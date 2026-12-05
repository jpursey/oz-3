// Copyright (c) 2024 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/core/processor.h"

#include <array>
#include <cstdint>
#include <memory>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/log/check.h"
#include "oz3/core/cpu_core.h"
#include "oz3/core/device.h"
#include "oz3/core/device_config.h"
#include "oz3/core/device_factory.h"
#include "oz3/core/memory_bank.h"
#include "oz3/core/memory_map.h"

namespace oz3 {

Processor::Processor(const ProcessorConfig& config, Contract contract)
    : ports_(config.GetPortCount()),
      mailboxes_(kMaxCores * kMaxCores),
      clock_hz_(config.GetClockHz()) {
  DCHECK_OK(config.Validate());
  gb::ValidatedContext context(std::move(contract));
  CHECK(context.IsValid()) << "The processor has no context";
  std::array<std::vector<MemoryMapPages>, kMaxMemoryBanks> bank_maps;
  for (const std::shared_ptr<const DeviceFactory>& factory :
       config.GetDevices()) {
    const DeviceConfig& device_config = factory->GetConfig();
    std::unique_ptr<Device> device = factory->CreateDevice(context);
    CHECK(device != nullptr)
        << device_config.name << " doesn't meet its contract in the context";
    MemoryMap* const map = device->GetMemoryMap();
    const DeviceMemory& memory = device_config.memory;
    if (memory.pages.page_count > 0) {
      DCHECK(map != nullptr)
          << device_config.name << " has pages, but no memory map";
      bank_maps[memory.bank].push_back(
          {.map = map, .pages = memory.pages, .masks = memory.masks});
    } else {
      DCHECK(map == nullptr)
          << device_config.name << " has a memory map, but no pages";
    }
    for (int port : device_config.ports) {
      ports_.GetPort(port).AddComponent({}, device.get());
    }
    devices_.push_back(std::move(device));
  }
  auto bank_configs = config.GetMemoryBankConfigs();
  for (int i = 0; i < kMaxMemoryBanks; ++i) {
    banks_[i] = std::make_unique<MemoryBank>(bank_configs[i], bank_maps[i]);
    banks_[i]->AttachProcessor({}, this);
  }
  for (const CpuCoreConfig& core_config : config.GetCpuCoreConfigs()) {
    cores_[num_cores_] = std::make_unique<CpuCore>(core_config, num_cores_);
    cores_[num_cores_]->AttachProcessor({}, this);
    cores_[num_cores_]->AttachClock({}, &clock_, num_cores_);
    ++num_cores_;
  }
  for (int i = 0; i < static_cast<int>(devices_.size()); ++i) {
    devices_[i]->AttachProcessor({}, this);
    devices_[i]->AttachClock({}, &clock_, GetDeviceStepOrder(i));
  }
}

Processor::~Processor() {
  if (trap_handler_ != nullptr) {
    trap_handler_->OnProcessorDestroyed();
  }
}

Device* Processor::GetDevice(std::string_view name) {
  for (const std::unique_ptr<Device>& device : devices_) {
    if (device->GetName() == name) {
      return device.get();
    }
  }
  return nullptr;
}

Cycles Processor::Execute(Cycles cycles) {
  // Cores that stopped the last Execute fetch the instruction they stopped
  // before in their next step, which is still due, so the first cycle runs it.
  // Only a core still in its trap has one to end. Nothing takes a stopped core
  // out of it, as resetting a core and CRUN both need its lock, which a stopped
  // core never grants, but a core in any other state is left as it is.
  if (stopped_cores_ != 0) {
    for (int i = 0; i < num_cores_; ++i) {
      if ((stopped_cores_ & (1 << i)) != 0 &&
          cores_[i]->GetState() == CpuCore::State::kTrap) {
        cores_[i]->EndTrap({});
      }
    }
    stopped_cores_ = 0;
  }

  Cycles executed = 0;
  while (executed < cycles && stopped_cores_ == 0) {
    ++executed;
    const Cycles cycle = ++clock_.cycles;
    for (int i = 0; i < num_cores_; ++i) {
      CpuCore* const core = cores_[i].get();
      if (core->GetDueCycle() < cycle) {
        clock_.step = i;
        core->Step({});
        if (core->GetState() == CpuCore::State::kTrap) [[unlikely]] {
          HandleTrap(i);
        }
        DCHECK(core->GetDueCycle() >= cycle || (stopped_cores_ & (1 << i)) != 0)
            << "Core " << i << " ended a step without a cycle, not at a trap";
      }
    }
    int step = GetDeviceStepOrder(0);
    for (const std::unique_ptr<Device>& device : devices_) {
      if (device->GetDueCycle() < cycle) {
        clock_.step = step;
        device->Step({});
      }
      ++step;
    }
  }
  clock_.step = ProcessorClock::kStepsDone;
  return executed;
}

uint8_t Processor::RaiseInterrupt(int interrupt, uint8_t cores) {
  return DoRaiseInterrupt(interrupt, cores, /*shared=*/false);
}

uint8_t Processor::RaiseSharedInterrupt(int interrupt, uint8_t cores) {
  return DoRaiseInterrupt(interrupt, cores, /*shared=*/true);
}

void Processor::SetTrap(uint8_t cores, bool trap) {
  for (int i = 0; i < num_cores_; ++i) {
    if ((cores & (1 << i)) != 0) {
      cores_[i]->SetTrap(trap);
    }
  }
}

void Processor::SetTrapHandler(TrapHandler* handler) {
  CHECK(handler == nullptr || trap_handler_ == nullptr)
      << "The processor already has a trap handler";
  trap_handler_ = handler;
}

void Processor::HandleTrap(int core_index) {
  CpuCore* const core = cores_[core_index].get();
  if (trap_handler_ == nullptr ||
      trap_handler_->ShouldStop(core_index, core->GetTrapBank(),
                                core->GetTrapAddress())) {
    stopped_cores_ |= static_cast<uint8_t>(1 << core_index);
    return;
  }
  core->EndTrap({});
  core->Step({});
}

uint8_t Processor::DoRaiseInterrupt(int interrupt, uint8_t cores, bool shared) {
  DCHECK(interrupt >= 0 && interrupt < CpuCore::kInterruptCount);
  uint8_t raised = 0;
  for (int i = 0; i < num_cores_; ++i) {
    const uint8_t core_bit = static_cast<uint8_t>(1 << i);
    if ((cores & core_bit) == 0) {
      continue;
    }
    if (shared ? cores_[i]->RaiseSharedInterrupt({}, interrupt)
               : cores_[i]->RaiseInterrupt(interrupt)) {
      raised |= core_bit;
    }
  }
  return raised;
}

}  // namespace oz3
