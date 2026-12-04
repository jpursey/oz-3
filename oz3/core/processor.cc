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
    cores_[num_cores_]->AttachClock({}, &cycles_);
    ++num_cores_;
  }
  for (const std::unique_ptr<Device>& device : devices_) {
    device->AttachProcessor({}, this);
    device->AttachClock({}, &cycles_);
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
  // Cores that stopped the last Execute finish their step of the cycle they
  // stopped in, which the other components have already run, before the next
  // cycle starts.
  if (stopped_cores_ != 0) {
    for (int i = 0; i < num_cores_; ++i) {
      if ((stopped_cores_ & (1 << i)) != 0) {
        cores_[i]->EndTrap({});
        cores_[i]->Step({});
      }
    }
    stopped_cores_ = 0;
  }

  Cycles executed = 0;
  while (executed < cycles && stopped_cores_ == 0) {
    ++executed;
    const Cycles cycle = ++cycles_;
    for (int i = 0; i < num_cores_; ++i) {
      CpuCore* const core = cores_[i].get();
      if (core->GetDueCycle() < cycle) {
        core->Step({});

        // A core ends a step without a cycle only when it traps.
        if (core->GetDueCycle() < cycle) [[unlikely]] {
          HandleTrap(i);
        }
      }
    }
    for (const std::unique_ptr<Device>& device : devices_) {
      if (device->GetDueCycle() < cycle) {
        device->Step({});
      }
    }
  }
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
  CHECK(core->GetState() == CpuCore::State::kTrap)
      << "Core " << core_index << " ended a step without a cycle, but not at "
      << "a trap";
  if (trap_handler_ == nullptr ||
      trap_handler_->ShouldStop(core_index, core->GetFetchBank(),
                                core->GetFetchAddress())) {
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
