// Copyright (c) 2024 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_CORE_BASE_CORE_TEST_H_
#define OZ3_CORE_BASE_CORE_TEST_H_

#include <cstdint>
#include <memory>
#include <vector>

#include "absl/container/flat_hash_map.h"
#include "absl/functional/function_ref.h"
#include "absl/log/log.h"
#include "gb/base/context.h"
#include "gtest/gtest.h"
#include "oz3/core/core_types.h"
#include "oz3/core/cpu_core.h"
#include "oz3/core/memory_bank.h"
#include "oz3/core/processor.h"
#include "oz3/core/processor_config.h"

namespace oz3 {

class BaseCoreTest : public testing::Test {
 protected:
  struct InitConfig {
    int num_cores = 1;
    int num_memory_banks = 1;
    int num_ports = 0;
    int64_t clock_hz = ProcessorConfig::kDefaultClockHz;
    std::vector<std::shared_ptr<const DeviceFactory>> devices;
    gb::Context context;  // The processor's, for its devices.
  };

  struct RegisterValue {
    RegisterValue(int in_index, int in_value)
        : index(in_index), value(in_value) {}
    int index;
    uint16_t value;
  };

  struct Arg {
    Arg() : value(0) {}
    Arg(int in_value) : value(in_value) {}
    Arg(const char* in_macro_code, int in_value = 0)
        : macro_code(in_macro_code), value(in_value) {}
    Arg(std::string_view in_macro_code, int in_value = 0)
        : macro_code(in_macro_code), value(in_value) {}

    std::string_view macro_code;
    uint16_t value;
  };

  // Helper class to sequentially write code and read/write data ina MemoryBank.
  class MemAccessor {
   public:
    MemAccessor() = default;
    MemAccessor(MemoryBank* memory_bank, uint16_t address = 0)
        : memory_bank_(memory_bank),
          mem_(memory_bank->GetMem(0, memory_bank->GetMemorySize())),
          address_(address) {
      CHECK(memory_bank->GetMemoryStart() == 0);
    }

    void SetBank(MemoryBank* memory_bank, uint16_t address = 0) {
      CHECK(memory_bank->GetMemoryStart() == 0);
      memory_bank_ = memory_bank;
      mem_ = memory_bank->GetMem(0, memory_bank->GetMemorySize());
      address_ = address;
    }

    MemoryBank* GetBank() { return memory_bank_; }
    const MemoryBank* GetBank() const { return memory_bank_; }

    uint16_t GetAddress() const { return address_; }

    MemAccessor& SetAddress(uint16_t address) {
      address_ = address;
      return *this;
    }

    MemAccessor& AddValue(uint16_t value) {
      mem_[address_++] = value;
      return *this;
    }

    MemAccessor& AddValue32(uint32_t value) {
      mem_[address_++] = value & 0xFFFF;
      mem_[address_++] = value >> 16;
      return *this;
    }

    uint16_t AddNopGetAddress() {
      mem_[address_++] = 0;
      return address_;
    }

    MemAccessor& PushValue(uint16_t value) {
      mem_[--address_] = value;
      return *this;
    }

    MemAccessor& PushValue32(uint32_t value) {
      mem_[--address_] = value >> 16;
      mem_[--address_] = value & 0xFFFF;
      return *this;
    }

    uint16_t GetValue() { return mem_[address_++]; }

    uint32_t GetValue32() {
      uint32_t value = mem_[address_++];
      value |= static_cast<uint32_t>(mem_[address_++]) << 16;
      return value;
    }

   private:
    MemoryBank* memory_bank_ = nullptr;
    absl::Span<uint16_t> mem_;
    uint16_t address_ = 0;
  };

  // Helper class to fetch and update the state of a CpuCore.
  struct CoreState {
    explicit CoreState(CpuCore& core) : core(core) { Update(); }

    // Locks and then resets the core.
    void ResetCore(CpuCore::ResetParams reset_params = {});

    // Locks and then sets the specified register values.
    void SetRegisters(absl::Span<const RegisterValue> values);

    // Updates the cached state of the core. This is done automatically when the
    // Execute*() methods are called.
    void Update();

    // Direct access to the core
    CpuCore& core;

    // Cached state of the core
    CpuCore::Registers r;
    const uint16_t& r0 = r[CpuCore::R0];
    const uint16_t& r1 = r[CpuCore::R1];
    const uint16_t& r2 = r[CpuCore::R2];
    const uint16_t& r3 = r[CpuCore::R3];
    const uint16_t& r4 = r[CpuCore::R4];
    const uint16_t& r5 = r[CpuCore::R5];
    const uint16_t& r6 = r[CpuCore::R6];
    const uint16_t& r7 = r[CpuCore::R7];
    uint32_t d0() const {
      return static_cast<uint32_t>(r[CpuCore::D0]) |
             (static_cast<uint32_t>(r[CpuCore::D0 + 1]) << 16);
    }
    uint32_t d1() const {
      return static_cast<uint32_t>(r[CpuCore::D1]) |
             (static_cast<uint32_t>(r[CpuCore::D1 + 1]) << 16);
    }
    uint32_t d2() const {
      return static_cast<uint32_t>(r[CpuCore::D2]) |
             (static_cast<uint32_t>(r[CpuCore::D2 + 1]) << 16);
    }
    uint32_t d3() const {
      return static_cast<uint32_t>(r[CpuCore::D3]) |
             (static_cast<uint32_t>(r[CpuCore::D3 + 1]) << 16);
    }
    const uint16_t& bc = r[CpuCore::BC];
    const uint16_t& bs = r[CpuCore::BS];
    const uint16_t& bd = r[CpuCore::BD];
    const uint16_t& be = r[CpuCore::BE];
    const uint16_t& mb = r[CpuCore::MB];
    const uint16_t& ip = r[CpuCore::IP];
    const uint16_t& fp = r[CpuCore::FP];
    const uint16_t& sp = r[CpuCore::SP];

    const uint16_t& st = r[CpuCore::ST];

    const uint16_t& c0 = r[CpuCore::C0];
    const uint16_t& c1 = r[CpuCore::C1];
    const uint16_t& c2 = r[CpuCore::C2];

    // Accessors for the memory banks accessed by this core.
    MemAccessor code;
    MemAccessor stack;
    MemAccessor data;
    MemAccessor extra;
  };

  // The most cycles ExecuteUntil runs before it gives up, so a test whose
  // program never reaches its condition fails rather than hangs.
  static constexpr Cycles kMaxExecuteUntilCycles = 1'000'000;

  BaseCoreTest(const InstructionSetDef& def,
               std::shared_ptr<const InstructionSet> instruction_set)
      : def_(def), instruction_set_(std::move(instruction_set)) {}
  BaseCoreTest(const BaseCoreTest&) = delete;
  BaseCoreTest& operator=(const BaseCoreTest&) = delete;
  ~BaseCoreTest() = default;

  // Initializes the processor and cores. This must be called first before any
  // other calls can be made. Calling it again replaces the processor and its
  // cores with new ones.
  bool Init() { return Init(InitConfig()); }
  bool Init(InitConfig config);

  // Initializes the processor and cores, and then resets each core, setting the
  // memory banks to cores in a round robin fashion, the exception being the
  // EXTRA bank which is set to the last memory bank. The BD register is set to
  // to 1000 and the BE register is set to 2000. The BC, BS, IP, FP, and SP
  // registers are all left at zero. Interrupts are enabled.
  bool InitAndReset() { return InitAndReset(InitConfig()); }
  bool InitAndReset(InitConfig config);

  // Destroys the processor, and its devices, so a test can check what they
  // leave behind. Nothing that uses the processor may be called after.
  void DestroyProcessor() {
    states_.clear();
    processor_.reset();
  }

  // Returns the processor, such as to load a program into it. Init() must have
  // been called.
  Processor& GetProcessor() {
    CHECK(processor_ != nullptr);
    return *processor_;
  }

  // Returns the core state for the specified core
  CoreState& GetState(int core_index = 0) {
    CHECK(core_index >= 0 && core_index < processor_->GetNumCores());
    return states_[core_index];
  }

  // Returns the memory bank for the specified index.
  MemAccessor GetMemory(int bank_index = 0) {
    CHECK(bank_index >= 0 && bank_index < kMaxMemoryBanks);
    return MemAccessor(processor_->GetMemory(bank_index));
  }

  // Returns the port for the specified index.
  Port& GetPort(int port_index) {
    CHECK(port_index >= 0 && port_index < processor_->GetNumPorts());
    return processor_->GetPort(port_index);
  }

  // Locks the port at the specified index.
  std::unique_ptr<Lock> LockPort(int port_index) {
    CHECK(port_index >= 0 && port_index < processor_->GetNumPorts());
    return processor_->LockPort(port_index);
  }

  // Returns the mailbox from core `from_core` to core `to_core`.
  Port& GetMailbox(int from_core, int to_core) {
    CheckMailbox(from_core, to_core);
    return processor_->GetMailbox(from_core, to_core);
  }

  // Locks the mailbox from core `from_core` to core `to_core`.
  std::unique_ptr<Lock> LockMailbox(int from_core, int to_core) {
    CheckMailbox(from_core, to_core);
    return processor_->LockMailbox(from_core, to_core);
  }

  // Encodes an instruction based on the instruction set.
  uint16_t Encode(uint8_t op, Arg a = {}, Arg b = {});
  uint16_t Encode(std::string_view op_name, Arg a = {}, Arg b = {});

  // Returns the number of cycles executed so far by the processor.
  Cycles GetCycles() const { return processor_->GetCycles(); }

  // Executes the specified number of cycles, resuming after any stop (see
  // Processor::Execute), then updates every core's state.
  void Execute(Cycles cycles) {
    while (cycles > 0) {
      cycles -= processor_->Execute(cycles);
    }
    for (CoreState& state : states_) {
      state.Update();
    }
  }

  // Executes the processor a cycle at a time until `condition` is met, which is
  // checked after each cycle. Returns false if the core goes idle, its IP
  // passes 1000, or kMaxExecuteUntilCycles pass first.
  bool ExecuteUntil(int core_index, absl::FunctionRef<bool()> condition);
  bool ExecuteUntil(absl::FunctionRef<bool()> condition) {
    return ExecuteUntil(0, condition);
  }
  bool ExecuteUntilIp(int core_index, uint16_t ip) {
    CHECK(core_index >= 0 && core_index < states_.size());
    auto& state = states_[core_index];
    return ExecuteUntil(core_index, [&] { return state.ip == ip; });
  }
  bool ExecuteUntilIp(uint16_t ip) { return ExecuteUntilIp(0, ip); }

  // Executes until the core is idle (halted, or never started). Returns false
  // if its IP passes 1000, or kMaxExecuteUntilCycles pass first.
  bool ExecuteUntilHalt(int core_index = 0) {
    ExecuteUntil(core_index, [] { return false; });
    return states_[core_index].core.GetState() == CpuCore::State::kIdle;
  }

  // Executes until core 0's IP reaches `ip`, which must be just past a NOP (as
  // returned by MemAccessor::AddNopGetAddress). Returns the number of cycles
  // the core executed before the NOP, or -1 if the core halts or IP passes
  // 1000 first (see ExecuteUntil).
  //
  // This is how a test times instructions: an instruction can end partway
  // through one of the core's steps, with the next instruction starting in the
  // same step, but the step that fetches a NOP always ends before the next
  // instruction starts. When this returns, the core is still executing the
  // NOP (the default NOP is "UL;"), and a running core goes straight from the
  // end of one instruction to fetching the next, so CoreState::SetRegisters
  // can't be used between timed instructions. Set registers with untimed
  // instructions instead.
  Cycles CyclesUntilIp(uint16_t ip) {
    return CyclesUntilIp(ip, [] {});
  }

  // As above, and calls `each_cycle` after every cycle, such as to run a fake
  // device.
  Cycles CyclesUntilIp(uint16_t ip, absl::FunctionRef<void()> each_cycle);

 private:
  uint16_t DoEncode(const InstructionDef& instruction, Arg a, Arg b);

  void CheckMailbox(int from_core, int to_core) const {
    CHECK(from_core >= 0 && from_core < processor_->GetNumCores());
    CHECK(to_core >= 0 && to_core < processor_->GetNumCores());
  }

  const InstructionSetDef def_;
  std::shared_ptr<const InstructionSet> instruction_set_;
  absl::flat_hash_map<uint8_t, InstructionDef> instructions_by_op_;
  absl::flat_hash_map<std::string_view, InstructionDef> instructions_by_name_;
  absl::flat_hash_map<std::string_view, MacroDef> macros_;
  std::unique_ptr<Processor> processor_;
  std::vector<CoreState> states_;
};

}  // namespace oz3

#endif  // OZ3_CORE_BASE_CORE_TEST_H_
