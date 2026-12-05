// Copyright (c) 2024 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_CORE_PROCESSOR_H_
#define OZ3_CORE_PROCESSOR_H_

#include <memory>
#include <string_view>
#include <vector>

#include "gb/base/context.h"
#include "gb/base/validated_context.h"
#include "gb/container/array.h"
#include "oz3/core/core_types.h"
#include "oz3/core/execution_component.h"
#include "oz3/core/port.h"
#include "oz3/core/processor_config.h"
#include "oz3/core/trap_handler.h"

namespace oz3 {

//==============================================================================
// Processor
//==============================================================================

// The Processor class manages and simulates all OZ-3 components as a single
// virtual machine.
class Processor final {
 public:
  //----------------------------------------------------------------------------
  // Types
  //----------------------------------------------------------------------------

  // What the Processor takes from its context: nothing of its own. It only
  // keeps the context for its devices.
  using Contract = gb::ContextContract<>;

  //----------------------------------------------------------------------------
  // Construction / Destruction
  //----------------------------------------------------------------------------

  // Creates a new Processor with the specified configuration, which must be
  // valid (see ProcessorConfig::Validate).
  //
  // The Processor gives `contract`'s context to each device's factory as it
  // creates the device. The context must meet every device's contract (see
  // DeviceFactory::CreateDevice), such as by holding the host's clock for the
  // devices that need it. A context the contract owns lives as long as the
  // devices that keep it; any other must outlive the Processor.
  explicit Processor(const ProcessorConfig& config,
                     Contract contract = gb::Context());

  Processor(const Processor&) = delete;
  Processor& operator=(const Processor&) = delete;
  ~Processor();

  //----------------------------------------------------------------------------
  // Accessors
  //----------------------------------------------------------------------------

  // Returns the MemoryBank at the specified index.
  //
  // The index must be in the range [0, kMaxMemoryBanks). There always is a
  // fully functional MemoryBank object, even if it does not have any physical
  // memory or external memory maps.
  MemoryBank* GetMemory(int bank_index);
  const MemoryBank* GetMemory(int bank_index) const;

  // Returns the number of cores in the processor.
  int GetNumCores() const;

  // Returns the core at the specified index.
  //
  // The index must be in the range [0, GetNumCores()-1].
  CpuCore* GetCore(int core_index);
  const CpuCore* GetCore(int core_index) const;

  // Returns the number of ports in the processor.
  int GetNumPorts() const { return ports_.GetCount(); }

  // Returns the port at the specified index.
  //
  // The index must be in the range [0, GetNumPorts()-1].
  Port& GetPort(int port_index);

  // Locks the port at the specified index. A lock granted later wakes
  // `component`, if one is given, as Lockable::RequestLock describes.
  //
  // The index must be in the range [0, GetNumPorts()-1].
  std::unique_ptr<Lock> LockPort(int port_index,
                                 ExecutionComponent* component = nullptr);

  // Returns the mailbox from core `from_core` to core `to_core`: a port that
  // only those two cores reach, on port numbers of their own (see
  // kMailboxSendPort). A core may send to itself, so the cores may be the same.
  //
  // Both cores must be in the range [0, GetNumCores()-1].
  Port& GetMailbox(int from_core, int to_core);

  // Locks the mailbox from core `from_core` to core `to_core`, as for
  // GetMailbox.
  std::unique_ptr<Lock> LockMailbox(int from_core, int to_core);

  // Returns the device with the specified name, or null if this processor has
  // none.
  Device* GetDevice(std::string_view name);

  // Returns the clock rate, in cycles per second (see
  // ProcessorConfig::SetClockHz).
  int64_t GetClockHz() const { return clock_hz_; }

  // Returns the number of cycles that have been executed.
  Cycles GetCycles() const;

  // Returns the cores that stopped the last Execute, a bit for each core index,
  // or 0 if it ran every cycle it was given.
  uint8_t GetStoppedCores() const { return stopped_cores_; }

  //----------------------------------------------------------------------------
  // Operations
  //----------------------------------------------------------------------------

  // Executes the processor for at most the specified number of cycles, and
  // returns the cycles it ran.
  //
  // This simulates all executable components of the processor in sync. Each
  // cycle runs the cores in index order, and then the devices in the order
  // they were added, skipping any that are asleep.
  //
  // A core whose trap is set can stop the processor before it fetches an
  // instruction (see SetTrap). Execute then finishes the cycle the stop
  // came in, and returns early, with the cores that stopped in it in
  // GetStoppedCores(). Executing again carries on from there exactly as if it
  // had never stopped: a stop takes no cycles. The trap handler is told of the
  // stop as Execute returns (TrapHandler::OnStopped), and when the next Execute
  // resumes from it (TrapHandler::OnResumed).
  //
  // This is a public function for the game, and components must therefore *not*
  // execute this function.
  Cycles Execute(Cycles cycles);

  // Raises the interrupt on the cores in `cores`, a mask with one bit for each
  // core index, ignoring bits for cores the processor doesn't have.
  //
  // The interrupt must be in the range [0, CpuCore::kInterruptCount). Returns
  // the mask of cores it was newly raised on, so 0 means it was a duplicate on
  // all of them (already pending on each, or `cores` names none of its cores).
  uint8_t RaiseInterrupt(int interrupt, uint8_t cores = kAllCores);

  // Raises the interrupt as a shared interrupt on the cores in `cores`, as
  // RaiseInterrupt does, so that only one of them handles it.
  //
  // It is pending on each of the cores until that core takes it. A core without
  // a handler for it drops it, on itself alone. The first core to take it with
  // a handler takes it from every core it is pending on, so the others never
  // see it. Returns the mask of cores it was newly raised on, so 0 means it was
  // already pending as a shared interrupt on each of them.
  uint8_t RaiseSharedInterrupt(int interrupt, uint8_t cores = kAllCores);

  // Sets or clears the trap on the cores in `cores`, a mask as for
  // RaiseInterrupt. A core whose trap is set traps before it fetches each
  // instruction, including an interrupt handler's first: it stops the
  // processor, unless the trap handler lets it run on (see SetTrapHandler).
  // An idle or waiting core fetches nothing, so it traps only once it runs.
  //
  // Like raising an interrupt, this takes no lock and may be done at any time.
  // Each core takes the new value as it starts its next instruction, so a trap
  // never changes partway through one. So a core stopped before an instruction
  // takes it at the instruction after, and a core that took a trap and is
  // waiting for its CODE lock still traps once it has it. A program can't see
  // a core's trap.
  void SetTrap(uint8_t cores, bool trap);

  // Sets the handler that a core asks at each trap whether to stop the
  // processor. With no handler (null), every trap stops it.
  //
  // A processor has at most one handler: setting one while another is set fails
  // a CHECK, so clear it first. The handler must stay valid while it is set,
  // and is told when the processor is destroyed.
  void SetTrapHandler(TrapHandler* handler);

 private:
  //----------------------------------------------------------------------------
  // Implementation
  //----------------------------------------------------------------------------

  uint8_t DoRaiseInterrupt(int interrupt, uint8_t cores, bool shared);

  // Called when core `core_index` has trapped in its step of the current
  // cycle: stops the processor, or lets the core run on in the same cycle, as
  // the trap handler says.
  void HandleTrap(int core_index);

  // Returns the index in mailboxes_ of the mailbox from `from_core` to
  // `to_core`.
  int GetMailboxIndex(int from_core, int to_core) const;

  // Returns the step order (see ExecutionComponent::AttachClock) of the device
  // at `index` in devices_. Each cycle steps the cores in index order, and
  // then the devices in the order added.
  int GetDeviceStepOrder(int index) const;

  // The clock is declared first, so it is destroyed last: a component
  // destroyed while it holds a lock grants it, which can wake a device.
  ProcessorClock clock_;

  // The devices are declared next, so they are destroyed after everything
  // else they use.
  std::vector<std::unique_ptr<Device>> devices_;

  gb::Array<std::unique_ptr<MemoryBank>, kMaxMemoryBanks> banks_;
  gb::Array<std::unique_ptr<CpuCore>, kMaxCores> cores_;
  int num_cores_ = 0;
  PortBank ports_;

  // A mailbox for every pair of cores a processor can have, whether it has
  // them or not, so a mailbox's index doesn't depend on the core count.
  PortBank mailboxes_;

  const int64_t clock_hz_;

  TrapHandler* trap_handler_ = nullptr;

  // The cores that stopped the last Execute. Each is in its trap, which the
  // next Execute ends, so the core fetches in its next step.
  uint8_t stopped_cores_ = 0;
};
static_assert(sizeof(Processor) <= 1024, "Processor is too large");

//==============================================================================
// Processor inlines
//==============================================================================

inline MemoryBank* Processor::GetMemory(int bank_index) {
  return banks_[bank_index].get();
}

inline const MemoryBank* Processor::GetMemory(int bank_index) const {
  DCHECK(bank_index >= 0 && bank_index < kMaxMemoryBanks);
  return banks_[bank_index].get();
}

inline int Processor::GetNumCores() const { return num_cores_; }

inline CpuCore* Processor::GetCore(int core_index) {
  DCHECK(core_index >= 0 && core_index < num_cores_);
  return cores_[core_index].get();
}

inline const CpuCore* Processor::GetCore(int core_index) const {
  DCHECK(core_index >= 0 && core_index < num_cores_);
  return cores_[core_index].get();
}

inline Port& Processor::GetPort(int port_index) {
  DCHECK(port_index >= 0 && port_index < ports_.GetCount());
  return ports_.GetPort(port_index);
}

inline std::unique_ptr<Lock> Processor::LockPort(
    int port_index, ExecutionComponent* component) {
  DCHECK(port_index >= 0 && port_index < ports_.GetCount());
  return ports_.LockPort(port_index, component);
}

inline int Processor::GetDeviceStepOrder(int index) const {
  return num_cores_ + index;
}

inline int Processor::GetMailboxIndex(int from_core, int to_core) const {
  DCHECK(from_core >= 0 && from_core < num_cores_);
  DCHECK(to_core >= 0 && to_core < num_cores_);
  return from_core * kMaxCores + to_core;
}

inline Port& Processor::GetMailbox(int from_core, int to_core) {
  return mailboxes_.GetPort(GetMailboxIndex(from_core, to_core));
}

inline std::unique_ptr<Lock> Processor::LockMailbox(int from_core,
                                                    int to_core) {
  return mailboxes_.LockPort(GetMailboxIndex(from_core, to_core));
}

inline Cycles Processor::GetCycles() const { return clock_.cycles; }

}  // namespace oz3

#endif  // OZ3_CORE_PROCESSOR_H_
