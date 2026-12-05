// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_CORE_TRAP_HANDLER_H_
#define OZ3_CORE_TRAP_HANDLER_H_

#include <cstdint>

namespace oz3 {

//==============================================================================
// TrapHandler
//==============================================================================

// Decides whether a core whose trap is set stops the processor before it
// fetches an instruction (see Processor::SetTrap).
class TrapHandler {
 public:
  virtual ~TrapHandler() = default;

  // Called when `core` traps before it fetches the instruction at `address` in
  // physical memory bank `bank`. Returns true to stop the processor there, or
  // false to let the core run on.
  //
  // This is called from within Processor::Execute, so it must not execute the
  // processor. It may set or clear the trap on any core (Processor::SetTrap),
  // which each core takes at its next instruction.
  virtual bool ShouldStop(int core, int bank, uint16_t address) = 0;

 protected:
  friend class Processor;

  // Called once Processor::Execute has finished the cycle a stop came in, just
  // before it returns, with the cores that stopped, a bit for each core index,
  // after ShouldStop has been called for every core that trapped in that
  // cycle. As in ShouldStop, it must not execute the processor, and may set or
  // clear the trap on any core.
  virtual void OnStopped(uint8_t cores) {}

  // Called when Processor::Execute resumes after a stop, ending the stopped
  // cores' traps, before it runs any cycle (so also when executing 0 cycles).
  // A handler set while the processor was stopped is called too, though it
  // wasn't told of the stop.
  // As in ShouldStop, it must not execute the processor, and may set or clear
  // the trap on any core.
  virtual void OnResumed() {}

  // Called when the processor this is the handler of is destroyed, after which
  // it is never called again.
  virtual void OnProcessorDestroyed() {}
};

}  // namespace oz3

#endif  // OZ3_CORE_TRAP_HANDLER_H_
