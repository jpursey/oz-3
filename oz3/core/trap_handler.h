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

// Decides whether a core whose trap flag (T) is set stops the processor before
// it fetches an instruction (see Processor::SetTrapHandler).
class TrapHandler {
 public:
  virtual ~TrapHandler() = default;

  // Called when `core`, whose T flag is set, traps before it fetches the
  // instruction at `address` in physical memory bank `bank`. Returns true to
  // stop the processor there, or false to let the core run on.
  //
  // This is called from within Processor::Execute, so it must not execute the
  // processor. It may set or clear T on any core (Processor::SetTrap), which
  // each core takes at its next instruction.
  virtual bool ShouldStop(int core, int bank, uint16_t address) = 0;

 protected:
  friend class Processor;

  // Called when the processor this is the handler of is destroyed, after which
  // it is never called again.
  virtual void OnProcessorDestroyed() {}
};

}  // namespace oz3

#endif  // OZ3_CORE_TRAP_HANDLER_H_
