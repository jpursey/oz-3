// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_DEBUG_TARGET_H_
#define OZ3_OZZY_APP_DEBUG_TARGET_H_

#include "oz3/core/processor.h"
#include "oz3/debugger/debugger.h"

namespace oz3 {

// What the debugger's views show, which each reads at its Update: the Ozzy
// while it is stopped (live), the last stop while it runs on (frozen), or
// nothing, before the first stop and once the Ozzy is gone (none). One owner
// changes it, through the functions below, and the views only read it.
struct DebugTarget {
  enum class Mode {
    kNone,    // No stop: a view says so.
    kLive,    // The Ozzy is stopped: a view reads the processor.
    kFrozen,  // The Ozzy runs on: a view keeps the last stop's, faint.
  };

  Mode mode = Mode::kNone;

  // The debugger and the processor stopped in it, while live, and otherwise
  // null, so a view never reads a processor that isn't stopped.
  const Debugger* debugger = nullptr;
  const Processor* processor = nullptr;

  // The current core, which steps run and the views show.
  int core = 0;

  // Makes the target live: `processor`, stopped in `debugger`, with `core` the
  // current core. Both must outlive the views, or the target must stop being
  // live first.
  void SetLive(const Debugger* in_debugger, const Processor* in_processor,
               int in_core) {
    mode = Mode::kLive;
    debugger = in_debugger;
    processor = in_processor;
    core = in_core;
  }

  // Freezes a live target, letting go of the processor, as it runs on. A
  // target that isn't live stays as it is.
  void Freeze() {
    if (mode == Mode::kLive) {
      mode = Mode::kFrozen;
      debugger = nullptr;
      processor = nullptr;
    }
  }

  // Makes the target none, as the Ozzy is gone.
  void Clear() { *this = {}; }
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_DEBUG_TARGET_H_
