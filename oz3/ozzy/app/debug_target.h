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
// changes it, and the views only read it.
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
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_DEBUG_TARGET_H_
