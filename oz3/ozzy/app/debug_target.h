// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_DEBUG_TARGET_H_
#define OZ3_OZZY_APP_DEBUG_TARGET_H_

#include <string_view>

#include "absl/log/check.h"
#include "oz3/core/processor.h"
#include "oz3/debugger/debugger.h"

namespace oz3 {

// What the debugger's views show, which each reads at its Update: the Ozzy
// while it is stopped (live), the last stop while it runs on (frozen), or
// nothing, before the first stop and once the Ozzy is gone (none). One owner
// changes it, and the views only read it.
class DebugTarget final {
 public:
  enum class Mode {
    kNone,    // No stop: a view says so, with kNoneText.
    kLive,    // The Ozzy is stopped: a view reads the processor.
    kFrozen,  // The Ozzy runs on: a view keeps the last stop's, faint.
  };

  // The line a view shows with no stop.
  static constexpr std::string_view kNoneText = "The Ozzy isn't stopped.";

  DebugTarget() = default;

  Mode GetMode() const { return mode_; }

  // The debugger and the processor stopped in it, while live, and otherwise
  // null, so a view never reads a processor that isn't stopped.
  const Debugger* GetDebugger() const { return debugger_; }
  const Processor* GetProcessor() const { return processor_; }

  // The current core, which steps run and the views show.
  int GetCore() const { return core_; }

  // Makes the target live: `processor`, stopped in `debugger`, with `core`,
  // one of its cores, the current core. Both must outlive the views, or the
  // target must stop being live first.
  void SetLive(const Debugger* debugger, const Processor* processor, int core) {
    mode_ = Mode::kLive;
    debugger_ = debugger;
    processor_ = processor;
    SetCore(core);
  }

  // Makes `core` the current core, which must be one of a live target's
  // cores.
  void SetCore(int core) {
    CHECK(processor_ == nullptr ||
          (core >= 0 && core < processor_->GetNumCores()))
        << "Core " << core << " isn't one of the processor's";
    core_ = core;
  }

  // Freezes a live target, letting go of the processor, as it runs on, so the
  // views keep what they read at their last Update while it was live. A
  // target that isn't live stays as it is.
  void Freeze() {
    if (mode_ == Mode::kLive) {
      mode_ = Mode::kFrozen;
      debugger_ = nullptr;
      processor_ = nullptr;
    }
  }

  // Makes the target none, as the Ozzy is gone.
  void Clear() { *this = DebugTarget(); }

 private:
  Mode mode_ = Mode::kNone;
  const Debugger* debugger_ = nullptr;
  const Processor* processor_ = nullptr;
  int core_ = 0;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_DEBUG_TARGET_H_
