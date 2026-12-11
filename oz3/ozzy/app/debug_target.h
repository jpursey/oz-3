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

// The Ozzy as the debugger's views see it, which each reads at its Update: off,
// running, or stopped in the debugger, and the current core. One owner changes
// it (DebuggerViews), and views only read it, the machine view included, which
// reads its stops. The owner updates the debugger's views each time it sets the
// Ozzy off, as a restart can power the Ozzy on again before they next update.
class DebugTarget final {
 public:
  enum class State {
    kOff,      // The Ozzy is off: there is none.
    kRunning,  // The Ozzy is on and running.
    kStopped,  // The Ozzy is stopped in the debugger.
  };

  // What a view that shows only a stop says while the Ozzy isn't stopped.
  static constexpr std::string_view kNotStoppedText = "The Ozzy isn't stopped.";

  DebugTarget() = default;

  State GetState() const { return state_; }

  // The debugger and the processor stopped in it, while stopped, and
  // otherwise null, so a view never reads a processor that isn't stopped.
  const Debugger* GetDebugger() const { return debugger_; }
  const Processor* GetProcessor() const { return processor_; }

  // The current core, which steps run and the code view shows.
  int GetCore() const { return core_; }

  // How many times the current core has been selected, which only grows: by
  // each stop on a core other than the current one, each SetCore, even naming
  // the current core, and each SetOff. A stop on the core that is already
  // current doesn't count. A view showing a core of its own shows the current
  // core again each time it is selected.
  int GetCoreSelectCount() const { return core_select_count_; }

  // How many times the Ozzy has stopped, which only grows: at each SetStopped.
  // Its memory and registers change only between stops, so a view that read
  // them at a stop (as the machine view reads the screen) reads them again only
  // when this moves.
  int GetStopCount() const { return stop_count_; }

  // Sets the Ozzy off, with core 0 the current core.
  void SetOff() {
    state_ = State::kOff;
    debugger_ = nullptr;
    processor_ = nullptr;
    SelectCore(0, /*even_if_current=*/true);
  }

  // Sets the Ozzy running, as it powers on.
  void SetRunning() {
    state_ = State::kRunning;
    debugger_ = nullptr;
    processor_ = nullptr;
  }

  // Sets the Ozzy stopped: `processor`, stopped in `debugger`, with `core`, one
  // of its cores, the current core. Both must outlive the views, or the target
  // must stop being stopped first.
  void SetStopped(const Debugger* debugger, const Processor* processor,
                  int core) {
    CHECK(debugger != nullptr && processor != nullptr);
    state_ = State::kStopped;
    ++stop_count_;
    debugger_ = debugger;
    processor_ = processor;
    SelectCore(core, /*even_if_current=*/false);
  }

  // Sets a stopped Ozzy running, as its stop ends. An Ozzy that is off stays
  // off, as when the stop ends because it powers off.
  void EndStop() {
    if (state_ == State::kStopped) {
      SetRunning();
    }
  }

  // Chooses `core` as the current core, as `core N` does, which must be one of
  // a stopped processor's cores.
  void SetCore(int core) { SelectCore(core, /*even_if_current=*/true); }

 private:
  // Makes `core` the current core, which must be one of a stopped processor's
  // cores, counting it as selected if it isn't the current core already, or
  // `even_if_current`.
  void SelectCore(int core, bool even_if_current) {
    CHECK(processor_ == nullptr ||
          (core >= 0 && core < processor_->GetNumCores()))
        << "Core " << core << " isn't one of the processor's";
    if (even_if_current || core != core_) {
      ++core_select_count_;
    }
    core_ = core;
  }

  State state_ = State::kOff;
  const Debugger* debugger_ = nullptr;
  const Processor* processor_ = nullptr;
  int core_ = 0;
  int core_select_count_ = 0;
  int stop_count_ = 0;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_DEBUG_TARGET_H_
