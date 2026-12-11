// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_APP_STATE_CONTEXT_H_
#define OZ3_OZZY_APP_APP_STATE_CONTEXT_H_

#include <cstdint>
#include <optional>
#include <string>
#include <string_view>

#include "absl/functional/any_invocable.h"
#include "absl/time/time.h"
#include "gb/base/validated_context.h"
#include "oz3/core/core_types.h"
#include "oz3/ozzy/app/debugger_views.h"
#include "oz3/ozzy/app/log_view.h"
#include "oz3/ozzy/app/machine_view.h"
#include "oz3/ozzy/app/ozzy_host.h"
#include "oz3/ozzy/app/panel.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/ui/command_registry.h"

namespace oz3 {

//==============================================================================
// What the app's states share
//
// The app's states (OffState, OnState, and its children RunState and
// BreakState) are in a state machine whose context holds what they share, each
// under its own type, which the app puts there and which outlives the state
// machine. Each state's contract names those it uses, from the constraints
// below.
//==============================================================================

// How an app's Ozzy ran, from its first power on, through each restart, to its
// last power off (what --stats writes).
struct OzzyAppStats {
  // The frames that ran the Ozzy.
  int64_t frames = 0;

  // The time from the frame before each of those frames to it, even where it
  // ran the Ozzy for less (at most RunState::kMaxRunTime). So the rates show
  // how fast the Ozzy ran in real time.
  absl::Duration time;

  // The time those frames took, without waiting for the next.
  absl::Duration frame_time;

  // The cycles those frames ran.
  Cycles cycles = 0;
};

// How fast the Ozzy is running.
struct OzzySpeed {
  // The cycles of the last second as a percent of the clock rate, while the
  // Ozzy runs, once it has run for a second.
  std::optional<int> percent;
};

// The active state's part of the status, which follows the Ozzy's power and
// clock rate. A state that sets it clears it as it exits.
class OzzyStatusPart final {
 public:
  std::string_view GetText() const { return text_; }

  // How many times the text has changed, which only grows.
  int GetChangeCount() const { return change_count_; }

  // Sets the text, a change only if it differs.
  void SetText(std::string_view text) {
    if (text != text_) {
      text_ = text;
      ++change_count_;
    }
  }

 private:
  std::string text_;
  int change_count_ = 0;
};

// Called with each Ozzy an app powers on, before it first runs.
using OzzyPowerOnCallback = absl::AnyInvocable<void(Ozzy& ozzy)>;

// REQUIRED: The host, with the Ozzy, its power, and its disks.
GB_CONTEXT_CONSTRAINT(kConstraintOzzyHost, kInRequired, OzzyHost);

// REQUIRED: The panel, and the parts of it that it hands out.
GB_CONTEXT_CONSTRAINT(kConstraintPanel, kInRequired, Panel);
GB_CONTEXT_CONSTRAINT(kConstraintCommandRegistry, kInRequired, CommandRegistry);
GB_CONTEXT_CONSTRAINT(kConstraintLogView, kInRequired, LogView);

// REQUIRED: The view of the Ozzy, the panel's main view.
GB_CONTEXT_CONSTRAINT(kConstraintMachineView, kInRequired, MachineView);

// REQUIRED: The stats, the speed, and the status's part, which the states
// write.
GB_CONTEXT_CONSTRAINT(kConstraintAppStats, kInRequired, OzzyAppStats);
GB_CONTEXT_CONSTRAINT(kConstraintSpeed, kInRequired, OzzySpeed);
GB_CONTEXT_CONSTRAINT(kConstraintStatusPart, kInRequired, OzzyStatusPart);

// REQUIRED: The debugger's views, which show a stop.
GB_CONTEXT_CONSTRAINT(kConstraintDebuggerViews, kInRequired, DebuggerViews);

// REQUIRED: Called with each Ozzy the app powers on.
GB_CONTEXT_CONSTRAINT(kConstraintAppPowerOnCallback, kInRequired,
                      OzzyPowerOnCallback);

}  // namespace oz3

#endif  // OZ3_OZZY_APP_APP_STATE_CONTEXT_H_
