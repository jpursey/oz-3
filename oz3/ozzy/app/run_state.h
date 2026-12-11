// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_RUN_STATE_H_
#define OZ3_OZZY_APP_RUN_STATE_H_

#include "absl/time/time.h"
#include "gb/base/validated_context.h"
#include "gb/game/game_state.h"
#include "oz3/devices/power_control/power_control.h"
#include "oz3/ozzy/app/app_state_context.h"
#include "oz3/ozzy/app/log_view.h"
#include "oz3/ozzy/app/on_state.h"
#include "oz3/ozzy/app/ozzy_host.h"
#include "oz3/ozzy/app/panel.h"

namespace oz3 {

// The app's state while the Ozzy runs, a child of OnState (see
// app_state_context.h).
//
// Each update runs the Ozzy for its time, at most kMaxRunTime, so a host that
// falls behind slows the Ozzy rather than racing to catch up, and adds it to
// the stats. An update of no time, as when the app starts, runs nothing. Once
// it has run for a second, it measures the speed each second, which is the
// status's part. The lines the host returns from each run, for the debug port
// records it dropped, are logged. A program's shutdown logs its exit code and
// changes to OffState, and its restart restarts OnState (see
// OnState::Restart), and logs it. A stop in the debugger changes to
// BreakState.
class RunState final : public gb::GameState {
 public:
  // The most time an update runs the Ozzy for.
  static constexpr absl::Duration kMaxRunTime = absl::Milliseconds(100);

  using Contract = gb::ContextContract<kConstraintOzzyHost, kConstraintPanel,
                                       kConstraintLogView, kConstraintAppStats,
                                       kConstraintSpeed, kConstraintStatusPart>;
  using ParentStates = gb::GameStates<OnState>;
  using Lifetime = gb::ActiveGameStateLifetime;

  RunState() = default;

 protected:
  void OnEnter() override;
  void OnExit() override;
  void OnUpdate(absl::Duration delta_time) override;

 private:
  // Measures the speed again once a second has run since it was last
  // measured, and sets the status's part to it.
  void UpdateSpeed();

  // Does what a program's power request asks.
  void DoPowerRequest(const PowerRequest& request);

  OzzyHost* host_ = nullptr;
  Panel* panel_ = nullptr;
  LogView* log_ = nullptr;
  OzzyAppStats* stats_ = nullptr;
  OzzySpeed* speed_ = nullptr;
  OzzyStatusPart* status_part_ = nullptr;

  // The stats when the speed was last measured, or the state entered.
  OzzyAppStats speed_start_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_RUN_STATE_H_
