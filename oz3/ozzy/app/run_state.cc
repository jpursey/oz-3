// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/run_state.h"

#include <algorithm>
#include <cmath>
#include <string>

#include "absl/status/status.h"
#include "absl/strings/str_cat.h"
#include "oz3/ozzy/app/break_state.h"
#include "oz3/ozzy/app/off_state.h"

namespace oz3 {

void RunState::OnEnter() {
  host_ = Context().GetPtr<OzzyHost>();
  panel_ = Context().GetPtr<Panel>();
  log_ = Context().GetPtr<LogView>();
  stats_ = Context().GetPtr<OzzyAppStats>();
  speed_ = Context().GetPtr<OzzySpeed>();
  status_part_ = Context().GetPtr<OzzyStatusPart>();
  speed_start_ = *stats_;
}

void RunState::OnExit() {
  speed_->percent.reset();
  status_part_->SetText("");
}

void RunState::OnUpdate(absl::Duration delta_time) {
  if (delta_time <= absl::ZeroDuration()) {
    return;
  }
  const OzzyHost::RunResult result =
      host_->Run(std::min(delta_time, kMaxRunTime));
  ++stats_->frames;
  stats_->time += delta_time;
  stats_->cycles += result.cycles;
  UpdateSpeed();

  // What the host dropped is logged, without showing the log.
  for (const std::string& line : result.log_lines) {
    log_->AddLines(line);
  }

  // A power request replaces or ends the Ozzy, which ends a stop in the same
  // run.
  if (result.power_request.has_value()) {
    DoPowerRequest(*result.power_request);
  } else if (result.stopped) {
    ChangeState<BreakState>();
  }
}

void RunState::UpdateSpeed() {
  const absl::Duration time = stats_->time - speed_start_.time;
  if (time < absl::Seconds(1)) {
    return;
  }
  const double expected_cycles =
      static_cast<double>(host_->GetClockHz()) * absl::ToDoubleSeconds(time);
  const Cycles cycles = stats_->cycles - speed_start_.cycles;
  const int percent = static_cast<int>(
      std::lround(100.0 * static_cast<double>(cycles) / expected_cycles));
  speed_->percent = percent;
  status_part_->SetText(absl::StrCat(", ", percent, "%"));
  speed_start_ = *stats_;
}

void RunState::DoPowerRequest(const PowerRequest& request) {
  switch (request.command) {
    case PowerCommand::kShutDown:
      log_->AddLines(absl::StrCat("The Ozzy shut down, exit code ",
                                  request.exit_code, "."));
      GetParent()->ChangeState<OffState>();
      return;
    case PowerCommand::kRestart:
      // The parent is always an OnState (see ParentStates). It restarts the
      // Ozzy without leaving this state, so the new Ozzy first runs in the
      // next update.
      if (const absl::Status status =
              static_cast<OnState*>(GetParent())->Restart();
          !status.ok()) {
        panel_->ShowError(status.message());
        return;
      }
      log_->AddLines("The Ozzy restarted.");
      return;
  }
}

}  // namespace oz3
