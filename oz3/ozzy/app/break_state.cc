// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/break_state.h"

#include <cstdint>
#include <functional>
#include <memory>
#include <string>
#include <utility>
#include <vector>

#include "absl/status/status.h"
#include "absl/strings/str_cat.h"
#include "absl/strings/str_format.h"
#include "absl/strings/str_join.h"
#include "oz3/core/cpu_core.h"
#include "oz3/core/processor.h"
#include "oz3/debugger/debug_text.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/app/run_state.h"

namespace oz3 {

namespace {

// The hot keys of the commands.
constexpr uint16_t kContinueKey = kKeyF5;
constexpr uint16_t kStepKey = kKeyF11;
constexpr uint16_t kOverKey = kKeyF10;
constexpr uint16_t kOutKey = kKeyF11 | kKeyShift;

}  // namespace

void BreakState::OnEnter() {
  host_ = Context().GetPtr<OzzyHost>();
  debugger_ = host_->GetDebugger();
  panel_ = Context().GetPtr<Panel>();
  commands_ = Context().GetPtr<CommandRegistry>();
  machine_view_ = Context().GetPtr<MachineView>();
  status_part_ = Context().GetPtr<OzzyStatusPart>();
  debugger_views_ = Context().GetPtr<DebuggerViews>();

  const DebugStops& stops = debugger_->GetStops();
  core_ = 0;
  if (!stops.empty()) {
    core_ = stops.front().core;
  }
  std::string why;
  if (!stops.empty()) {
    why = absl::StrCat(": ", FormatStops(stops));
  }
  status_part_->text = absl::StrCat(", stopped", why);

  // The log keeps where each core that stopped is, as the views show only the
  // latest stop. It isn't shown: a stop shows only the panel and the
  // debugger.
  const Processor* const processor = host_->GetOzzy()->GetProcessor();
  std::vector<std::string> lines = {absl::StrCat("Stopped", why)};
  for (const DebugStop& stop : stops) {
    lines.push_back(absl::StrCat(
        "Core ", stop.core, " is ",
        FormatCoreState(*debugger_, *processor->GetCore(stop.core)), "."));
  }
  Context().GetPtr<LogView>()->AddLines(absl::StrJoin(lines, "\n"));

  // The debugger's views show the stop, opening if they are closed, which
  // moves no focus.
  debugger_views_->Show(debugger_, processor, core_);

  // The Ozzy gets no keys while it is stopped.
  machine_view_->SetPaused(true);

  // Opening an open panel would move its focus.
  if (!panel_->IsOpen()) {
    panel_->SetOpen(true);
  }

  // The paused machine view can't take keys, so the prompt has focus.
  panel_->MoveFocusOffMainView();

  AddCommand({.name = "continue",
              .usage = "continue",
              .summary = "Runs the Ozzy from where it stopped.",
              .hot_keys = {{kContinueKey}},
              .run = std::bind_front(&BreakState::RunContinue, this)});
  AddCommand({.name = "step",
              .usage = "step",
              .summary = "Runs the current core's next instruction.",
              .hot_keys = {{kStepKey}},
              .run = std::bind_front(&BreakState::RunStep, this)});
  AddCommand(
      {.name = "over",
       .usage = "over",
       .summary = "Steps the current core over calls and interrupts.",
       .description =
           "It stops at the next instruction after this one, or at the first "
           "whose SP is at or above where it was, so it runs through what a "
           "call or an interrupt runs until it returns.",
       .hot_keys = {{kOverKey}},
       .run = std::bind_front(&BreakState::RunOver, this)});
  AddCommand({.name = "out",
              .usage = "out",
              .summary = "Runs the current core until its function returns.",
              .description = "It stops after the first instruction that leaves "
                             "SP above where it was, and IP equal to the word "
                             "it popped.",
              .hot_keys = {{kOutKey}},
              .run = std::bind_front(&BreakState::RunOut, this)});
  AddCommand({.name = "core",
              .args = "$core=%int",
              .usage = "core <n>",
              .summary = "Makes a core the current core, which steps run.",
              .run = std::bind_front(&BreakState::RunCore, this)});
}

void BreakState::OnExit() {
  command_registrations_.clear();

  // The debugger's views keep the stop, faint, as the Ozzy runs on, unless it
  // is off.
  debugger_views_->EndStop();
  machine_view_->SetPaused(false);
  status_part_->text.clear();
}

void BreakState::OnUpdate(absl::Duration) {
  // A restart replaces the Ozzy with one that isn't stopped. One that failed
  // leaves none, as OnState changes to OffState.
  Ozzy* const ozzy = host_->GetOzzy();
  if (ozzy != nullptr && ozzy->GetProcessor()->GetStoppedCores() == 0) {
    ChangeState<RunState>();
  }
}

absl::Status BreakState::ValidateStopped() {
  Ozzy* const ozzy = host_->GetOzzy();
  if (ozzy == nullptr || ozzy->GetProcessor()->GetStoppedCores() == 0) {
    return absl::FailedPreconditionError("The Ozzy isn't stopped.");
  }
  return absl::OkStatus();
}

void BreakState::AddCommand(CommandDef def) {
  command_registrations_.push_back(
      commands_->Register(std::make_unique<CommandDef>(std::move(def))));
}

absl::StatusOr<std::string> BreakState::Resume() {
  // The panel stays open, and the machine view has focus once the Ozzy runs on
  // and it takes keys again.
  panel_->FocusMainViewOnceItTakesKeys();
  ChangeState<RunState>();
  return std::string();
}

absl::StatusOr<std::string> BreakState::RunContinue(const CommandArgs&) {
  if (const absl::Status status = ValidateStopped(); !status.ok()) {
    return status;
  }
  debugger_->Continue();
  return Resume();
}

absl::StatusOr<std::string> BreakState::RunStep(const CommandArgs&) {
  if (const absl::Status status = ValidateStopped(); !status.ok()) {
    return status;
  }
  debugger_->Step(core_);
  return Resume();
}

absl::StatusOr<std::string> BreakState::RunOver(const CommandArgs&) {
  if (const absl::Status status = ValidateStopped(); !status.ok()) {
    return status;
  }
  debugger_->StepOver(core_);
  return Resume();
}

absl::StatusOr<std::string> BreakState::RunOut(const CommandArgs&) {
  if (const absl::Status status = ValidateStopped(); !status.ok()) {
    return status;
  }
  debugger_->StepOut(core_);
  return Resume();
}

absl::StatusOr<std::string> BreakState::RunCore(const CommandArgs& args) {
  if (const absl::Status status = ValidateStopped(); !status.ok()) {
    return status;
  }
  const Processor* const processor = host_->GetOzzy()->GetProcessor();
  const int64_t value = args.GetInt("core");
  const int count = processor->GetNumCores();
  if (value >= count) {
    return absl::FailedPreconditionError(absl::StrFormat(
        "%d isn't a core. The Ozzy's cores are 0 to %d.", value, count - 1));
  }
  core_ = static_cast<int>(value);
  debugger_views_->SetCore(core_);
  return absl::StrCat("Core ", core_, " is the current core, ",
                      FormatCoreState(*debugger_, *processor->GetCore(core_)),
                      ".");
}

}  // namespace oz3
