// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/on_state.h"

#include <cstdint>
#include <functional>
#include <memory>
#include <string>

#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "absl/strings/str_cat.h"
#include "oz3/debugger/debugger.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/app/off_state.h"
#include "oz3/ozzy/app/run_state.h"
#include "oz3/ozzy/ui/keys.h"

namespace oz3 {

namespace {

// The hot key that stops the Ozzy.
constexpr uint16_t kBreakKey = CtrlKey('B') | kKeyAlt;

}  // namespace

absl::Status PowerOnHost(OzzyHost* host) {
  if (const absl::Status status = host->PowerOn(); !status.ok()) {
    return absl::FailedPreconditionError(
        absl::StrCat("Failed to power on the Ozzy: ", status.message()));
  }
  return absl::OkStatus();
}

void OnState::OnEnter() {
  host_ = Context().GetPtr<OzzyHost>();
  panel_ = Context().GetPtr<Panel>();
  machine_view_ = Context().GetPtr<MachineView>();
  power_on_callback_ = Context().GetPtr<OzzyPowerOnCallback>();
  debugger_views_ = Context().GetPtr<DebuggerViews>();
  if (const absl::Status status = PowerOn(); !status.ok()) {
    panel_->ShowError(status.message());
    return;
  }

  CommandRegistry* const commands = Context().GetPtr<CommandRegistry>();
  command_registrations_.push_back(
      commands->Register(std::make_unique<CommandDef>(CommandDef{
          .name = "off",
          .usage = "off",
          .summary = "Powers the Ozzy off, as at a clean shutdown.",
          .run = std::bind_front(&OnState::RunOff, this),
      })));
  command_registrations_.push_back(
      commands->Register(std::make_unique<CommandDef>(CommandDef{
          .name = "restart",
          .usage = "restart",
          .summary = "Powers the Ozzy off, then on.",
          .run = std::bind_front(&OnState::RunRestart, this),
      })));
  command_registrations_.push_back(
      commands->Register(std::make_unique<CommandDef>(CommandDef{
          .name = "break",
          .usage = "break",
          .summary =
              "Stops the Ozzy before the next instruction any core runs.",
          .description = "Ctrl+Alt+B stops it with the panel open or closed.",
          .hot_keys = {{.key = kBreakKey, .always = true}},
          .run = std::bind_front(&OnState::RunBreak, this),
      })));

  // The debugger's commands only read and change the debugger, so they are
  // there while the Ozzy runs, as well as while it is stopped.
  debug_commands_ =
      std::make_unique<DebugCommands>(host_, debugger_views_, commands);
  ChangeChildState<RunState>();
}

void OnState::OnExit() {
  command_registrations_.clear();
  debug_commands_.reset();
  PowerOff();
}

absl::Status OnState::Restart() {
  PowerOff();
  return PowerOn();
}

absl::Status OnState::PowerOn() {
  if (absl::Status status = PowerOnHost(host_); !status.ok()) {
    ChangeState<OffState>();
    return status;
  }
  debugger_views_->SetRunning();
  Ozzy* const ozzy = host_->GetOzzy();
  (*power_on_callback_)(*ozzy);
  machine_view_->Attach(ozzy);
  return absl::OkStatus();
}

void OnState::PowerOff() {
  // The Ozzy is gone, so the debugger's views drop what they showed of it, and
  // a resume that asked for the machine view's focus ends with it, so the panel
  // is left as it is.
  debugger_views_->SetOff();
  panel_->CancelFocusMainView();
  if (!host_->IsOn()) {
    return;
  }
  machine_view_->Detach();
  host_->PowerOff();
}

absl::StatusOr<std::string> OnState::RunOff(const CommandArgs&) {
  ChangeState<OffState>();
  return "The Ozzy is off.";
}

absl::StatusOr<std::string> OnState::RunBreak(const CommandArgs&) {
  if (!host_->IsOn()) {
    return absl::FailedPreconditionError("The Ozzy is off.");
  }
  Debugger* const debugger = host_->GetDebugger();
  if (!debugger->GetStops().empty()) {
    return absl::FailedPreconditionError("The Ozzy is stopped already.");
  }
  debugger->BreakAll();
  return std::string();
}

absl::StatusOr<std::string> OnState::RunRestart(const CommandArgs&) {
  if (absl::Status status = Restart(); !status.ok()) {
    return status;
  }
  return "The Ozzy restarted.";
}

}  // namespace oz3
