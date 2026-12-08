// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/on_state.h"

#include <cstdint>
#include <functional>
#include <memory>
#include <string>
#include <string_view>
#include <vector>

#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "absl/strings/str_cat.h"
#include "absl/strings/str_join.h"
#include "oz3/debugger/debug_location.h"
#include "oz3/debugger/debug_text.h"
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
  command_registrations_.push_back(
      commands->Register(std::make_unique<CommandDef>(CommandDef{
          .name = "mem",
          .args = "$location=Text",
          .usage = "mem <location>",
          .summary = "Shows memory from a location in the memory view.",
          .description =
              "It needs a stop. While the view has focus, Up and Down scroll "
              "it a row, PageUp and PageDown a page, Ctrl+Up and Ctrl+Down a "
              "memory page (1000h words), Ctrl+Left and Ctrl+Right go to the "
              "previous and next bank, and Home goes back to the location.",
          .run = std::bind_front(&OnState::RunMem, this),
      })));
  ChangeChildState<RunState>();
}

void OnState::OnExit() {
  command_registrations_.clear();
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
  Ozzy* const ozzy = host_->GetOzzy();
  (*power_on_callback_)(*ozzy);
  machine_view_->Attach(ozzy);
  return absl::OkStatus();
}

void OnState::PowerOff() {
  // The Ozzy is gone, so the debugger's views are cleared of its stop, and a
  // stop that opened the panel, or a resume that asked for the machine view's
  // focus, ends with it, so the panel is left as it is.
  debugger_views_->Clear();
  panel_->ForgetTemporary();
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

absl::StatusOr<std::string> OnState::RunMem(const CommandArgs& args) {
  if (absl::Status status = debugger_views_->ValidateMemoryStop();
      !status.ok()) {
    return status;
  }
  const std::string_view text = args.GetText("location");
  const absl::StatusOr<DebugLocation> location = ParseLocation(text);
  if (!location.ok()) {
    return absl::FailedPreconditionError(location.status().message());
  }
  const absl::StatusOr<std::vector<DebugAddress>> addresses =
      host_->GetDebugger()->Resolve(*location);
  if (!addresses.ok()) {
    return absl::FailedPreconditionError(addresses.status().message());
  }
  if (addresses->empty()) {
    return absl::FailedPreconditionError(
        absl::StrCat("No module has ", text, "."));
  }
  if (addresses->size() > 1) {
    return absl::FailedPreconditionError(absl::StrCat(
        text, " is in several places: ",
        absl::StrJoin(*addresses, ", ",
                      [](std::string* out, const DebugAddress& address) {
                        absl::StrAppend(out, FormatLocation(address));
                      }),
        ". Name its module, or give an address."));
  }
  if (const absl::Status status =
          debugger_views_->ShowMemory(addresses->front());
      !status.ok()) {
    return status;
  }
  return std::string();
}

absl::StatusOr<std::string> OnState::RunRestart(const CommandArgs&) {
  if (absl::Status status = Restart(); !status.ok()) {
    return status;
  }
  return "The Ozzy restarted.";
}

}  // namespace oz3
