// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/on_state.h"

#include <functional>
#include <memory>
#include <string>

#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "absl/strings/str_cat.h"
#include "oz3/ozzy/app/off_state.h"
#include "oz3/ozzy/app/run_state.h"

namespace oz3 {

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
  if (!host_->IsOn()) {
    return;
  }
  machine_view_->Detach();
  host_->PowerOff();
}

absl::StatusOr<std::string> OnState::RunOff(const gb::ParsedItem&) {
  ChangeState<OffState>();
  return "The Ozzy is off.";
}

absl::StatusOr<std::string> OnState::RunRestart(const gb::ParsedItem&) {
  if (absl::Status status = Restart(); !status.ok()) {
    return status;
  }
  return "The Ozzy restarted.";
}

}  // namespace oz3
