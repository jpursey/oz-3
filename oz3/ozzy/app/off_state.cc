// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/off_state.h"

#include <functional>
#include <memory>
#include <string>

#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "oz3/ozzy/app/on_state.h"
#include "oz3/ozzy/app/panel.h"

namespace oz3 {

void OffState::OnEnter() {
  host_ = Context().GetPtr<OzzyHost>();
  Context().GetPtr<Panel>()->SetOpen(true);
  on_registration_ = Context().GetPtr<CommandRegistry>()->Register(
      std::make_unique<CommandDef>(CommandDef{
          .name = "on",
          .usage = "on",
          .summary = "Powers the Ozzy on.",
          .run = std::bind_front(&OffState::RunOn, this),
      }));
}

absl::StatusOr<std::string> OffState::RunOn(const gb::ParsedItem&) {
  // The Ozzy is powered on here, so `on` says whether it did. OnState finds it
  // on as it enters.
  if (const absl::Status status = PowerOnHost(host_); !status.ok()) {
    return status;
  }
  ChangeState<OnState>();
  return "The Ozzy is on.";
}

}  // namespace oz3
