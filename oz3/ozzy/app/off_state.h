// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_OFF_STATE_H_
#define OZ3_OZZY_APP_OFF_STATE_H_

#include <string>

#include "absl/status/statusor.h"
#include "gb/base/validated_context.h"
#include "gb/game/game_state.h"
#include "gb/parse/parse_result.h"
#include "oz3/ozzy/app/app_state_context.h"
#include "oz3/ozzy/app/ozzy_host.h"
#include "oz3/ozzy/ui/command_registry.h"

namespace oz3 {

// The app's state while the Ozzy is off, at the top of its state machine (see
// app_state_context.h). It opens the panel as it enters, so the panel is ready
// for a command, and registers `on` while it is active, which powers the Ozzy
// on and changes to OnState.
class OffState final : public gb::GameState {
 public:
  using Contract = gb::ContextContract<kConstraintOzzyHost, kConstraintPanel,
                                       kConstraintCommandRegistry>;
  using ParentStates = gb::NoGameStates;
  using Lifetime = gb::ActiveGameStateLifetime;

  OffState() = default;

 protected:
  void OnEnter() override;

 private:
  // The handler of `on`, which returns what it says.
  absl::StatusOr<std::string> RunOn(const gb::ParsedItem& args);

  OzzyHost* host_ = nullptr;
  CommandRegistration on_registration_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_OFF_STATE_H_
