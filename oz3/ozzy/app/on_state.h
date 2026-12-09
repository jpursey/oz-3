// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_ON_STATE_H_
#define OZ3_OZZY_APP_ON_STATE_H_

#include <memory>
#include <string>
#include <vector>

#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "gb/base/validated_context.h"
#include "gb/game/game_state.h"
#include "oz3/ozzy/app/app_state_context.h"
#include "oz3/ozzy/app/debug_commands.h"
#include "oz3/ozzy/app/debugger_views.h"
#include "oz3/ozzy/app/machine_view.h"
#include "oz3/ozzy/app/ozzy_host.h"
#include "oz3/ozzy/app/panel.h"
#include "oz3/ozzy/ui/command_registry.h"

namespace oz3 {

// Powers `host` on, if it is off. Returns the error for the user if it fails,
// leaving it off.
absl::Status PowerOnHost(OzzyHost* host);

// The app's state while the Ozzy is on, at the top of its state machine (see
// app_state_context.h), with RunState as its child. Entering it powers the
// Ozzy on (see PowerOnHost), changing to OffState if that fails, and exiting
// it powers the Ozzy off, so everything that exists only while the Ozzy is on
// is in this state.
class OnState final : public gb::GameState {
 public:
  using Contract =
      gb::ContextContract<kConstraintOzzyHost, kConstraintPanel,
                          kConstraintCommandRegistry, kConstraintMachineView,
                          kConstraintAppPowerOnCallback,
                          kConstraintDebuggerViews>;
  using ParentStates = gb::NoGameStates;
  using Lifetime = gb::ActiveGameStateLifetime;

  OnState() = default;

  // Powers the Ozzy off and on again, staying in this state and its child, so
  // its commands stay registered. If it doesn't power on, it changes to
  // OffState, and returns the error for the user, which the caller shows.
  absl::Status Restart();

 protected:
  void OnEnter() override;
  void OnExit() override;

 private:
  // Powers the Ozzy on, unless it is on, then sets the debugger's views
  // running, calls the power on callback, and attaches it to the machine view.
  // If it doesn't power on, it changes to OffState, and returns the error for
  // the user.
  absl::Status PowerOn();

  // Sets the debugger's views off, detaches the Ozzy from the machine view,
  // and powers it off, if it is on, and drops a resume's request for the
  // machine view's focus (see Panel::FocusMainViewOnceItTakesKeys).
  void PowerOff();

  // The handlers of the commands, which return what each says.
  absl::StatusOr<std::string> RunOff(const CommandArgs& args);
  absl::StatusOr<std::string> RunRestart(const CommandArgs& args);
  absl::StatusOr<std::string> RunBreak(const CommandArgs& args);

  OzzyHost* host_ = nullptr;
  Panel* panel_ = nullptr;
  MachineView* machine_view_ = nullptr;
  OzzyPowerOnCallback* power_on_callback_ = nullptr;
  DebuggerViews* debugger_views_ = nullptr;
  std::vector<CommandRegistration> command_registrations_;
  std::unique_ptr<DebugCommands> debug_commands_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_ON_STATE_H_
