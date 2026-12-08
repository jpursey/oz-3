// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_BREAK_STATE_H_
#define OZ3_OZZY_APP_BREAK_STATE_H_

#include <string>
#include <vector>

#include "absl/status/statusor.h"
#include "absl/time/time.h"
#include "gb/base/validated_context.h"
#include "gb/game/game_state.h"
#include "oz3/debugger/debugger.h"
#include "oz3/ozzy/app/app_state_context.h"
#include "oz3/ozzy/app/debugger_views.h"
#include "oz3/ozzy/app/log_view.h"
#include "oz3/ozzy/app/machine_view.h"
#include "oz3/ozzy/app/on_state.h"
#include "oz3/ozzy/app/ozzy_host.h"
#include "oz3/ozzy/app/panel.h"
#include "oz3/ozzy/ui/command_registry.h"

namespace oz3 {

// The app's state while the Ozzy is stopped in the debugger (break mode), a
// child of OnState (see app_state_context.h), which doesn't run the Ozzy.
//
// As it enters, it writes why each core stopped, and where it is, to the log,
// without showing the log, and the stop is the status's part. It pauses the
// machine view, so the Ozzy gets no keys, gives the debugger's views the stop,
// which opens them if they are closed and shows the code view, and opens the
// panel if it is closed, giving the code view focus where the Ozzy had the keys
// (see Panel::OpenForStop). It registers `continue`, `step`, `over`, `out`,
// and `core`, with their hot keys. The first core that stopped is the current
// core, which steps run. The steps and `continue` change to RunState, and ask
// the panel to give the machine view focus once the Ozzy runs on (see
// Panel::FocusMainViewOnceItTakesKeys), and `continue` also closes the panel if
// a stop opened it and it has stayed open since. As it exits, it drops its
// commands, freezes the debugger's views, which keep the stop faint, and
// resumes the machine view. If the Ozzy isn't stopped at an update, as after a
// restart, it changes to RunState.
class BreakState final : public gb::GameState {
 public:
  using Contract =
      gb::ContextContract<kConstraintOzzyHost, kConstraintPanel,
                          kConstraintCommandRegistry, kConstraintLogView,
                          kConstraintMachineView, kConstraintStatusPart,
                          kConstraintDebuggerViews>;
  using ParentStates = gb::GameStates<OnState>;
  using Lifetime = gb::ActiveGameStateLifetime;

  BreakState() = default;

 protected:
  void OnEnter() override;
  void OnExit() override;
  void OnUpdate(absl::Duration delta_time) override;

 private:
  // Returns an error for a command that needs the Ozzy stopped if it isn't, as
  // after a restart that the state hasn't left for yet.
  absl::Status ValidateStopped();

  // Registers `def` until the state exits.
  void AddCommand(CommandDef def);

  // Changes to RunState, which runs the Ozzy to its next stop. Returns what the
  // command that resumed says, which is nothing.
  absl::StatusOr<std::string> Resume();

  // The handlers of the commands, which return what each says.
  absl::StatusOr<std::string> RunContinue(const CommandArgs& args);
  absl::StatusOr<std::string> RunStep(const CommandArgs& args);
  absl::StatusOr<std::string> RunOver(const CommandArgs& args);
  absl::StatusOr<std::string> RunOut(const CommandArgs& args);
  absl::StatusOr<std::string> RunCore(const CommandArgs& args);

  OzzyHost* host_ = nullptr;
  Debugger* debugger_ = nullptr;
  Panel* panel_ = nullptr;
  CommandRegistry* commands_ = nullptr;
  MachineView* machine_view_ = nullptr;
  OzzyStatusPart* status_part_ = nullptr;
  DebuggerViews* debugger_views_ = nullptr;

  // The current core, which steps run.
  int core_ = 0;

  std::vector<CommandRegistration> command_registrations_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_BREAK_STATE_H_
