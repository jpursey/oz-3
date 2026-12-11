// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_OZZY_APP_H_
#define OZ3_OZZY_APP_OZZY_APP_H_

#include <memory>
#include <string>
#include <string_view>
#include <vector>

#include "absl/status/statusor.h"
#include "absl/time/time.h"
#include "gb/base/clock.h"
#include "gb/base/validated_context.h"
#include "gb/cli/cli_command_line.h"
#include "gb/cli/cli_path.h"
#include "gb/game/game.h"
#include "gb/game/game_state_machine.h"
#include "oz3/ozzy/app/app_state_context.h"
#include "oz3/ozzy/app/debug_target.h"
#include "oz3/ozzy/app/disk_commands.h"
#include "oz3/ozzy/app/frontend.h"
#include "oz3/ozzy/app/machine_view.h"
#include "oz3/ozzy/app/ozzy_host.h"
#include "oz3/ozzy/app/panel.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/ui/command_registry.h"

namespace oz3 {

//==============================================================================
// OzzyApp
//==============================================================================

// Runs an Ozzy until the user quits, presented by the frontend of its
// context's frontend type. It is the whole of an Ozzy app's logic, whichever
// frontend presents it: its command line, reading the config, the OzzyHost,
// the panel, the states the app is in, the frame loop, and the stats. It shows
// the Ozzy as a MachineView, which takes the keys while the Ozzy is on.
//
// The quit key (see IsQuitKey) quits. The panel (see Panel) is the host's
// controls for the Ozzy, which the panel key (see IsPanelKey) opens and
// closes: the views around the machine view, and the commands, which power the
// Ozzy on and off, change disks (see DiskCommands), show and hide views and
// areas, and quit. What the Ozzy does, and which commands there are, is up to
// the state the app is in: OffState, or OnState and its RunState. A program's
// shutdown, or a power on that fails, leaves the Ozzy off with the panel open.
//
// The frame rate is gb::Game's (kConstraintMaxFps). Each frame gives the keys
// to the panel, updates the states, and shows the views.
class OzzyApp final : public gb::Game {
 public:
  //----------------------------------------------------------------------------
  // Contract constraints
  //----------------------------------------------------------------------------

  // REQUIRED: The clock gb::Game runs the frames by (its optional
  // kConstraintClock), which the app times them by too. main gives it the
  // real time clock.
  static GB_CONTEXT_CONSTRAINT(kConstraintGameClock, kInRequired, gb::Clock);

  // REQUIRED: How the app is presented.
  static GB_CONTEXT_CONSTRAINT(kConstraintFrontendType, kInRequired,
                               FrontendType);

  // OUTPUT: The app's exit code, which Run leaves in the context for main to
  // return: as gb::RunCommandLine returns it, or 1 if the app failed once it
  // started.
  static inline constexpr const char* kKeyExitCode = "ozzy_exit_code";
  static GB_CONTEXT_CONSTRAINT_NAMED(kConstraintExitCode, kOutRequired, int,
                                     kKeyExitCode);

  // SCOPED: The app, while its command line runs, which is how the command
  // finds it.
  static GB_CONTEXT_CONSTRAINT(kConstraintOzzyApp, kScoped, OzzyApp);

  // OPTIONAL: Called with each Ozzy the app powers on, before it first runs,
  // for whatever embeds the app to prepare it, such as by loading a program.
  static GB_CONTEXT_CONSTRAINT(kConstraintPowerOnCallback, kInOptional,
                               OzzyPowerOnCallback);

  // What the app reads and writes: the above, and gb_cli's file system
  // (gb::kConstraintCliFileSystem), which the config file and the disk images
  // are opened in, and writer (gb::kConstraintCliWriter), which the app's
  // errors and stats go to, as gb_cli's help and errors do.
  //
  // The app registers the "config" protocol in the file system for the config
  // file's folder (or without one, the default protocol's current folder, if
  // it has one), so the file system must not have one already. A protocol can't
  // be unregistered, so it outlives the app, and a file system runs only one
  // app.
  using Contract = gb::DerivedContextContract<
      GameContract, kConstraintGameClock, kConstraintFrontendType,
      kConstraintExitCode, kConstraintOzzyApp, kConstraintPowerOnCallback,
      gb::kConstraintCliFileSystem, gb::kConstraintCliWriter>;

  //----------------------------------------------------------------------------
  // Construction / Destruction
  //----------------------------------------------------------------------------

  OzzyApp();

  //----------------------------------------------------------------------------
  // gb::Game interface
  //----------------------------------------------------------------------------

  gb::ValidatedContext& Context() override { return context_; }

 protected:
  bool Init(const std::vector<std::string_view>& args) override;
  bool Update(absl::Duration delta_time) override;
  void CleanUp() override;

 private:
  //----------------------------------------------------------------------------
  // Implementation
  //----------------------------------------------------------------------------

  // The command line's run function, which starts the app found in
  // `context`.
  static bool RunCommand(gb::ValidatedContext& context,
                         const gb::CliCommandLine& command_line);

  // Starts the app as `command_line` asks: reads the config, registers the
  // config protocol (see Contract), sets up the frontend, creates the host,
  // the frontend, and the state machine, and powers the Ozzy on. Returns
  // whether it started, failing (see Fail) if it didn't. A power on that fails
  // doesn't fail it: the app starts with the Ozzy off, showing the error.
  bool Start(const gb::CliCommandLine& command_line);

  // Creates the state machine, with what the states share in its context, and
  // enters OnState.
  void StartStates();

  // Stops the app with exit code 1, keeping `message` for CleanUp to write
  // once the frontend is gone. Returns false.
  bool Fail(std::string_view message);

  //----------------------------------------------------------------------------
  // Views
  //----------------------------------------------------------------------------

  // Returns the status's text. ShowViews builds it again only when the host's
  // power and disk change count or the status part's change count moves, so
  // it shows nothing else that changes.
  std::string GetStatusText() const;

  // Updates the views, and shows them in the frontend, ringing its bell if
  // the teletype printed one.
  void ShowViews();

  // Writes the error that stopped the app, if one did, and the stats if they
  // were asked for.
  void WriteResults();

  //----------------------------------------------------------------------------
  // Commands
  //----------------------------------------------------------------------------

  // The handler of `stats`, which returns what it says.
  absl::StatusOr<std::string> RunStats(const CommandArgs& args) const;

  gb::ValidatedContext context_;
  gb::Clock* clock_ = nullptr;
  // Calls the context's power-on callback, or does nothing if it has none.
  OzzyPowerOnCallback power_on_callback_ = [](Ozzy&) {};

  // The Ozzy as the debugger's views show it, which they change, and the
  // machine view reads.
  DebugTarget debug_target_;

  // The panel, around the machine view, with `stats` registered in it while
  // the app lives.
  MachineView machine_view_{&debug_target_};
  Panel panel_{&machine_view_};
  CommandRegistration stats_registration_;

  // What the states write, which the app reads.
  OzzyAppStats stats_;
  OzzySpeed speed_;
  OzzyStatusPart status_part_;

  // The host's power and disk changes, and the status part's changes, as the
  // status last showed them, -1 before it ever did.
  int status_host_changes_ = -1;
  int status_part_changes_ = -1;

  // Set by Start, once it has created them. The disk commands and the states
  // use the host, so they are reset before it.
  std::unique_ptr<OzzyHost> host_;

  // The debugger's views, and `debug`, in the panel once the host is created,
  // which show the stops the states give them, and the host's modules.
  std::unique_ptr<DebuggerViews> debugger_views_;
  std::unique_ptr<DiskCommands> disk_commands_;
  std::unique_ptr<Frontend> frontend_;
  std::unique_ptr<gb::GameStateMachine> states_;
  bool write_stats_ = false;

  // Why the app failed, if it did (see Fail).
  std::string error_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_OZZY_APP_H_
