// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_OZZY_APP_H_
#define OZ3_OZZY_APP_OZZY_APP_H_

#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

#include "absl/functional/any_invocable.h"
#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "absl/time/time.h"
#include "gb/base/clock.h"
#include "gb/base/context.h"
#include "gb/base/validated_context.h"
#include "gb/cli/cli_command_line.h"
#include "gb/cli/cli_path.h"
#include "gb/game/game.h"
#include "gb/game/game_state_machine.h"
#include "oz3/core/core_types.h"
#include "oz3/devices/power_control/power_control.h"
#include "oz3/ozzy/app/error_view.h"
#include "oz3/ozzy/app/frontend.h"
#include "oz3/ozzy/app/log_view.h"
#include "oz3/ozzy/app/machine_view.h"
#include "oz3/ozzy/app/memory_view.h"
#include "oz3/ozzy/app/ozzy_host.h"
#include "oz3/ozzy/app/prompt_view.h"
#include "oz3/ozzy/app/registers_view.h"
#include "oz3/ozzy/app/status_view.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/ui/command_registry.h"
#include "oz3/ozzy/ui/view_set.h"

namespace oz3 {

//==============================================================================
// OzzyAppStats
//==============================================================================

// How an app's Ozzy ran, from its first power on, through each restart, to its
// last power off (what --stats writes).
struct OzzyAppStats {
  // The frames that ran the Ozzy.
  int64_t frames = 0;

  // The time from the frame before each of those frames to it, even where it
  // ran the Ozzy for less (at most OzzyApp::kMaxRunTime). So the rates show how
  // fast the Ozzy ran in real time.
  absl::Duration time;

  // The time those frames took, without waiting for the next.
  absl::Duration frame_time;

  // The cycles those frames ran.
  Cycles cycles = 0;
};

//==============================================================================
// OzzyApp
//==============================================================================

// Called with each Ozzy an app powers on, before it first runs.
using OzzyPowerOnCallback = absl::AnyInvocable<void(Ozzy& ozzy)>;

// Runs an Ozzy until the user quits, presented by the frontend of its
// context's frontend type. It is the whole of an Ozzy app's logic, whichever
// frontend presents it: its command line, reading the config, the OzzyHost,
// what a program's power requests do, the panel, the frame loop, and the
// stats. It shows the Ozzy as a MachineView, which takes the keys while the
// Ozzy is on.
//
// The quit key (see IsQuitKey) quits. The panel is the host's controls for the
// Ozzy, which the panel key (see IsPanelKey) opens and closes: the views
// around the machine view, in the areas of its layout (see ViewArea): a status
// in the header, a log in the bottom, a command prompt in the footer, and an
// error over them all until it is dismissed. Its commands power the Ozzy on
// and off, change disks, show and hide views and areas, and quit. A program's
// shutdown, or a power on that fails, leaves the Ozzy off with the panel open.
//
// When the Ozzy stops in the host's debugger (see OzzyHost), the app is in
// break mode until the user continues or steps, or powers the Ozzy off. Break
// mode opens the panel, says why the Ozzy stopped and where in the status and
// the log, adds the debugger's views to the panel (the registers, in a Debug
// tab on the right, and the memory in the bottom), doesn't run the Ozzy, and
// gives it no keys. Its commands continue and step the Ozzy, and choose the
// core that steps run.
//
// Each frame runs the Ozzy for the time since the last, at most kMaxRunTime,
// so a host that falls behind slows the Ozzy rather than racing to catch up.
// The frame rate is gb::Game's (kConstraintMaxFps).
class OzzyApp final : public gb::Game {
 public:
  //----------------------------------------------------------------------------
  // Constants
  //----------------------------------------------------------------------------

  // The most time a frame runs the Ozzy for.
  static constexpr absl::Duration kMaxRunTime = absl::Milliseconds(100);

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

  // The app's state while the Ozzy is stopped in the debugger.
  class BreakMode;

  // Starts the app as `command_line` asks: reads the config, registers the
  // config protocol (see Contract), sets up the frontend, creates the host,
  // creates the frontend, and powers the Ozzy on. Returns whether it started,
  // failing (see Fail) if it didn't. A power on that fails doesn't fail it:
  // the app starts with the Ozzy off, showing the error.
  bool Start(const gb::CliCommandLine& command_line);

  // Stops the app with exit code 1, keeping `message` for CleanUp to write
  // once the frontend is gone. Returns false.
  bool Fail(std::string_view message);

  //----------------------------------------------------------------------------
  // Power
  //----------------------------------------------------------------------------

  // Powers the Ozzy on, attaches it to the machine view, and registers the
  // break and mem commands. Returns the error for the user if it didn't power
  // on, leaving it off.
  absl::Status PowerOn();

  // Leaves break mode, unregisters the break and mem commands, detaches the
  // Ozzy from the machine view, and powers it off.
  void PowerOff();

  // Shows the error of a power on that failed, and opens the panel.
  void ShowPowerOnError(const absl::Status& status);

  // Does what a program's power request asks.
  void DoPowerRequest(const PowerRequest& request);

  // Measures the speed again once a second has run since it was last
  // measured.
  void UpdateSpeed();

  //----------------------------------------------------------------------------
  // Break mode
  //----------------------------------------------------------------------------

  // Returns whether the app is in break mode. Its commands leave it at the
  // state machine's next update.
  bool IsInBreakMode() const;

  // Enters break mode at once, as the Ozzy has stopped.
  void EnterBreakMode();

  // Leaves break mode at once, if the app is in it, as the Ozzy powers off.
  void LeaveBreakMode();

  //----------------------------------------------------------------------------
  // Keys and views
  //----------------------------------------------------------------------------

  // Gives the frontend's typed keys to the first that takes each: the quit
  // key, the panel key, a shown modal view, the panel's hot keys (its
  // commands', and those that move focus and select tabs) while it is open or
  // the app is in break mode, or else the break key, then the focused view. Key
  // changes go to the focused view, unless the typed keys moved focus to
  // another view or were the break key.
  void HandleKeys();
  void HandleKey(uint16_t key);

  // Runs the panel's hot key `key`, if it is one, and is the panel's now (see
  // HandleKeys). Returns whether it ran.
  bool RunHotKey(uint16_t key);

  // Runs the line entered at the prompt, adding it to the log.
  void RunLine(std::string_view line);

  // Adds what a command said to the log, or shows its error.
  void ShowResult(absl::StatusOr<std::string> result);

  // Shows `message` in the error, and adds it to the log.
  void ShowError(std::string_view message);

  // Opens or closes the panel, its views being the set's tool views (see
  // ViewSet::SetToolViewsShown), focusing the prompt or the machine view.
  void SetPanelOpen(bool open);

  // Returns the status's text.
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

  // Registers the panel's commands.
  void RegisterCommands();

  // Hides `view` if it is drawn, or else reveals it, returning what `view`
  // says. Outside break mode, a debugger's view is set to be shown or hidden at
  // the next stop instead.
  std::string ToggleView(View* view);

  // Returns the drive the command's `drive` argument names, or the error for
  // the user if the Ozzy has no such drive.
  absl::StatusOr<int> GetDrive(const CommandArgs& args) const;

  // The handlers of the commands, which return what each says.
  absl::StatusOr<std::string> RunOn(const CommandArgs& args);
  absl::StatusOr<std::string> RunOff(const CommandArgs& args);
  absl::StatusOr<std::string> RunRestart(const CommandArgs& args);
  absl::StatusOr<std::string> RunInsert(const CommandArgs& args);
  absl::StatusOr<std::string> RunEject(const CommandArgs& args);
  absl::StatusOr<std::string> RunDrives(const CommandArgs& args) const;
  absl::StatusOr<std::string> RunStats(const CommandArgs& args) const;
  absl::StatusOr<std::string> RunView(const CommandArgs& args);
  absl::StatusOr<std::string> RunArea(const CommandArgs& args);
  absl::StatusOr<std::string> RunLayout(const CommandArgs& args);
  absl::StatusOr<std::string> RunHelp(const CommandArgs& args);
  absl::StatusOr<std::string> RunQuit(const CommandArgs& args);
  absl::StatusOr<std::string> RunBreak(const CommandArgs& args);
  absl::StatusOr<std::string> RunMem(const CommandArgs& args);

  gb::ValidatedContext context_;
  gb::Clock* clock_ = nullptr;
  // Calls the context's power-on callback, or does nothing if it has none.
  OzzyPowerOnCallback power_on_callback_ = [](Ozzy&) {};

  // The views, each registered in the set while the app lives, in drawing
  // order, so the log is between the machine view and the prompt.
  ViewSet views_;
  MachineView machine_view_;
  StatusView status_view_;
  LogView log_view_;
  PromptView prompt_view_;
  ErrorView error_view_;
  std::vector<ViewRegistration> view_registrations_;

  // The debugger's views, which break mode adds to the set while it is the
  // state (see BreakMode), each where it is placed in the bottom's layout, and
  // whether it is shown, which `view` sets in or out of break mode, and keeps
  // through later stops.
  struct DebuggerView {
    // Returns where the view is placed in `layout`.
    const ViewPlacement& GetPlacement(ViewBottomLayout layout) const {
      if (layout == ViewBottomLayout::kBetween &&
          between_placement.has_value()) {
        return *between_placement;
      }
      return placement;
    }

    View* view;
    ViewPlacement placement;

    // Where it is placed in the between layout instead, if not at
    // `placement`.
    std::optional<ViewPlacement> between_placement;

    bool shown = true;
  };
  RegistersView registers_view_;
  MemoryView memory_view_;
  std::vector<DebuggerView> debugger_views_;

  // The panel's commands, registered while the app lives, and the break and
  // mem commands, registered while the Ozzy is on.
  CommandRegistry commands_;
  std::vector<CommandRegistration> command_registrations_;
  CommandRegistration break_command_;
  CommandRegistration mem_command_;

  // Set by the quit key and the quit command, which end the app once the
  // frame's keys are handled.
  bool quit_ = false;

  // Set by Start, once it has created them.
  std::unique_ptr<OzzyHost> host_;
  std::unique_ptr<Frontend> frontend_;
  bool write_stats_ = false;

  // Why the app failed, if it did (see Fail).
  std::string error_;

  OzzyAppStats stats_;

  // The stats when the speed was last measured (or the Ozzy powered on), and
  // the speed, as the cycles of the last second as a percent of the clock
  // rate, while the Ozzy is on and once a second has run since power on.
  OzzyAppStats speed_start_;
  std::optional<int> speed_percent_;

  // The app's states, which have the app in their context: break mode, or
  // none. They are destroyed first, so a state leaves while what it uses is
  // still alive.
  gb::Context state_context_;
  std::unique_ptr<gb::GameStateMachine> states_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_OZZY_APP_H_
