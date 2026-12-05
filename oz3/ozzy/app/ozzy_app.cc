// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/ozzy_app.h"

#include <algorithm>
#include <cmath>
#include <cstdint>
#include <functional>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "absl/algorithm/container.h"
#include "absl/log/check.h"
#include "absl/log/log.h"
#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "absl/strings/ascii.h"
#include "absl/strings/match.h"
#include "absl/strings/numbers.h"
#include "absl/strings/str_cat.h"
#include "absl/strings/str_format.h"
#include "absl/strings/str_join.h"
#include "absl/time/time.h"
#include "absl/types/span.h"
#include "gb/cli/cli.h"
#include "gb/cli/cli_writer.h"
#include "gb/cli/run_command_line.h"
#include "gb/file/file_system.h"
#include "gb/file/path.h"
#include "gb/game/game_state.h"
#include "oz3/core/cpu_core.h"
#include "oz3/core/processor.h"
#include "oz3/debugger/debug_location.h"
#include "oz3/debugger/debug_text.h"
#include "oz3/debugger/debugger.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/app/frontend_keys.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/machine/ozzy_settings.h"
#include "oz3/ozzy/ui/keys.h"

namespace oz3 {

namespace {

//==============================================================================
// Command line
//==============================================================================

const gb::CliFlag<bool> kStats = {
    .name = "stats",
    .help =
        "Writes how the Ozzy ran once it quits: the frames a second, the time "
        "each took on average to run the Ozzy and show it, and the cycles a "
        "second.",
};

const gb::CliArg<std::string_view> kConfigFile = {
    .name = "config file",
    .help =
        "The Ozzy to run (.ozzy). Without one, it runs the default Ozzy, "
        "which an empty config file describes.",
    .optional = true,
    .validators = {&gb::kCliFileExists},
};

//==============================================================================
// The config file
//==============================================================================

// The name of the protocol that is the config file's folder.
constexpr std::string_view kConfigProtocol = "config";

// Returns the settings of the Ozzy in the config file at `path`, a normalized
// path in `file_system`, or the error for the user.
absl::StatusOr<OzzySettings> ReadSettings(gb::FileSystem& file_system,
                                          std::string_view path) {
  std::string text;
  if (!file_system.ReadFile(path, &text)) {
    return absl::NotFoundError(absl::StrCat("Failed to read ", path));
  }
  return ReadOzzySettings(std::move(text), path);
}

// Registers the config protocol in `file_system` for `folder`, a folder in any
// of its protocols, or if `folder` is empty, for the default protocol's current
// folder, if it has one. Returns the error for the user if `file_system` has a
// config protocol already, or the folder can't be one.
//
// Its current folder is its root, which the app never changes, so a relative
// path in it is from the config file's folder.
absl::Status RegisterConfigProtocol(gb::FileSystem& file_system,
                                    std::string_view folder) {
  const std::string name(kConfigProtocol);
  if (file_system.IsRegistered(name)) {
    return absl::FailedPreconditionError(
        absl::StrCat("Failed to make the ", kConfigProtocol,
                     ": protocol, as the file system already has one"));
  }
  std::string path(folder);
  if (path.empty()) {
    path = file_system.GetCurrentFolder(file_system.GetDefaultProtocolName());
    if (path.empty()) {
      return absl::OkStatus();
    }
  }
  if (!file_system.Register(path, name)) {
    if (folder.empty()) {
      return absl::FailedPreconditionError(
          absl::StrCat("Failed to make the ", kConfigProtocol,
                       ": protocol for the current folder"));
    }
    return absl::FailedPreconditionError(
        absl::StrCat("Failed to make the ", kConfigProtocol,
                     ": protocol for the folder ", folder));
  }
  return absl::OkStatus();
}

// Returns `stats`, which must have a frame, as --stats writes them, a line
// each, ending with a newline.
std::string FormatStats(const OzzyAppStats& stats) {
  const double secs = absl::ToDoubleSeconds(stats.time);
  return absl::StrFormat(
      "%d frames in %.2f s: %.2f frames a second\n"
      "Each frame took %.3f ms on average to run and show\n"
      "%d cycles: %.0f cycles a second\n",
      stats.frames, secs, stats.frames / secs,
      absl::ToDoubleMilliseconds(stats.frame_time / stats.frames), stats.cycles,
      stats.cycles / secs);
}

// Returns `hz` in units of 10 to the `digits` Hz, exactly, with no trailing
// zeros after the point, followed by `name`.
std::string FormatInUnit(int64_t hz, int digits, std::string_view name) {
  int64_t unit = 1;
  for (int digit = 0; digit < digits; ++digit) {
    unit *= 10;
  }
  std::string fraction = absl::StrFormat("%0*d", digits, hz % unit);
  while (!fraction.empty() && fraction.back() == '0') {
    fraction.pop_back();
  }
  return absl::StrCat(hz / unit, fraction.empty() ? "" : ".", fraction, " ",
                      name);
}

// Returns the clock rate `hz` for the user, exactly, in Hz, kHz, or MHz.
std::string FormatClockRate(int64_t hz) {
  if (hz >= 1'000'000) {
    return FormatInUnit(hz, 6, "MHz");
  }
  if (hz >= 1'000) {
    return FormatInUnit(hz, 3, "kHz");
  }
  return absl::StrCat(hz, " Hz");
}

//==============================================================================
// The panel
//==============================================================================

// The panel's hot keys of its own, which move focus to the next or previous
// shown view that takes keys.
constexpr uint16_t kFocusNextKey = kKeyF6;
constexpr uint16_t kFocusPreviousKey = kKeyF6 | kKeyShift;

// The panel's hot keys of its own, which select the previous or next tab of
// the area that has focus.
constexpr uint16_t kPreviousTabKey = kKeyPageUp | kKeyCtrl;
constexpr uint16_t kNextTabKey = kKeyPageDown | kKeyCtrl;

// The hot keys of the commands.
constexpr uint16_t kLogKey = CtrlKey('L');
constexpr uint16_t kHelpKey = CtrlKey('H');
constexpr uint16_t kLeftAreaKey = kKeyLeft | kKeyCtrl | kKeyAlt;
constexpr uint16_t kRightAreaKey = kKeyRight | kKeyCtrl | kKeyAlt;
constexpr uint16_t kBottomAreaKey = kKeyDown | kKeyCtrl | kKeyAlt;
constexpr uint16_t kLayoutKey = kKeyUp | kKeyCtrl | kKeyAlt;
constexpr uint16_t kBreakKey = CtrlKey('B') | kKeyAlt;
constexpr uint16_t kContinueKey = kKeyF5;
constexpr uint16_t kStepKey = kKeyF11;
constexpr uint16_t kOverKey = kKeyF10;
constexpr uint16_t kOutKey = kKeyF11 | kKeyShift;

// The areas `area` names, by their names.
struct AreaName {
  std::string_view name;
  ViewArea area;
};
constexpr AreaName kAreaNames[] = {
    {"left", ViewArea::kLeft},
    {"right", ViewArea::kRight},
    {"bottom", ViewArea::kBottom},
};

// The error a command returns for the user.
absl::Status CommandError(std::string_view message) {
  return absl::FailedPreconditionError(message);
}

// A source file of a module's map, by the module's id and the file's index.
struct ModuleFile {
  int module = 0;
  int file = 0;
};

// Returns each source file of `debugger`'s modules, in memory order, that
// `line` names, in its module or any module.
std::vector<ModuleFile> FindSourceFiles(const Debugger& debugger,
                                        const DebugLine& line) {
  const std::string file = gb::NormalizePath(line.file);
  std::vector<ModuleFile> found;
  for (const int id : debugger.GetModuleIds()) {
    const DebugModule* const module = debugger.GetModule(id);
    if (module->map == nullptr ||
        (line.module.has_value() &&
         !absl::EqualsIgnoreCase(*line.module, module->name))) {
      continue;
    }
    const absl::Span<const std::string> paths = module->map->GetFiles();
    for (int index = 0; index < static_cast<int>(paths.size()); ++index) {
      if (SourcePathEndsWith(paths[index], file)) {
        found.push_back({.module = id, .file = index});
      }
    }
  }
  return found;
}

}  // namespace

//==============================================================================
// OzzyApp::BreakMode
//==============================================================================

// The app while the Ozzy is stopped in the debugger: it opens the panel, says
// where each core that stopped is, pauses the machine view's keys, adds the
// debugger's views, focusing the code view if it is drawn, and registers the
// commands that continue and step the Ozzy, from OnEnter until OnExit. The
// first core that stopped is the current core, which steps run and the views
// show.
class OzzyApp::BreakMode final : public gb::GameState {
 public:
  static GB_CONTEXT_CONSTRAINT(kConstraintApp, kInRequired, OzzyApp);
  using Contract = gb::ContextContract<kConstraintApp>;

  BreakMode() = default;

 protected:
  void OnEnter() override;
  void OnExit() override;

 private:
  // Registers `def` until OnExit.
  void AddCommand(CommandDef def);

  // Makes `core` the current core, which steps run and the views show.
  void SetCurrentCore(int core);

  // Adds the debugger's views to the app's view set until OnExit, each where
  // the app places it, and shown as `view` last left it.
  void AddViews();

  // Closes the panel if break mode opened it, and leaves break mode, so the
  // app runs the Ozzy to its next stop.
  void Resume();

  absl::StatusOr<std::string> RunContinue(const CommandArgs& args);
  absl::StatusOr<std::string> RunStep(const CommandArgs& args);
  absl::StatusOr<std::string> RunOver(const CommandArgs& args);
  absl::StatusOr<std::string> RunOut(const CommandArgs& args);
  absl::StatusOr<std::string> RunCore(const CommandArgs& args);
  absl::StatusOr<std::string> RunCode(const CommandArgs& args);

  // Shows the source line `line` names in the code view, or returns the error
  // for the user if no module has its file, several do, or it doesn't read.
  absl::Status ShowLine(const DebugLine& line);

  // Set at OnEnter.
  OzzyApp* app_ = nullptr;
  Debugger* debugger_ = nullptr;
  const Processor* processor_ = nullptr;
  int core_ = 0;
  bool opened_panel_ = false;

  std::vector<CommandRegistration> command_registrations_;
  std::vector<ViewRegistration> view_registrations_;
};

void OzzyApp::BreakMode::OnEnter() {
  app_ = Context().GetPtr<OzzyApp>();
  debugger_ = app_->host_->GetDebugger();
  processor_ = app_->host_->GetOzzy()->GetProcessor();
  const DebugStops& stops = debugger_->GetStops();
  int core = 0;
  if (!stops.empty()) {
    core = stops.front().core;
  }
  SetCurrentCore(core);

  // The log keeps where each core that stopped is, as the views show only the
  // latest stop.
  std::vector<std::string> lines = {FormatStops(stops)};
  for (const DebugStop& stop : stops) {
    lines.push_back(absl::StrCat(
        "Core ", stop.core, " is ",
        DescribeCore(*debugger_, *processor_->GetCore(stop.core)), "."));
  }
  app_->log_view_.AddLines(absl::StrJoin(lines, "\n"));
  app_->views_.Reveal(&app_->log_view_);
  app_->machine_view_.SetPaused(true);
  opened_panel_ = !app_->views_.AreToolViewsShown();
  app_->SetPanelOpen(true);
  AddViews();
  app_->debug_commands_->SetBreakMode(true);
  if (app_->views_.IsDrawn(&app_->code_view_)) {
    app_->views_.SetFocus(&app_->code_view_);
  }

  AddCommand({.name = "continue",
              .usage = "continue",
              .summary = "Runs the Ozzy from where it stopped.",
              .hot_keys = {{kContinueKey}},
              .run = std::bind_front(&BreakMode::RunContinue, this)});
  AddCommand({.name = "step",
              .usage = "step",
              .summary = "Runs the current core's next instruction.",
              .hot_keys = {{kStepKey}},
              .run = std::bind_front(&BreakMode::RunStep, this)});
  AddCommand(
      {.name = "over",
       .usage = "over",
       .summary = "Steps the current core over calls and interrupts.",
       .description =
           "It stops at the next instruction after this one, or at the first "
           "whose SP is at or above where it was, so it runs through what a "
           "call or an interrupt runs until it returns.",
       .hot_keys = {{kOverKey}},
       .run = std::bind_front(&BreakMode::RunOver, this)});
  AddCommand(
      {.name = "out",
       .usage = "out",
       .summary = "Runs the current core until its function returns.",
       .description =
           "It stops after the first instruction that leaves SP above where "
           "it was, and IP equal to the word it popped.",
       .hot_keys = {{kOutKey}},
       .run = std::bind_front(&BreakMode::RunOut, this)});
  AddCommand({.name = "core",
              .args = "$core=%number",
              .usage = "core <n>",
              .summary = "Makes a core the current core, which steps run.",
              .run = std::bind_front(&BreakMode::RunCore, this)});
  AddCommand(
      {.name = "code",
       .args = "$where=Text:\"Expected a location\"",
       .usage = "code <location>",
       .summary = "Shows a location in the code view.",
       .description =
           "A source line shows its file there, in its module, or the one "
           "module that has the file. Any other location shows the code at "
           "its address, which must be in one place.",
       .run = std::bind_front(&BreakMode::RunCode, this)});
}

void OzzyApp::BreakMode::AddCommand(CommandDef def) {
  command_registrations_.push_back(
      app_->commands_.Register(std::make_unique<CommandDef>(std::move(def))));
}

void OzzyApp::BreakMode::SetCurrentCore(int core) {
  core_ = core;
  app_->code_view_.Show(debugger_, processor_, app_->host_->GetSourceFiles(),
                        core_);
  app_->registers_view_.Show(debugger_, processor_, core_);
}

void OzzyApp::BreakMode::AddViews() {
  for (const DebuggerView& debugger_view : app_->debugger_views_) {
    view_registrations_.push_back(
        app_->views_.Add(debugger_view.view, debugger_view.placement));
    app_->views_.SetShown(debugger_view.view, debugger_view.shown);
  }
}

void OzzyApp::BreakMode::OnExit() {
  for (DebuggerView& debugger_view : app_->debugger_views_) {
    debugger_view.shown = app_->views_.IsShown(debugger_view.view);
  }
  view_registrations_.clear();
  app_->debug_commands_->SetBreakMode(false);
  app_->code_view_.Clear();
  app_->registers_view_.Clear();
  command_registrations_.clear();
  app_->machine_view_.SetPaused(false);
}

void OzzyApp::BreakMode::Resume() {
  if (opened_panel_) {
    app_->SetPanelOpen(false);
  }
  ExitState();
}

absl::StatusOr<std::string> OzzyApp::BreakMode::RunContinue(
    const CommandArgs&) {
  debugger_->Continue();
  Resume();
  return std::string();
}

absl::StatusOr<std::string> OzzyApp::BreakMode::RunStep(const CommandArgs&) {
  debugger_->Step(core_);
  Resume();
  return std::string();
}

absl::StatusOr<std::string> OzzyApp::BreakMode::RunOver(const CommandArgs&) {
  debugger_->StepOver(core_);
  Resume();
  return std::string();
}

absl::StatusOr<std::string> OzzyApp::BreakMode::RunOut(const CommandArgs&) {
  debugger_->StepOut(core_);
  Resume();
  return std::string();
}

absl::StatusOr<std::string> OzzyApp::BreakMode::RunCore(
    const CommandArgs& args) {
  const std::string_view text = args.GetString("core");
  const int count = processor_->GetNumCores();
  int core = 0;
  if (!absl::SimpleAtoi(text, &core) || core < 0 || core >= count) {
    return CommandError(absl::StrFormat(
        "\"%s\" isn't a core. The Ozzy's cores are 0 to %d.", text, count - 1));
  }
  SetCurrentCore(core);
  return absl::StrCat("Core ", core, " is the current core, ",
                      DescribeCore(*debugger_, *processor_->GetCore(core)),
                      ".");
}

absl::StatusOr<std::string> OzzyApp::BreakMode::RunCode(
    const CommandArgs& args) {
  absl::StatusOr<DebugLocation> location =
      ParseCommandLocation(args.GetText("where"));
  if (!location.ok()) {
    return location.status();
  }
  if (const DebugLine* const line = std::get_if<DebugLine>(&*location)) {
    if (absl::Status status = ShowLine(*line); !status.ok()) {
      return status;
    }
  } else {
    absl::StatusOr<std::optional<DebugAddress>> address =
        ResolveOneAddress(*debugger_, *location);
    if (!address.ok()) {
      return address.status();
    }
    if (!address->has_value()) {
      return CommandError(
          absl::StrCat(FormatLocation(*location), " is in no module."));
    }
    app_->code_view_.ShowAddress(**address);
  }
  app_->views_.Reveal(&app_->code_view_);
  return std::string();
}

absl::Status OzzyApp::BreakMode::ShowLine(const DebugLine& line) {
  const std::vector<ModuleFile> files = FindSourceFiles(*debugger_, line);
  if (files.empty()) {
    return CommandError(
        absl::StrCat(FormatLocation(line), " is in no module's source files."));
  }

  // The same file in modules of one name (a program loaded more than once) is
  // shown in the first. Any other files it names fail it, listing them.
  const DebugModule* const first = debugger_->GetModule(files.front().module);
  const std::string_view first_path =
      first->map->GetFiles()[files.front().file];
  std::vector<std::string> places;
  bool same = true;
  for (const ModuleFile& file : files) {
    const DebugModule* const module = debugger_->GetModule(file.module);
    const std::string_view path = module->map->GetFiles()[file.file];
    same = same && absl::EqualsIgnoreCase(module->name, first->name) &&
           path == first_path;
    places.push_back(absl::StrCat("\"", module->name, "\" ", path));
  }
  if (!same) {
    return CommandError(
        absl::StrCat(FormatLocation(line),
                     " names several files: ", absl::StrJoin(places, ", "),
                     ". Name its module, or more of its path."));
  }
  if (!app_->code_view_.ShowFile(files.front().module, files.front().file,
                                 line.line - 1)) {
    return CommandError(absl::StrCat("The source file of ",
                                     FormatLocation(line), " doesn't read."));
  }
  return absl::OkStatus();
}

//==============================================================================
// OzzyApp
//==============================================================================

OzzyApp::OzzyApp() {
  view_registrations_.push_back(
      views_.Add(&machine_view_, {.area = ViewArea::kMain}));
  view_registrations_.push_back(
      views_.Add(&status_view_, {.area = ViewArea::kHeader}));
  view_registrations_.push_back(
      views_.Add(&log_view_, {.area = ViewArea::kBottom, .tab = "Log"}));
  view_registrations_.push_back(
      views_.Add(&prompt_view_, {.area = ViewArea::kFooter}));
  view_registrations_.push_back(
      views_.Add(&error_view_, {.area = ViewArea::kFloating}));

  // The panel's views are the tool views, so they are drawn while it is open.
  // The log is shown once something asks for it, and the error while it has a
  // message.
  views_.SetShown(&machine_view_, true);
  views_.SetShown(&status_view_, true);
  views_.SetShown(&prompt_view_, true);
  views_.SetFocus(&machine_view_);
  RegisterCommands();

  // The debugger's views, which break mode adds, shown at first.
  debugger_views_.push_back(
      {.view = &code_view_,
       .placement = {.area = ViewArea::kRight, .tab = "Debug", .order = 0}});
  debugger_views_.push_back(
      {.view = &registers_view_,
       .placement = {.area = ViewArea::kRight, .tab = "Debug", .order = 1}});

  state_context_.SetPtr<OzzyApp>(this);
  states_ = gb::GameStateMachine::Create(&state_context_);
  CHECK(states_ != nullptr);
  states_->Register<BreakMode>();
}

bool OzzyApp::Init(const std::vector<std::string_view>& args) {
  context_ = Contract(gb::Game::Context());
  if (!context_.IsValid() || !context_.SetPtr<OzzyApp>(this)) {
    return false;
  }
  clock_ = context_.GetPtr<gb::Clock>();
  // The context's callback is an input, so it outlives the app.
  if (OzzyPowerOnCallback* const callback =
          context_.GetPtr<OzzyPowerOnCallback>();
      callback != nullptr && *callback != nullptr) {
    power_on_callback_ = [callback](Ozzy& ozzy) { (*callback)(ozzy); };
  }

  // The command line is the frontend's name, help, and flags, and the app's
  // own flags and arguments. It is a local, which keeps the arrays of its
  // braced lists while it runs.
  const FrontendType* type = context_.GetPtr<FrontendType>();
  const gb::CliCommand command = {
      .name = type->GetProgramName(),
      .help = type->GetProgramHelp(),
      .flags = {&kStats},
      .added_flags = type->GetFlags(),
      .args = {&kConfigFile},
      .constraints = {&gb::kConstraintCliFileSystem, &kConstraintOzzyApp},
      .run = RunCommand,
  };
  context_.SetValue<int>(kKeyExitCode,
                         gb::RunCommandLine(context_, &command, args));

  // The command started the app if it created the frontend without failing,
  // which help or a mistake doesn't.
  return frontend_ != nullptr && error_.empty();
}

bool OzzyApp::Update(absl::Duration delta_time) {
  if (frontend_->IsQuitRequested()) {
    return false;
  }
  HandleKeys();
  if (quit_) {
    return false;
  }

  // Commands leave break mode here, so the Ozzy runs this frame.
  states_->Update(delta_time);
  if (!host_->IsOn() || IsInBreakMode()) {
    ShowViews();
    return true;
  }

  const absl::Time frame_start = clock_->Now();
  const OzzyHost::RunResult result =
      host_->Run(std::min(delta_time, kMaxRunTime));
  ++stats_.frames;
  stats_.time += delta_time;
  stats_.cycles += result.cycles;
  UpdateSpeed();

  // A power request changes the Ozzy, which ends a stop in the same run.
  if (result.power_request.has_value()) {
    DoPowerRequest(*result.power_request);
  } else if (result.stopped) {
    EnterBreakMode();
  }
  ShowViews();
  stats_.frame_time += clock_->Now() - frame_start;
  return true;
}

void OzzyApp::CleanUp() {
  if (!context_.IsValid()) {
    return;
  }
  // The Ozzy is detached from the machine view before it powers off, even
  // where creating the frontend failed.
  if (host_ != nullptr && host_->IsOn()) {
    PowerOff();
  }

  // The frontend gives the console back first, so the results are in the
  // console's own buffer.
  frontend_.reset();
  host_.reset();
  WriteResults();
  LOG_IF(ERROR, !context_.Complete()) << "OzzyApp's contract was violated";
}

bool OzzyApp::RunCommand(gb::ValidatedContext& context,
                         const gb::CliCommandLine& command_line) {
  OzzyApp* const app = context.GetPtr<OzzyApp>();
  CHECK(app != nullptr);
  return app->Start(command_line);
}

bool OzzyApp::Start(const gb::CliCommandLine& command_line) {
  gb::FileSystem& file_system = *context_.GetPtr<gb::FileSystem>();

  // The config's relative images are joined onto its folder as written, so a
  // relative config gives relative images. The validator of the config file
  // checks that its path normalizes.
  const std::optional<std::string_view> config_file =
      command_line.Get(kConfigFile);
  std::string config_path;
  absl::StatusOr<OzzySettings> settings = OzzySettings();
  if (config_file.has_value()) {
    config_path = gb::NormalizePath(*config_file);
    settings = ReadSettings(file_system, config_path);
  }
  if (!settings.ok()) {
    return Fail(settings.status().message());
  }
  if (const absl::Status status =
          RegisterConfigProtocol(file_system, gb::RemoveFilename(config_path));
      !status.ok()) {
    return Fail(status.message());
  }

  // The frontend is set up first, as it decides some of the settings, such as
  // whether the screen draws its pixels.
  absl::StatusOr<std::unique_ptr<FrontendFactory>> factory =
      context_.GetPtr<FrontendType>()->Configure(&*settings, command_line);
  if (!factory.ok()) {
    return Fail(factory.status().message());
  }

  // Each Ozzy is created in the app's context, which has the file system for
  // the drives' images, and the host's power request callback while it lives.
  //
  // Programs see the date and time where the user is, and files are stamped
  // with it, as the context has no clock for them (see kConstraintHostClock).
  // It is the host's time, so when the Ozzy can't keep up with its clock
  // rate, it drifts from the timer's ticks and milliseconds.
  absl::StatusOr<std::unique_ptr<OzzyHost>> host =
      OzzyHost::Create(*std::move(settings), context_);
  if (!host.ok()) {
    return Fail(host.status().message());
  }
  host_ = *std::move(host);

  // The frontend is created before the Ozzy powers on, so a power on that
  // fails is shown in the panel.
  absl::StatusOr<std::unique_ptr<Frontend>> frontend = (*factory)->Create();
  if (!frontend.ok()) {
    return Fail(frontend.status().message());
  }
  frontend_ = *std::move(frontend);
  write_stats_ = command_line.Get(kStats);
  if (const absl::Status status = PowerOn(); !status.ok()) {
    ShowPowerOnError(status);
  }
  return true;
}

bool OzzyApp::Fail(std::string_view message) {
  error_ = message;
  context_.SetValue<int>(kKeyExitCode, 1);
  return false;
}

//------------------------------------------------------------------------------
// Power
//------------------------------------------------------------------------------

absl::Status OzzyApp::PowerOn() {
  if (const absl::Status status = host_->PowerOn(); !status.ok()) {
    return CommandError(
        absl::StrCat("Failed to power on the Ozzy: ", status.message()));
  }
  Ozzy* const ozzy = host_->GetOzzy();
  power_on_callback_(*ozzy);
  machine_view_.Attach(ozzy);
  speed_start_ = stats_;
  break_command_ = commands_.Register(std::make_unique<CommandDef>(CommandDef{
      .name = "break",
      .usage = "break",
      .summary = "Stops the Ozzy before the next instruction any core runs.",
      .description = "Ctrl+Alt+B stops it whether the panel is open or not.",
      .hot_keys = {{kBreakKey}},
      .run = std::bind_front(&OzzyApp::RunBreak, this)}));
  debug_commands_ = std::make_unique<DebugCommands>(
      host_.get(), &commands_, [this] { views_.Reveal(&log_view_); },
      [this] { return code_view_.GetSelectedLocation(); });
  return absl::OkStatus();
}

void OzzyApp::PowerOff() {
  LeaveBreakMode();
  break_command_.Reset();
  debug_commands_.reset();
  machine_view_.Detach();
  host_->PowerOff();
  speed_percent_.reset();
}

void OzzyApp::ShowPowerOnError(const absl::Status& status) {
  ShowError(status.message());
  SetPanelOpen(true);
}

void OzzyApp::DoPowerRequest(const PowerRequest& request) {
  switch (request.command) {
    case PowerCommand::kShutDown:
      // The app stays open, with the Ozzy off and the panel ready for `on`,
      // until the user quits.
      PowerOff();
      log_view_.AddLines(absl::StrCat("The Ozzy shut down, exit code ",
                                      request.exit_code, "."));
      views_.Reveal(&log_view_);
      SetPanelOpen(true);
      return;
    case PowerCommand::kRestart:
      PowerOff();
      if (const absl::Status status = PowerOn(); !status.ok()) {
        ShowPowerOnError(status);
        return;
      }
      log_view_.AddLines("The Ozzy restarted.");
      return;
  }
}

void OzzyApp::UpdateSpeed() {
  const absl::Duration time = stats_.time - speed_start_.time;
  if (time < absl::Seconds(1)) {
    return;
  }
  const double expected_cycles =
      static_cast<double>(host_->GetClockHz()) * absl::ToDoubleSeconds(time);
  const Cycles cycles = stats_.cycles - speed_start_.cycles;
  speed_percent_ = static_cast<int>(
      std::lround(100.0 * static_cast<double>(cycles) / expected_cycles));
  speed_start_ = stats_;
}

//------------------------------------------------------------------------------
// Break mode
//------------------------------------------------------------------------------

bool OzzyApp::IsInBreakMode() const { return states_->IsActive<BreakMode>(); }

void OzzyApp::EnterBreakMode() {
  states_->ChangeState(gb::kNoGameStateId, gb::GetGameStateId<BreakMode>());
  states_->Update(absl::ZeroDuration());
}

void OzzyApp::LeaveBreakMode() {
  if (IsInBreakMode()) {
    states_->ChangeState(gb::kNoGameStateId, gb::kNoGameStateId);
    states_->Update(absl::ZeroDuration());
  }
}

//------------------------------------------------------------------------------
// Keys and views
//------------------------------------------------------------------------------

void OzzyApp::HandleKeys() {
  // Keys are taken while no view takes them too, so they don't pile up.
  const FrontendKeys keys = frontend_->TakeKeys();
  const View* const focus = views_.GetFocus();
  for (const uint16_t key : keys.typed) {
    HandleKey(key);
    if (quit_) {
      return;
    }
  }

  // In a frame where the typed keys moved focus to another view, or typed the
  // break key, key changes are dropped, so the keys that moved it (such as the
  // panel key's tap) don't reach that view, and a program never sees the break
  // key.
  if (views_.GetFocus() == focus &&
      !absl::c_linear_search(keys.typed, kBreakKey)) {
    for (const KeyChange& change : keys.changes) {
      views_.HandleKeyChange(change);
    }
  }
}

void OzzyApp::HandleKey(uint16_t key) {
  if (IsQuitKey(key)) {
    quit_ = true;
    return;
  }
  if (IsPanelKey(key)) {
    SetPanelOpen(!views_.AreToolViewsShown());
    return;
  }

  // A modal view takes every key, ahead of the panel's hot keys.
  const View* const focus = views_.GetFocus();
  if (focus != nullptr && focus->IsModal()) {
    views_.HandleKey(key);
    return;
  }
  if (RunHotKey(key)) {
    return;
  }
  views_.HandleKey(key);
  if (std::optional<std::string> line = prompt_view_.TakeLine();
      line.has_value()) {
    RunLine(*line);
  }
}

bool OzzyApp::RunHotKey(uint16_t key) {
  // While the Ozzy runs with the whole console, only the break key is the
  // panel's, so a program gets every other key. In break mode, the Ozzy gets
  // none.
  if (!views_.AreToolViewsShown() && !IsInBreakMode() && key != kBreakKey) {
    return false;
  }
  if (key == kFocusNextKey || key == kFocusPreviousKey) {
    views_.FocusNext(/*backward=*/key == kFocusPreviousKey);
    return true;
  }
  if (key == kNextTabKey || key == kPreviousTabKey) {
    const std::optional<ViewArea> area = views_.GetFocusArea();
    if (area.has_value() && IsTabbedArea(*area)) {
      views_.SelectNextTab(*area, /*backward=*/key == kPreviousTabKey);
      return true;
    }
  }
  std::optional<absl::StatusOr<std::string>> result = commands_.RunHotKey(key);
  if (!result.has_value()) {
    return false;
  }
  ShowResult(*std::move(result));
  return true;
}

void OzzyApp::RunLine(std::string_view line) {
  log_view_.AddLines(absl::StrCat("> ", line));
  ShowResult(commands_.Run(line));
}

void OzzyApp::ShowResult(absl::StatusOr<std::string> result) {
  if (!result.ok()) {
    ShowError(result.status().message());
  } else if (!result->empty()) {
    log_view_.AddLines(*result);
  }
}

void OzzyApp::ShowError(std::string_view message) {
  error_view_.SetMessage(message);
  log_view_.AddLines(message);
  views_.SetShown(&error_view_, true);
}

void OzzyApp::SetPanelOpen(bool open) {
  // Opening an open panel still focuses the prompt, as the machine view may
  // have focus.
  views_.SetToolViewsShown(open);
  views_.SetFocus(open ? static_cast<View*>(&prompt_view_) : &machine_view_);
}

std::string OzzyApp::GetStatusText() const {
  std::string text;
  if (IsInBreakMode()) {
    text = FormatStops(host_->GetDebugger()->GetStops());
  } else {
    text = absl::StrCat("Ozzy: ", host_->IsOn() ? "on" : "off", ", ",
                        FormatClockRate(host_->GetClockHz()));
    if (speed_percent_.has_value()) {
      absl::StrAppend(&text, ", ", *speed_percent_, "%");
    }
  }
  for (int drive = 0; drive < host_->GetDriveCount(); ++drive) {
    const std::string_view image = host_->GetDiskImage(drive);
    absl::StrAppend(&text, "   ", Ozzy::kDriveNames[drive], " ",
                    image.empty() ? "empty" : gb::RemoveFolder(image));
  }
  return text;
}

void OzzyApp::ShowViews() {
  // The status is only kept up to date while it is shown.
  if (views_.IsDrawn(&status_view_)) {
    status_view_.SetText(GetStatusText());
  }
  views_.Update();
  frontend_->Update(views_);
  if (machine_view_.TakeBell()) {
    frontend_->RingBell();
  }
}

void OzzyApp::WriteResults() {
  const gb::CliWriter& writer = *context_.GetPtr<gb::CliWriter>();
  if (!error_.empty()) {
    writer(gb::CliText::kError, error_);
    return;
  }

  // The stats were asked for, so they are written as help is.
  if (write_stats_) {
    writer(gb::CliText::kHelp, stats_.frames == 0
                                   ? "The Ozzy quit before its first frame.\n"
                                   : FormatStats(stats_));
  }
}

//------------------------------------------------------------------------------
// Commands
//------------------------------------------------------------------------------

void OzzyApp::RegisterCommands() {
  const auto add = [this](CommandDef def) {
    command_registrations_.push_back(
        commands_.Register(std::make_unique<CommandDef>(std::move(def))));
  };
  add({.name = "on",
       .usage = "on",
       .summary = "Powers the Ozzy on, and closes the panel.",
       .run = std::bind_front(&OzzyApp::RunOn, this)});
  add({.name = "off",
       .usage = "off",
       .summary = "Powers the Ozzy off, as at a clean shutdown.",
       .run = std::bind_front(&OzzyApp::RunOff, this)});
  add({.name = "restart",
       .usage = "restart",
       .summary = "Powers the Ozzy off if it is on, then on as on does.",
       .run = std::bind_front(&OzzyApp::RunRestart, this)});
  add({.name = "insert",
       .args = R"($drive=%ident [^":"] $image=%string)",
       .usage = "insert <drive> \"<image>\"",
       .summary = "Puts a disk image in an empty drive.",
       .description =
           "The image is a path in double quotes, as written, with no "
           "escapes: absolute, relative to the current directory, or from the "
           "config file's folder as config:/. The disk stays in its drive "
           "through restarts until it is ejected.",
       .run = std::bind_front(&OzzyApp::RunInsert, this)});
  add({.name = "eject",
       .args = R"($drive=%ident [^":"])",
       .usage = "eject <drive>",
       .summary = "Takes the disk out of a drive, as a floppy pulled.",
       .description =
           "What the Ozzy's file system hadn't written to the disk is lost.",
       .run = std::bind_front(&OzzyApp::RunEject, this)});
  add({.name = "drives",
       .usage = "drives",
       .summary = "Lists each drive and the path of its disk image.",
       .run = std::bind_front(&OzzyApp::RunDrives, this)});
  add({.name = "stats",
       .usage = "stats",
       .summary = "Says how the Ozzy has run so far, as --stats does.",
       .run = std::bind_front(&OzzyApp::RunStats, this)});
  add({.name = "view",
       .args = "$view=%ident",
       .usage = "view <name>",
       .summary = "Shows or hides a view: status, log, or registers.",
       .description = "While the log has focus (F6), Up, Down, PageUp, "
                      "PageDown, Home, and End scroll it.",
       .hot_keys = {{kLogKey, "log"}},
       .run = std::bind_front(&OzzyApp::RunView, this)});
  add({.name = "area",
       .args = "$area=%ident",
       .usage = "area left | right | bottom",
       .summary = "Shows or hides an area of the panel.",
       .description = "Each area keeps what it was set to while the panel "
                      "is closed.",
       .hot_keys = {{kLeftAreaKey, "left"},
                    {kRightAreaKey, "right"},
                    {kBottomAreaKey, "bottom"}},
       .run = std::bind_front(&OzzyApp::RunArea, this)});
  add({.name = "layout",
       .args = "[$layout=%ident]",
       .usage = "layout [full | between]",
       .summary = "Lays out the bottom area, or switches its layout.",
       .description = "The bottom area is full across the whole width, or "
                      "between the left and right areas.",
       .hot_keys = {{kLayoutKey}},
       .run = std::bind_front(&OzzyApp::RunLayout, this)});
  add({.name = "help",
       .args = "[$command=%ident]",
       .usage = "help [<command>]",
       .summary = "Lists the commands, or describes one.",
       .description =
           "Ctrl+Alt+P closes the panel, F6 and Shift+F6 move focus between "
           "the machine, the log, and the prompt, and Ctrl+PageUp and "
           "Ctrl+PageDown select the previous and next tab of the area that "
           "has focus.",
       .hot_keys = {{kHelpKey}, {kKeyF1}},
       .run = std::bind_front(&OzzyApp::RunHelp, this)});
  add({.name = "quit",
       .usage = "quit",
       .summary = "Powers the Ozzy off, and quits.",
       .run = std::bind_front(&OzzyApp::RunQuit, this)});
}

absl::StatusOr<int> OzzyApp::GetDrive(const CommandArgs& args) const {
  const std::string_view name = args.GetString("drive");
  if (name.size() != 1 || !absl::ascii_isalpha(name[0])) {
    return CommandError(absl::StrFormat("\"%s\" isn't a drive.", name));
  }
  const int drive = name[0] - 'a';
  if (drive >= host_->GetDriveCount()) {
    return CommandError(absl::StrCat("The Ozzy has no drive ",
                                     absl::AsciiStrToUpper(name), ":."));
  }
  return drive;
}

absl::StatusOr<std::string> OzzyApp::RunOn(const CommandArgs& args) {
  if (host_->IsOn()) {
    return CommandError("The Ozzy is on already.");
  }
  return RunRestart(args);
}

absl::StatusOr<std::string> OzzyApp::RunOff(const CommandArgs&) {
  if (!host_->IsOn()) {
    return CommandError("The Ozzy is off already.");
  }
  PowerOff();
  return "The Ozzy is off.";
}

absl::StatusOr<std::string> OzzyApp::RunRestart(const CommandArgs&) {
  const bool was_on = host_->IsOn();
  if (was_on) {
    PowerOff();
  }
  if (const absl::Status status = PowerOn(); !status.ok()) {
    return status;
  }
  SetPanelOpen(false);
  return was_on ? "The Ozzy restarted." : "The Ozzy is on.";
}

absl::StatusOr<std::string> OzzyApp::RunInsert(const CommandArgs& args) {
  const absl::StatusOr<int> drive = GetDrive(args);
  if (!drive.ok()) {
    return drive.status();
  }
  if (const absl::Status status =
          host_->InsertDisk(*drive, args.GetString("image"));
      !status.ok()) {
    return status;
  }
  return absl::StrCat(Ozzy::kDriveNames[*drive], " has ",
                      host_->GetDiskImage(*drive), ".");
}

absl::StatusOr<std::string> OzzyApp::RunEject(const CommandArgs& args) {
  const absl::StatusOr<int> drive = GetDrive(args);
  if (!drive.ok()) {
    return drive.status();
  }
  const std::string image(host_->GetDiskImage(*drive));
  if (const absl::Status status = host_->EjectDisk(*drive); !status.ok()) {
    return status;
  }
  return absl::StrCat("Ejected ", image, " from ", Ozzy::kDriveNames[*drive],
                      ".");
}

absl::StatusOr<std::string> OzzyApp::RunDrives(const CommandArgs&) const {
  if (host_->GetDriveCount() == 0) {
    return "The Ozzy has no drives.";
  }
  std::vector<std::string> lines;
  for (int drive = 0; drive < host_->GetDriveCount(); ++drive) {
    const std::string_view image = host_->GetDiskImage(drive);
    lines.push_back(absl::StrCat(Ozzy::kDriveNames[drive], " ",
                                 image.empty() ? "empty" : image));
  }
  return absl::StrJoin(lines, "\n");
}

absl::StatusOr<std::string> OzzyApp::RunStats(const CommandArgs&) const {
  std::string text =
      stats_.frames == 0 ? "The Ozzy hasn't run yet.\n" : FormatStats(stats_);
  absl::StrAppend(&text, "The clock rate is ",
                  FormatClockRate(host_->GetClockHz()));
  if (speed_percent_.has_value()) {
    absl::StrAppend(&text, ", and the Ozzy ran at ", *speed_percent_,
                    "% of it over the last second.");
  } else {
    absl::StrAppend(&text, ".");
  }
  return text;
}

absl::StatusOr<std::string> OzzyApp::RunView(const CommandArgs& args) {
  const std::string_view name = args.GetString("view");
  std::vector<View*> views = {&status_view_, &log_view_};
  for (DebuggerView& debugger_view : debugger_views_) {
    views.push_back(debugger_view.view);
  }
  for (View* const view : views) {
    if (view->GetName() == name) {
      return ToggleView(view);
    }
  }
  std::vector<std::string_view> names;
  for (const View* const view : views) {
    names.push_back(view->GetName());
  }
  return CommandError(absl::StrFormat(
      "\"%s\" isn't a view. The views are %s, and %s.", name,
      absl::StrJoin(absl::MakeConstSpan(names).first(names.size() - 1), ", "),
      names.back()));
}

std::string OzzyApp::ToggleView(View* view) {
  // Outside break mode, a debugger's view is only set to be shown or hidden at
  // the next stop.
  for (DebuggerView& debugger_view : debugger_views_) {
    if (debugger_view.view == view && !IsInBreakMode()) {
      debugger_view.shown = !debugger_view.shown;
      return absl::StrFormat("The %s view is %s in break mode.",
                             view->GetName(),
                             debugger_view.shown ? "shown" : "hidden");
    }
  }
  if (views_.IsDrawn(view)) {
    views_.SetShown(view, false);
  } else {
    views_.Reveal(view);
  }
  return std::string();
}

absl::StatusOr<std::string> OzzyApp::RunArea(const CommandArgs& args) {
  const std::string_view name = args.GetString("area");
  for (const AreaName& area : kAreaNames) {
    if (area.name == name) {
      views_.SetAreaShown(area.area, !views_.IsAreaShown(area.area));
      return std::string();
    }
  }
  return CommandError(absl::StrFormat(
      "\"%s\" isn't an area. The areas are left, right, and bottom.", name));
}

absl::StatusOr<std::string> OzzyApp::RunLayout(const CommandArgs& args) {
  const std::string_view name = args.GetString("layout");
  ViewBottomLayout layout = ViewBottomLayout::kFull;
  if (name.empty()) {
    if (views_.GetBottomLayout() == ViewBottomLayout::kFull) {
      layout = ViewBottomLayout::kBetween;
    }
  } else if (name == "between") {
    layout = ViewBottomLayout::kBetween;
  } else if (name != "full") {
    return CommandError(absl::StrFormat(
        "\"%s\" isn't a layout. The layouts are full and between.", name));
  }
  views_.SetBottomLayout(layout);
  return std::string();
}

absl::StatusOr<std::string> OzzyApp::RunHelp(const CommandArgs& args) {
  const std::string_view name = args.GetString("command");
  absl::StatusOr<std::string> help =
      name.empty() ? commands_.GetHelp() : commands_.GetHelp(name);
  if (help.ok()) {
    views_.Reveal(&log_view_);
  }
  return help;
}

absl::StatusOr<std::string> OzzyApp::RunQuit(const CommandArgs&) {
  quit_ = true;
  return std::string();
}

absl::StatusOr<std::string> OzzyApp::RunBreak(const CommandArgs&) {
  if (IsInBreakMode()) {
    return CommandError("The Ozzy is stopped already.");
  }
  host_->GetDebugger()->BreakAll();
  return std::string();
}

}  // namespace oz3
