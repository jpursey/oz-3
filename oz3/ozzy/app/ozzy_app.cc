// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/ozzy_app.h"

#include <algorithm>
#include <cmath>
#include <cstdint>
#include <initializer_list>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/log/check.h"
#include "absl/log/log.h"
#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "absl/strings/ascii.h"
#include "absl/strings/str_cat.h"
#include "absl/strings/str_format.h"
#include "absl/strings/str_join.h"
#include "absl/time/time.h"
#include "gb/base/context_builder.h"
#include "gb/cli/cli.h"
#include "gb/cli/cli_writer.h"
#include "gb/cli/run_command_line.h"
#include "gb/file/file_system.h"
#include "gb/file/local_file_protocol.h"
#include "gb/file/path.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/app/file_paths.h"
#include "oz3/ozzy/app/frontend_keys.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/machine/ozzy_settings.h"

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

// Registers the config protocol in `file_system`, rooted at `folder` (a local
// folder, or the current directory if it is empty), unless `file_system` has
// one already, which stays, as a protocol can't be unregistered. Returns the
// error for the user if it can't be created.
//
// A `config` the file system has is for hosts, such as tests, whose file
// system's paths aren't the operating system's, until Game Bits has a folder
// protocol (see the backlog's "Config protocol as a folder protocol").
//
// It has no current folder, so a relative path in it is invalid.
absl::Status RegisterConfigProtocol(gb::FileSystem& file_system,
                                    std::string_view folder) {
  const std::string name(kConfigProtocol);
  if (file_system.IsRegistered(name)) {
    return absl::OkStatus();
  }
  // The root is given as a UTF-8 string, as a std::filesystem::path made from
  // one would read it in Windows' code page.
  std::unique_ptr<gb::LocalFileProtocol> protocol =
      gb::LocalFileProtocol::Create(
          gb::ContextBuilder()
              .SetValue<std::string>(gb::LocalFileProtocol::kKeyRoot,
                                     std::string(folder))
              .SetValue<gb::FileProtocolFlags>(
                  gb::FileProtocolFlags({gb::kReadWriteFileProtocolFlags,
                                         gb::FileProtocolFlag::kMove}))
              .Build());
  if (protocol == nullptr || !file_system.Register(std::move(protocol), name)) {
    if (folder.empty()) {
      return absl::FailedPreconditionError(
          absl::StrCat("Failed to make the ", kConfigProtocol,
                       ": protocol for the current folder"));
    }
    return absl::FailedPreconditionError(absl::StrCat(
        "Failed to make the ", kConfigProtocol, ": protocol for the folder ",
        folder, ", which must be written the operating system's way"));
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

// Returns `hz` in units of `unit`, which is 10 to the `digits`, exactly, with
// no trailing zeros after the point, followed by `name`.
std::string FormatInUnit(int64_t hz, int64_t unit, int digits,
                         std::string_view name) {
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
    return FormatInUnit(hz, 1'000'000, 6, "MHz");
  }
  if (hz >= 1'000) {
    return FormatInUnit(hz, 1'000, 3, "kHz");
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

// The hot keys of the log and help commands.
constexpr uint16_t kLogKey = CtrlKey('L');
constexpr uint16_t kHelpKey = CtrlKey('H');

// The error a command returns for the user.
absl::Status CommandError(std::string_view message) {
  return absl::FailedPreconditionError(message);
}

}  // namespace

//==============================================================================
// OzzyApp
//==============================================================================

OzzyApp::OzzyApp() {
  for (View* view :
       std::initializer_list<View*>{&machine_view_, &status_view_, &log_view_,
                                    &prompt_view_, &error_view_}) {
    view_registrations_.push_back(views_.Add(view));
  }
  views_.SetShown(&machine_view_, true);
  views_.SetFocus(&machine_view_);
  RegisterCommands();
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
  if (!host_->IsOn()) {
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
  if (result.power_request.has_value()) {
    DoPowerRequest(*result.power_request);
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

  // The config file's path is made absolute before it is read, so the drives'
  // relative images are joined onto an absolute folder. The validator of the
  // config file checks that its path normalizes.
  const std::optional<std::string_view> config_file =
      command_line.Get(kConfigFile);
  std::string config_path;
  absl::StatusOr<OzzySettings> settings = OzzySettings();
  if (config_file.has_value()) {
    config_path = gb::NormalizePath(*config_file);
    settings =
        ReadSettings(file_system, MakeAbsolutePath(&file_system, config_path));
  }
  if (!settings.ok()) {
    return Fail(settings.status().message());
  }

  // The config protocol is rooted at the folder as written, not made absolute,
  // as a local file protocol's root is the operating system's path, and the
  // default protocol's current folder may not be (as with Windows' drives
  // under gb::CreateCliFileSystem's "file"). A relative root is made absolute
  // against the same current directory.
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
  return absl::OkStatus();
}

void OzzyApp::PowerOff() {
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
      log_shown_ = true;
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
// Keys and views
//------------------------------------------------------------------------------

void OzzyApp::HandleKeys() {
  // Keys are taken while no view takes them too, so they don't pile up.
  const FrontendKeys keys = frontend_->TakeKeys();
  bool panel_key = false;
  for (const uint16_t key : keys.typed) {
    if (IsPanelKey(key)) {
      SetPanelOpen(!panel_open_);
      panel_key = true;
    } else {
      HandleKey(key);
    }
    if (quit_) {
      return;
    }
  }

  // In a frame with the panel key, key changes are dropped, so its tap
  // doesn't reach the keyboard.
  if (!panel_key) {
    for (const KeyChange& change : keys.changes) {
      views_.HandleKeyChange(change);
    }
  }

  // No key stays held in the keyboard while the machine view doesn't have the
  // keys, as the program wouldn't see its release.
  if (views_.GetInputView() != &machine_view_) {
    machine_view_.ReleaseKeys();
  }
}

void OzzyApp::HandleKey(uint16_t key) {
  const View* const input_view = views_.GetInputView();
  if (input_view != nullptr && input_view->IsModal()) {
    views_.HandleKey(key);
    if (error_view_.TakeDismissed()) {
      error_shown_ = false;
      UpdateShownViews();
    }
    return;
  }
  if (panel_open_ && RunHotKey(key)) {
    return;
  }
  views_.HandleKey(key);
  if (std::optional<std::string> line = prompt_view_.TakeLine();
      line.has_value()) {
    RunLine(*line);
  }
}

bool OzzyApp::RunHotKey(uint16_t key) {
  if (key == kFocusNextKey || key == kFocusPreviousKey) {
    views_.FocusNext(/*backward=*/key == kFocusPreviousKey);
    return true;
  }
  const std::optional<absl::StatusOr<std::string>> result =
      commands_.RunHotKey(key);
  if (!result.has_value()) {
    return false;
  }
  ShowResult(*result);
  return true;
}

void OzzyApp::RunLine(std::string_view line) {
  log_view_.AddLines(absl::StrCat("> ", line));
  ShowResult(commands_.Run(line));
}

void OzzyApp::ShowResult(const absl::StatusOr<std::string>& result) {
  if (!result.ok()) {
    ShowError(result.status().message());
  } else if (!result->empty()) {
    log_view_.AddLines(*result);
  }
}

void OzzyApp::ShowError(std::string_view message) {
  error_view_.SetMessage(message);
  log_view_.AddLines(message);
  error_shown_ = true;
  UpdateShownViews();
}

void OzzyApp::SetPanelOpen(bool open) {
  // Opening an open panel still gives the prompt the keys, which the machine
  // view may have.
  panel_open_ = open;
  UpdateShownViews();
  views_.SetFocus(open ? static_cast<View*>(&prompt_view_) : &machine_view_);
}

void OzzyApp::UpdateShownViews() {
  views_.SetShown(&status_view_, panel_open_ && status_shown_);
  views_.SetShown(&log_view_, panel_open_ && log_shown_);
  views_.SetShown(&prompt_view_, panel_open_);
  views_.SetShown(&error_view_, error_shown_);
}

std::string OzzyApp::GetStatusText() const {
  std::string text = absl::StrCat("Ozzy: ", host_->IsOn() ? "on" : "off", ", ",
                                  FormatClockRate(host_->GetClockHz()));
  if (speed_percent_.has_value()) {
    absl::StrAppend(&text, ", ", *speed_percent_, "%");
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
  if (panel_open_ && status_shown_) {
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
       .run = [this](const gb::ParsedItem&) { return RunOn(); }});
  add({.name = "off",
       .usage = "off",
       .summary = "Powers the Ozzy off, as at a clean shutdown.",
       .run = [this](const gb::ParsedItem&) { return RunOff(); }});
  add({.name = "restart",
       .usage = "restart",
       .summary = "Powers the Ozzy off if it is on, then on as on does.",
       .run = [this](const gb::ParsedItem&) { return RunRestart(); }});
  add({.name = "insert",
       .args = R"($drive=%ident [":"] $image=%string)",
       .usage = "insert <drive> \"<image>\"",
       .summary = "Puts a disk image in an empty drive.",
       .description =
           "The image is a path in double quotes, as written, with no "
           "escapes: absolute, relative to the current directory, or from the "
           "config file's folder as config:/. The disk stays in its drive "
           "through restarts until it is ejected.",
       .run = [this](const gb::ParsedItem& args) { return RunInsert(args); }});
  add({.name = "eject",
       .args = R"($drive=%ident [":"])",
       .usage = "eject <drive>",
       .summary = "Takes the disk out of a drive, as a floppy pulled.",
       .description =
           "What the Ozzy's file system hadn't written to the disk is lost.",
       .run = [this](const gb::ParsedItem& args) { return RunEject(args); }});
  add({.name = "drives",
       .usage = "drives",
       .summary = "Lists each drive and the path of its disk image.",
       .run = [this](const gb::ParsedItem&) { return RunDrives(); }});
  add({.name = "stats",
       .usage = "stats",
       .summary = "Says how the Ozzy has run so far, as --stats does.",
       .run = [this](const gb::ParsedItem&) { return RunStats(); }});
  add({.name = "status",
       .usage = "status",
       .summary = "Shows or hides the status.",
       .run = [this](const gb::ParsedItem&) { return RunStatus(); }});
  add({.name = "log",
       .usage = "log",
       .summary = "Shows or hides the log.",
       .description = "While the log has focus (F6), Up, Down, PageUp, "
                      "PageDown, Home, and End scroll it.",
       .hot_keys = {kLogKey},
       .run = [this](const gb::ParsedItem&) { return RunLog(); }});
  add({.name = "help",
       .args = "[$command=%ident]",
       .usage = "help [<command>]",
       .summary = "Lists the commands, or describes one.",
       .description = "Ctrl+Alt+P closes the panel, and F6 and Shift+F6 move "
                      "the keys between the machine, the log, and the prompt.",
       .hot_keys = {kHelpKey, kKeyF1},
       .run = [this](const gb::ParsedItem& args) { return RunHelp(args); }});
  add({.name = "quit",
       .usage = "quit",
       .summary = "Powers the Ozzy off, and quits.",
       .run = [this](const gb::ParsedItem&) { return RunQuit(); }});
}

absl::StatusOr<int> OzzyApp::GetDrive(const gb::ParsedItem& args) const {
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

absl::StatusOr<std::string> OzzyApp::RunOn() {
  if (host_->IsOn()) {
    return CommandError("The Ozzy is on already.");
  }
  return RunRestart();
}

absl::StatusOr<std::string> OzzyApp::RunOff() {
  if (!host_->IsOn()) {
    return CommandError("The Ozzy is off already.");
  }
  PowerOff();
  return "The Ozzy is off.";
}

absl::StatusOr<std::string> OzzyApp::RunRestart() {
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

absl::StatusOr<std::string> OzzyApp::RunInsert(const gb::ParsedItem& args) {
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

absl::StatusOr<std::string> OzzyApp::RunEject(const gb::ParsedItem& args) {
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

absl::StatusOr<std::string> OzzyApp::RunDrives() const {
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

absl::StatusOr<std::string> OzzyApp::RunStats() const {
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

absl::StatusOr<std::string> OzzyApp::RunStatus() {
  status_shown_ = !status_shown_;
  UpdateShownViews();
  return std::string();
}

absl::StatusOr<std::string> OzzyApp::RunLog() {
  log_shown_ = !log_shown_;
  UpdateShownViews();
  return std::string();
}

absl::StatusOr<std::string> OzzyApp::RunHelp(const gb::ParsedItem& args) {
  const std::string_view name = args.GetString("command");
  absl::StatusOr<std::string> help =
      name.empty() ? commands_.GetHelp() : commands_.GetHelp(name);
  if (help.ok()) {
    log_shown_ = true;
    UpdateShownViews();
  }
  return help;
}

absl::StatusOr<std::string> OzzyApp::RunQuit() {
  quit_ = true;
  return std::string();
}

}  // namespace oz3
