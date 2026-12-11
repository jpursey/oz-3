// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/ozzy_app.h"

#include <cstdint>
#include <functional>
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
#include "absl/strings/str_cat.h"
#include "absl/strings/str_format.h"
#include "absl/time/time.h"
#include "gb/base/context_builder.h"
#include "gb/cli/cli.h"
#include "gb/cli/cli_writer.h"
#include "gb/cli/run_command_line.h"
#include "gb/file/file_system.h"
#include "gb/file/path.h"
#include "oz3/ozzy/app/break_state.h"
#include "oz3/ozzy/app/off_state.h"
#include "oz3/ozzy/app/on_state.h"
#include "oz3/ozzy/app/run_state.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/machine/ozzy_settings.h"
#include "oz3/ozzy/ui/view_set.h"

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

}  // namespace

//==============================================================================
// OzzyApp
//==============================================================================

OzzyApp::OzzyApp() {
  stats_registration_ =
      panel_.GetCommands()->Register(std::make_unique<CommandDef>(CommandDef{
          .name = "stats",
          .usage = "stats",
          .summary = "Says how the Ozzy has run so far, as --stats does.",
          .run = std::bind_front(&OzzyApp::RunStats, this),
      }));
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
  // Keys are taken while no view takes them too, so they don't pile up.
  panel_.HandleKeys(frontend_->TakeKeys());
  if (panel_.IsQuitRequested()) {
    return false;
  }

  // A frame's time is counted in the stats if it ran the Ozzy.
  const absl::Time frame_start = clock_->Now();
  const int64_t frames = stats_.frames;
  states_->Update(delta_time);
  ShowViews();
  if (stats_.frames != frames) {
    stats_.frame_time += clock_->Now() - frame_start;
  }
  return true;
}

void OzzyApp::CleanUp() {
  if (!context_.IsValid()) {
    return;
  }
  // The states exit first, which powers the Ozzy off. The frontend gives the
  // console back next, so the results are in the console's own buffer.
  states_.reset();
  frontend_.reset();
  disk_commands_.reset();
  debugger_views_.reset();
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
  debugger_views_ = std::make_unique<DebuggerViews>(
      panel_.GetViews(), panel_.GetCommands(), &debug_target_,
      host_->GetDebugger(), host_->GetSourceFiles());
  disk_commands_ =
      std::make_unique<DiskCommands>(host_.get(), panel_.GetCommands());

  // The frontend is created before the Ozzy powers on, so a power on that
  // fails is shown in the panel.
  absl::StatusOr<std::unique_ptr<Frontend>> frontend = (*factory)->Create();
  if (!frontend.ok()) {
    return Fail(frontend.status().message());
  }
  frontend_ = *std::move(frontend);
  write_stats_ = command_line.Get(kStats);
  StartStates();
  return true;
}

void OzzyApp::StartStates() {
  states_ = gb::GameStateMachine::Create(
      gb::ContextBuilder()
          .SetPtr<OzzyHost>(host_.get())
          .SetPtr<Panel>(&panel_)
          .SetPtr<CommandRegistry>(panel_.GetCommands())
          .SetPtr<LogView>(panel_.GetLog())
          .SetPtr<MachineView>(&machine_view_)
          .SetPtr<OzzyAppStats>(&stats_)
          .SetPtr<OzzySpeed>(&speed_)
          .SetPtr<OzzyStatusPart>(&status_part_)
          .SetPtr<DebuggerViews>(debugger_views_.get())
          .SetPtr<OzzyPowerOnCallback>(&power_on_callback_)
          .Build());
  states_->Register<OffState>();
  states_->Register<OnState>();
  states_->Register<RunState>();
  states_->Register<BreakState>();

  // The Ozzy powers on as the app starts, in an update of no time, which runs
  // nothing.
  states_->ChangeState(gb::kNoGameStateId, gb::GetGameStateId<OnState>());
  states_->Update(absl::ZeroDuration());
}

bool OzzyApp::Fail(std::string_view message) {
  error_ = message;
  context_.SetValue<int>(kKeyExitCode, 1);
  return false;
}

//------------------------------------------------------------------------------
// Views
//------------------------------------------------------------------------------

std::string OzzyApp::GetStatusText() const {
  std::string text = absl::StrCat("Ozzy: ", host_->IsOn() ? "on" : "off", ", ",
                                  FormatClockRate(host_->GetClockHz()),
                                  status_part_.GetText());
  for (int drive = 0; drive < host_->GetDriveCount(); ++drive) {
    const std::string_view image = host_->GetDiskImage(drive);
    absl::StrAppend(&text, "   ", Ozzy::kDriveNames[drive], " ",
                    image.empty() ? "empty" : gb::RemoveFolder(image));
  }
  return text;
}

void OzzyApp::ShowViews() {
  // The status is only kept up to date while it is shown, and built only when
  // what it shows changed.
  ViewSet* const views = panel_.GetViews();
  const int host_changes = host_->GetPowerAndDiskChangeCount();
  const int part_changes = status_part_.GetChangeCount();
  if ((host_changes != status_host_changes_ ||
       part_changes != status_part_changes_) &&
      views->IsDrawn(panel_.GetStatus())) {
    status_host_changes_ = host_changes;
    status_part_changes_ = part_changes;
    panel_.GetStatus()->SetText(GetStatusText());
  }
  views->Update();
  frontend_->Update(*views);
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

absl::StatusOr<std::string> OzzyApp::RunStats(const CommandArgs&) const {
  std::string text =
      stats_.frames == 0 ? "The Ozzy hasn't run yet.\n" : FormatStats(stats_);
  absl::StrAppend(&text, "The clock rate is ",
                  FormatClockRate(host_->GetClockHz()));
  if (speed_.percent.has_value()) {
    absl::StrAppend(&text, ", and the Ozzy ran at ", *speed_.percent,
                    "% of it over the last second.");
  } else {
    absl::StrAppend(&text, ".");
  }
  return text;
}

}  // namespace oz3
