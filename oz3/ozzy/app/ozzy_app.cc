// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/ozzy_app.h"

#include <algorithm>
#include <cstdint>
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
#include "gb/file/local_file_protocol.h"
#include "gb/file/path.h"
#include "oz3/devices/keyboard/keyboard.h"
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

// Returns `path`, a normalized path in `file_system`, made absolute against
// the current folder of its protocol, or of the default protocol if it has
// none. It is returned as it is if it is absolute already, or that protocol
// has no current folder. This is how gb::FileSystem resolves a relative path
// (its private GetNormalizedPath), which it doesn't make public.
std::string MakeAbsolutePath(gb::FileSystem& file_system,
                             std::string_view path) {
  if (gb::IsPathAbsolute(path)) {
    return std::string(path);
  }
  std::string_view protocol;
  gb::RemoveProtocol(path, &protocol);
  const std::string folder = file_system.GetCurrentFolder(
      protocol.empty() ? file_system.GetDefaultProtocolName() : protocol);
  if (folder.empty()) {
    return std::string(path);
  }
  return gb::NormalizePath(gb::JoinPath(folder, path));
}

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

// Registers the config protocol in `file_system`, rooted at `folder`, a
// local folder that is absolute or relative to the current directory (the
// current directory itself if it is empty), unless `file_system` has one
// already. Returns the error for the user if it can't be created.
//
// The protocol has no current folder, so a relative path in it is invalid
// rather than one from the current directory's place in the folder, and
// setting a current folder in it doesn't change the process's.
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

// Returns `stats` as --stats writes them, ending with a newline.
std::string FormatStats(const OzzyAppStats& stats) {
  if (stats.frames == 0) {
    return "The Ozzy quit before its first frame.\n";
  }
  const double secs = absl::ToDoubleSeconds(stats.time);
  return absl::StrFormat(
      "%d frames in %.2f s: %.2f frames a second\n"
      "Each frame took %.3f ms on average to run and show\n"
      "%d cycles: %.0f cycles a second\n",
      stats.frames, secs, stats.frames / secs,
      absl::ToDoubleMilliseconds(stats.frame_time / stats.frames), stats.cycles,
      stats.cycles / secs);
}

}  // namespace

//==============================================================================
// OzzyApp
//==============================================================================

bool OzzyApp::Init(const std::vector<std::string_view>& args) {
  context_ = Contract(gb::Game::Context());
  if (!context_.IsValid() || !context_.SetPtr<OzzyApp>(this)) {
    return false;
  }
  clock_ = context_.GetPtr<gb::Clock>();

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
  if (!host_->IsOn()) {
    frontend_->Update();
    return true;
  }

  const absl::Time frame_start = clock_->Now();
  const OzzyHost::RunResult result =
      host_->Run(std::min(delta_time, kMaxRunTime));
  ++stats_.frames;
  stats_.time += delta_time;
  stats_.cycles += result.cycles;
  if (result.power_request.has_value() &&
      !DoPowerRequest(*result.power_request)) {
    return false;
  }
  frontend_->Update();
  stats_.frame_time += clock_->Now() - frame_start;
  return true;
}

void OzzyApp::CleanUp() {
  if (!context_.IsValid()) {
    return;
  }
  // The Ozzy is detached from the frontend if it was attached, and the host
  // powers it off when destroyed, which it is with no frontend if creating the
  // frontend failed.
  if (frontend_ != nullptr && host_->IsOn()) {
    PowerOff(std::nullopt);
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
        ReadSettings(file_system, MakeAbsolutePath(file_system, config_path));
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

  // The Ozzy is powered on before the frontend is created, so an Ozzy that
  // fails never touches what the frontend takes over, such as the console.
  if (!PowerOnHost()) {
    return false;
  }
  absl::StatusOr<std::unique_ptr<Frontend>> frontend = (*factory)->Create();
  if (!frontend.ok()) {
    return Fail(frontend.status().message());
  }
  frontend_ = *std::move(frontend);
  frontend_->Attach(host_->GetOzzy());
  write_stats_ = command_line.Get(kStats);
  return true;
}

bool OzzyApp::Fail(std::string_view message) {
  error_ = message;
  context_.SetValue<int>(kKeyExitCode, 1);
  return false;
}

bool OzzyApp::PowerOnHost() {
  if (const absl::Status status = host_->PowerOn(); !status.ok()) {
    return Fail(absl::StrCat("Failed to create the Ozzy: ", status.message()));
  }
  return true;
}

bool OzzyApp::PowerOn() {
  if (!PowerOnHost()) {
    return false;
  }
  frontend_->Attach(host_->GetOzzy());
  return true;
}

void OzzyApp::PowerOff(std::optional<int> exit_code) {
  frontend_->Detach(exit_code);
  host_->PowerOff();
}

bool OzzyApp::DoPowerRequest(const PowerRequest& request) {
  switch (request.command) {
    case PowerCommand::kShutDown:
      // The app stays open, with the Ozzy off, until the user quits.
      PowerOff(request.exit_code);
      return true;
    case PowerCommand::kRestart:
      PowerOff(std::nullopt);
      return PowerOn();
  }
  return true;
}

void OzzyApp::HandleKeys() {
  // Keys are taken while the Ozzy is off or has no keyboard too, so they
  // don't pile up.
  const FrontendKeys keys = frontend_->TakeKeys();
  Keyboard* const keyboard =
      host_->IsOn() ? host_->GetOzzy()->GetKeyboard() : nullptr;
  if (keyboard == nullptr) {
    return;
  }
  for (const uint16_t key : keys.typed) {
    keyboard->TypeKey(key);
  }
  for (const KeyChange& change : keys.changes) {
    keyboard->SetKeyState(change.key, change.held);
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
    writer(gb::CliText::kHelp, FormatStats(stats_));
  }
}

}  // namespace oz3
