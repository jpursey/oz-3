// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/disk_commands.h"

#include <functional>
#include <memory>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "absl/strings/ascii.h"
#include "absl/strings/str_cat.h"
#include "absl/strings/str_format.h"
#include "absl/strings/str_join.h"
#include "oz3/ozzy/machine/ozzy.h"

namespace oz3 {

namespace {

// The error a command returns for the user.
absl::Status CommandError(std::string_view message) {
  return absl::FailedPreconditionError(message);
}

// Returns the names of `host`'s drives, "A:" and on.
std::vector<std::string> GetDriveNames(const OzzyHost& host) {
  std::vector<std::string> names;
  for (int drive = 0; drive < host.GetDriveCount(); ++drive) {
    names.emplace_back(Ozzy::kDriveNames[drive]);
  }
  return names;
}

}  // namespace

DiskCommands::DiskCommands(OzzyHost* host, CommandRegistry* commands)
    : host_(host), commands_(commands), drive_names_(GetDriveNames(*host)) {
  AddCommand(
      {.name = "insert",
       .args = R"($drive=%ident [^":"] $image=%string)",
       .usage = "insert <drive> \"<image>\"",
       .summary = "Puts a disk image in an empty drive.",
       .description =
           "The image is a path in double quotes, as written, with no "
           "escapes: absolute, relative to the current directory, or from the "
           "config file's folder as config:/. The disk stays in its drive "
           "through restarts until it is ejected.",
       .run = std::bind_front(&DiskCommands::RunInsert, this),
       .complete = std::bind_front(&CompleteFirstArgument, &drive_names_)});
  AddCommand(
      {.name = "eject",
       .args = R"($drive=%ident [^":"])",
       .usage = "eject <drive>",
       .summary = "Takes the disk out of a drive, as a floppy pulled.",
       .description =
           "What the Ozzy's file system hadn't written to the disk is lost.",
       .run = std::bind_front(&DiskCommands::RunEject, this),
       .complete = std::bind_front(&CompleteFirstArgument, &drive_names_)});
  AddCommand({.name = "drives",
              .usage = "drives",
              .summary = "Lists each drive and the path of its disk image.",
              .run = std::bind_front(&DiskCommands::RunDrives, this)});
}

DiskCommands::~DiskCommands() = default;

void DiskCommands::AddCommand(CommandDef def) {
  registrations_.push_back(
      commands_->Register(std::make_unique<CommandDef>(std::move(def))));
}

absl::StatusOr<int> DiskCommands::GetDrive(const CommandArgs& args) const {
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

absl::StatusOr<std::string> DiskCommands::RunInsert(const CommandArgs& args) {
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

absl::StatusOr<std::string> DiskCommands::RunEject(const CommandArgs& args) {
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

absl::StatusOr<std::string> DiskCommands::RunDrives(const CommandArgs&) const {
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

}  // namespace oz3
