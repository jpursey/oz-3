// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/ozzy_host.h"

#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <utility>

#include "absl/log/check.h"
#include "absl/memory/memory.h"
#include "absl/status/statusor.h"
#include "absl/strings/str_cat.h"
#include "gb/file/file_system.h"
#include "gb/file/path.h"
#include "oz3/devices/disk_drive/disk_drive.h"
#include "oz3/disk/disk_image.h"

namespace oz3 {

namespace {

// Returns `path` made absolute against its protocol's current folder (or the
// default protocol's, with none), and normalized. A protocol with no current
// folder keeps a relative path as it is. Returns empty if `path` isn't a path.
std::string MakeImagePath(gb::FileSystem* file_system, std::string_view path) {
  std::string normalized = gb::NormalizePath(path);
  if (normalized.empty() || gb::IsPathAbsolute(normalized)) {
    return normalized;
  }
  std::string protocol_name;
  gb::RemoveProtocol(normalized, &protocol_name);
  if (protocol_name.empty()) {
    protocol_name = file_system->GetDefaultProtocolName();
  }
  const std::string folder = file_system->GetCurrentFolder(protocol_name);
  if (folder.empty()) {
    return normalized;
  }
  std::string absolute = gb::NormalizePath(gb::JoinPath(folder, normalized));
  return absolute.empty() ? normalized : absolute;
}

// Returns the image at `path` as drives' images are compared: made absolute
// (see MakeImagePath), with its protocol named, so two spellings of one path,
// such as a relative one and an absolute one, are the same.
std::string GetImageKey(gb::FileSystem* file_system, std::string_view path) {
  std::string key = MakeImagePath(file_system, path);
  std::string protocol_name;
  gb::RemoveProtocol(key, &protocol_name);
  if (key.empty() || !protocol_name.empty()) {
    return key;
  }
  return absl::StrCat(file_system->GetDefaultProtocolName(), ":", key);
}

// Returns the error for a drive the Ozzy doesn't have.
absl::Status NoDriveError(int drive) {
  return absl::NotFoundError(absl::StrCat("The Ozzy has no drive ",
                                          drive >= 0 && drive < kOzzyDriveCount
                                              ? Ozzy::kDriveNames[drive]
                                              : absl::StrCat(drive),
                                          "."));
}

}  // namespace

absl::StatusOr<std::unique_ptr<OzzyHost>> OzzyHost::Create(
    OzzySettings settings, Contract contract) {
  gb::ValidatedContext context(std::move(contract));
  if (!context.IsValid()) {
    return absl::InvalidArgumentError("The Ozzy's host has an invalid context");
  }
  if (absl::Status status = ValidateOzzySettings(settings); !status.ok()) {
    return status;
  }
  return absl::WrapUnique(
      new OzzyHost(std::move(settings), std::move(context)));
}

OzzyHost::OzzyHost(OzzySettings settings, gb::ValidatedContext context)
    : settings_(std::move(settings)), context_(std::move(context)) {
  context_.SetNew<PowerRequestCallback>(
      [this](PowerRequest request) { OnPowerRequest(request); });
}

OzzyHost::~OzzyHost() { PowerOff(); }

absl::Status OzzyHost::PowerOn() {
  if (ozzy_ != nullptr) {
    return absl::OkStatus();
  }
  absl::StatusOr<std::unique_ptr<Ozzy>> ozzy =
      Ozzy::Create(settings_, context_);
  if (!ozzy.ok()) {
    return ozzy.status();
  }
  ozzy_ = *std::move(ozzy);
  return absl::OkStatus();
}

void OzzyHost::PowerOff() { ozzy_.reset(); }

OzzyHost::RunResult OzzyHost::Run(absl::Duration time) {
  CHECK(ozzy_ != nullptr) << "The Ozzy is off";
  // A request from running the Ozzy other than through Run is dropped.
  power_request_.reset();
  RunResult result;
  result.cycles = ozzy_->Run(time);
  result.power_request = power_request_;
  return result;
}

std::string_view OzzyHost::GetDiskImage(int drive) const {
  if (!HasDrive(drive)) {
    return {};
  }
  return settings_.drives[drive].image;
}

absl::Status OzzyHost::InsertDisk(int drive, std::string_view path) {
  if (!HasDrive(drive)) {
    return NoDriveError(drive);
  }
  OzzyDriveSettings& settings = settings_.drives[drive];
  if (!settings.image.empty()) {
    return absl::FailedPreconditionError(absl::StrCat(Ozzy::kDriveNames[drive],
                                                      " has ", settings.image,
                                                      "; eject it first."));
  }
  gb::FileSystem* const file_system = context_.GetPtr<gb::FileSystem>();
  if (file_system == nullptr) {
    return absl::FailedPreconditionError(
        absl::StrCat("There is no file system to open ", path, " in."));
  }
  std::string image_path = MakeImagePath(file_system, path);
  if (image_path.empty()) {
    return absl::InvalidArgumentError(
        absl::StrCat("\"", path, "\" isn't a path."));
  }

  // Images are compared as text, so two spellings of one file through a link
  // may still get past this, as with ValidateOzzySettings.
  const std::string key = GetImageKey(file_system, image_path);
  for (int i = 0; i < GetDriveCount(); ++i) {
    const std::string& other = settings_.drives[i].image;
    if (!other.empty() && GetImageKey(file_system, other) == key) {
      return absl::FailedPreconditionError(
          absl::StrCat(image_path, " is in ", Ozzy::kDriveNames[i], "."));
    }
  }

  absl::StatusOr<std::unique_ptr<DiskImage>> image =
      DiskImage::Open(file_system, image_path);
  if (!image.ok()) {
    return image.status();
  }
  if (DiskDrive* const running_drive = GetRunningDrive(drive)) {
    running_drive->AttachImage(*std::move(image));
  }
  settings.image = std::move(image_path);
  return absl::OkStatus();
}

absl::Status OzzyHost::EjectDisk(int drive) {
  if (!HasDrive(drive)) {
    return NoDriveError(drive);
  }
  OzzyDriveSettings& settings = settings_.drives[drive];
  if (settings.image.empty()) {
    return absl::FailedPreconditionError(
        absl::StrCat(Ozzy::kDriveNames[drive], " is empty."));
  }
  if (DiskDrive* const running_drive = GetRunningDrive(drive)) {
    running_drive->DetachImage();
  }
  settings.image.clear();
  return absl::OkStatus();
}

bool OzzyHost::HasDrive(int drive) const {
  return drive >= 0 && drive < GetDriveCount();
}

DiskDrive* OzzyHost::GetRunningDrive(int drive) {
  if (ozzy_ == nullptr) {
    return nullptr;
  }
  DiskDrive* const running_drive = ozzy_->GetDrive(GetOzzyDriveLetter(drive));
  CHECK(running_drive != nullptr)
      << "The Ozzy has no drive " << Ozzy::kDriveNames[drive];
  return running_drive;
}

void OzzyHost::OnPowerRequest(PowerRequest request) {
  if (!power_request_.has_value()) {
    power_request_ = request;
  }
}

}  // namespace oz3
