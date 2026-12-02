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
  std::string image_path = gb::NormalizePath(path);
  if (image_path.empty()) {
    return absl::InvalidArgumentError(
        absl::StrCat("\"", path, "\" isn't a path."));
  }

  // Images are compared by their canonical paths, which don't resolve case or
  // links, so two spellings of one file that differ that way may still get
  // past this. A path with no canonical path doesn't open.
  if (const std::string canonical_path =
          file_system->GetCanonicalPath(image_path);
      !canonical_path.empty()) {
    for (int i = 0; i < GetDriveCount(); ++i) {
      const std::string& other = settings_.drives[i].image;
      if (!other.empty() &&
          file_system->GetCanonicalPath(other) == canonical_path) {
        return absl::FailedPreconditionError(
            absl::StrCat(image_path, " is in ", Ozzy::kDriveNames[i], "."));
      }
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
