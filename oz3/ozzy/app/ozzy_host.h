// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_OZZY_HOST_H_
#define OZ3_OZZY_APP_OZZY_HOST_H_

#include <cstdint>
#include <memory>
#include <optional>
#include <string_view>

#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "absl/time/time.h"
#include "gb/base/validated_context.h"
#include "oz3/core/core_types.h"
#include "oz3/devices/disk_drive/disk_drive.h"
#include "oz3/devices/power_control/power_control.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/machine/ozzy_settings.h"

namespace oz3 {

//==============================================================================
// OzzyHost
//==============================================================================

// The host's side of an Ozzy: its settings, the context it is created in,
// whether it is on, and the disk in each drive. The Ozzy exists only while it
// is on, while the disks outlive it: each drive's disk is in the settings, so
// it is in the drive at each power on until it is ejected.
//
// Disks are changed only through InsertDisk and EjectDisk, which keep the
// settings and the running drive together. Attaching or detaching an image
// through the Ozzy's drive (Ozzy::GetDrive) leaves the settings behind, so the
// disk changes back at the next power on.
class OzzyHost final {
 public:
  //----------------------------------------------------------------------------
  // Contract
  //----------------------------------------------------------------------------

  // The host puts its power request callback in its context while it lives,
  // replacing any already there, for each Ozzy it creates (see
  // PowerControl::kConstraintPowerRequestCallback).
  static GB_CONTEXT_CONSTRAINT(kConstraintPowerRequestCallback, kScoped,
                               PowerRequestCallback);

  // Each Ozzy is created in the host's context, so it holds the rest of what
  // the Ozzy needs from the host (see Ozzy::Contract), such as the file system,
  // which the host also opens the images it inserts in. It must outlive the
  // host unless the contract owns it.
  using Contract = gb::ContextContract<kConstraintPowerRequestCallback,
                                       Ozzy::kConstraintFileSystem>;

  //----------------------------------------------------------------------------
  // Types
  //----------------------------------------------------------------------------

  // What a Run did.
  struct RunResult {
    // The cycles run.
    Cycles cycles = 0;

    // The first request a program made on the power port during the run, if
    // any. Later requests in the same run are dropped.
    std::optional<PowerRequest> power_request;
  };

  //----------------------------------------------------------------------------
  // Construction / Destruction
  //----------------------------------------------------------------------------

  // Creates a host for an Ozzy with `settings`, which is off. Returns an
  // error if the contract is invalid, or the settings are (see
  // ValidateOzzySettings). What the processor and devices check themselves,
  // and whether the images open, are checked at PowerOn.
  static absl::StatusOr<std::unique_ptr<OzzyHost>> Create(OzzySettings settings,
                                                          Contract contract);

  OzzyHost(const OzzyHost&) = delete;
  OzzyHost& operator=(const OzzyHost&) = delete;

  // Powers the Ozzy off, if it is on.
  ~OzzyHost();

  //----------------------------------------------------------------------------
  // Accessors
  //----------------------------------------------------------------------------

  // Returns the Ozzy, or null while it is off. It is destroyed at PowerOff.
  Ozzy* GetOzzy() { return ozzy_.get(); }

  bool IsOn() const { return ozzy_ != nullptr; }

  // Returns the Ozzy's clock rate, from the settings, which never changes.
  int64_t GetClockHz() const { return settings_.clock_hz; }

  // Returns the drives, from the settings, which never change.
  int GetDriveCount() const {
    return static_cast<int>(settings_.drives.size());
  }

  // Returns the path of the image in drive `drive` (0 for A:), or empty for
  // none or a drive the Ozzy doesn't have. It is the settings' until a disk is
  // inserted or ejected, and stays through restarts. The view is valid until
  // the drive's disk changes.
  std::string_view GetDiskImage(int drive) const;

  //----------------------------------------------------------------------------
  // Operations
  //----------------------------------------------------------------------------

  // Powers the Ozzy on, creating it from the settings, if it is off. Returns
  // the error if it can't be created (see Ozzy::Create), such as a context
  // without what it needs, and stays off.
  absl::Status PowerOn();

  // Powers the Ozzy off, if it is on, which destroys it, committing each drive
  // as at a clean shutdown. A restart is PowerOff then PowerOn, so RAM is
  // cleared and every device starts as at power on.
  void PowerOff();

  // Runs the Ozzy for `time` (see Ozzy::Run), which must be on. The Ozzy is
  // still on after a program's power request: what a request does is up to
  // the caller. Only the requests made during this run are returned, so a
  // caller that runs the Ozzy itself, rather than through Run, never sees
  // them.
  RunResult Run(absl::Duration time);

  // Puts the image at `path` in `drive` (0 for A:), which must be empty: opens
  // it in the context's file system, and while the Ozzy is on, attaches it to
  // the running drive. The drive keeps `path` normalized, so a relative path
  // stays relative, and is opened from its protocol's current folder at each
  // power on. Returns an error if the Ozzy doesn't have the drive, the
  // drive has a disk, `path` isn't a path, another drive has the image (by
  // any path with the same canonical path, see gb::FileSystem), or it doesn't
  // open as a disk image (see DiskImage::Open), changing nothing.
  absl::Status InsertDisk(int drive, std::string_view path);

  // Takes the disk out of `drive` (0 for A:). While the Ozzy is on, that is a
  // floppy pulled from the running drive, which loses what its file system
  // hadn't committed (see DiskDrive::DetachImage). Returns an error if the Ozzy
  // doesn't have the drive, or it is empty.
  absl::Status EjectDisk(int drive);

 private:
  //----------------------------------------------------------------------------
  // Implementation
  //----------------------------------------------------------------------------

  OzzyHost(OzzySettings settings, gb::ValidatedContext context);

  // Returns whether the Ozzy has drive `drive`.
  bool HasDrive(int drive) const;

  // Returns the running Ozzy's drive `drive`, which HasDrive, or null while
  // the Ozzy is off.
  DiskDrive* GetRunningDrive(int drive);

  // Called by the power control, from inside Ozzy::Run.
  void OnPowerRequest(PowerRequest request);

  // Each drive's image is the disk in it now, which the Ozzy is created with
  // at each power on.
  OzzySettings settings_;

  // Each Ozzy is created in this, so it outlives each Ozzy, as the drives write
  // to their images as it is destroyed.
  gb::ValidatedContext context_;

  // The first power request of the current Run.
  std::optional<PowerRequest> power_request_;

  std::unique_ptr<Ozzy> ozzy_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_OZZY_HOST_H_
