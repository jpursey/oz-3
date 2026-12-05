// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_OZZY_HOST_H_
#define OZ3_OZZY_APP_OZZY_HOST_H_

#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <string_view>

#include "absl/container/flat_hash_map.h"
#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "absl/time/time.h"
#include "gb/base/validated_context.h"
#include "oz3/core/core_types.h"
#include "oz3/debugger/debug_files.h"
#include "oz3/debugger/debugger.h"
#include "oz3/devices/debug_port/debug_port.h"
#include "oz3/devices/disk_drive/disk_drive.h"
#include "oz3/devices/power_control/power_control.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/machine/ozzy_settings.h"
#include "oz3/program/program_map.h"

namespace oz3 {

//==============================================================================
// OzzyHost
//==============================================================================

// The host's side of an Ozzy: its settings, the context it is created in,
// whether it is on, the disk in each drive, and its debugger. The Ozzy exists
// only while it is on, while the disks outlive it: each drive's disk is in the
// settings, so it is in the drive at each power on until it is ejected.
//
// The debugger is the host's for its life, and is attached to the Ozzy while it
// is on, so its breakpoints carry through restarts and power cycles. Its
// modules are the boot ROM's, from power on, and those the debug port announces
// (see Debugging below).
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

  // The host puts its debug port callback in its context while it lives,
  // replacing any already there, for each Ozzy it creates (see
  // DebugPort::kConstraintDebugPortCallback).
  static GB_CONTEXT_CONSTRAINT(kConstraintDebugPortCallback, kScoped,
                               DebugPortCallback);

  // Each Ozzy is created in the host's context, so it holds the rest of what
  // the Ozzy needs from the host (see Ozzy::Contract), such as the file system,
  // which the host also opens the images it inserts in. It must outlive the
  // host unless the contract owns it.
  using Contract = gb::ContextContract<kConstraintPowerRequestCallback,
                                       kConstraintDebugPortCallback,
                                       Ozzy::kConstraintFileSystem>;

  //----------------------------------------------------------------------------
  // Constants
  //----------------------------------------------------------------------------

  // The boot ROM's module, which the debugger has from power on, on core 0.
  // Its id is one no debug port record uses.
  static constexpr int kBootRomModuleId = 0;
  static constexpr std::string_view kBootRomModuleName = "<BOOTROM>";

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

    // Whether a core stopped the Ozzy for the debugger, which ended the run
    // early, dropping the rest of its time (see Ozzy::Run). The debugger's
    // GetStops says why. The next Run carries on from the stop.
    bool stopped = false;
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

  // Returns the debugger, which is attached to the Ozzy while it is on. Its
  // modules are the host's, which the caller must not add or remove.
  Debugger* GetDebugger() { return &debugger_; }

  // Returns the source files of the debugger's modules' maps, read in the
  // context's file system, or null if it has none. A file that doesn't read at
  // its path is looked for by name in the settings' debug maps' folders (the
  // folder of each that ends in .oz3m, as a map file). Every file is read
  // again once a module is given a new map, or the Ozzy powers on, as the
  // files may have changed.
  SourceFiles* GetSourceFiles() { return source_files_.get(); }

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

  //----------------------------------------------------------------------------
  // Debugging
  //
  // At each power on, the debugger is attached to the new Ozzy, and given the
  // boot ROM's module, kBootRomModuleName, with its map. Each module the debug
  // port announces is added to it as it loads, from inside Run, before the code
  // it announces runs, and removed as it unloads. A module's map is the first
  // of these that has as many segments as the module:
  //   1. The map SetModuleMap gave for its name.
  //   2. On the disk in the drive it was loaded from: its name with the
  //      extension OZ3M ("OZOS.OZ3M" for "OZOS.SYS"), in any case. The disk is
  //      read from its image as the drive last wrote it, opened again beside
  //      the drive's, so the drive is undisturbed. This needs a file system
  //      that opens a file twice, as the operating system's does, though the
  //      memory protocol doesn't.
  //   3. In the settings' debug maps (see FindMap).
  //   4. For "<LOADER>", the default loader's map, if its words in memory are
  //      the default loader's (see GetDefaultLoaderBootArea).
  // A module with none of them has no map. A break record stops the core it
  // names, if the Ozzy has it.
  //----------------------------------------------------------------------------

  // Gives every module named `name`, in any case, the map in the map file at
  // `path`, in the context's file system: those added now, and those added
  // later, through restarts and power cycles, until another map is given for
  // the name. Returns an error, changing nothing, if the map doesn't read, or
  // doesn't have as many segments as a module of that name added now.
  absl::Status SetModuleMap(std::string_view name, std::string_view path);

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

  // Forgets the source files read, if there are any, so each is read again.
  void ForgetSourceFiles();

  // Called by the power control, from inside Ozzy::Run.
  void OnPowerRequest(PowerRequest request);

  // Called by the debug port, from inside Ozzy::Run.
  void OnDebugPortRecord(const DebugPortRecord& record);

  // Adds the module the debug port announced, with its map.
  void AddDebugPortModule(const DebugPortModule& record);

  // Returns the map SetModuleMap gave for `module`'s name, if it fits it, or
  // null.
  std::shared_ptr<const ProgramMap> FindGivenMap(const DebugModule& module);

  // Returns the map for `module`, which the debug port announced as loaded
  // from `drive` (-1 for none), from the first place that has one that fits
  // it, or null if none does (see Debugging).
  std::shared_ptr<const ProgramMap> FindModuleMap(const DebugModule& module,
                                                  int drive);

  // Returns the map of the module named `name` on the disk in `drive`, read
  // from its image, or nullopt if the drive is empty or the disk has none.
  std::optional<ProgramMap> ReadDiskMap(int drive, std::string_view name);

  // Returns whether `module` is the default loader, by its words in memory.
  bool IsDefaultLoader(const DebugModule& module);

  // Each drive's image is the disk in it now, which the Ozzy is created with
  // at each power on.
  OzzySettings settings_;

  // Each Ozzy is created in this, so it outlives each Ozzy, as the drives write
  // to their images as it is destroyed.
  gb::ValidatedContext context_;

  // The first power request of the current Run.
  std::optional<PowerRequest> power_request_;

  Debugger debugger_;
  std::unique_ptr<SourceFiles> source_files_;  // Null without a file system.

  // The maps SetModuleMap gave, by module name in upper case.
  absl::flat_hash_map<std::string, std::shared_ptr<const ProgramMap>>
      module_maps_;

  std::unique_ptr<Ozzy> ozzy_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_OZZY_HOST_H_
