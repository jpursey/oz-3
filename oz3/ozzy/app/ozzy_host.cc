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
#include <variant>
#include <vector>

#include "absl/algorithm/container.h"
#include "absl/log/check.h"
#include "absl/memory/memory.h"
#include "absl/status/statusor.h"
#include "absl/strings/ascii.h"
#include "absl/strings/match.h"
#include "absl/strings/str_cat.h"
#include "absl/types/span.h"
#include "gb/file/file_system.h"
#include "gb/file/path.h"
#include "oz3/core/memory_bank.h"
#include "oz3/debugger/debug_files.h"
#include "oz3/debugger/debug_text.h"
#include "oz3/devices/disk_drive/disk_drive.h"
#include "oz3/disk/disk_file_protocol.h"
#include "oz3/disk/disk_filename.h"
#include "oz3/disk/disk_image.h"
#include "oz3/disk/disk_status.h"
#include "oz3/disk/disk_superblock.h"
#include "oz3/ozzy/machine/boot_rom.h"
#include "oz3/program/program_map_file.h"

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

// Returns `map`, which outlives every use, as a module's map, which owns
// nothing.
std::shared_ptr<const ProgramMap> GetUnownedMap(const ProgramMap& map) {
  return std::shared_ptr<const ProgramMap>(std::shared_ptr<void>(), &map);
}

// Returns the folders source files are looked for in, from the debug maps
// `maps`: each entry, or for one that ends in .oz3m, as a map file, its folder,
// which is empty, the current folder, for a map file named alone.
std::vector<std::string> GetSourceFolders(absl::Span<const std::string> maps) {
  std::vector<std::string> folders;
  folders.reserve(maps.size());
  for (const std::string& path : maps) {
    if (absl::EndsWithIgnoreCase(path, ".oz3m")) {
      folders.emplace_back(gb::RemoveFilename(path));
    } else {
      folders.push_back(path);
    }
  }
  return folders;
}

// Returns the boot ROM's module, with its own map: its code in page 0 of bank
// 0, and its stack, from the end of the loader to kBootRomStackEnd.
DebugModule GetBootRomModule() {
  constexpr int kStackStart = kLoaderStart + DiskSuperblock::kBootAreaWords;
  return {
      .name = std::string(OzzyHost::kBootRomModuleName),
      .cores = 0x01,
      .segments = {{.bank = 0, .address = 0, .size = kMemoryBankPageSize},
                   {.bank = 0,
                    .address = kStackStart,
                    .size = kBootRomStackEnd - kStackStart}},
      .map = GetUnownedMap(GetBootRom().GetMap()),
  };
}

// Returns whether `map` fits `module`, as the debugger requires of a module's
// map (see ValidateModuleMap).
bool MapFits(const ProgramMap& map, const DebugModule& module) {
  return ValidateModuleMap(map, module.segments).ok();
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
    : settings_(std::move(settings)),
      context_(std::move(context)),
      source_files_(context_.GetPtr<gb::FileSystem>(),
                    GetSourceFolders(settings_.debug.maps)),
      boot_rom_(GetBootRomModule()) {
  context_.SetNew<PowerRequestCallback>(
      [this](PowerRequest request) { OnPowerRequest(request); });
  context_.SetNew<DebugPortCallback>(
      [this](const DebugPortRecord& record) { OnDebugPortRecord(record); });
  source_files_.AddFile(kBootRomFile, GetBootRomSource());
  source_files_.AddFile(kDefaultLoaderFile, GetDefaultLoaderSource());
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
  ++power_and_disk_changes_;
  dropped_record_count_ = 0;

  // The source files may have changed since they were read.
  source_files_.ForgetFiles();
  const DebugSyntax syntax = {.cores = kAllCores,
                              .syntax = &GetDefaultSyntax()};
  debugger_.Attach(ozzy_->GetProcessor(), {syntax});
  const absl::Status status = debugger_.AddModule(kBootRomModuleId, boot_rom_);
  CHECK(status.ok()) << status;
  return absl::OkStatus();
}

void OzzyHost::PowerOff() {
  if (ozzy_ == nullptr) {
    return;
  }
  debugger_.Detach();
  ozzy_.reset();
  ++power_and_disk_changes_;
}

OzzyHost::RunResult OzzyHost::Run(absl::Duration time) {
  CHECK(ozzy_ != nullptr) << "The Ozzy is off";
  // A request or dropped record from running the Ozzy other than through Run
  // is forgotten.
  power_request_.reset();
  dropped_record_lines_.clear();
  RunResult result;
  result.cycles = ozzy_->Run(time);
  result.power_request = power_request_;
  result.stopped = ozzy_->GetProcessor()->GetStoppedCores() != 0;
  result.log_lines = std::exchange(dropped_record_lines_, {});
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
  ++power_and_disk_changes_;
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
  ++power_and_disk_changes_;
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

absl::Status OzzyHost::SetModuleMap(std::string_view name,
                                    std::string_view path) {
  if (absl::EqualsIgnoreCase(name, kBootRomModuleName)) {
    return absl::InvalidArgumentError(
        absl::StrCat(kBootRomModuleName, "'s map is built in."));
  }
  gb::FileSystem* const file_system = context_.GetPtr<gb::FileSystem>();
  if (file_system == nullptr) {
    return absl::FailedPreconditionError(
        absl::StrCat("There is no file system to read ", path, " in."));
  }
  absl::StatusOr<ProgramMap> read = ReadProgramMapFile(*file_system, path);
  if (!read.ok()) {
    return read.status();
  }
  auto map = std::make_shared<const ProgramMap>(*std::move(read));

  // Each module of the name gets the map, which must fit them all first.
  std::vector<int> ids;
  for (const int id : debugger_.GetModuleIds()) {
    const DebugModule* const module = debugger_.GetModule(id);
    if (!absl::EqualsIgnoreCase(module->name, name)) {
      continue;
    }
    if (const absl::Status status = ValidateModuleMap(*map, module->segments);
        !status.ok()) {
      return absl::InvalidArgumentError(absl::StrCat(
          path, " doesn't fit ", module->name, ": ", status.message(), "."));
    }
    ids.push_back(id);
  }
  for (const int id : ids) {
    DebugModule module = *debugger_.GetModule(id);
    module.map = map;
    const absl::Status status = debugger_.AddModule(id, std::move(module));
    CHECK(status.ok()) << status;
  }
  source_files_.ForgetFiles(*map);
  module_maps_[absl::AsciiStrToUpper(name)] = std::move(map);
  return absl::OkStatus();
}

void OzzyHost::OnPowerRequest(PowerRequest request) {
  if (!power_request_.has_value()) {
    power_request_ = request;
  }
}

void OzzyHost::OnDebugPortRecord(const DebugPortRecord& record) {
  const DebugPortModule* const module = std::get_if<DebugPortModule>(&record);
  const DebugPortUnloaded* const unloaded =
      std::get_if<DebugPortUnloaded>(&record);
  const DebugPortBreak* const break_record =
      std::get_if<DebugPortBreak>(&record);
  if (module != nullptr) {
    AddDebugPortModule(*module);
  } else if (unloaded != nullptr) {
    debugger_.RemoveModule(unloaded->id);
  } else if (break_record != nullptr) {
    // The debug port allows any core up to kMaxCores.
    const int core = break_record->core;
    const int core_count = ozzy_->GetProcessor()->GetNumCores();
    if (core < core_count) {
      debugger_.Break(core);
    } else if (CountDroppedRecord()) {
      std::string line = absl::StrCat("Debug port: break for core ", core,
                                      " dropped: the Ozzy has ", core_count);
      if (core_count == 1) {
        absl::StrAppend(&line, " core.");
      } else {
        absl::StrAppend(&line, " cores.");
      }
      dropped_record_lines_.push_back(std::move(line));
    }
  }
}

void OzzyHost::AddDebugPortModule(const DebugPortModule& record) {
  DebugModule module = {.name = record.name, .cores = record.cores};
  module.segments.reserve(record.segments.size());
  for (const DebugPortSegment& segment : record.segments) {
    module.segments.push_back(
        {.bank = segment.bank,
         .address = static_cast<uint16_t>(segment.address),
         .size = segment.size});
  }
  module.map = FindModuleMap(module, record.drive);
  if (module.map != nullptr) {
    source_files_.ForgetFiles(*module.map);
  }

  // The debug port checks each field's range, and FindModuleMap gives only a
  // map that fits, so what the debugger rejects is a module whose segments
  // overlap each other, which can't be debugged. The id's module before it is
  // gone all the same, as its memory has been reused.
  const absl::Status status = debugger_.AddModule(record.id, std::move(module));
  if (status.ok()) {
    return;
  }
  debugger_.RemoveModule(record.id);
  if (CountDroppedRecord()) {
    dropped_record_lines_.push_back(
        absl::StrCat("Debug port: module ", FormatModuleName(record.name),
                     " (id ", record.id, ") dropped: ", status.message(), "."));
  }
}

bool OzzyHost::CountDroppedRecord() {
  if (dropped_record_count_ > kMaxDroppedRecordLines) {
    return false;
  }

  // The lines are moved out at the end of each Run, so the first of a run
  // sizes them for the most the rest of the power on can return: a line for
  // each record still logged, and the one that says no more are.
  if (dropped_record_lines_.empty()) {
    dropped_record_lines_.reserve(kMaxDroppedRecordLines + 1 -
                                  dropped_record_count_);
  }
  ++dropped_record_count_;
  if (dropped_record_count_ > kMaxDroppedRecordLines) {
    dropped_record_lines_.emplace_back(
        "Debug port: more records dropped, which aren't logged until the Ozzy "
        "powers on again.");
    return false;
  }
  return true;
}

std::shared_ptr<const ProgramMap> OzzyHost::FindModuleMap(
    const DebugModule& module, int drive) {
  if (auto it = module_maps_.find(absl::AsciiStrToUpper(module.name));
      it != module_maps_.end() && MapFits(*it->second, module)) {
    return it->second;
  }
  if (std::optional<ProgramMap> map = ReadDiskMap(drive, module.name);
      map.has_value() && MapFits(*map, module)) {
    return std::make_shared<const ProgramMap>(*std::move(map));
  }
  if (gb::FileSystem* const file_system = context_.GetPtr<gb::FileSystem>()) {
    if (absl::StatusOr<ProgramMap> map =
            FindMap(*file_system, settings_.debug.maps, module.name);
        map.ok() && MapFits(*map, module)) {
      return std::make_shared<const ProgramMap>(*std::move(map));
    }
  }
  if (absl::EqualsIgnoreCase(module.name, "<LOADER>") &&
      MapFits(GetDefaultLoader().GetMap(), module) && IsDefaultLoader(module)) {
    return GetUnownedMap(GetDefaultLoader().GetMap());
  }
  return nullptr;
}

std::optional<ProgramMap> OzzyHost::ReadDiskMap(int drive,
                                                std::string_view name) {
  gb::FileSystem* const file_system = context_.GetPtr<gb::FileSystem>();
  if (!HasDrive(drive) || settings_.drives[drive].image.empty() ||
      file_system == nullptr || !DiskFilename::Parse(name).has_value()) {
    return std::nullopt;
  }

  // The image is opened again, apart from the drive's, and only read, so the
  // drive's state and timing are as they were.
  absl::StatusOr<std::unique_ptr<DiskImage>> image =
      DiskImage::Open(file_system, settings_.drives[drive].image);
  if (!image.ok()) {
    return std::nullopt;
  }
  auto protocol = std::make_unique<DiskFileProtocol>();
  if (protocol->Mount(*std::move(image)) != DiskStatus::kOk) {
    return std::nullopt;
  }
  gb::FileSystem disk;
  CHECK(disk.Register(std::move(protocol)));
  const std::string root = absl::StrCat(DiskFileProtocol::kDefaultName, ":/");
  absl::StatusOr<ProgramMap> map =
      FindMap(disk, absl::MakeConstSpan(&root, 1), name);
  if (!map.ok()) {
    return std::nullopt;
  }
  return *std::move(map);
}

bool OzzyHost::IsDefaultLoader(const DebugModule& module) {
  if (module.segments.size() != 1) {
    return false;
  }
  const DebugSegment& segment = module.segments[0];
  const DiskSuperblock::BootArea& loader = GetDefaultLoaderBootArea();
  if (segment.size != static_cast<int>(loader.size())) {
    return false;
  }
  const MemoryBank* const bank = ozzy_->GetProcessor()->GetMemory(segment.bank);
  return absl::c_equal(bank->GetMem(segment.address, segment.size), loader);
}

}  // namespace oz3
