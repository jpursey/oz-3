// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/machine/ozzy.h"

#include <array>
#include <bit>
#include <cstdint>
#include <memory>
#include <optional>
#include <utility>

#include "absl/algorithm/container.h"
#include "absl/log/check.h"
#include "absl/memory/memory.h"
#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "absl/strings/str_cat.h"
#include "absl/time/time.h"
#include "absl/types/span.h"
#include "gb/base/validated_context.h"
#include "oz3/core/cpu_core.h"
#include "oz3/core/cpu_core_config.h"
#include "oz3/core/device_config.h"
#include "oz3/core/device_factory.h"
#include "oz3/core/lockable.h"
#include "oz3/core/memory_bank.h"
#include "oz3/core/memory_bank_config.h"
#include "oz3/core/processor_config.h"
#include "oz3/disk/disk_image.h"
#include "oz3/instructions/default_instruction_set.h"
#include "oz3/ozzy/machine/boot_rom.h"
#include "oz3/ozzy/machine/machine_table.h"
#include "oz3/program/program_loader.h"

namespace oz3 {

namespace {

//==============================================================================
// The machine table
//==============================================================================

// Writes a device's entry into `entry` from its wiring: its first port,
// interrupt, and page, if it has them. The interrupt cores are only the ones
// the Ozzy has, as the processor connects no others.
void WriteDeviceEntry(MachineDeviceType type, const DeviceConfig& config,
                      int cores, absl::Span<uint16_t> entry) {
  entry[kMachineDeviceType] = static_cast<uint16_t>(type);
  entry[kMachineDevicePort] = kMachineTableNone;
  entry[kMachineDeviceInterrupt] = kMachineTableNone;
  entry[kMachineDeviceBank] = kMachineTableNone;
  entry[kMachineDevicePage] = kMachineTableNone;
  if (!config.ports.empty()) {
    entry[kMachineDevicePort] = static_cast<uint16_t>(config.ports[0]);
  }
  if (!config.interrupts.empty()) {
    const DeviceInterrupt& interrupt = config.interrupts[0];
    entry[kMachineDeviceInterrupt] = static_cast<uint16_t>(interrupt.interrupt);
    entry[kMachineDeviceInterruptCores] =
        static_cast<uint16_t>(interrupt.cores & ((1 << cores) - 1));
    if (interrupt.shared) {
      entry[kMachineDeviceInterruptCores] |= kMachineInterruptShared;
    }
  }
  if (config.memory.pages.page_count > 0) {
    entry[kMachineDeviceBank] = static_cast<uint16_t>(config.memory.bank);
    entry[kMachineDevicePage] =
        static_cast<uint16_t>(config.memory.pages.start_page);
  }
}

// Returns the machine table for `settings`, which must be valid, and the
// processor config made from them.
std::array<uint16_t, kMachineTableSize> GetMachineTable(
    const OzzySettings& settings, const ProcessorConfig& config) {
  std::array<uint16_t, kMachineTableSize> table = {};
  const int bank_count = static_cast<int>(settings.banks.size());
  const absl::Span<const std::shared_ptr<const DeviceFactory>> devices =
      config.GetDevices();
  table[kMachineHeaderVersion] = kMachineTableVersion;
  table[kMachineHeaderClockHzLow] =
      static_cast<uint16_t>(settings.clock_hz & 0xFFFF);
  table[kMachineHeaderClockHzHigh] =
      static_cast<uint16_t>(settings.clock_hz >> 16);
  table[kMachineHeaderCores] = static_cast<uint16_t>(settings.cores);
  table[kMachineHeaderPorts] = static_cast<uint16_t>(settings.ports);
  table[kMachineHeaderBanks] = static_cast<uint16_t>(bank_count);
  table[kMachineHeaderDevices] = static_cast<uint16_t>(devices.size());

  absl::Span<uint16_t> entries =
      absl::MakeSpan(table).subspan(kMachineTableBanks);
  for (int i = 0; i < bank_count; ++i) {
    entries[kMachineBankRom] = GetBootRomPages(i);
    entries[kMachineBankRam] = settings.banks[i];
    entries.remove_prefix(kMachineBankSize);
  }
  entries = absl::MakeSpan(table).subspan(kMachineTableDevices);
  for (const std::shared_ptr<const DeviceFactory>& device : devices) {
    const DeviceConfig& device_config = device->GetConfig();
    if (device_config.name == Ozzy::kPowerName) {
      WriteDeviceEntry(MachineDeviceType::kPower, device_config, settings.cores,
                       entries);
    } else if (device_config.name == Ozzy::kDebugPortName) {
      WriteDeviceEntry(MachineDeviceType::kDebugPort, device_config,
                       settings.cores, entries);
    } else if (device_config.name == Ozzy::kScreenName) {
      WriteDeviceEntry(MachineDeviceType::kScreen, device_config,
                       settings.cores, entries);
      entries[kMachineDeviceData] =
          static_cast<uint16_t>(settings.screen->columns);
      entries[kMachineDeviceData + 1] =
          static_cast<uint16_t>(settings.screen->rows);
    } else if (device_config.name == Ozzy::kKeyboardName) {
      WriteDeviceEntry(MachineDeviceType::kKeyboard, device_config,
                       settings.cores, entries);
      const std::optional<int> state_port =
          GetOzzyKeyboardSettings().state_port;
      entries[kMachineDeviceData] = state_port.has_value()
                                        ? static_cast<uint16_t>(*state_port)
                                        : kMachineTableNone;
    } else if (device_config.name == Ozzy::kTeletypeName) {
      WriteDeviceEntry(MachineDeviceType::kTeletype, device_config,
                       settings.cores, entries);
    } else if (device_config.name == Ozzy::kTimerName) {
      WriteDeviceEntry(MachineDeviceType::kTimer, device_config, settings.cores,
                       entries);
      entries[kMachineDeviceData] =
          static_cast<uint16_t>(settings.timer->tick_hz);
    } else {
      // Every device but the drives was named above.
      const int drive =
          static_cast<int>(absl::c_find(Ozzy::kDriveNames, device_config.name) -
                           Ozzy::kDriveNames.begin());
      CHECK_LT(drive, kOzzyDriveCount)
          << "No machine table entry for " << device_config.name;
      WriteDeviceEntry(MachineDeviceType::kDrive, device_config, settings.cores,
                       entries);
      entries[kMachineDeviceData] =
          static_cast<uint16_t>(GetOzzyDriveLetter(drive));
      entries[kMachineDeviceData + 1] =
          static_cast<uint16_t>(settings.drives[drive].slots);
    }
    entries.remove_prefix(kMachineDeviceSize);
  }
  return table;
}

//==============================================================================
// The processor
//==============================================================================

// Returns the memory of a bank with `ram` pages, which has physical memory
// only up to its last readable page.
MemoryBankConfig GetMemoryBankConfig(int bank, uint16_t ram) {
  const uint16_t readable = ram | GetBootRomPages(bank);
  return MemoryBankConfig().SetMemPages(
      {.start_page = 0, .page_count = std::bit_width(readable)},
      {.read_mask = readable, .write_mask = ram});
}

// Returns the processor config for `settings`, which must be valid, or an
// error from a device's factory.
absl::StatusOr<ProcessorConfig> GetProcessorConfig(
    const OzzySettings& settings) {
  ProcessorConfig config;
  config.SetClockHz(settings.clock_hz);
  for (int i = 0; i < settings.cores; ++i) {
    config.AddCpuCore(CpuCoreConfig(GetDefaultInstructionSet()));
  }
  config.SetPortCount(settings.ports);
  const int bank_count = static_cast<int>(settings.banks.size());
  for (int i = 0; i < bank_count; ++i) {
    config.SetMemoryBank(i, GetMemoryBankConfig(i, settings.banks[i]));
  }
  config.AddDevice(std::make_shared<PowerControlFactory>(
      Ozzy::kPowerName, PowerControlSettings{.port = kOzzyPowerPort}));
  config.AddDevice(std::make_shared<DebugPortFactory>(
      Ozzy::kDebugPortName, DebugPortSettings{.port = kOzzyDebugPort}));
  if (settings.screen.has_value()) {
    absl::StatusOr<std::unique_ptr<ScreenFactory>> screen =
        ScreenFactory::Create(Ozzy::kScreenName,
                              GetOzzyScreenSettings(*settings.screen));
    if (!screen.ok()) {
      return screen.status();
    }
    config.AddDevice(std::move(*screen));
  }
  if (settings.keyboard) {
    absl::StatusOr<std::unique_ptr<KeyboardFactory>> keyboard =
        KeyboardFactory::Create(Ozzy::kKeyboardName, GetOzzyKeyboardSettings());
    if (!keyboard.ok()) {
      return keyboard.status();
    }
    config.AddDevice(std::move(*keyboard));
  }
  if (settings.teletype.has_value()) {
    absl::StatusOr<std::unique_ptr<TeletypeFactory>> teletype =
        TeletypeFactory::Create(Ozzy::kTeletypeName,
                                GetOzzyTeletypeSettings(*settings.teletype));
    if (!teletype.ok()) {
      return teletype.status();
    }
    config.AddDevice(std::move(*teletype));
  }
  if (settings.timer.has_value()) {
    absl::StatusOr<std::unique_ptr<TimerFactory>> timer = TimerFactory::Create(
        Ozzy::kTimerName, GetOzzyTimerSettings(*settings.timer));
    if (!timer.ok()) {
      return timer.status();
    }
    config.AddDevice(std::move(*timer));
  }
  const int drive_count = static_cast<int>(settings.drives.size());
  for (int i = 0; i < drive_count; ++i) {
    absl::StatusOr<std::unique_ptr<DiskDriveFactory>> drive =
        DiskDriveFactory::Create(Ozzy::kDriveNames[i],
                                 GetOzzyDriveSettings(i, settings.drives[i]));
    if (!drive.ok()) {
      return drive.status();
    }
    config.AddDevice(std::move(*drive));
  }
  return config;
}

// The drives' images at power on, by drive number, with null for none.
using DriveImages = std::array<std::unique_ptr<DiskImage>, kOzzyDriveCount>;

// Opens the drives' images in `file_system`, or returns an error naming the
// drive whose image doesn't open.
absl::StatusOr<DriveImages> OpenDriveImages(const OzzySettings& settings,
                                            gb::FileSystem* file_system) {
  DriveImages images;
  const int drive_count = static_cast<int>(settings.drives.size());
  for (int i = 0; i < drive_count; ++i) {
    const OzzyDriveSettings& drive = settings.drives[i];
    if (drive.image.empty()) {
      continue;
    }
    if (file_system == nullptr) {
      return absl::InvalidArgumentError(
          absl::StrCat("Drive ", Ozzy::kDriveNames[i], " has image ",
                       drive.image, ", but no file system to open it"));
    }
    absl::StatusOr<std::unique_ptr<DiskImage>> image =
        DiskImage::Open(file_system, drive.image);
    if (!image.ok()) {
      return absl::Status(image.status().code(),
                          absl::StrCat("Drive ", Ozzy::kDriveNames[i], " ",
                                       image.status().message()));
    }
    images[i] = *std::move(image);
  }
  return images;
}

}  // namespace

//==============================================================================
// Ozzy
//==============================================================================

absl::StatusOr<std::unique_ptr<Ozzy>> Ozzy::Create(const OzzySettings& settings,
                                                   Contract contract) {
  gb::ValidatedContext context(std::move(contract));
  if (!context.IsValid()) {
    return absl::InvalidArgumentError(
        "The context doesn't meet the Ozzy's contract");
  }
  absl::Status status = ValidateOzzySettings(settings);
  if (!status.ok()) {
    return status;
  }
  absl::StatusOr<ProcessorConfig> config = GetProcessorConfig(settings);
  if (!config.ok()) {
    return config.status();
  }
  status = config->Validate();
  if (!status.ok()) {
    return status;
  }
  absl::StatusOr<DriveImages> images =
      OpenDriveImages(settings, context.GetPtr<gb::FileSystem>());
  if (!images.ok()) {
    return images.status();
  }
  auto processor = std::make_unique<Processor>(*config, context);

  // The loader writes the boot ROM into its page, as a ROM programmer would,
  // and places its stack in RAM, which the settings always have.
  ProgramLoader loader(processor.get());
  const ProgramLoader::Handle boot_rom = loader.Load(GetBootRom().GetProgram());
  CHECK_NE(boot_rom, ProgramLoader::kInvalidHandle);

  // The table is in the boot ROM's page, after its code.
  const std::array<uint16_t, kMachineTableSize> table =
      GetMachineTable(settings, *config);
  absl::Span<uint16_t> memory =
      processor->GetMemory(0)->GetMem(kMachineTableAddress, kMachineTableSize);
  DCHECK_EQ(memory.size(), table.size());
  absl::c_copy(table, memory.begin());

  // The boot ROM's stack is in page 1 of bank 0, which the settings always
  // have as RAM, where it reads the loader. The stack ends part way into the
  // page, so the loader and the stack leave the rest of it free.
  static_assert(kLoaderStart / kMemoryBankPageSize == kOzzyBootRamPage);
  static_assert((kBootRomStackEnd - 1) / kMemoryBankPageSize ==
                kOzzyBootRamPage);
  CpuCore::ResetParams reset_params = loader.GetResetParams(boot_rom);
  CHECK_EQ(CpuCore::Banks::FromWord(reset_params.mb).stack, 0);
  CHECK_EQ(reset_params.bs, (kOzzyBootRamPage + 1) * kMemoryBankPageSize);
  reset_params.bs = kBootRomStackEnd;

  // Power on: core 0 starts the boot ROM.
  CpuCore* core = processor->GetCore(0);
  std::unique_ptr<Lock> lock = core->RequestLock();
  DCHECK(lock->IsLocked());
  core->Reset(*lock, reset_params);
  lock.reset();

  // The disks are in their drives at power on, which read their superblocks
  // in their first runs.
  auto ozzy = absl::WrapUnique(new Ozzy(std::move(processor)));
  for (int i = 0; i < kOzzyDriveCount; ++i) {
    if ((*images)[i] != nullptr) {
      ozzy->drives_[i]->AttachImage(std::move((*images)[i]));
    }
  }
  return ozzy;
}

Ozzy::Ozzy(std::unique_ptr<Processor> processor)
    : processor_(std::move(processor)),
      debug_port_(
          static_cast<DebugPort*>(processor_->GetDevice(kDebugPortName))),
      screen_(static_cast<Screen*>(processor_->GetDevice(kScreenName))),
      keyboard_(static_cast<Keyboard*>(processor_->GetDevice(kKeyboardName))),
      teletype_(static_cast<Teletype*>(processor_->GetDevice(kTeletypeName))),
      timer_(static_cast<Timer*>(processor_->GetDevice(kTimerName))) {
  for (int i = 0; i < kOzzyDriveCount; ++i) {
    drives_[i] = static_cast<DiskDrive*>(processor_->GetDevice(kDriveNames[i]));
  }
}

Ozzy::~Ozzy() = default;

DiskDrive* Ozzy::GetDrive(char letter) {
  const int drive = letter - 'A';
  if (drive < 0 || drive >= kOzzyDriveCount) {
    return nullptr;
  }
  return drives_[drive];
}

Cycles Ozzy::Run(absl::Duration time) {
  DCHECK(time != absl::InfiniteDuration());
  if (time <= absl::ZeroDuration()) {
    // It runs no cycles, but carries on from any stop, as any Run does.
    return processor_->Execute(0);
  }
  const Cycles cycles =
      absl::IDivDuration(time * processor_->GetClockHz() + run_remainder_,
                         absl::Seconds(1), &run_remainder_);
  const Cycles ran = processor_->Execute(cycles);
  if (processor_->GetStoppedCores() != 0) {
    run_remainder_ = absl::ZeroDuration();
  }
  return ran;
}

}  // namespace oz3
