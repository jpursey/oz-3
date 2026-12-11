// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "absl/strings/match.h"
#include "absl/strings/str_format.h"
#include "absl/time/time.h"
#include "absl/types/span.h"
#include "gb/base/context.h"
#include "gb/base/context_builder.h"
#include "gb/file/file_system.h"
#include "gb/file/local_file_protocol.h"
#include "gb/file/memory_file_protocol.h"
#include "gb/parse/parse_error.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/asm/program_assembler.h"
#include "oz3/core/core_types.h"
#include "oz3/core/cpu_core.h"
#include "oz3/debugger/debug_files.h"
#include "oz3/debugger/debug_location.h"
#include "oz3/debugger/debugger.h"
#include "oz3/devices/debug_port/debug_port.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/disk/disk_file_protocol.h"
#include "oz3/disk/disk_image.h"
#include "oz3/disk/disk_status.h"
#include "oz3/disk/disk_superblock.h"
#include "oz3/ozzy/app/ozzy_host.h"
#include "oz3/ozzy/machine/boot_rom.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/machine/ozzy_settings.h"
#include "oz3/ozzy/machine/ozzy_testing.h"
#include "oz3/program/program_file.h"
#include "oz3/program/program_map.h"
#include "oz3/program/program_map_file.h"

namespace oz3 {
namespace {

using ::testing::ElementsAre;
using ::testing::ElementsAreArray;
using ::testing::HasSubstr;
using ::testing::IsEmpty;
using ::testing::Not;

constexpr int kBootRomId = OzzyHost::kBootRomModuleId;
constexpr int kLoaderId = 1;
constexpr int kOsId = 2;

// The image in drive A:, in the temporary folder.
constexpr std::string_view kImagePath = "temp:/a.ozd";

// The folder of maps in the settings' debug maps, and where a test's map of
// the OS is, outside it.
constexpr std::string_view kMapFolder = "temp:/maps";
constexpr std::string_view kOsMapPath = "temp:/os.oz3m";

// An image in memory, as most tests of the app have.
constexpr std::string_view kMemoryImagePath = "mem:/a.ozd";

// The most time a test runs the Ozzy for, in steps of kRunStep.
constexpr absl::Duration kMaxRunTime = absl::Seconds(10);
constexpr absl::Duration kRunStep = absl::Milliseconds(10);

// The test OS, which halts at STOP.
constexpr std::string_view kOsSource = R"(
    .STACK 16
    MAIN:
        MVQ R0, 1
    STOP:
        HALT
)";

// A test OS that unloads the loader's module before it halts.
constexpr std::string_view kUnloadingOsSource = R"(
    .STACK 16
        MVQ R1, 1               ; The loader's module
    start:
        OUTS.ID 5, 00010002h    ; Start an unloaded record
        JC NS, start
    id:
        OUTS.IW 5, R1
        JC NS, id
    wait:
        TSTP.I 5
        JC S, wait
        HALT
)";

// A loader of its own, which halts, filling the boot area.
constexpr std::string_view kOwnLoaderSource = R"(
    .STACK 0
        HALT
        .DS 221
        .DW 4F42h, 544Fh
)";

// A program that asks the debug port to break core `%d`, `%d` times, then
// halts with R0 as 1.
constexpr std::string_view kBreakProgram = R"---(
    .STACK 16
        MVQ R1, %d
        MOV R2, %d
    start:
        OUTS.ID 5, 00010003h    ; Start a break
        JC NS, start
    core:
        OUTS.IW 5, R1
        JC NS, core
    wait:
        TSTP.I 5
        JC S, wait
        SUB R2, 1
        JC NZ, start
        MVQ R0, 1
        HALT
)---";

// A program that announces module 5, "AB", at 2000h, and then announces it
// again with segments that overlap each other.
constexpr std::string_view kReannounceProgram = R"---(
    .SEGMENT main CODE
    start_first:
        OUTS.ID 5, 00010001h    ; Start a loaded record
        JC NS, start_first
        MOV R1, first
        MVQ R7, 15
    send_first:
        OUTR.IW 5, (R1)
        JC NS, send_first
    wait_first:
        TSTP.I 5
        JC S, wait_first
    start_second:
        OUTS.ID 5, 00010001h
        JC NS, start_second
        MOV R1, second
        MVQ R7, 18
    send_second:
        OUTR.IW 5, (R1)
        JC NS, send_second
    wait_second:
        TSTP.I 5
        JC S, wait_second
        HALT
    .SEGMENT vars DATA
    first:
        .DW 5, 0FFFFh, 4241h, 0, 0, 0, 0, 0, 0, 0, 1, 1
        .DW 0, 2000h, 10h
    second:
        .DW 5, 0FFFFh, 4241h, 0, 0, 0, 0, 0, 0, 0, 1, 2
        .DW 0, 2000h, 10h, 0, 2008h, 10h
)---";

// What a run until the Ozzy halts or stops ended with.
struct RunEnd {
  bool halted = false;
  bool stopped = false;

  // The log lines of every run (see OzzyHost::RunResult::log_lines).
  std::vector<std::string> log_lines;
};

// Expects `module` to have `map`, by its segments and labels.
void ExpectMap(const DebugModule* module, const ProgramMap& map) {
  ASSERT_NE(module, nullptr);
  ASSERT_NE(module->map, nullptr) << module->name << " has no map";
  EXPECT_THAT(module->map->GetSegments(),
              ::testing::ElementsAreArray(map.GetSegments()));
  EXPECT_THAT(module->map->GetLabels(),
              ::testing::ElementsAreArray(map.GetLabels()));
}

//==============================================================================
// OzzyHostDebuggerTest
//==============================================================================

// Tests of the host's debugger, which boot a system disk in drive A:. The host
// reads a map on a disk from its image while the drive has it open, so the
// images are files in a new temporary folder, as a host's are, and in memory.
class OzzyHostDebuggerTest : public ::testing::Test {
 protected:
  void SetUp() override {
    std::unique_ptr<gb::LocalFileProtocol> temp =
        gb::LocalFileProtocol::CreateTemp("ozzy_host_debugger_test");
    ASSERT_NE(temp, nullptr);
    ASSERT_TRUE(file_system_.Register(std::move(temp), "temp"));
    ASSERT_TRUE(
        file_system_.Register(std::make_unique<gb::MemoryFileProtocol>()));
  }

  // Makes a system disk at `path`, with `boot_area` as its loader, and the OS
  // assembled from `os_source` as OZOS.SYS. With `os_map`, the disk has its
  // map as OZOS.OZ3M. Returns the OS, or null after failing the test.
  std::unique_ptr<AsmProgram> MakeSystemDisk(
      const DiskSuperblock::BootArea& boot_area, std::string_view os_source,
      bool os_map, std::string_view path = kImagePath) {
    std::unique_ptr<AsmProgram> os = AssembleTestProgram(os_source);
    if (os == nullptr || !os->GetBareProgram().ok()) {
      ADD_FAILURE() << "The OS isn't a bare program";
      return nullptr;
    }
    MakeTestImage(&file_system_, path);
    absl::StatusOr<std::unique_ptr<DiskImage>> image =
        DiskImage::Open(&file_system_, path);
    if (!image.ok()) {
      ADD_FAILURE() << image.status();
      return nullptr;
    }
    auto protocol = std::make_unique<DiskFileProtocol>();
    DiskFileProtocol* const disk = protocol.get();
    gb::FileSystem disk_files;
    disk_files.Register(std::move(protocol));
    EXPECT_EQ(disk->Mount(*std::move(image)), DiskStatus::kOk);
    EXPECT_EQ(disk->SetBootArea(boot_area), DiskStatus::kOk);
    absl::Status status = WriteBareProgramFile(disk_files, "ozdisk:/OZOS.SYS",
                                               *os->GetBareProgram());
    EXPECT_TRUE(status.ok()) << status;
    if (os_map) {
      status =
          WriteProgramMapFile(disk_files, "ozdisk:/OZOS.OZ3M", os->GetMap());
      EXPECT_TRUE(status.ok()) << status;
    }
    EXPECT_EQ(disk->Unmount(), DiskStatus::kOk);
    return os;
  }

  // Writes a map of one segment, as the OS has, with a statement past the end
  // of the OS's, to the host at `path`.
  void WriteLargeMap(std::string_view path) {
    absl::StatusOr<ProgramMap> map = ProgramMap::Create(
        {"os.oza"}, {"code"},
        {{.segment = 0, .offset = 0xFFF0, .size = 1, .location = {.line = 0}}},
        {}, {});
    ASSERT_TRUE(map.ok()) << map.status();
    WriteMap(path, *map);
  }

  // Writes `map` to the host at `path`.
  void WriteMap(std::string_view path, const ProgramMap& map) {
    const absl::Status status = WriteProgramMapFile(file_system_, path, map);
    EXPECT_TRUE(status.ok()) << status;
  }

  // Returns a host that is off, with `image` in drive A:, and `maps` as its
  // settings' debug maps, or null after failing the test.
  std::unique_ptr<OzzyHost> CreateHost(std::vector<std::string> maps = {},
                                       std::string_view image = kImagePath) {
    OzzySettings settings;
    settings.drives = {{.image = std::string(image)}};
    settings.debug.maps = std::move(maps);
    absl::StatusOr<std::unique_ptr<OzzyHost>> host = OzzyHost::Create(
        std::move(settings),
        gb::ContextBuilder().SetPtr<gb::FileSystem>(&file_system_).Build());
    EXPECT_TRUE(host.ok()) << host.status();
    if (!host.ok()) {
      return nullptr;
    }
    return *std::move(host);
  }

  // Runs `host`, which must be on, until core 0 halts, a run stops, or `done`
  // returns true, for at most kMaxRunTime.
  static RunEnd RunUntil(OzzyHost& host, bool (*done)(Ozzy&) = nullptr) {
    RunEnd end;
    for (absl::Duration time; time < kMaxRunTime; time += kRunStep) {
      const OzzyHost::RunResult result = host.Run(kRunStep);
      end.log_lines.insert(end.log_lines.end(), result.log_lines.begin(),
                           result.log_lines.end());
      if (result.stopped) {
        end.stopped = true;
        return end;
      }
      if (IsHalted(*host.GetOzzy()) ||
          (done != nullptr && done(*host.GetOzzy()))) {
        end.halted = IsHalted(*host.GetOzzy());
        return end;
      }
    }
    ADD_FAILURE() << "The Ozzy didn't halt or stop";
    return end;
  }

  // Powers `host` on, if it is off, and boots it: runs the boot ROM until it
  // waits for Enter, types Enter, and runs until core 0 halts or a run stops.
  static RunEnd Boot(OzzyHost& host) {
    const absl::Status status = host.PowerOn();
    EXPECT_TRUE(status.ok()) << status;
    if (!status.ok()) {
      return {};
    }
    RunUntil(host, [](Ozzy& ozzy) {
      return GetState(ozzy) == CpuCore::State::kWaiting;
    });
    EXPECT_TRUE(host.GetOzzy()->GetKeyboard()->TypeKey(kKeyEnter));
    return RunUntil(host);
  }

  // Loads the program that breaks core 2 `breaks` times on `host`, which must
  // be on, runs it, which takes far less than the run's time, and returns the
  // run's log lines.
  static std::vector<std::string> RunBreaks(OzzyHost& host, int breaks) {
    EXPECT_TRUE(LoadOnCore0(*host.GetOzzy(),
                            absl::StrFormat(kBreakProgram, 2, breaks)));
    OzzyHost::RunResult result = host.Run(absl::Seconds(1));
    EXPECT_TRUE(IsHalted(*host.GetOzzy()));
    return std::move(result.log_lines);
  }

  // Returns the names of the host's debugger's modules, in memory order.
  static std::vector<std::string> GetModuleNames(OzzyHost& host) {
    std::vector<std::string> names;
    const Debugger* const debugger = host.GetDebugger();
    for (const int id : debugger->GetModuleIds()) {
      names.push_back(debugger->GetModule(id)->name);
    }
    return names;
  }

  gb::FileSystem file_system_;
};

TEST_F(OzzyHostDebuggerTest, DebugPortCallbackIsInTheContextWhileTheHostLives) {
  gb::Context context;
  absl::StatusOr<std::unique_ptr<OzzyHost>> host =
      OzzyHost::Create(OzzySettings(), &context);
  ASSERT_TRUE(host.ok()) << host.status();
  EXPECT_NE(context.GetPtr<DebugPortCallback>(), nullptr);
  host->reset();
  EXPECT_EQ(context.GetPtr<DebugPortCallback>(), nullptr);
}

TEST_F(OzzyHostDebuggerTest, AttachedWhileOn) {
  MakeTestImage(&file_system_, kImagePath);
  std::unique_ptr<OzzyHost> host = CreateHost();
  ASSERT_NE(host, nullptr);
  EXPECT_FALSE(host->GetDebugger()->IsAttached());

  ASSERT_TRUE(host->PowerOn().ok());
  EXPECT_TRUE(host->GetDebugger()->IsAttached());

  host->PowerOff();
  EXPECT_FALSE(host->GetDebugger()->IsAttached());
}

TEST_F(OzzyHostDebuggerTest, BootRomIsAModuleAtPowerOn) {
  MakeTestImage(&file_system_, kImagePath);
  std::unique_ptr<OzzyHost> host = CreateHost();
  ASSERT_NE(host, nullptr);
  ASSERT_TRUE(host->PowerOn().ok());
  const Debugger* const debugger = host->GetDebugger();
  EXPECT_THAT(debugger->GetModuleIds(), ElementsAre(kBootRomId));
  const DebugModule* const boot_rom = debugger->GetModule(kBootRomId);
  ASSERT_NE(boot_rom, nullptr);
  EXPECT_EQ(boot_rom->name, "<BOOTROM>");
  EXPECT_EQ(boot_rom->cores, 0x01);
  constexpr int kStackStart = kLoaderStart + DiskSuperblock::kBootAreaWords;
  EXPECT_THAT(
      boot_rom->segments,
      ElementsAre(
          DebugSegment{.bank = 0, .address = 0, .size = kMemoryBankPageSize},
          DebugSegment{.bank = 0,
                       .address = kStackStart,
                       .size = kBootRomStackEnd - kStackStart}));
  ExpectMap(boot_rom, GetBootRom().GetMap());

  // Its first word is the boot ROM's first statement.
  const std::optional<DebugAddressInfo> info =
      debugger->FindAddress({.bank = 0, .address = 0});
  ASSERT_TRUE(info.has_value());
  EXPECT_EQ(info->module, kBootRomId);
  EXPECT_NE(info->statement, nullptr);
}

TEST_F(OzzyHostDebuggerTest, BootGivesTheModulesTheirMaps) {
  std::unique_ptr<AsmProgram> os =
      MakeSystemDisk(GetDefaultLoaderBootArea(), kOsSource, /*os_map=*/true);
  ASSERT_NE(os, nullptr);
  std::string image_before;
  ASSERT_TRUE(file_system_.ReadFile(kImagePath, &image_before));
  std::unique_ptr<OzzyHost> host = CreateHost();
  ASSERT_NE(host, nullptr);

  const RunEnd end = Boot(*host);
  EXPECT_TRUE(end.halted);
  EXPECT_FALSE(end.stopped);
  EXPECT_THAT(GetModuleNames(*host),
              ElementsAre("<BOOTROM>", "<LOADER>", "OZOS.SYS"));
  const Debugger* const debugger = host->GetDebugger();
  ExpectMap(debugger->GetModule(kBootRomId), GetBootRom().GetMap());
  ExpectMap(debugger->GetModule(kLoaderId), GetDefaultLoader().GetMap());
  ExpectMap(debugger->GetModule(kOsId), os->GetMap());

  // Reading the map left the image as the drive had it.
  host->PowerOff();
  std::string image_after;
  ASSERT_TRUE(file_system_.ReadFile(kImagePath, &image_after));
  EXPECT_TRUE(image_after == image_before);
}

TEST_F(OzzyHostDebuggerTest, MapOnADiskWhoseImageIsInMemory) {
  std::unique_ptr<AsmProgram> os =
      MakeSystemDisk(GetDefaultLoaderBootArea(), kOsSource,
                     /*os_map=*/true, kMemoryImagePath);
  ASSERT_NE(os, nullptr);
  std::unique_ptr<OzzyHost> host = CreateHost({}, kMemoryImagePath);
  ASSERT_NE(host, nullptr);

  EXPECT_TRUE(Boot(*host).halted);
  ExpectMap(host->GetDebugger()->GetModule(kOsId), os->GetMap());
}

TEST_F(OzzyHostDebuggerTest, MapFoundInTheSettingsMaps) {
  std::unique_ptr<AsmProgram> os =
      MakeSystemDisk(GetDefaultLoaderBootArea(), kOsSource, /*os_map=*/false);
  ASSERT_NE(os, nullptr);
  ASSERT_TRUE(file_system_.CreateFolder(kMapFolder));
  WriteMap(absl::StrFormat("%s/ozos.oz3m", kMapFolder), os->GetMap());
  std::unique_ptr<OzzyHost> host = CreateHost({std::string(kMapFolder)});
  ASSERT_NE(host, nullptr);

  EXPECT_TRUE(Boot(*host).halted);
  ExpectMap(host->GetDebugger()->GetModule(kOsId), os->GetMap());
}

TEST_F(OzzyHostDebuggerTest, ModuleWhoseOnlyMapDoesntFitHasNone) {
  ASSERT_NE(
      MakeSystemDisk(GetDefaultLoaderBootArea(), kOsSource, /*os_map=*/false),
      nullptr);
  ASSERT_TRUE(file_system_.CreateFolder(kMapFolder));
  ASSERT_NO_FATAL_FAILURE(
      WriteLargeMap(absl::StrFormat("%s/ozos.oz3m", kMapFolder)));
  std::unique_ptr<OzzyHost> host = CreateHost({std::string(kMapFolder)});
  ASSERT_NE(host, nullptr);

  EXPECT_TRUE(Boot(*host).halted);
  const DebugModule* const os = host->GetDebugger()->GetModule(kOsId);
  ASSERT_NE(os, nullptr);
  EXPECT_EQ(os->map, nullptr);
}

TEST_F(OzzyHostDebuggerTest, MapOnTheDiskComesBeforeTheSettingsMaps) {
  std::unique_ptr<AsmProgram> os =
      MakeSystemDisk(GetDefaultLoaderBootArea(), kOsSource, /*os_map=*/true);
  ASSERT_NE(os, nullptr);

  // The settings' map is another program's.
  ASSERT_TRUE(file_system_.CreateFolder(kMapFolder));
  std::unique_ptr<AsmProgram> other = AssembleTestProgram(kUnloadingOsSource);
  ASSERT_NE(other, nullptr);
  WriteMap(absl::StrFormat("%s/ozos.oz3m", kMapFolder), other->GetMap());
  std::unique_ptr<OzzyHost> host = CreateHost({std::string(kMapFolder)});
  ASSERT_NE(host, nullptr);

  EXPECT_TRUE(Boot(*host).halted);
  ExpectMap(host->GetDebugger()->GetModule(kOsId), os->GetMap());
}

TEST_F(OzzyHostDebuggerTest, ProgramWithoutAMap) {
  ASSERT_NE(
      MakeSystemDisk(GetDefaultLoaderBootArea(), kOsSource, /*os_map=*/false),
      nullptr);
  std::unique_ptr<OzzyHost> host = CreateHost();
  ASSERT_NE(host, nullptr);

  EXPECT_TRUE(Boot(*host).halted);
  const DebugModule* const os = host->GetDebugger()->GetModule(kOsId);
  ASSERT_NE(os, nullptr);
  EXPECT_EQ(os->name, "OZOS.SYS");
  EXPECT_EQ(os->map, nullptr);
}

TEST_F(OzzyHostDebuggerTest, OwnLoaderHasNoMap) {
  std::unique_ptr<AsmProgram> loader = AssembleTestProgram(kOwnLoaderSource);
  ASSERT_NE(loader, nullptr);
  ASSERT_NE(MakeSystemDisk(GetBootArea(*loader), kOsSource, /*os_map=*/true),
            nullptr);
  std::unique_ptr<OzzyHost> host = CreateHost();
  ASSERT_NE(host, nullptr);

  EXPECT_TRUE(Boot(*host).halted);
  EXPECT_THAT(GetModuleNames(*host), ElementsAre("<BOOTROM>", "<LOADER>"));
  const DebugModule* const own_loader =
      host->GetDebugger()->GetModule(kLoaderId);
  ASSERT_NE(own_loader, nullptr);
  EXPECT_EQ(own_loader->map, nullptr);
}

TEST_F(OzzyHostDebuggerTest, UnloadedRemovesTheModule) {
  ASSERT_NE(MakeSystemDisk(GetDefaultLoaderBootArea(), kUnloadingOsSource,
                           /*os_map=*/false),
            nullptr);
  std::unique_ptr<OzzyHost> host = CreateHost();
  ASSERT_NE(host, nullptr);

  EXPECT_TRUE(Boot(*host).halted);
  EXPECT_THAT(GetModuleNames(*host), ElementsAre("<BOOTROM>", "OZOS.SYS"));
}

TEST_F(OzzyHostDebuggerTest, ModuleAnnouncedAgainBadlyIsRemoved) {
  MakeTestImage(&file_system_, kImagePath);
  std::unique_ptr<OzzyHost> host = CreateHost();
  ASSERT_NE(host, nullptr);
  ASSERT_TRUE(host->PowerOn().ok());
  ASSERT_TRUE(LoadOnCore0(*host->GetOzzy(), kReannounceProgram));

  const RunEnd end = RunUntil(*host);
  EXPECT_TRUE(end.halted);
  EXPECT_EQ(host->GetOzzy()->GetDebugPort()->GetModules().size(), 1);
  EXPECT_EQ(host->GetDebugger()->GetModule(5), nullptr);
  EXPECT_THAT(end.log_lines,
              ElementsAre("Debug port: module \"AB\" (id 5) dropped: Segment "
                          "1 of AB overlaps segment 0."));
}

TEST_F(OzzyHostDebuggerTest, BreakpointInTheOsStopsItAgainAfterARestart) {
  ASSERT_NE(
      MakeSystemDisk(GetDefaultLoaderBootArea(), kOsSource, /*os_map=*/true),
      nullptr);
  std::unique_ptr<OzzyHost> host = CreateHost();
  ASSERT_NE(host, nullptr);
  Debugger* const debugger = host->GetDebugger();
  const absl::StatusOr<int> breakpoint = debugger->AddBreakpoint(
      DebugLabel{.module = "OZOS.SYS", .label = "STOP"});
  ASSERT_TRUE(breakpoint.ok()) << breakpoint.status();

  for (const bool restart : {false, true}) {
    SCOPED_TRACE(restart ? "After a restart" : "At the first boot");
    if (restart) {
      host->PowerOff();
    }
    const RunEnd end = Boot(*host);
    ASSERT_TRUE(end.stopped);
    EXPECT_THAT(debugger->GetStops(),
                ElementsAre(DebugStop{.core = 0,
                                      .reason = DebugStop::Reason::kBreakpoint,
                                      .breakpoint = *breakpoint}));
    const std::optional<DebugAddressInfo> info = debugger->FindAddress(
        {.bank = 0,
         .address = static_cast<uint16_t>(
             GetRegisters(*host->GetOzzy())[CpuCore::BC] +
             GetRegisters(*host->GetOzzy())[CpuCore::IP])});
    ASSERT_TRUE(info.has_value());
    EXPECT_EQ(info->module, kOsId);
    ASSERT_NE(info->label, nullptr);
    EXPECT_EQ(info->label->name, "STOP");

    // Running on carries on from the stop, to the HALT.
    EXPECT_TRUE(RunUntil(*host).halted);
  }
}

TEST_F(OzzyHostDebuggerTest, SetModuleMapGivesTheMapNowAndAfterAPowerCycle) {
  std::unique_ptr<AsmProgram> os =
      MakeSystemDisk(GetDefaultLoaderBootArea(), kOsSource, /*os_map=*/false);
  ASSERT_NE(os, nullptr);
  WriteMap(kOsMapPath, os->GetMap());
  std::unique_ptr<OzzyHost> host = CreateHost();
  ASSERT_NE(host, nullptr);
  ASSERT_TRUE(Boot(*host).halted);
  ASSERT_EQ(host->GetDebugger()->GetModule(kOsId)->map, nullptr);

  // The name is matched in any case.
  const absl::Status status = host->SetModuleMap("ozos.sys", kOsMapPath);
  ASSERT_TRUE(status.ok()) << status;
  ExpectMap(host->GetDebugger()->GetModule(kOsId), os->GetMap());

  host->PowerOff();
  EXPECT_TRUE(Boot(*host).halted);
  ExpectMap(host->GetDebugger()->GetModule(kOsId), os->GetMap());
}

TEST_F(OzzyHostDebuggerTest, SetModuleMapFailsForTheBootRom) {
  MakeTestImage(&file_system_, kImagePath);
  std::unique_ptr<AsmProgram> other = AssembleTestProgram(R"(
      .STACK 16
      .SEGMENT rom CODE
      OTHER:
          HALT
      .SEGMENT stack STACK
  )");
  ASSERT_NE(other, nullptr);
  ASSERT_EQ(other->GetMap().GetSegments().size(), 2);
  WriteMap(kOsMapPath, other->GetMap());
  std::unique_ptr<OzzyHost> host = CreateHost();
  ASSERT_NE(host, nullptr);

  // Its map is built in, so a map for its name, in any case, fails while off
  // and while on, though the map would fit.
  EXPECT_EQ(host->SetModuleMap("<BOOTROM>", kOsMapPath).code(),
            absl::StatusCode::kInvalidArgument);
  ASSERT_TRUE(host->PowerOn().ok());
  EXPECT_EQ(host->SetModuleMap("<bootrom>", kOsMapPath).code(),
            absl::StatusCode::kInvalidArgument);
  ExpectMap(host->GetDebugger()->GetModule(kBootRomId), GetBootRom().GetMap());

  // It has its own map after a power cycle too.
  host->PowerOff();
  ASSERT_TRUE(host->PowerOn().ok());
  ExpectMap(host->GetDebugger()->GetModule(kBootRomId), GetBootRom().GetMap());
}

TEST_F(OzzyHostDebuggerTest, SetModuleMapFailsForAMapThatDoesntFit) {
  // The OS's map has one segment, and this map two.
  std::unique_ptr<AsmProgram> os =
      MakeSystemDisk(GetDefaultLoaderBootArea(), kOsSource, /*os_map=*/true);
  ASSERT_NE(os, nullptr);
  std::unique_ptr<AsmProgram> other = AssembleTestProgram(R"(
      .STACK 16
      .SEGMENT code CODE
          HALT
      .SEGMENT stack STACK
  )");
  ASSERT_NE(other, nullptr);
  ASSERT_EQ(other->GetMap().GetSegments().size(), 2);
  WriteMap(kOsMapPath, other->GetMap());
  std::unique_ptr<OzzyHost> host = CreateHost();
  ASSERT_NE(host, nullptr);
  ASSERT_TRUE(Boot(*host).halted);

  EXPECT_EQ(host->SetModuleMap("OZOS.SYS", kOsMapPath).code(),
            absl::StatusCode::kInvalidArgument);
  ExpectMap(host->GetDebugger()->GetModule(kOsId), os->GetMap());
}

TEST_F(OzzyHostDebuggerTest, SetModuleMapFailsForAMapLargerThanTheModule) {
  // The map has the OS's one segment, with a statement past its end.
  std::unique_ptr<AsmProgram> os =
      MakeSystemDisk(GetDefaultLoaderBootArea(), kOsSource, /*os_map=*/true);
  ASSERT_NE(os, nullptr);
  ASSERT_NO_FATAL_FAILURE(WriteLargeMap(kOsMapPath));
  std::unique_ptr<OzzyHost> host = CreateHost();
  ASSERT_NE(host, nullptr);
  ASSERT_TRUE(Boot(*host).halted);

  const absl::Status status = host->SetModuleMap("OZOS.SYS", kOsMapPath);
  EXPECT_EQ(status.code(), absl::StatusCode::kInvalidArgument);
  EXPECT_THAT(status.message(), HasSubstr("doesn't fit OZOS.SYS"));
  ExpectMap(host->GetDebugger()->GetModule(kOsId), os->GetMap());
}

TEST_F(OzzyHostDebuggerTest, SetModuleMapFailsForAMapThatDoesntRead) {
  std::unique_ptr<OzzyHost> host = CreateHost();
  ASSERT_NE(host, nullptr);
  EXPECT_FALSE(host->SetModuleMap("OZOS.SYS", "temp:/missing.oz3m").ok());
}

TEST_F(OzzyHostDebuggerTest, BreakRecordStopsTheCore) {
  MakeTestImage(&file_system_, kImagePath);
  std::unique_ptr<OzzyHost> host = CreateHost();
  ASSERT_NE(host, nullptr);
  ASSERT_TRUE(host->PowerOn().ok());
  ASSERT_TRUE(
      LoadOnCore0(*host->GetOzzy(), absl::StrFormat(kBreakProgram, 0, 1)));

  const RunEnd end = RunUntil(*host);
  ASSERT_TRUE(end.stopped);
  EXPECT_THAT(
      host->GetDebugger()->GetStops(),
      ElementsAre(DebugStop{.core = 0, .reason = DebugStop::Reason::kBreak}));
  EXPECT_EQ(GetRegisters(*host->GetOzzy())[CpuCore::R0], 0);
  EXPECT_THAT(end.log_lines, IsEmpty());

  // A run of no time runs nothing, so nothing stops it.
  const OzzyHost::RunResult result = host->Run(absl::ZeroDuration());
  EXPECT_EQ(result.cycles, 0);
  EXPECT_FALSE(result.stopped);
}

TEST_F(OzzyHostDebuggerTest, BreakRecordForACoreTheOzzyDoesntHaveIsDropped) {
  MakeTestImage(&file_system_, kImagePath);
  std::unique_ptr<OzzyHost> host = CreateHost();
  ASSERT_NE(host, nullptr);
  ASSERT_TRUE(host->PowerOn().ok());
  ASSERT_EQ(host->GetOzzy()->GetProcessor()->GetNumCores(), 1);
  ASSERT_TRUE(
      LoadOnCore0(*host->GetOzzy(), absl::StrFormat(kBreakProgram, 1, 1)));

  const RunEnd end = RunUntil(*host);
  EXPECT_TRUE(end.halted);
  EXPECT_FALSE(end.stopped);
  EXPECT_THAT(host->GetDebugger()->GetStops(), IsEmpty());
  EXPECT_EQ(GetRegisters(*host->GetOzzy())[CpuCore::R0], 1);
  EXPECT_THAT(end.log_lines,
              ElementsAre("Debug port: break for core 1 dropped: the Ozzy has "
                          "1 core."));
}

TEST_F(OzzyHostDebuggerTest, DroppedRecordsLoggedAreLimitedEachPowerOn) {
  constexpr std::string_view kLine =
      "Debug port: break for core 2 dropped: the Ozzy has 1 core.";
  constexpr std::string_view kLastLine =
      "Debug port: more records dropped, which aren't logged until the Ozzy "
      "powers on again.";
  constexpr int kBreaks = OzzyHost::kMaxDroppedRecordLines - 4;
  MakeTestImage(&file_system_, kImagePath);
  std::unique_ptr<OzzyHost> host = CreateHost();
  ASSERT_NE(host, nullptr);

  for (const bool power_cycle : {false, true}) {
    SCOPED_TRACE(power_cycle ? "After a power cycle" : "At the first power on");
    if (power_cycle) {
      host->PowerOff();
    }
    ASSERT_TRUE(host->PowerOn().ok());

    // The limit holds across runs, and the line that says so comes once.
    EXPECT_THAT(
        RunBreaks(*host, kBreaks),
        ElementsAreArray(std::vector<std::string_view>(kBreaks, kLine)));
    std::vector<std::string_view> expected(
        OzzyHost::kMaxDroppedRecordLines - kBreaks, kLine);
    expected.push_back(kLastLine);
    EXPECT_THAT(RunBreaks(*host, kBreaks), ElementsAreArray(expected));
    EXPECT_THAT(RunBreaks(*host, kBreaks), IsEmpty());
  }
}

//------------------------------------------------------------------------------
// Source files
//------------------------------------------------------------------------------

TEST_F(OzzyHostDebuggerTest, SourceFilesFoundInTheSettingsMapsFolders) {
  ASSERT_TRUE(file_system_.CreateFolder(kMapFolder));
  ASSERT_TRUE(file_system_.CreateFolder("temp:/other"));
  ASSERT_TRUE(file_system_.WriteFile("temp:/maps/kernel.oza", "KERNEL\n"));
  ASSERT_TRUE(file_system_.WriteFile("temp:/other/lib.oza", "LIB\n"));
  ASSERT_TRUE(file_system_.WriteFile("temp:/other/os.oz3m", ""));

  // A map file in the settings gives its folder.
  std::unique_ptr<OzzyHost> host =
      CreateHost({std::string(kMapFolder), "temp:/other/os.oz3m"});
  ASSERT_NE(host, nullptr);
  SourceFiles* const files = host->GetSourceFiles();
  EXPECT_THAT(files->GetLines("/build/kernel.oza"), ElementsAre("KERNEL"));
  EXPECT_THAT(files->GetLines("/build/lib.oza"), ElementsAre("LIB"));
}

TEST_F(OzzyHostDebuggerTest, SourceFilesReadAgainForANewMapAndAtPowerOn) {
  MakeTestImage(&file_system_, kImagePath);
  std::vector<gb::ParseError> errors;
  std::unique_ptr<AsmProgram> os = AssembleProgram(
      GetDefaultSyntax(), "temp:/main.oza", std::string(kOsSource), &errors);
  ASSERT_NE(os, nullptr) << (errors.empty() ? ""
                                            : errors.front().FormatMessage());
  WriteMap(kOsMapPath, os->GetMap());
  std::unique_ptr<OzzyHost> host = CreateHost();
  ASSERT_NE(host, nullptr);
  SourceFiles* const files = host->GetSourceFiles();

  // A new map reads its own files again, and no others.
  ASSERT_TRUE(file_system_.WriteFile("temp:/main.oza", "1\n"));
  ASSERT_TRUE(file_system_.WriteFile("temp:/other.oza", "1\n"));
  EXPECT_THAT(files->GetLines("temp:/main.oza"), ElementsAre("1"));
  EXPECT_THAT(files->GetLines("temp:/other.oza"), ElementsAre("1"));
  ASSERT_TRUE(file_system_.WriteFile("temp:/main.oza", "2\n"));
  ASSERT_TRUE(file_system_.WriteFile("temp:/other.oza", "2\n"));
  EXPECT_THAT(files->GetLines("temp:/main.oza"), ElementsAre("1"));
  ASSERT_TRUE(host->SetModuleMap("OZOS.SYS", kOsMapPath).ok());
  EXPECT_THAT(files->GetLines("temp:/main.oza"), ElementsAre("2"));
  EXPECT_THAT(files->GetLines("temp:/other.oza"), ElementsAre("1"));

  // Power on reads every file again.
  ASSERT_TRUE(file_system_.WriteFile("temp:/main.oza", "3\n"));
  ASSERT_TRUE(host->PowerOn().ok());
  EXPECT_THAT(files->GetLines("temp:/main.oza"), ElementsAre("3"));
  EXPECT_THAT(files->GetLines("temp:/other.oza"), ElementsAre("2"));
}

TEST_F(OzzyHostDebuggerTest, BootRomAndLoaderSourceWithoutAFileSystem) {
  absl::StatusOr<std::unique_ptr<OzzyHost>> host =
      OzzyHost::Create({}, gb::ContextBuilder().Build());
  ASSERT_TRUE(host.ok()) << host.status();
  SourceFiles* const files = (*host)->GetSourceFiles();
  const absl::Span<const std::string> boot_rom = files->GetLines(kBootRomFile);
  ASSERT_THAT(boot_rom, Not(IsEmpty()));
  EXPECT_TRUE(absl::StartsWith(GetBootRomSource(), boot_rom.front()));
  const std::vector<std::string> boot_rom_lines(boot_rom.begin(),
                                                boot_rom.end());
  EXPECT_THAT(files->GetLines(kDefaultLoaderFile), Not(IsEmpty()));
  EXPECT_THAT(files->GetLines("temp:/main.oza"), IsEmpty());

  // They are kept through power on, which reads every other file again.
  ASSERT_TRUE((*host)->PowerOn().ok());
  EXPECT_THAT(files->GetLines(kBootRomFile), ElementsAreArray(boot_rom_lines));
}

}  // namespace
}  // namespace oz3
