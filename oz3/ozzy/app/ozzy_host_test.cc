// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/ozzy_host.h"

#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "absl/time/time.h"
#include "gb/base/context.h"
#include "gb/base/context_builder.h"
#include "gb/file/file_protocol.h"
#include "gb/file/file_system.h"
#include "gb/file/memory_file_protocol.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/devices/power_control/power_control.h"
#include "oz3/disk/disk_dir_entry.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/machine/ozzy_settings.h"
#include "oz3/ozzy/machine/ozzy_testing.h"

namespace oz3 {
namespace {

using ::testing::ElementsAre;
using ::testing::HasSubstr;
using ::testing::IsEmpty;
using ::testing::Optional;

// The path of the image the drive tests give drive A:.
constexpr std::string_view kImagePath = "mem:/a.ozd";

// The path of a second image, which isn't in a drive at first.
constexpr std::string_view kOtherImagePath = "mem:/b.ozd";

// A memory protocol whose current folder is always /disks.
class CurrentFolderProtocol : public gb::MemoryFileProtocol {
 public:
  CurrentFolderProtocol()
      : MemoryFileProtocol(
            {kDefaultFlags, gb::FileProtocolFlag::kCurrentPath}) {}

 protected:
  std::string DoGetCurrentPath(std::string_view protocol_name) override {
    return "/disks";
  }
};

// Tests of a host, with a file system in memory as its host's, which outlives
// every host a test makes.
class OzzyHostTest : public ::testing::Test {
 protected:
  OzzyHostTest() {
    file_system_.Register(std::make_unique<gb::MemoryFileProtocol>());
  }

  // Returns a host for `settings` in `contract`, or null after failing the
  // test if it can't be created.
  static std::unique_ptr<OzzyHost> CreateHostIn(OzzySettings settings,
                                                OzzyHost::Contract contract) {
    absl::StatusOr<std::unique_ptr<OzzyHost>> host =
        OzzyHost::Create(std::move(settings), std::move(contract));
    EXPECT_TRUE(host.ok()) << host.status();
    return host.ok() ? *std::move(host) : nullptr;
  }

  // Returns a host for `settings`, whose context has `file_system_`, or null
  // after failing the test if it can't be created.
  std::unique_ptr<OzzyHost> CreateHost(OzzySettings settings = {}) {
    return CreateHostIn(
        std::move(settings),
        gb::ContextBuilder().SetPtr<gb::FileSystem>(&file_system_).Build());
  }

  // Returns a host that is on, with drive A: holding a formatted image, and
  // core 0 about to run kWriteLogProgram, or null after failing the test.
  std::unique_ptr<OzzyHost> CreateHostWritingTheLog() {
    MakeTestImage(&file_system_, kImagePath);
    OzzySettings settings;
    settings.drives = {{.image = std::string(kImagePath)}};
    std::unique_ptr<OzzyHost> host = CreateHost(std::move(settings));
    if (host == nullptr) {
      return nullptr;
    }
    const absl::Status status = host->PowerOn();
    EXPECT_TRUE(status.ok()) << status;
    if (!status.ok() || !LoadOnCore0(*host->GetOzzy(), kWriteLogProgram)) {
      return nullptr;
    }
    return host;
  }

  // Returns a host that is off, with `drive_count` empty drives, and formatted
  // images at kImagePath and kOtherImagePath, or null after failing the test.
  std::unique_ptr<OzzyHost> CreateHostWithEmptyDrives(int drive_count = 2) {
    MakeTestImage(&file_system_, kImagePath);
    MakeTestImage(&file_system_, kOtherImagePath);
    OzzySettings settings;
    settings.drives.resize(drive_count);
    return CreateHost(std::move(settings));
  }

  // Powers `host` on, which must be off, and runs kWriteLogProgram, then
  // powers it off and expects the image at kImagePath to hold the log.
  void ExpectPowerOnWritesTheLog(OzzyHost& host) {
    const absl::Status status = host.PowerOn();
    ASSERT_TRUE(status.ok()) << status;
    ASSERT_TRUE(LoadOnCore0(*host.GetOzzy(), kWriteLogProgram));
    RunTheLogProgram(host);
    host.PowerOff();
    ExpectTheLog();
  }

  // Expects the running drive A: of `host`, which must be on, to be empty.
  // This detaches any image it has.
  void ExpectRunningDriveAIsEmpty(OzzyHost& host) {
    EXPECT_EQ(host.GetOzzy()->GetDrive('A')->DetachImage(), nullptr);
  }

  // Runs `host`'s Ozzy until kWriteLogProgram halts, expecting it to succeed.
  void RunTheLogProgram(OzzyHost& host) {
    ASSERT_TRUE(RunUntilCore0Halts(*host.GetOzzy()));
    EXPECT_EQ(GetRegisters(*host.GetOzzy())[CpuCore::R5], 0);
  }

  // Expects the image to hold the log kWriteLogProgram writes.
  void ExpectTheLog() {
    std::optional<std::pair<DiskDirEntry, std::vector<uint16_t>>> file =
        ReadTestFile(&file_system_, kImagePath, "LOG");
    ASSERT_TRUE(file.has_value());
    EXPECT_THAT(file->second, ElementsAre(1, 2, 3, 4));
  }

  gb::FileSystem file_system_;
};

TEST_F(OzzyHostTest, InvalidContract) {
  EXPECT_EQ(OzzyHost::Create(OzzySettings(), static_cast<gb::Context*>(nullptr))
                .status()
                .code(),
            absl::StatusCode::kInvalidArgument);
}

TEST_F(OzzyHostTest, InvalidSettings) {
  OzzySettings settings;
  settings.drives.resize(kOzzyDriveCount + 1);
  const absl::StatusOr<std::unique_ptr<OzzyHost>> host = OzzyHost::Create(
      std::move(settings),
      gb::ContextBuilder().SetPtr<gb::FileSystem>(&file_system_).Build());
  ASSERT_FALSE(host.ok());
  EXPECT_THAT(host.status().message(), HasSubstr("drives"));
}

TEST_F(OzzyHostTest, PowerCallbackIsInTheContextWhileTheHostLives) {
  gb::Context context;
  std::unique_ptr<OzzyHost> host = CreateHostIn(OzzySettings(), &context);
  ASSERT_NE(host, nullptr);
  EXPECT_NE(context.GetPtr<PowerRequestCallback>(), nullptr);
  host.reset();
  EXPECT_EQ(context.GetPtr<PowerRequestCallback>(), nullptr);
}

TEST_F(OzzyHostTest, ReplacesAPowerCallbackInTheContext) {
  std::vector<PowerRequest> requests;
  gb::Context context = WithPowerCallback(gb::Context(), &requests);
  context.SetPtr<gb::FileSystem>(&file_system_);
  std::unique_ptr<OzzyHost> host = CreateHostIn(OzzySettings(), &context);
  ASSERT_NE(host, nullptr);
  ASSERT_TRUE(host->PowerOn().ok());
  ASSERT_TRUE(LoadOnCore0(*host->GetOzzy(), R"---(
      .STACK 0
      OUT.ID 0, 0FFFD0001h
      HALT
  )---"));
  EXPECT_THAT(host->Run(absl::Milliseconds(1)).power_request,
              Optional(PowerRequest{.command = PowerCommand::kShutDown,
                                    .exit_code = -3}));
  EXPECT_THAT(requests, IsEmpty());
}

TEST_F(OzzyHostTest, OffUntilPoweredOn) {
  std::unique_ptr<OzzyHost> host = CreateHost();
  ASSERT_NE(host, nullptr);
  EXPECT_FALSE(host->IsOn());
  EXPECT_EQ(host->GetOzzy(), nullptr);

  ASSERT_TRUE(host->PowerOn().ok());
  EXPECT_TRUE(host->IsOn());
  EXPECT_NE(host->GetOzzy(), nullptr);

  host->PowerOff();
  EXPECT_FALSE(host->IsOn());
  EXPECT_EQ(host->GetOzzy(), nullptr);
}

TEST_F(OzzyHostTest, PowerOnWhileOnKeepsTheOzzy) {
  std::unique_ptr<OzzyHost> host = CreateHost();
  ASSERT_NE(host, nullptr);
  ASSERT_TRUE(host->PowerOn().ok());
  Ozzy* const ozzy = host->GetOzzy();
  ASSERT_TRUE(host->PowerOn().ok());
  EXPECT_EQ(host->GetOzzy(), ozzy);
}

TEST_F(OzzyHostTest, PowerOffWhileOff) {
  std::unique_ptr<OzzyHost> host = CreateHost();
  ASSERT_NE(host, nullptr);
  host->PowerOff();
  EXPECT_FALSE(host->IsOn());
}

TEST_F(OzzyHostTest, CountsEachPowerAndDiskChange) {
  std::unique_ptr<OzzyHost> host = CreateHostWithEmptyDrives();
  ASSERT_NE(host, nullptr);
  EXPECT_EQ(host->GetPowerAndDiskChangeCount(), 0);

  // Each change counts, on or off.
  ASSERT_TRUE(host->InsertDisk(0, kImagePath).ok());
  EXPECT_EQ(host->GetPowerAndDiskChangeCount(), 1);
  ASSERT_TRUE(host->PowerOn().ok());
  EXPECT_EQ(host->GetPowerAndDiskChangeCount(), 2);
  ASSERT_TRUE(host->EjectDisk(0).ok());
  EXPECT_EQ(host->GetPowerAndDiskChangeCount(), 3);
  host->PowerOff();
  EXPECT_EQ(host->GetPowerAndDiskChangeCount(), 4);

  // What changes nothing doesn't count.
  host->PowerOff();
  EXPECT_FALSE(host->EjectDisk(0).ok());
  ASSERT_TRUE(host->InsertDisk(1, kOtherImagePath).ok());
  EXPECT_FALSE(host->InsertDisk(1, kImagePath).ok());
  ASSERT_TRUE(host->PowerOn().ok());
  ASSERT_TRUE(host->PowerOn().ok());
  host->Run(absl::Milliseconds(1));
  EXPECT_EQ(host->GetPowerAndDiskChangeCount(), 6);
}

TEST_F(OzzyHostTest, FailedPowerOnStaysOff) {
  OzzySettings settings;
  settings.drives = {{.image = "mem:/missing.ozd"}};
  std::unique_ptr<OzzyHost> host = CreateHost(std::move(settings));
  ASSERT_NE(host, nullptr);
  const absl::Status status = host->PowerOn();
  EXPECT_FALSE(status.ok());
  EXPECT_THAT(status.message(), HasSubstr("mem:/missing.ozd"));
  EXPECT_FALSE(host->IsOn());
  EXPECT_EQ(host->GetOzzy(), nullptr);
}

TEST_F(OzzyHostTest, PowerOnWithoutWhatTheOzzyNeeds) {
  // The default Ozzy has no drives, so this needs a drive's image.
  OzzySettings settings;
  settings.drives = {{.image = std::string(kImagePath)}};
  std::unique_ptr<OzzyHost> host =
      CreateHostIn(std::move(settings), gb::Context());
  ASSERT_NE(host, nullptr);
  EXPECT_FALSE(host->PowerOn().ok());
  EXPECT_FALSE(host->IsOn());
}

TEST_F(OzzyHostTest, RunReturnsTheCycles) {
  OzzySettings settings;
  settings.clock_hz = 1'000'000;
  std::unique_ptr<OzzyHost> host = CreateHost(std::move(settings));
  ASSERT_NE(host, nullptr);
  ASSERT_TRUE(host->PowerOn().ok());
  const OzzyHost::RunResult result = host->Run(absl::Milliseconds(2));
  EXPECT_EQ(result.cycles, 2'000);
  EXPECT_EQ(result.power_request, std::nullopt);
}

TEST_F(OzzyHostTest, RunReturnsAShutDown) {
  std::unique_ptr<OzzyHost> host = CreateHost();
  ASSERT_NE(host, nullptr);
  ASSERT_TRUE(host->PowerOn().ok());

  // The power port is port 0, with the command in word 0 and the exit code in
  // word 1.
  ASSERT_TRUE(LoadOnCore0(*host->GetOzzy(), R"---(
      .STACK 0
      OUT.ID 0, 0FFFD0001h
      HALT
  )---"));
  EXPECT_THAT(host->Run(absl::Milliseconds(1)).power_request,
              Optional(PowerRequest{.command = PowerCommand::kShutDown,
                                    .exit_code = -3}));

  // What the request does is up to the caller.
  EXPECT_TRUE(host->IsOn());
}

TEST_F(OzzyHostTest, RunReturnsARestart) {
  std::unique_ptr<OzzyHost> host = CreateHost();
  ASSERT_NE(host, nullptr);
  ASSERT_TRUE(host->PowerOn().ok());
  ASSERT_TRUE(LoadOnCore0(*host->GetOzzy(), R"---(
      .STACK 0
      OUT.ID 0, 2
      HALT
  )---"));
  EXPECT_THAT(host->Run(absl::Milliseconds(1)).power_request,
              Optional(PowerRequest{.command = PowerCommand::kRestart}));
}

TEST_F(OzzyHostTest, RunDropsRequestsFromOutsideIt) {
  std::unique_ptr<OzzyHost> host = CreateHost();
  ASSERT_NE(host, nullptr);
  ASSERT_TRUE(host->PowerOn().ok());
  ASSERT_TRUE(LoadOnCore0(*host->GetOzzy(), R"---(
      .STACK 0
      OUT.ID 0, 2
      HALT
  )---"));
  host->GetOzzy()->Run(absl::Milliseconds(1));
  EXPECT_EQ(host->Run(absl::Milliseconds(1)).power_request, std::nullopt);
}

TEST_F(OzzyHostTest, OnlyTheFirstRequestInARun) {
  std::unique_ptr<OzzyHost> host = CreateHost();
  ASSERT_NE(host, nullptr);
  ASSERT_TRUE(host->PowerOn().ok());
  ASSERT_TRUE(LoadOnCore0(*host->GetOzzy(), R"---(
      .STACK 0
      OUT.ID 0, 2
      OUT.ID 0, 0FFFD0001h
      HALT
  )---"));
  EXPECT_THAT(host->Run(absl::Milliseconds(1)).power_request,
              Optional(PowerRequest{.command = PowerCommand::kRestart}));

  // Each run starts with no request.
  EXPECT_EQ(host->Run(absl::Milliseconds(1)).power_request, std::nullopt);
}

TEST_F(OzzyHostTest, PowerOffCommitsTheDrives) {
  std::unique_ptr<OzzyHost> host = CreateHostWritingTheLog();
  ASSERT_NE(host, nullptr);
  RunTheLogProgram(*host);
  host->PowerOff();
  ExpectTheLog();
}

TEST_F(OzzyHostTest, DestroyingTheHostWhileOnCommitsTheDrives) {
  std::unique_ptr<OzzyHost> host = CreateHostWritingTheLog();
  ASSERT_NE(host, nullptr);
  RunTheLogProgram(*host);
  host.reset();
  ExpectTheLog();
}

TEST_F(OzzyHostTest, PowerOnAfterPowerOffStartsAgain) {
  std::unique_ptr<OzzyHost> host = CreateHostWritingTheLog();
  ASSERT_NE(host, nullptr);
  RunTheLogProgram(*host);
  host->PowerOff();
  ASSERT_TRUE(host->PowerOn().ok());

  // Core 0 is about to run the boot ROM, with none of the program's registers.
  EXPECT_FALSE(IsHalted(*host->GetOzzy()));
  EXPECT_EQ(GetRegisters(*host->GetOzzy())[CpuCore::R6], 0);
}

//------------------------------------------------------------------------------
// Disks
//------------------------------------------------------------------------------

TEST_F(OzzyHostTest, TheSettingsImagesAreTheDisks) {
  OzzySettings settings;
  settings.drives = {{.image = std::string(kImagePath)}, {}};
  std::unique_ptr<OzzyHost> host = CreateHost(std::move(settings));
  ASSERT_NE(host, nullptr);
  EXPECT_EQ(host->GetDriveCount(), 2);
  EXPECT_EQ(host->GetDiskImage(0), kImagePath);
  EXPECT_EQ(host->GetDiskImage(1), "");

  // Drives the Ozzy doesn't have are empty.
  EXPECT_EQ(host->GetDiskImage(2), "");
  EXPECT_EQ(host->GetDiskImage(-1), "");
}

TEST_F(OzzyHostTest, NoDrives) {
  std::unique_ptr<OzzyHost> host = CreateHost();
  ASSERT_NE(host, nullptr);
  EXPECT_EQ(host->GetDriveCount(), 0);
  EXPECT_EQ(host->GetDiskImage(0), "");
}

TEST_F(OzzyHostTest, InsertWhileOffIsInTheDriveAtPowerOn) {
  std::unique_ptr<OzzyHost> host = CreateHostWithEmptyDrives();
  ASSERT_NE(host, nullptr);
  const absl::Status status = host->InsertDisk(0, kImagePath);
  ASSERT_TRUE(status.ok()) << status;
  EXPECT_EQ(host->GetDiskImage(0), kImagePath);
  EXPECT_FALSE(host->IsOn());

  ExpectPowerOnWritesTheLog(*host);
}

TEST_F(OzzyHostTest, InsertWhileOnIsInTheRunningDrive) {
  std::unique_ptr<OzzyHost> host = CreateHostWithEmptyDrives();
  ASSERT_NE(host, nullptr);
  ASSERT_TRUE(host->PowerOn().ok());
  ASSERT_TRUE(LoadOnCore0(*host->GetOzzy(), kWriteLogProgram));
  const absl::Status status = host->InsertDisk(0, kImagePath);
  ASSERT_TRUE(status.ok()) << status;
  EXPECT_EQ(host->GetDiskImage(0), kImagePath);

  RunTheLogProgram(*host);
  host->PowerOff();
  ExpectTheLog();
}

TEST_F(OzzyHostTest, InsertWhileOnIsInTheDriveAfterARestart) {
  std::unique_ptr<OzzyHost> host = CreateHostWithEmptyDrives();
  ASSERT_NE(host, nullptr);
  ASSERT_TRUE(host->PowerOn().ok());
  const absl::Status status = host->InsertDisk(0, kImagePath);
  ASSERT_TRUE(status.ok()) << status;
  host->PowerOff();
  EXPECT_EQ(host->GetDiskImage(0), kImagePath);

  ExpectPowerOnWritesTheLog(*host);
}

TEST_F(OzzyHostTest, EjectWhileOnDiscardsWhatWasntCommitted) {
  std::unique_ptr<OzzyHost> host = CreateHostWritingTheLog();
  ASSERT_NE(host, nullptr);
  RunTheLogProgram(*host);
  const absl::Status status = host->EjectDisk(0);
  ASSERT_TRUE(status.ok()) << status;
  EXPECT_EQ(host->GetDiskImage(0), "");

  // The running drive is empty, and stays so after a restart.
  ExpectRunningDriveAIsEmpty(*host);
  host->PowerOff();
  ASSERT_TRUE(host->PowerOn().ok());
  ExpectRunningDriveAIsEmpty(*host);
  host->PowerOff();

  // The words written to the log were never committed.
  std::optional<std::pair<DiskDirEntry, std::vector<uint16_t>>> file =
      ReadTestFile(&file_system_, kImagePath, "LOG");
  ASSERT_TRUE(file.has_value());
  EXPECT_THAT(file->second, IsEmpty());
}

TEST_F(OzzyHostTest, EjectWhileOffEmptiesTheDriveAtPowerOn) {
  OzzySettings settings;
  settings.drives = {{.image = std::string(kImagePath)}};
  MakeTestImage(&file_system_, kImagePath);
  std::unique_ptr<OzzyHost> host = CreateHost(std::move(settings));
  ASSERT_NE(host, nullptr);
  const absl::Status status = host->EjectDisk(0);
  ASSERT_TRUE(status.ok()) << status;
  EXPECT_EQ(host->GetDiskImage(0), "");
  ASSERT_TRUE(host->PowerOn().ok());
  ExpectRunningDriveAIsEmpty(*host);
}

TEST_F(OzzyHostTest, InsertAfterEject) {
  std::unique_ptr<OzzyHost> host = CreateHostWithEmptyDrives();
  ASSERT_NE(host, nullptr);
  ASSERT_TRUE(host->PowerOn().ok());
  ASSERT_TRUE(host->InsertDisk(0, kOtherImagePath).ok());
  ASSERT_TRUE(host->EjectDisk(0).ok());
  ASSERT_TRUE(host->InsertDisk(0, kImagePath).ok());
  EXPECT_EQ(host->GetDiskImage(0), kImagePath);
  host->PowerOff();

  ExpectPowerOnWritesTheLog(*host);
}

TEST_F(OzzyHostTest, InsertIntoADriveTheOzzyDoesntHave) {
  std::unique_ptr<OzzyHost> host = CreateHostWithEmptyDrives(1);
  ASSERT_NE(host, nullptr);
  absl::Status status = host->InsertDisk(1, kImagePath);
  EXPECT_EQ(status.code(), absl::StatusCode::kNotFound);
  EXPECT_EQ(status.message(), "The Ozzy has no drive B:.");
  status = host->InsertDisk(-1, kImagePath);
  EXPECT_EQ(status.code(), absl::StatusCode::kNotFound);
  EXPECT_EQ(host->GetDiskImage(0), "");
  EXPECT_EQ(host->GetDiskImage(1), "");
}

TEST_F(OzzyHostTest, InsertIntoADriveWithADisk) {
  std::unique_ptr<OzzyHost> host = CreateHostWithEmptyDrives();
  ASSERT_NE(host, nullptr);
  ASSERT_TRUE(host->InsertDisk(0, kImagePath).ok());
  const absl::Status status = host->InsertDisk(0, kOtherImagePath);
  EXPECT_EQ(status.code(), absl::StatusCode::kFailedPrecondition);
  EXPECT_EQ(status.message(), "A: has mem:/a.ozd; eject it first.");
  EXPECT_EQ(host->GetDiskImage(0), kImagePath);
}

TEST_F(OzzyHostTest, InsertAnImageInAnotherDrive) {
  std::unique_ptr<OzzyHost> host = CreateHostWithEmptyDrives();
  ASSERT_NE(host, nullptr);
  ASSERT_TRUE(host->InsertDisk(0, kImagePath).ok());

  // The paths are compared once normalized.
  const absl::Status status = host->InsertDisk(1, "mem:/x/../a.ozd");
  EXPECT_EQ(status.code(), absl::StatusCode::kFailedPrecondition);
  EXPECT_EQ(status.message(), "mem:/a.ozd is in A:.");
  EXPECT_EQ(host->GetDiskImage(1), "");
}

TEST_F(OzzyHostTest, InsertAnImageInAnotherDriveFromTheSettings) {
  // The settings' images may not be normalized.
  OzzySettings settings;
  settings.drives = {{.image = "mem:/x/../a.ozd"}, {}};
  std::unique_ptr<OzzyHost> host = CreateHost(std::move(settings));
  ASSERT_NE(host, nullptr);
  MakeTestImage(&file_system_, kImagePath);
  const absl::Status status = host->InsertDisk(1, kImagePath);
  EXPECT_EQ(status.code(), absl::StatusCode::kFailedPrecondition);
  EXPECT_EQ(status.message(), "mem:/a.ozd is in A:.");
  EXPECT_EQ(host->GetDiskImage(1), "");
}

TEST_F(OzzyHostTest, InsertAnImageInAnotherDriveByARelativePath) {
  // A config read from a relative path gives relative images.
  file_system_.Register(std::make_unique<CurrentFolderProtocol>(), "cur");
  ASSERT_TRUE(file_system_.SetDefaultProtocol("cur"));
  ASSERT_TRUE(file_system_.CreateFolder("cur:/disks"));
  MakeTestImage(&file_system_, "cur:/disks/a.ozd");
  OzzySettings settings;
  settings.drives = {{.image = "a.ozd"}, {}, {}};
  std::unique_ptr<OzzyHost> host = CreateHost(std::move(settings));
  ASSERT_NE(host, nullptr);
  absl::Status status = host->InsertDisk(1, "/disks/a.ozd");
  EXPECT_EQ(status.code(), absl::StatusCode::kFailedPrecondition);
  EXPECT_EQ(status.message(), "/disks/a.ozd is in A:.");

  // A path with the default protocol named is the same.
  status = host->InsertDisk(2, "cur:/disks/a.ozd");
  EXPECT_EQ(status.code(), absl::StatusCode::kFailedPrecondition);
  EXPECT_EQ(host->GetDiskImage(1), "");
  EXPECT_EQ(host->GetDiskImage(2), "");
}

TEST_F(OzzyHostTest, InsertAnImageThatDoesntExist) {
  std::unique_ptr<OzzyHost> host = CreateHostWithEmptyDrives();
  ASSERT_NE(host, nullptr);
  ASSERT_TRUE(host->PowerOn().ok());
  const absl::Status status = host->InsertDisk(0, "mem:/missing.ozd");
  EXPECT_EQ(status.code(), absl::StatusCode::kNotFound);
  EXPECT_THAT(status.message(), HasSubstr("mem:/missing.ozd"));
  EXPECT_EQ(host->GetDiskImage(0), "");
  ExpectRunningDriveAIsEmpty(*host);
}

TEST_F(OzzyHostTest, InsertAFileThatIsntADiskImage) {
  std::unique_ptr<OzzyHost> host = CreateHostWithEmptyDrives();
  ASSERT_NE(host, nullptr);
  ASSERT_TRUE(file_system_.WriteFile("mem:/text.ozd", "Not a disk image"));
  const absl::Status status = host->InsertDisk(0, "mem:/text.ozd");
  EXPECT_EQ(status.code(), absl::StatusCode::kInvalidArgument);
  EXPECT_THAT(status.message(), HasSubstr("isn't a disk image"));
  EXPECT_EQ(host->GetDiskImage(0), "");
}

TEST_F(OzzyHostTest, InsertSomethingThatIsntAPath) {
  std::unique_ptr<OzzyHost> host = CreateHostWithEmptyDrives();
  ASSERT_NE(host, nullptr);
  const absl::Status status = host->InsertDisk(0, "");
  EXPECT_EQ(status.code(), absl::StatusCode::kInvalidArgument);
  EXPECT_EQ(status.message(), "\"\" isn't a path.");
  EXPECT_EQ(host->GetDiskImage(0), "");
}

TEST_F(OzzyHostTest, InsertWithoutAFileSystem) {
  OzzySettings settings;
  settings.drives.resize(1);
  std::unique_ptr<OzzyHost> host =
      CreateHostIn(std::move(settings), gb::Context());
  ASSERT_NE(host, nullptr);
  const absl::Status status = host->InsertDisk(0, kImagePath);
  EXPECT_EQ(status.code(), absl::StatusCode::kFailedPrecondition);
  EXPECT_EQ(host->GetDiskImage(0), "");
}

TEST_F(OzzyHostTest, EjectFromADriveTheOzzyDoesntHave) {
  std::unique_ptr<OzzyHost> host = CreateHostWithEmptyDrives(1);
  ASSERT_NE(host, nullptr);
  const absl::Status status = host->EjectDisk(1);
  EXPECT_EQ(status.code(), absl::StatusCode::kNotFound);
  EXPECT_EQ(status.message(), "The Ozzy has no drive B:.");
}

TEST_F(OzzyHostTest, EjectAnEmptyDrive) {
  std::unique_ptr<OzzyHost> host = CreateHostWithEmptyDrives();
  ASSERT_NE(host, nullptr);
  const absl::Status status = host->EjectDisk(1);
  EXPECT_EQ(status.code(), absl::StatusCode::kFailedPrecondition);
  EXPECT_EQ(status.message(), "B: is empty.");
}

TEST_F(OzzyHostTest, InsertKeepsARelativePath) {
  file_system_.Register(std::make_unique<CurrentFolderProtocol>(), "cur");
  ASSERT_TRUE(file_system_.CreateFolder("cur:/disks"));
  ASSERT_TRUE(file_system_.SetDefaultProtocol("cur"));
  MakeTestImage(&file_system_, "cur:/disks/a.ozd");
  MakeTestImage(&file_system_, "cur:/b.ozd");
  OzzySettings settings;
  settings.drives.resize(2);
  std::unique_ptr<OzzyHost> host = CreateHost(std::move(settings));
  ASSERT_NE(host, nullptr);
  absl::Status status = host->InsertDisk(0, "a.ozd");
  ASSERT_TRUE(status.ok()) << status;
  EXPECT_EQ(host->GetDiskImage(0), "a.ozd");

  // It is normalized, which keeps a leading "..".
  status = host->InsertDisk(1, "cur:./x/../../b.ozd");
  ASSERT_TRUE(status.ok()) << status;
  EXPECT_EQ(host->GetDiskImage(1), "cur:../b.ozd");
}

TEST_F(OzzyHostTest, InsertAnImageInAnotherDriveThroughAFolderProtocol) {
  ASSERT_TRUE(file_system_.CreateFolder("mem:/disks"));
  ASSERT_TRUE(file_system_.Register("mem:/disks", "disks"));
  MakeTestImage(&file_system_, "mem:/disks/a.ozd");
  std::unique_ptr<OzzyHost> host = CreateHostWithEmptyDrives();
  ASSERT_NE(host, nullptr);
  ASSERT_TRUE(host->InsertDisk(0, "disks:/a.ozd").ok());
  const absl::Status status = host->InsertDisk(1, "mem:/disks/a.ozd");
  EXPECT_EQ(status.code(), absl::StatusCode::kFailedPrecondition);
  EXPECT_EQ(status.message(), "mem:/disks/a.ozd is in A:.");
  EXPECT_EQ(host->GetDiskImage(0), "disks:/a.ozd");
  EXPECT_EQ(host->GetDiskImage(1), "");
}

TEST_F(OzzyHostTest, InsertARelativePathWithNoCurrentFolderFails) {
  // The memory protocol has no current folder, so a relative path in it
  // doesn't open.
  std::unique_ptr<OzzyHost> host = CreateHostWithEmptyDrives();
  ASSERT_NE(host, nullptr);
  const absl::Status status = host->InsertDisk(0, "mem:a.ozd");
  EXPECT_EQ(status.code(), absl::StatusCode::kNotFound);
  EXPECT_THAT(status.message(), HasSubstr("mem:a.ozd"));
  EXPECT_EQ(host->GetDiskImage(0), "");
}

}  // namespace
}  // namespace oz3
