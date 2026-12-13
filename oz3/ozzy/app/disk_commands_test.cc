// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/disk_commands.h"

#include <memory>
#include <string>
#include <string_view>
#include <utility>

#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "gb/base/context_builder.h"
#include "gb/file/file_system.h"
#include "gb/file/memory_file_protocol.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/ozzy/app/ozzy_host.h"
#include "oz3/ozzy/machine/ozzy_settings.h"
#include "oz3/ozzy/machine/ozzy_testing.h"
#include "oz3/ozzy/ui/command_registry.h"

namespace oz3 {
namespace {

using ::testing::ElementsAre;
using ::testing::HasSubstr;
using ::testing::IsEmpty;

// The images the tests make, neither in a drive at first.
constexpr std::string_view kImagePath = "mem:/a.ozd";
constexpr std::string_view kOtherImagePath = "mem:/b.ozd";

// Tests of the disk commands on a host with empty drives, in a registry of
// their own.
class DiskCommandsTest : public ::testing::Test {
 protected:
  DiskCommandsTest() {
    file_system_.Register(std::make_unique<gb::MemoryFileProtocol>());
    MakeTestImage(&file_system_, kImagePath);
    MakeTestImage(&file_system_, kOtherImagePath);
  }

  // Creates the host with `drive_count` empty drives, and the commands on it.
  void CreateCommands(int drive_count = 2) {
    OzzySettings settings;
    settings.drives.resize(drive_count);
    absl::StatusOr<std::unique_ptr<OzzyHost>> host = OzzyHost::Create(
        std::move(settings),
        gb::ContextBuilder().SetPtr<gb::FileSystem>(&file_system_).Build());
    ASSERT_TRUE(host.ok()) << host.status();
    host_ = *std::move(host);
    disk_commands_ = std::make_unique<DiskCommands>(host_.get(), &commands_);
  }

  // Runs `line`, expecting it to succeed, and returns what it said.
  std::string Run(std::string_view line) {
    absl::StatusOr<std::string> result = commands_.Run(line);
    EXPECT_TRUE(result.ok()) << line << ": " << result.status();
    return result.ok() ? *std::move(result) : std::string();
  }

  // Runs `line`, expecting it to fail, and returns its error's message.
  std::string RunError(std::string_view line) {
    absl::StatusOr<std::string> result = commands_.Run(line);
    EXPECT_FALSE(result.ok()) << line;
    return std::string(result.status().message());
  }

  gb::FileSystem file_system_;
  CommandRegistry commands_;
  std::unique_ptr<OzzyHost> host_;
  std::unique_ptr<DiskCommands> disk_commands_;
};

TEST_F(DiskCommandsTest, DrivesListsEachDrive) {
  CreateCommands();
  EXPECT_EQ(Run("drives"), "A: empty\nB: empty");
}

TEST_F(DiskCommandsTest, DrivesWithNoDrives) {
  CreateCommands(/*drive_count=*/0);
  EXPECT_EQ(Run("drives"), "The Ozzy has no drives.");
}

TEST_F(DiskCommandsTest, InsertAndEject) {
  CreateCommands();
  EXPECT_EQ(Run(R"(insert b: "mem:/b.ozd")"), "B: has mem:/b.ozd.");
  EXPECT_EQ(host_->GetDiskImage(1), "mem:/b.ozd");
  EXPECT_EQ(Run(R"(insert A "mem:/a.ozd")"), "A: has mem:/a.ozd.");
  EXPECT_EQ(Run("drives"), "A: mem:/a.ozd\nB: mem:/b.ozd");
  EXPECT_EQ(Run("eject a"), "Ejected mem:/a.ozd from A:.");
  EXPECT_THAT(host_->GetDiskImage(0), IsEmpty());
  EXPECT_EQ(Run("drives"), "A: empty\nB: mem:/b.ozd");
}

TEST_F(DiskCommandsTest, InsertAndEjectCompleteTheirDrive) {
  CreateCommands();
  EXPECT_THAT(commands_.Complete("insert ").words, ElementsAre("A:", "B:"));
  EXPECT_THAT(commands_.Complete("insert b").words, ElementsAre("B:"));
  EXPECT_THAT(commands_.Complete("eject ").words, ElementsAre("A:", "B:"));
  EXPECT_THAT(commands_.Complete("eject a:").words, ElementsAre("A:"));

  // Nothing completes after the drive.
  EXPECT_THAT(commands_.Complete(R"(insert a: ")").words, IsEmpty());
  EXPECT_THAT(commands_.Complete("eject a: ").words, IsEmpty());
}

TEST_F(DiskCommandsTest, InsertAndEjectWhileOn) {
  CreateCommands();
  ASSERT_TRUE(host_->PowerOn().ok());
  EXPECT_EQ(Run(R"(insert a "mem:/a.ozd")"), "A: has mem:/a.ozd.");
  EXPECT_EQ(Run("eject a"), "Ejected mem:/a.ozd from A:.");
  host_->PowerOff();
}

TEST_F(DiskCommandsTest, Errors) {
  CreateCommands();
  ASSERT_EQ(Run(R"(insert a "mem:/a.ozd")"), "A: has mem:/a.ozd.");
  EXPECT_EQ(RunError(R"(insert a "mem:/b.ozd")"),
            "A: has mem:/a.ozd; eject it first.");
  EXPECT_EQ(RunError(R"(insert b "mem:/a.ozd")"), "mem:/a.ozd is in A:.");
  EXPECT_THAT(RunError(R"(insert b "mem:/missing.ozd")"),
              HasSubstr("missing.ozd"));
  EXPECT_EQ(RunError(R"(insert c "mem:/b.ozd")"), "The Ozzy has no drive C:.");
  EXPECT_EQ(RunError("eject b"), "B: is empty.");
  EXPECT_EQ(RunError("eject z"), "The Ozzy has no drive Z:.");
  EXPECT_EQ(RunError("eject a1"), "\"a1\" isn't a drive.");
}

TEST_F(DiskCommandsTest, UnregisteredWhenDestroyed) {
  CreateCommands();
  disk_commands_.reset();
  for (const std::string_view line :
       {"drives", R"(insert a "mem:/a.ozd")", "eject a"}) {
    EXPECT_EQ(commands_.Run(line).status().code(),
              absl::StatusCode::kInvalidArgument)
        << line;
  }
}

}  // namespace
}  // namespace oz3
