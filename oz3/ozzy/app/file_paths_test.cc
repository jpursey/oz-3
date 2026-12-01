// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/file_paths.h"

#include <memory>
#include <string>
#include <string_view>

#include "gb/file/file_system.h"
#include "gb/file/memory_file_protocol.h"
#include "gtest/gtest.h"

namespace oz3 {
namespace {

// A memory protocol whose current folder is always `folder`.
class CurrentFolderProtocol : public gb::MemoryFileProtocol {
 public:
  explicit CurrentFolderProtocol(std::string_view folder = "/work")
      : MemoryFileProtocol({kDefaultFlags, gb::FileProtocolFlag::kCurrentPath}),
        folder_(folder) {}

 protected:
  std::string DoGetCurrentPath(std::string_view protocol_name) override {
    return folder_;
  }

 private:
  const std::string folder_;
};

// Tests with "cur", which has a current folder and is the default protocol,
// and "mem", which has none.
class MakeAbsolutePathTest : public ::testing::Test {
 protected:
  MakeAbsolutePathTest() {
    file_system_.Register(std::make_unique<CurrentFolderProtocol>(), "cur");
    file_system_.Register(std::make_unique<gb::MemoryFileProtocol>(), "mem");
    file_system_.SetDefaultProtocol("cur");
  }

  gb::FileSystem file_system_;
};

TEST_F(MakeAbsolutePathTest, AbsolutePathIsNormalized) {
  EXPECT_EQ(MakeAbsolutePath(&file_system_, "/a/./b/../c.ozd"), "/a/c.ozd");
  EXPECT_EQ(MakeAbsolutePath(&file_system_, "mem:/a\\b.ozd"), "mem:/a/b.ozd");
}

TEST_F(MakeAbsolutePathTest, RelativePathIsFromItsProtocolsCurrentFolder) {
  EXPECT_EQ(MakeAbsolutePath(&file_system_, "cur:a.ozd"), "cur:/work/a.ozd");
  EXPECT_EQ(MakeAbsolutePath(&file_system_, "cur:../a.ozd"), "cur:/a.ozd");
}

TEST_F(MakeAbsolutePathTest, RelativePathWithNoProtocolIsTheDefaults) {
  EXPECT_EQ(MakeAbsolutePath(&file_system_, "disks/a.ozd"),
            "/work/disks/a.ozd");
}

TEST_F(MakeAbsolutePathTest, ProtocolWithNoCurrentFolderKeepsItRelative) {
  EXPECT_EQ(MakeAbsolutePath(&file_system_, "mem:disks/./a.ozd"),
            "mem:disks/a.ozd");
  EXPECT_EQ(MakeAbsolutePath(&file_system_, "none:a.ozd"), "none:a.ozd");
}

TEST_F(MakeAbsolutePathTest, CurrentFolderThatDoesntJoinKeepsItRelative) {
  // A current folder in another protocol can't be joined onto the path.
  file_system_.Register(std::make_unique<CurrentFolderProtocol>("zz:/work"),
                        "odd");
  EXPECT_EQ(MakeAbsolutePath(&file_system_, "odd:a.ozd"), "odd:a.ozd");
}

TEST_F(MakeAbsolutePathTest, EmptyPathIsEmpty) {
  EXPECT_EQ(MakeAbsolutePath(&file_system_, ""), "");
}

}  // namespace
}  // namespace oz3
