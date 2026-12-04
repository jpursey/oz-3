// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/debugger/debug_files.h"

#include <memory>
#include <string>
#include <vector>

#include "gb/file/file_system.h"
#include "gb/file/memory_file_protocol.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/program/program_map.h"
#include "oz3/program/program_map_file.h"

namespace oz3 {
namespace {

using ::testing::ElementsAre;
using ::testing::IsEmpty;

class DebugFilesTest : public ::testing::Test {
 protected:
  DebugFilesTest() {
    file_system_.Register(std::make_unique<gb::MemoryFileProtocol>());
  }

  // Writes a map file at `path` with one source file, `file`.
  void WriteMap(std::string_view path, std::string_view file) {
    absl::StatusOr<ProgramMap> map =
        ProgramMap::Create({std::string(file)}, {""}, {}, {}, {});
    ASSERT_TRUE(map.ok()) << map.status();
    ASSERT_TRUE(WriteProgramMapFile(file_system_, path, *map).ok());
  }

  // Returns the first source file of the map FindMap finds, or the error's
  // message.
  std::string Find(const std::vector<std::string>& places,
                   std::string_view module_name) {
    absl::StatusOr<ProgramMap> map = FindMap(file_system_, places, module_name);
    if (!map.ok()) {
      return std::string(map.status().message());
    }
    return map->GetFiles().empty() ? "" : map->GetFiles()[0];
  }

  gb::FileSystem file_system_;
};

//==============================================================================
// FindMap
//==============================================================================

TEST_F(DebugFilesTest, FindMapByFile) {
  ASSERT_TRUE(file_system_.CreateFolder("mem:/maps"));
  WriteMap("mem:/maps/ozos.oz3m", "ozos.oza");
  WriteMap("mem:/maps/other.oz3m", "other.oza");
  EXPECT_EQ(Find({"mem:/maps/other.oz3m", "mem:/maps/ozos.oz3m"}, "OZOS.SYS"),
            "ozos.oza");
  EXPECT_EQ(Find({"mem:/maps/ozos.oz3m"}, "ozos"), "ozos.oza");
  EXPECT_THAT(Find({"mem:/maps/other.oz3m"}, "OZOS.SYS"),
              ::testing::HasSubstr("No map"));
}

TEST_F(DebugFilesTest, FindMapByFolder) {
  ASSERT_TRUE(file_system_.CreateFolder("mem:/a"));
  ASSERT_TRUE(
      file_system_.CreateFolder("mem:/b/sub", gb::FolderMode::kRecursive));
  WriteMap("mem:/a/OZOS.OZ3M", "a.oza");
  WriteMap("mem:/b/ozos.oz3m", "b.oza");
  WriteMap("mem:/b/sub/prog.oz3m", "prog.oza");

  // The first place with a map wins, and folders aren't searched below.
  EXPECT_EQ(Find({"mem:/missing", "mem:/a", "mem:/b"}, "OZOS.SYS"), "a.oza");
  EXPECT_EQ(Find({"mem:/b", "mem:/a"}, "OZOS.SYS"), "b.oza");
  EXPECT_THAT(Find({"mem:/b"}, "PROG.SYS"), ::testing::HasSubstr("No map"));
  EXPECT_THAT(Find({}, "PROG.SYS"), ::testing::HasSubstr("No map"));
}

TEST_F(DebugFilesTest, FindMapThatDoesNotRead) {
  ASSERT_TRUE(file_system_.WriteFile("mem:/bad.oz3m", "not a map"));
  ASSERT_TRUE(file_system_.CreateFolder("mem:/maps"));
  WriteMap("mem:/maps/bad.oz3m", "bad.oza");
  const std::vector<std::string> places = {"mem:/", "mem:/maps"};
  absl::StatusOr<ProgramMap> map = FindMap(file_system_, places, "BAD.SYS");
  EXPECT_FALSE(map.ok());
  EXPECT_NE(map.status().code(), absl::StatusCode::kNotFound);
}

//==============================================================================
// SourceFiles
//==============================================================================

TEST_F(DebugFilesTest, LinesAtPath) {
  ASSERT_TRUE(file_system_.CreateFolder("mem:/src"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/src/main.oza",
                                     "MAIN: NOP\r\n  ; Comment\n\n  NOP\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/src/empty.oza", ""));
  ASSERT_TRUE(file_system_.WriteFile("mem:/src/last.oza", "NOP\n  NOP"));
  SourceFiles files(&file_system_, {});

  const std::vector<std::string>* lines = files.GetLines("mem:/src/main.oza");
  ASSERT_NE(lines, nullptr);
  EXPECT_THAT(*lines, ElementsAre("MAIN: NOP", "  ; Comment", "", "  NOP"));
  EXPECT_EQ(files.GetLines("mem:/src/main.oza"), lines);

  lines = files.GetLines("mem:/src/empty.oza");
  ASSERT_NE(lines, nullptr);
  EXPECT_THAT(*lines, IsEmpty());
  lines = files.GetLines("mem:/src/last.oza");
  ASSERT_NE(lines, nullptr);
  EXPECT_THAT(*lines, ElementsAre("NOP", "  NOP"));
  EXPECT_EQ(files.GetLines("mem:/src/missing.oza"), nullptr);
}

TEST_F(DebugFilesTest, LinesFoundByNameInFolders) {
  ASSERT_TRUE(file_system_.CreateFolder("mem:/a"));
  ASSERT_TRUE(file_system_.CreateFolder("mem:/b"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/a/LIB.OZA", "A\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/b/main.oza", "B\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/b/lib.oza", "B\n"));
  SourceFiles files(&file_system_, {"mem:/missing", "mem:/a", "mem:/b"});

  const std::vector<std::string>* lines =
      files.GetLines("C:/build/src/main.oza");
  ASSERT_NE(lines, nullptr);
  EXPECT_THAT(*lines, ElementsAre("B"));
  lines = files.GetLines("src/lib.oza");
  ASSERT_NE(lines, nullptr);
  EXPECT_THAT(*lines, ElementsAre("A"));
  EXPECT_EQ(files.GetLines("src/other.oza"), nullptr);
}

TEST_F(DebugFilesTest, ForgetFilesReadsThemAgain) {
  ASSERT_TRUE(file_system_.WriteFile("mem:/main.oza", "OLD\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/other.oza", "OTHER\n"));
  SourceFiles files(&file_system_, {});
  ASSERT_NE(files.GetLines("mem:/main.oza"), nullptr);
  ASSERT_NE(files.GetLines("mem:/other.oza"), nullptr);
  EXPECT_EQ(files.GetLines("mem:/new.oza"), nullptr);

  // What was read is kept, until the map that names it is forgotten.
  ASSERT_TRUE(file_system_.WriteFile("mem:/main.oza", "NEW\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/other.oza", "CHANGED\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/new.oza", "NEW\n"));
  EXPECT_THAT(*files.GetLines("mem:/main.oza"), ElementsAre("OLD"));
  EXPECT_EQ(files.GetLines("mem:/new.oza"), nullptr);

  absl::StatusOr<ProgramMap> map =
      ProgramMap::Create({"mem:/main.oza", "mem:/new.oza"}, {""}, {}, {}, {});
  ASSERT_TRUE(map.ok()) << map.status();
  files.ForgetFiles(*map);
  EXPECT_THAT(*files.GetLines("mem:/main.oza"), ElementsAre("NEW"));
  EXPECT_THAT(*files.GetLines("mem:/new.oza"), ElementsAre("NEW"));
  EXPECT_THAT(*files.GetLines("mem:/other.oza"), ElementsAre("OTHER"));
}

}  // namespace
}  // namespace oz3
