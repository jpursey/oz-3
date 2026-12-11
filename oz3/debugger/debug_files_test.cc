// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/debugger/debug_files.h"

#include <cstdint>
#include <memory>
#include <string>
#include <utility>
#include <vector>

#include "absl/status/statusor.h"
#include "absl/strings/str_cat.h"
#include "absl/types/span.h"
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

  // Returns a map whose source files are `files`.
  static ProgramMap MakeMap(std::vector<std::string> files) {
    absl::StatusOr<ProgramMap> map =
        ProgramMap::Create(std::move(files), {""}, {}, {}, {});
    EXPECT_TRUE(map.ok()) << map.status();
    return map.value_or(ProgramMap());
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
                                     "MAIN: NOP\r\n  ; Comment\r\r  NOP\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/src/empty.oza", ""));
  ASSERT_TRUE(file_system_.WriteFile("mem:/src/last.oza", "NOP\n  NOP"));
  SourceFiles files(&file_system_, {});

  absl::Span<const std::string> lines = files.GetLines("mem:/src/main.oza");
  EXPECT_THAT(lines, ElementsAre("MAIN: NOP", "  ; Comment", "", "  NOP"));
  EXPECT_EQ(files.GetLines("mem:/src/main.oza").data(), lines.data());

  EXPECT_THAT(files.GetLines("mem:/src/empty.oza"), IsEmpty());
  EXPECT_THAT(files.GetLines("mem:/src/last.oza"), ElementsAre("NOP", "  NOP"));
  EXPECT_THAT(files.GetLines("mem:/src/missing.oza"), IsEmpty());

  // Reading more files doesn't move the lines already read.
  for (int i = 0; i < 100; ++i) {
    files.GetLines(absl::StrCat("mem:/src/missing", i, ".oza"));
  }
  EXPECT_EQ(files.GetLines("mem:/src/main.oza").data(), lines.data());
  EXPECT_THAT(lines, ElementsAre("MAIN: NOP", "  ; Comment", "", "  NOP"));
}

TEST_F(DebugFilesTest, LinesFoundByNameInFolders) {
  ASSERT_TRUE(file_system_.CreateFolder("mem:/a"));
  ASSERT_TRUE(file_system_.CreateFolder("mem:/b"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/a/LIB.OZA", "A\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/b/main.oza", "B\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/b/lib.oza", "B\n"));
  SourceFiles files(&file_system_, {"mem:/missing", "mem:/a", "mem:/b"});

  EXPECT_THAT(files.GetLines("C:/build/src/main.oza"), ElementsAre("B"));
  EXPECT_THAT(files.GetLines("src/lib.oza"), ElementsAre("A"));
  EXPECT_THAT(files.GetLines("src/other.oza"), IsEmpty());
}

TEST_F(DebugFilesTest, LinesFoundAtRelativePathInFolders) {
  ASSERT_TRUE(
      file_system_.CreateFolder("mem:/a/lib", gb::FolderMode::kRecursive));
  ASSERT_TRUE(
      file_system_.CreateFolder("mem:/b/lib", gb::FolderMode::kRecursive));
  ASSERT_TRUE(file_system_.WriteFile("mem:/a/lib/io.oza", "A\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/b/lib/io.oza", "B\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/b/lib/text.oza", "B\n"));
  SourceFiles files(&file_system_, {"mem:/missing", "mem:/a", "mem:/b"});

  EXPECT_THAT(files.GetLines("lib/io.oza"), ElementsAre("A"));
  EXPECT_THAT(files.GetLines("lib/text.oza"), ElementsAre("B"));
  EXPECT_THAT(files.GetLines("other/io.oza"), IsEmpty());
}

TEST_F(DebugFilesTest, RelativePathInLaterFolderBeatsNameInEarlierFolder) {
  ASSERT_TRUE(file_system_.CreateFolder("mem:/a"));
  ASSERT_TRUE(
      file_system_.CreateFolder("mem:/b/lib", gb::FolderMode::kRecursive));
  ASSERT_TRUE(file_system_.WriteFile("mem:/a/io.oza", "A\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/b/lib/io.oza", "B\n"));
  SourceFiles files(&file_system_, {"mem:/a", "mem:/b"});

  EXPECT_THAT(files.GetLines("lib/io.oza"), ElementsAre("B"));
}

TEST_F(DebugFilesTest, AbsolutePathIsNotJoinedToFolders) {
  ASSERT_TRUE(
      file_system_.CreateFolder("mem:/a/src", gb::FolderMode::kRecursive));
  ASSERT_TRUE(file_system_.CreateFolder("mem:/b"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/a/src/io.oza", "A\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/b/io.oza", "B\n"));
  SourceFiles files(&file_system_, {"mem:/a", "mem:/b"});

  // Joined to "mem:/a", "/src/io.oza" would read "mem:/a/src/io.oza".
  EXPECT_THAT(files.GetLines("/src/io.oza"), ElementsAre("B"));
}

TEST_F(DebugFilesTest, PathAsGivenBeatsFolders) {
  ASSERT_TRUE(file_system_.CreateFolder("mem:/b"));
  ASSERT_TRUE(file_system_.CreateFolder("mem:/lib"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/b/io.oza", "B\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/lib/io.oza", "MAIN\n"));
  SourceFiles files(&file_system_, {"mem:/b"});

  // The in-memory file system has no current folder, so only an absolute path
  // reads as given here.
  EXPECT_THAT(files.GetLines("mem:/lib/io.oza"), ElementsAre("MAIN"));
}

TEST_F(DebugFilesTest, EmptyFolderIsTheCurrentFolder) {
  ASSERT_TRUE(file_system_.CreateFolder("mem:/run"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/run/io.oza", "IO\n"));

  // A folder protocol's current folder is its root, so the default protocol,
  // "run:", runs in "mem:/run".
  ASSERT_TRUE(file_system_.Register("mem:/run", "run"));
  ASSERT_TRUE(file_system_.SetDefaultProtocol("run"));
  SourceFiles files(&file_system_, {"mem:/missing", ""});

  EXPECT_THAT(files.GetLines("C:/build/lib/io.oza"), ElementsAre("IO"));
}

TEST_F(DebugFilesTest, ForgetFilesReadsThemAgain) {
  ASSERT_TRUE(file_system_.WriteFile("mem:/main.oza", "OLD\n"));
  SourceFiles files(&file_system_, {});
  EXPECT_THAT(files.GetLines("mem:/main.oza"), ElementsAre("OLD"));
  EXPECT_THAT(files.GetLines("mem:/new.oza"), IsEmpty());

  // What was read is kept, until every file is forgotten.
  ASSERT_TRUE(file_system_.WriteFile("mem:/main.oza", "NEW\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/new.oza", "NEW\n"));
  EXPECT_THAT(files.GetLines("mem:/main.oza"), ElementsAre("OLD"));
  EXPECT_THAT(files.GetLines("mem:/new.oza"), IsEmpty());

  files.ForgetFiles();
  EXPECT_THAT(files.GetLines("mem:/main.oza"), ElementsAre("NEW"));
  EXPECT_THAT(files.GetLines("mem:/new.oza"), ElementsAre("NEW"));
}

TEST_F(DebugFilesTest, ForgetFilesOfAMapReadsOnlyThemAgain) {
  ASSERT_TRUE(file_system_.WriteFile("mem:/main.oza", "OLD\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/other.oza", "OLD\n"));
  SourceFiles files(&file_system_, {});
  EXPECT_THAT(files.GetLines("mem:/main.oza"), ElementsAre("OLD"));
  EXPECT_THAT(files.GetLines("mem:/other.oza"), ElementsAre("OLD"));
  EXPECT_THAT(files.GetLines("mem:/new.oza"), IsEmpty());
  ASSERT_TRUE(file_system_.WriteFile("mem:/main.oza", "NEW\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/other.oza", "NEW\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/new.oza", "NEW\n"));

  // The files the map names are read again, and the others kept. A map that
  // names only files not read changes nothing.
  const int64_t stamp = files.GetStamp();
  files.ForgetFiles(MakeMap({"mem:/unread.oza"}));
  EXPECT_EQ(files.GetStamp(), stamp);
  files.ForgetFiles(MakeMap({"mem:/main.oza", "mem:/new.oza"}));
  EXPECT_NE(files.GetStamp(), stamp);
  EXPECT_THAT(files.GetLines("mem:/main.oza"), ElementsAre("NEW"));
  EXPECT_THAT(files.GetLines("mem:/new.oza"), ElementsAre("NEW"));
  EXPECT_THAT(files.GetLines("mem:/other.oza"), ElementsAre("OLD"));

  // A file is forgotten by its name, in any case, as another map may name it
  // by another path.
  ASSERT_TRUE(file_system_.WriteFile("mem:/main.oza", "NEWER\n"));
  files.ForgetFiles(MakeMap({"build/MAIN.OZA"}));
  EXPECT_THAT(files.GetLines("mem:/main.oza"), ElementsAre("NEWER"));
  EXPECT_THAT(files.GetLines("mem:/other.oza"), ElementsAre("OLD"));
}

TEST_F(DebugFilesTest, StampChangesWhenLinesMayBeInvalid) {
  ASSERT_TRUE(file_system_.WriteFile("mem:/main.oza", "MAIN\n"));
  SourceFiles files(&file_system_, {});
  const int64_t first = files.GetStamp();

  // Forgetting files with none read, and reading one, change nothing.
  files.ForgetFiles();
  files.GetLines("mem:/main.oza");
  EXPECT_EQ(files.GetStamp(), first);
  files.ForgetFiles();
  const int64_t forgotten = files.GetStamp();
  EXPECT_NE(forgotten, first);
  files.AddFile("<main.oza>", "MAIN\n");
  EXPECT_NE(files.GetStamp(), forgotten);
}

TEST_F(DebugFilesTest, AddedFileLines) {
  // An added file's lines are split as a file's that is read are.
  ASSERT_TRUE(file_system_.WriteFile("mem:/main.oza", "FILE\n"));
  SourceFiles files(&file_system_, {});
  files.AddFile("<main.oza>", "MAIN: NOP\r\n  ; Comment\r\r  NOP\n");
  files.AddFile("<last.oza>", "NOP\n  NOP");
  files.AddFile("<empty.oza>", "");
  absl::Span<const std::string> lines = files.GetLines("<main.oza>");
  EXPECT_THAT(lines, ElementsAre("MAIN: NOP", "  ; Comment", "", "  NOP"));
  EXPECT_THAT(files.GetLines("<last.oza>"), ElementsAre("NOP", "  NOP"));
  EXPECT_THAT(files.GetLines("<empty.oza>"), IsEmpty());

  // An added file is ahead of a file of its path, which is never read.
  files.AddFile("mem:/main.oza", "ADDED\n");
  EXPECT_THAT(files.GetLines("mem:/main.oza"), ElementsAre("ADDED"));

  // Added files are kept through ForgetFiles, where they are.
  files.ForgetFiles();
  EXPECT_THAT(files.GetLines("mem:/main.oza"), ElementsAre("ADDED"));
  EXPECT_EQ(files.GetLines("<main.oza>").data(), lines.data());

  // Adding a path again replaces its lines.
  files.AddFile("mem:/main.oza", "AGAIN\n");
  EXPECT_THAT(files.GetLines("mem:/main.oza"), ElementsAre("AGAIN"));
}

TEST_F(DebugFilesTest, AddedFileAheadOfFileAlreadyRead) {
  ASSERT_TRUE(file_system_.WriteFile("mem:/main.oza", "FILE\n"));
  SourceFiles files(&file_system_, {});
  EXPECT_THAT(files.GetLines("mem:/main.oza"), ElementsAre("FILE"));
  files.AddFile("mem:/main.oza", "ADDED\n");
  EXPECT_THAT(files.GetLines("mem:/main.oza"), ElementsAre("ADDED"));
}

TEST_F(DebugFilesTest, OnlyAddedFilesWithNoFileSystem) {
  SourceFiles files(nullptr, {"mem:/"});
  files.AddFile("<main.oza>", "NOP\n");
  EXPECT_THAT(files.GetLines("<main.oza>"), ElementsAre("NOP"));
  EXPECT_THAT(files.GetLines("mem:/main.oza"), IsEmpty());
  files.ForgetFiles();
  EXPECT_THAT(files.GetLines("<main.oza>"), ElementsAre("NOP"));
}

}  // namespace
}  // namespace oz3
