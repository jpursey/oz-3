// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/modules_view.h"

#include <cstdint>
#include <memory>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/strings/ascii.h"
#include "absl/strings/str_cat.h"
#include "gb/file/file_system.h"
#include "gb/file/memory_file_protocol.h"
#include "gb/parse/parse_error.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/asm/program_assembler.h"
#include "oz3/core/processor.h"
#include "oz3/debugger/debug_files.h"
#include "oz3/debugger/debug_location.h"
#include "oz3/debugger/debugger.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/app/debug_target.h"
#include "oz3/ozzy/machine/boot_rom.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/machine/ozzy_testing.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view_testing.h"
#include "oz3/program/program_loader.h"
#include "oz3/program/program_map.h"

namespace oz3 {
namespace {

using ::testing::ElementsAre;
using ::testing::IsEmpty;
using ::testing::StartsWith;

// The size tests lay the view out at.
constexpr TextSize kSize = {.columns = 24, .rows = 6};

// The program's main file, which includes kLibSource.
constexpr std::string_view kMainSource = R"---(    .STACK 16
MAIN:
    CALL FUNC
STOP:
    JP STOP
    .INCLUDE "lib.oza"
)---";

// The program's second file.
constexpr std::string_view kLibSource = R"---(FUNC:
    RET
)---";

// The ids of the modules tests add.
constexpr int kTestId = 1;
constexpr int kDataId = 2;
constexpr int kCopyId = 3;

// Returns the line of an open or closed module, whose name and id are `text`.
std::string Marked(char32_t mark, std::string_view text) {
  return absl::StrCat(Utf8(std::u32string(1, mark)), " ", text);
}
std::string Open(std::string_view text) {
  return Marked(ModulesView::kOpenMark, text);
}
std::string Closed(std::string_view text) {
  return Marked(ModulesView::kClosedMark, text);
}

// A file Enter asked to show: its module's id and its index in the map.
struct ShownFile {
  int module = 0;
  int file = 0;

  bool operator==(const ShownFile&) const = default;
};

// Tests of the modules view, of a debugger, attached to an Ozzy, to which
// Start adds a module, "TEST", for a program of kMainSource and kLibSource,
// with its map, and sets the target running.
class ModulesViewTest : public ::testing::Test {
 protected:
  ModulesViewTest() {
    file_system_.Register(std::make_unique<gb::MemoryFileProtocol>());
  }

  // Creates the Ozzy with the debugger attached, sets the target running, and
  // loads the program as "TEST".
  void Start() {
    target_.SetRunning();
    ASSERT_TRUE(file_system_.WriteFile("mem:/main.oza", kMainSource));
    ASSERT_TRUE(file_system_.WriteFile("mem:/lib.oza", kLibSource));
    std::vector<gb::ParseError> errors;
    program_ = AssembleProgramFile(GetDefaultSyntax(), file_system_,
                                   "mem:/main.oza", &errors);
    ASSERT_NE(program_, nullptr)
        << (errors.empty() ? "" : errors.front().FormatMessage());

    ozzy_ = CreateTestOzzy();
    ASSERT_NE(ozzy_, nullptr);
    processor_ = ozzy_->GetProcessor();
    debugger_.Attach(processor_,
                     {{.cores = kAllCores, .syntax = &GetDefaultSyntax()}});
    loader_ = std::make_unique<ProgramLoader>(processor_);
    const ProgramLoader::Handle handle = loader_->Load(program_->GetProgram());
    ASSERT_NE(handle, ProgramLoader::kInvalidHandle);
    module_ = MakeDebugModule("TEST", program_->GetProgram(),
                              *loader_->GetProgram(handle),
                              std::make_shared<ProgramMap>(program_->GetMap()));
    ASSERT_TRUE(debugger_.AddModule(kTestId, module_).ok());
  }

  // Adds a module without a map, of 10h words at `address` in bank 0.
  void AddMapless(int id, std::string_view name, uint16_t address) {
    DebugModule module = {.name = std::string(name)};
    module.segments.push_back({.bank = 0, .address = address, .size = 0x10});
    ASSERT_TRUE(debugger_.AddModule(id, std::move(module)).ok());
  }

  // Adds "DATA", a module without a map, at 0:3000.
  void AddData() { AddMapless(kDataId, "DATA", 0x3000); }

  // Adds a module named `name`, the program's moved to bank 1, with its map.
  void AddCopy(int id = kCopyId, std::string_view name = "COPY") {
    DebugModule copy = module_;
    copy.name = std::string(name);
    for (DebugSegment& segment : copy.segments) {
      segment.bank = 1;
    }
    ASSERT_TRUE(debugger_.AddModule(id, std::move(copy)).ok());
  }

  // Returns the view's rows, laid out at `size`, without trailing spaces.
  std::vector<std::string> GetText(TextSize size = kSize) {
    view_.Update();
    std::vector<std::string> rows = GetRows(view_.GetText(size));
    for (std::string& row : rows) {
      absl::StripTrailingAsciiWhitespace(&row);
    }
    return rows;
  }

  // Returns the attributes of the first cell of each row of the view, laid
  // out at `size`.
  std::vector<uint8_t> GetAttributes(TextSize size = kSize) {
    view_.Update();
    const TextContent& content = view_.GetText(size);
    std::vector<uint8_t> attributes;
    for (int row = 0; row < content.size.rows; ++row) {
      attributes.push_back(GetRowAttributes(content, row).front());
    }
    return attributes;
  }

  // Types `keys` in the view, which must take each, once it is laid out at
  // `size`.
  void Type(std::vector<uint16_t> keys, TextSize size = kSize) {
    GetText(size);
    for (const uint16_t key : keys) {
      EXPECT_TRUE(view_.HandleKey(key)) << key;
    }
  }

  gb::FileSystem file_system_;
  SourceFiles source_files_{&file_system_, {}};
  Debugger debugger_;
  std::unique_ptr<Ozzy> ozzy_;
  Processor* processor_ = nullptr;
  std::unique_ptr<AsmProgram> program_;
  std::unique_ptr<ProgramLoader> loader_;
  DebugModule module_;

  // What Enter asked to show.
  std::vector<ShownFile> shown_files_;
  std::vector<DebugAddress> shown_addresses_;

  DebugTarget target_;
  ModulesView view_{
      &target_, &debugger_, &source_files_,
      [this](int module, int file) { shown_files_.push_back({module, file}); },
      [this](DebugAddress address) { shown_addresses_.push_back(address); }};
  ViewInSet in_set_{&view_};
};

TEST_F(ModulesViewTest, NoModules) {
  EXPECT_THAT(GetText(),
              ElementsAre(ModulesView::kNoModulesText, "", "", "", "", ""));

  // Keys do nothing.
  for (const uint16_t key :
       {kKeyUp, kKeyDown, kKeyPageUp, kKeyPageDown, kKeyHome, kKeyEnd, kKeyLeft,
        kKeyRight, kKeyEnter}) {
    EXPECT_FALSE(view_.HandleKey(key)) << key;
  }
  EXPECT_THAT(shown_files_, IsEmpty());
  EXPECT_THAT(shown_addresses_, IsEmpty());
}

TEST_F(ModulesViewTest, UpdateDoesNothingUntilSomethingChanges) {
  Start();
  GetText();
  in_set_.Changed();
  view_.Update();
  EXPECT_FALSE(in_set_.Changed());

  // A change of the source files, as the files laid out are forgotten, only
  // lays the lines out again.
  source_files_.ForgetFiles();
  view_.Update();
  EXPECT_TRUE(in_set_.Changed());
  view_.Update();
  EXPECT_FALSE(in_set_.Changed());
}

TEST_F(ModulesViewTest, FilesAreReadOnlyAsTheyAreLaidOut) {
  Start();
  AddCopy();

  // Updated, but never laid out, it has read no file, so one deleted since is
  // faint once laid out.
  view_.Update();
  ASSERT_TRUE(file_system_.DeleteFile("mem:/lib.oza"));
  EXPECT_THAT(GetAttributes(),
              ElementsAre(kTextInverse, 0, kTextFaint, 0, 0, kTextFaint));

  // Laid out in two rows, it reads only the files in them, so lib.oza, below
  // them, is read only once scrolled to.
  constexpr TextSize kShort = {.columns = 24, .rows = 2};
  ASSERT_TRUE(file_system_.WriteFile("mem:/lib.oza", kLibSource));
  source_files_.ForgetFiles();
  GetText(kShort);
  ASSERT_TRUE(file_system_.DeleteFile("mem:/lib.oza"));
  Type({kKeyDown, kKeyDown}, kShort);
  EXPECT_THAT(GetText(kShort), ElementsAre("    main.oza", "    lib.oza"));
  EXPECT_THAT(GetAttributes(kShort), ElementsAre(0, kTextFaint | kTextInverse));
}

TEST_F(ModulesViewTest, PrefersItsColumnsAndEveryRow) {
  EXPECT_EQ(view_.GetPreferredTextSize({.columns = 100, .rows = 40}),
            (TextSize{.columns = ModulesView::kPreferredColumns, .rows = 40}));
  EXPECT_EQ(view_.GetPreferredTextSize({.columns = 20, .rows = 10}),
            (TextSize{.columns = 20, .rows = 10}));
}

TEST_F(ModulesViewTest, ModulesWithAndWithoutMaps) {
  Start();
  AddData();
  AddCopy();

  // In memory order, each module's files under it, and the selected line
  // inverse.
  EXPECT_THAT(GetText(),
              ElementsAre(Open("TEST 1"), "    main.oza", "    lib.oza",
                          "  DATA 2", Open("COPY 3"), "    main.oza"));
  EXPECT_THAT(GetAttributes(), ElementsAre(kTextInverse, 0, 0, 0, 0, 0));
}

TEST_F(ModulesViewTest, MarksAreSmallTriangles) {
  Start();
  AddCopy();
  Type({kKeyLeft});

  // The marks' UTF-8 bytes, pinned here once, as the other tests build their
  // text from the constants: U+25B8 and U+25BE.
  EXPECT_THAT(GetText(),
              ElementsAre("\xE2\x96\xB8 TEST 1", "\xE2\x96\xBE COPY 3",
                          "    main.oza", "    lib.oza", "", ""));
}

TEST_F(ModulesViewTest, WithoutSourceFilesEveryFileIsFaint) {
  Start();
  ModulesView view(
      &target_, &debugger_, nullptr, [](int, int) {}, [](DebugAddress) {});
  view.Update();
  const TextContent& content = view.GetText(kSize);
  EXPECT_EQ(GetRowAttributes(content, 1).front(), kTextFaint);
  EXPECT_EQ(GetRowAttributes(content, 2).front(), kTextFaint);
}

TEST_F(ModulesViewTest, FileThatDoesNotReadIsFaint) {
  Start();
  ASSERT_TRUE(file_system_.DeleteFile("mem:/lib.oza"));
  source_files_.ForgetFiles();
  Type({kKeyDown, kKeyDown});
  EXPECT_THAT(GetAttributes(),
              ElementsAre(0, 0, kTextFaint | kTextInverse, 0, 0, 0));

  // Enter on it shows nothing.
  Type({kKeyEnter});
  EXPECT_THAT(shown_files_, IsEmpty());
  EXPECT_THAT(shown_addresses_, IsEmpty());
}

TEST_F(ModulesViewTest, UpAndDownMoveTheSelection) {
  Start();
  AddData();

  // Up at the top and Down at the bottom stay there.
  Type({kKeyUp});
  EXPECT_THAT(GetAttributes(), ElementsAre(kTextInverse, 0, 0, 0, 0, 0));
  Type({kKeyDown, kKeyDown, kKeyDown, kKeyDown});
  EXPECT_THAT(GetAttributes(), ElementsAre(0, 0, 0, kTextInverse, 0, 0));
  Type({kKeyUp});
  EXPECT_THAT(GetAttributes(), ElementsAre(0, 0, kTextInverse, 0, 0, 0));
}

TEST_F(ModulesViewTest, PageUpAndPageDownMoveTheSelectionAPage) {
  Start();
  AddData();
  AddCopy();

  // A page is a row less than the rows shown.
  constexpr TextSize kShort = {.columns = 24, .rows = 3};
  Type({kKeyPageDown}, kShort);
  EXPECT_THAT(GetText(kShort),
              ElementsAre(Open("TEST 1"), "    main.oza", "    lib.oza"));
  EXPECT_THAT(GetAttributes(kShort), ElementsAre(0, 0, kTextInverse));
  Type({kKeyPageDown}, kShort);
  EXPECT_THAT(GetText(kShort),
              ElementsAre("    lib.oza", "  DATA 2", Open("COPY 3")));
  EXPECT_THAT(GetAttributes(kShort), ElementsAre(0, 0, kTextInverse));

  // PageDown stops at the last line, and PageUp at the first.
  Type({kKeyPageDown, kKeyPageDown}, kShort);
  EXPECT_THAT(GetText(kShort),
              ElementsAre(Open("COPY 3"), "    main.oza", "    lib.oza"));
  EXPECT_THAT(GetAttributes(kShort), ElementsAre(0, 0, kTextInverse));
  Type({kKeyPageUp}, kShort);
  EXPECT_THAT(GetText(kShort),
              ElementsAre(Open("COPY 3"), "    main.oza", "    lib.oza"));
  EXPECT_THAT(GetAttributes(kShort), ElementsAre(kTextInverse, 0, 0));
  Type({kKeyPageUp, kKeyPageUp, kKeyPageUp}, kShort);
  EXPECT_THAT(GetText(kShort),
              ElementsAre(Open("TEST 1"), "    main.oza", "    lib.oza"));
  EXPECT_THAT(GetAttributes(kShort), ElementsAre(kTextInverse, 0, 0));
}

TEST_F(ModulesViewTest, HomeAndEndSelectTheFirstAndLastLines) {
  Start();
  AddData();
  AddCopy();
  constexpr TextSize kShort = {.columns = 24, .rows = 3};
  Type({kKeyEnd}, kShort);
  EXPECT_THAT(GetText(kShort),
              ElementsAre(Open("COPY 3"), "    main.oza", "    lib.oza"));
  EXPECT_THAT(GetAttributes(kShort), ElementsAre(0, 0, kTextInverse));
  Type({kKeyEnd}, kShort);
  EXPECT_THAT(GetAttributes(kShort), ElementsAre(0, 0, kTextInverse));
  Type({kKeyHome}, kShort);
  EXPECT_THAT(GetText(kShort),
              ElementsAre(Open("TEST 1"), "    main.oza", "    lib.oza"));
  EXPECT_THAT(GetAttributes(kShort), ElementsAre(kTextInverse, 0, 0));
  Type({kKeyHome}, kShort);
  EXPECT_THAT(GetAttributes(kShort), ElementsAre(kTextInverse, 0, 0));
}

TEST_F(ModulesViewTest, ModifiedKeysDoNothing) {
  Start();
  AddData();
  Type({kKeyDown});
  for (const uint16_t key :
       {kKeyUp | kKeyShift, kKeyDown | kKeyCtrl, kKeyPageDown | kKeyAlt,
        kKeyHome | kKeyCtrl, kKeyEnd | kKeyShift, kKeyLeft | kKeyCtrl,
        kKeyRight | kKeyShift, kKeyEnter | kKeyCtrl}) {
    EXPECT_FALSE(view_.HandleKey(key)) << key;
  }
  EXPECT_THAT(GetText(), ElementsAre(Open("TEST 1"), "    main.oza",
                                     "    lib.oza", "  DATA 2", "", ""));
  EXPECT_THAT(GetAttributes(), ElementsAre(0, kTextInverse, 0, 0, 0, 0));
  EXPECT_THAT(shown_files_, IsEmpty());
  EXPECT_THAT(shown_addresses_, IsEmpty());
}

TEST_F(ModulesViewTest, SelectionScrollsIntoView) {
  Start();
  AddData();
  AddCopy();
  constexpr TextSize kShort = {.columns = 24, .rows = 2};
  Type({kKeyDown, kKeyDown, kKeyDown}, kShort);
  EXPECT_THAT(GetText(kShort), ElementsAre("    lib.oza", "  DATA 2"));
  Type({kKeyUp, kKeyUp}, kShort);
  EXPECT_THAT(GetText(kShort), ElementsAre("    main.oza", "    lib.oza"));

  // Given more rows, lines above fill them, rather than none below.
  Type({kKeyDown, kKeyDown, kKeyDown, kKeyDown}, kShort);
  EXPECT_THAT(GetText(kShort), ElementsAre(Open("COPY 3"), "    main.oza"));
  EXPECT_THAT(GetText(),
              ElementsAre("    main.oza", "    lib.oza", "  DATA 2",
                          Open("COPY 3"), "    main.oza", "    lib.oza"));
}

TEST_F(ModulesViewTest, SelectionStaysInViewAsLinesAreAddedAbove) {
  Start();
  constexpr TextSize kShort = {.columns = 24, .rows = 3};
  Type({kKeyDown, kKeyDown}, kShort);
  AddMapless(4, "LOW", 0x0000);
  EXPECT_THAT(GetText(kShort),
              ElementsAre(Open("TEST 1"), "    main.oza", "    lib.oza"));

  // Up moves the selection within the lines shown, scrolling nothing.
  Type({kKeyUp}, kShort);
  EXPECT_THAT(GetText(kShort),
              ElementsAre(Open("TEST 1"), "    main.oza", "    lib.oza"));
  EXPECT_THAT(GetAttributes(kShort), ElementsAre(0, kTextInverse, 0));
}

TEST_F(ModulesViewTest, RightAndLeftOpenAndClose) {
  Start();
  AddData();
  Type({kKeyLeft});
  EXPECT_THAT(GetText(),
              ElementsAre(Closed("TEST 1"), "  DATA 2", "", "", "", ""));
  EXPECT_TRUE(in_set_.Changed());
  Type({kKeyRight});
  EXPECT_THAT(GetText(), ElementsAre(Open("TEST 1"), "    main.oza",
                                     "    lib.oza", "  DATA 2", "", ""));

  // Left on a file selects its module, leaving it open, and a module without
  // files neither opens nor closes.
  Type({kKeyDown, kKeyDown, kKeyLeft});
  EXPECT_THAT(GetAttributes(), ElementsAre(kTextInverse, 0, 0, 0, 0, 0));
  Type({kKeyDown, kKeyDown, kKeyDown, kKeyLeft});
  EXPECT_THAT(GetText(), ElementsAre(Open("TEST 1"), "    main.oza",
                                     "    lib.oza", "  DATA 2", "", ""));
  EXPECT_THAT(GetAttributes(), ElementsAre(0, 0, 0, kTextInverse, 0, 0));

  // So once a module of that name has files, it is open.
  AddCopy(kDataId, "DATA");
  EXPECT_THAT(GetText(),
              ElementsAre(Open("TEST 1"), "    main.oza", "    lib.oza",
                          Open("DATA 2"), "    main.oza", "    lib.oza"));

  // A module stays closed by name, when loaded again with another id.
  Type({kKeyUp, kKeyUp, kKeyUp, kKeyLeft});
  debugger_.RemoveModule(kTestId);
  ASSERT_TRUE(debugger_.AddModule(kCopyId, module_).ok());
  EXPECT_THAT(GetText(), ElementsAre(Closed("TEST 3"), Open("DATA 2"),
                                     "    main.oza", "    lib.oza", "", ""));
}

TEST_F(ModulesViewTest, FollowsModulesAddedAndRemoved) {
  Start();
  AddCopy();

  // The selection stays on its file as a module is added above it.
  Type({kKeyDown, kKeyDown, kKeyDown, kKeyDown});
  EXPECT_THAT(GetAttributes(), ElementsAre(0, 0, 0, 0, kTextInverse, 0));
  AddMapless(kDataId, "DATA", 0x0000);
  EXPECT_THAT(GetText(),
              ElementsAre("  DATA 2", Open("TEST 1"), "    main.oza",
                          "    lib.oza", Open("COPY 3"), "    main.oza"));
  EXPECT_THAT(GetAttributes(), ElementsAre(0, 0, 0, 0, 0, kTextInverse));

  // Without its file, it goes to its module.
  DebugModule copy = *debugger_.GetModule(kCopyId);
  copy.map = nullptr;
  ASSERT_TRUE(debugger_.AddModule(kCopyId, copy).ok());
  EXPECT_THAT(GetText(), ElementsAre("  DATA 2", Open("TEST 1"), "    main.oza",
                                     "    lib.oza", "  COPY 3", ""));
  EXPECT_THAT(GetAttributes(), ElementsAre(0, 0, 0, 0, kTextInverse, 0));

  // Without its module, it stays at the same line, or the last.
  debugger_.RemoveModule(kCopyId);
  EXPECT_THAT(GetAttributes(), ElementsAre(0, 0, 0, kTextInverse, 0, 0));

  // It stays on its file as a module above it is removed.
  Type({kKeyUp});
  debugger_.RemoveModule(kDataId);
  EXPECT_THAT(GetText(), ElementsAre(Open("TEST 1"), "    main.oza",
                                     "    lib.oza", "", "", ""));
  EXPECT_THAT(GetAttributes(), ElementsAre(0, kTextInverse, 0, 0, 0, 0));

  // Nothing changed since, so the view didn't.
  in_set_.Changed();
  view_.Update();
  EXPECT_FALSE(in_set_.Changed());

  // Without modules, as the Ozzy powers off, it says so.
  debugger_.Detach();
  EXPECT_THAT(GetText(),
              ElementsAre(ModulesView::kNoModulesText, "", "", "", "", ""));
}

TEST_F(ModulesViewTest, EnterShowsAFile) {
  Start();
  Type({kKeyDown, kKeyDown, kKeyEnter});
  EXPECT_THAT(shown_files_,
              ElementsAre(ShownFile{.module = kTestId, .file = 1}));
  EXPECT_THAT(shown_addresses_, IsEmpty());
}

TEST_F(ModulesViewTest, EnterShowsAModulesStart) {
  Start();
  AddData();
  AddCopy();
  Type({kKeyDown, kKeyDown, kKeyDown, kKeyEnter, kKeyDown, kKeyEnter});
  const DebugModule* const copy = debugger_.GetModule(kCopyId);
  EXPECT_THAT(shown_addresses_,
              ElementsAre(DebugAddress{.bank = 0, .address = 0x3000},
                          DebugAddress{.bank = 1,
                                       .address = copy->segments[0].address}));
  EXPECT_THAT(shown_files_, IsEmpty());
}

TEST_F(ModulesViewTest, OffListsNoneThroughARestart) {
  Start();
  AddCopy();
  Type({kKeyLeft, kKeyDown, kKeyDown});

  // A restart sets the target off while the debugger still has the old Ozzy's
  // modules, and powers the new one on before the view next updates.
  target_.SetOff();
  view_.Update();
  debugger_.Detach();
  debugger_.Attach(processor_,
                   {{.cores = kAllCores, .syntax = &GetDefaultSyntax()}});
  AddData();
  ASSERT_TRUE(debugger_.AddModule(kCopyId, module_).ok());
  target_.SetRunning();
  EXPECT_THAT(GetRows(view_.GetText(kSize)).front(),
              StartsWith(ModulesView::kNoModulesText));

  // Updated, it lists the new Ozzy's modules, "TEST" still closed by name, and
  // the selection back at the first line.
  EXPECT_THAT(GetText(),
              ElementsAre(Closed("TEST 3"), "  DATA 2", "", "", "", ""));
  EXPECT_THAT(GetAttributes(), ElementsAre(kTextInverse, 0, 0, 0, 0, 0));
}

}  // namespace
}  // namespace oz3
