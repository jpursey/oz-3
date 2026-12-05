// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/modules_view.h"

#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "absl/strings/ascii.h"
#include "gb/file/file_system.h"
#include "gb/file/memory_file_protocol.h"
#include "gb/parse/parse_error.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/asm/program_assembler.h"
#include "oz3/core/cpu_core.h"
#include "oz3/core/processor.h"
#include "oz3/debugger/debug_files.h"
#include "oz3/debugger/debug_location.h"
#include "oz3/debugger/debugger.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/app/code_view.h"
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
using ::testing::Optional;
using ::testing::VariantWith;

// The size tests lay the view out at.
constexpr TextSize kSize = {.columns = 20, .rows = 6};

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

// Tests of the modules view, of an Ozzy whose debugger has a module, "TEST",
// for a program of kMainSource and kLibSource, with its map, on core 0.
class ModulesViewTest : public ::testing::Test {
 protected:
  ModulesViewTest() {
    file_system_.Register(std::make_unique<gb::MemoryFileProtocol>());
  }

  // Creates the Ozzy with the debugger attached, loads the program as "TEST",
  // starting core 0 on it, and shows the code view and the modules view.
  void Start() {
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
    CpuCore* const core = processor_->GetCore(0);
    std::unique_ptr<Lock> lock = core->RequestLock();
    ASSERT_TRUE(lock->IsLocked());
    core->Reset(*lock, loader_->GetResetParams(handle));

    code_view_.Show(&debugger_, processor_, &source_files_, 0);
    view_.Show(&debugger_, &source_files_);
  }

  // Adds a module without a map, of 10h words at `address` in bank 0.
  void AddMapless(int id, std::string_view name, uint16_t address) {
    DebugModule module = {.name = std::string(name)};
    module.segments.push_back({.bank = 0, .address = address, .size = 0x10});
    ASSERT_TRUE(debugger_.AddModule(id, std::move(module)).ok());
  }

  // Adds "DATA", a module without a map, at 0:3000.
  void AddData() { AddMapless(kDataId, "DATA", 0x3000); }

  // Adds "COPY", the program's module moved to bank 1, with its map.
  void AddCopy() {
    DebugModule copy = module_;
    copy.name = "COPY";
    for (DebugSegment& segment : copy.segments) {
      segment.bank = 1;
    }
    ASSERT_TRUE(debugger_.AddModule(kCopyId, std::move(copy)).ok());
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

  // Returns the attributes of the first cell of each row of the view.
  std::vector<uint8_t> GetAttributes() {
    view_.Update();
    const TextContent& content = view_.GetText(kSize);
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
  CodeView code_view_;
  int code_shown_ = 0;
  ModulesView view_{&code_view_, [this] { ++code_shown_; }};
  ViewInSet in_set_{&view_};
};

TEST_F(ModulesViewTest, ShowsNothingUntilShown) {
  EXPECT_FALSE(view_.TakesKeys());
  EXPECT_FALSE(view_.HandleKey(kKeyDown));
  EXPECT_THAT(GetText(), ElementsAre("", "", "", "", "", ""));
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
  EXPECT_TRUE(view_.TakesKeys());

  // In memory order, each module's files under it, and the selected line
  // inverse.
  EXPECT_THAT(GetText(),
              ElementsAre(Utf8(U"\u25BE TEST 1"), "    main.oza", "    lib.oza",
                          "  DATA 2", Utf8(U"\u25BE COPY 3"), "    main.oza"));
  EXPECT_THAT(GetAttributes(), ElementsAre(kTextInverse, 0, 0, 0, 0, 0));

  // Clearing it shows nothing.
  view_.Clear();
  EXPECT_FALSE(view_.TakesKeys());
  EXPECT_THAT(GetText(), ElementsAre("", "", "", "", "", ""));
}

TEST_F(ModulesViewTest, SelectionIsKeptThroughClearAndShow) {
  Start();
  AddData();
  Type({kKeyDown, kKeyDown});
  view_.Clear();
  AddMapless(4, "LOW", 0x0000);
  EXPECT_THAT(GetText(), ElementsAre("", "", "", "", "", ""));
  view_.Show(&debugger_, &source_files_);
  EXPECT_THAT(GetText(),
              ElementsAre("  LOW 4", Utf8(U"\u25BE TEST 1"), "    main.oza",
                          "    lib.oza", "  DATA 2", ""));
  EXPECT_THAT(GetAttributes(), ElementsAre(0, 0, 0, kTextInverse, 0, 0));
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
  EXPECT_EQ(code_shown_, 0);
  EXPECT_THAT(code_view_.GetSelectedLocation(),
              Optional(VariantWith<DebugLine>(
                  DebugLine{.module = "TEST", .file = "main.oza", .line = 3})));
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

TEST_F(ModulesViewTest, SelectionScrollsIntoView) {
  Start();
  AddData();
  AddCopy();
  constexpr TextSize kShort = {.columns = 20, .rows = 2};
  Type({kKeyDown, kKeyDown, kKeyDown}, kShort);
  EXPECT_THAT(GetText(kShort), ElementsAre("    lib.oza", "  DATA 2"));
  Type({kKeyUp, kKeyUp}, kShort);
  EXPECT_THAT(GetText(kShort), ElementsAre("    main.oza", "    lib.oza"));
}

TEST_F(ModulesViewTest, RightAndLeftOpenAndClose) {
  Start();
  AddData();
  Type({kKeyLeft});
  EXPECT_THAT(GetText(),
              ElementsAre(Utf8(U"\u25B8 TEST 1"), "  DATA 2", "", "", "", ""));
  EXPECT_TRUE(in_set_.Changed());
  Type({kKeyRight});
  EXPECT_THAT(GetText(), ElementsAre(Utf8(U"\u25BE TEST 1"), "    main.oza",
                                     "    lib.oza", "  DATA 2", "", ""));

  // Left on a file selects its module, leaving it open, and a module without
  // files neither opens nor closes.
  Type({kKeyDown, kKeyDown, kKeyLeft});
  EXPECT_THAT(GetAttributes(), ElementsAre(kTextInverse, 0, 0, 0, 0, 0));
  Type({kKeyDown, kKeyDown, kKeyDown, kKeyLeft});
  EXPECT_THAT(GetText(), ElementsAre(Utf8(U"\u25BE TEST 1"), "    main.oza",
                                     "    lib.oza", "  DATA 2", "", ""));
  EXPECT_THAT(GetAttributes(), ElementsAre(0, 0, 0, kTextInverse, 0, 0));

  // Left on a module without files doesn't close it, for when it has some.
  DebugModule data = module_;
  data.name = "DATA";
  for (DebugSegment& segment : data.segments) {
    segment.bank = 1;
  }
  ASSERT_TRUE(debugger_.AddModule(kDataId, std::move(data)).ok());
  EXPECT_THAT(GetText(), ElementsAre(Utf8(U"\u25BE TEST 1"), "    main.oza",
                                     "    lib.oza", Utf8(U"\u25BE DATA 2"),
                                     "    main.oza", "    lib.oza"));

  // A module stays closed by name, when loaded again with another id.
  Type({kKeyUp, kKeyUp, kKeyUp, kKeyLeft});
  debugger_.RemoveModule(kTestId);
  ASSERT_TRUE(debugger_.AddModule(kCopyId, module_).ok());
  EXPECT_THAT(GetText(),
              ElementsAre(Utf8(U"\u25B8 TEST 3"), Utf8(U"\u25BE DATA 2"),
                          "    main.oza", "    lib.oza", "", ""));
}

TEST_F(ModulesViewTest, FollowsModulesAddedAndRemoved) {
  Start();
  AddCopy();

  // The selection stays on its file as a module is added above it.
  Type({kKeyDown, kKeyDown, kKeyDown, kKeyDown});
  EXPECT_THAT(GetAttributes(), ElementsAre(0, 0, 0, 0, kTextInverse, 0));
  AddMapless(kDataId, "DATA", 0x0000);
  EXPECT_THAT(GetText(), ElementsAre("  DATA 2", Utf8(U"\u25BE TEST 1"),
                                     "    main.oza", "    lib.oza",
                                     Utf8(U"\u25BE COPY 3"), "    main.oza"));
  EXPECT_THAT(GetAttributes(), ElementsAre(0, 0, 0, 0, 0, kTextInverse));

  // Without its file, it goes to its module.
  DebugModule copy = *debugger_.GetModule(kCopyId);
  copy.map = nullptr;
  ASSERT_TRUE(debugger_.AddModule(kCopyId, copy).ok());
  EXPECT_THAT(GetText(),
              ElementsAre("  DATA 2", Utf8(U"\u25BE TEST 1"), "    main.oza",
                          "    lib.oza", "  COPY 3", ""));
  EXPECT_THAT(GetAttributes(), ElementsAre(0, 0, 0, 0, kTextInverse, 0));

  // Without its module, it stays at the same line, or the last.
  debugger_.RemoveModule(kCopyId);
  EXPECT_THAT(GetAttributes(), ElementsAre(0, 0, 0, kTextInverse, 0, 0));

  // It stays on its file as a module above it is removed.
  Type({kKeyUp});
  debugger_.RemoveModule(kDataId);
  EXPECT_THAT(GetText(), ElementsAre(Utf8(U"\u25BE TEST 1"), "    main.oza",
                                     "    lib.oza", "", "", ""));
  EXPECT_THAT(GetAttributes(), ElementsAre(0, kTextInverse, 0, 0, 0, 0));

  // Nothing changed since, so the view didn't.
  in_set_.Changed();
  view_.Update();
  EXPECT_FALSE(in_set_.Changed());
}

TEST_F(ModulesViewTest, EnterShowsAFile) {
  Start();
  Type({kKeyDown, kKeyDown, kKeyEnter});
  EXPECT_EQ(code_shown_, 1);
  EXPECT_THAT(code_view_.GetSelectedLocation(),
              Optional(VariantWith<DebugLine>(
                  DebugLine{.module = "TEST", .file = "lib.oza", .line = 1})));
}

TEST_F(ModulesViewTest, EnterShowsAModulesStart) {
  Start();
  AddData();
  AddCopy();
  Type({kKeyDown, kKeyDown, kKeyDown, kKeyEnter});
  EXPECT_EQ(code_shown_, 1);
  EXPECT_THAT(code_view_.GetSelectedLocation(),
              Optional(VariantWith<DebugAddress>(
                  DebugAddress{.bank = 0, .address = 0x3000})));

  // A module with a map shows the source at its start.
  Type({kKeyDown, kKeyEnter});
  EXPECT_EQ(code_shown_, 2);
  EXPECT_THAT(code_view_.GetSelectedLocation(),
              Optional(VariantWith<DebugLine>(
                  DebugLine{.module = "COPY", .file = "main.oza", .line = 3})));
}

}  // namespace
}  // namespace oz3
