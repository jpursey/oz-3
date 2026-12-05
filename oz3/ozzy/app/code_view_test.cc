// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/code_view.h"

#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "absl/status/statusor.h"
#include "absl/strings/ascii.h"
#include "absl/strings/str_format.h"
#include "absl/strings/str_join.h"
#include "absl/strings/str_replace.h"
#include "gb/file/file_system.h"
#include "gb/file/memory_file_protocol.h"
#include "gb/parse/parse_error.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/asm/program_assembler.h"
#include "oz3/core/core_types.h"
#include "oz3/core/cpu_core.h"
#include "oz3/core/processor.h"
#include "oz3/debugger/debug_files.h"
#include "oz3/debugger/debug_location.h"
#include "oz3/debugger/debug_text.h"
#include "oz3/debugger/debugger.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/machine/boot_rom.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/machine/ozzy_settings.h"
#include "oz3/ozzy/machine/ozzy_testing.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view_testing.h"
#include "oz3/program/program_loader.h"
#include "oz3/program/program_map.h"

namespace oz3 {
namespace {

using ::testing::_;
using ::testing::Contains;
using ::testing::ElementsAre;
using ::testing::Optional;
using ::testing::VariantWith;

// The most cycles a test runs the processor for to reach a stop.
constexpr Cycles kMaxCycles = 10000;

// The size tests lay the view out at: a title and 6 lines.
constexpr TextSize kSize = {.columns = 32, .rows = 7};

// The program's main file, which includes kLibSource.
constexpr std::string_view kMainSource = R"---(    .STACK 16
MAIN:
    MVQ R0, 1
    CALL FUNC
; Loops forever.
STOP:
    JP STOP
    .INCLUDE "lib.oza"
)---";

// The program's second file, with a tab.
constexpr std::string_view kLibSource =
    "FUNC:\n"
    "\tMOV R1, 1234h\n"
    "    RET\n";

// Tests of the code view, of an Ozzy whose debugger has a module, "TEST", for
// a program of kMainSource and kLibSource, on core 0.
class CodeViewTest : public ::testing::Test {
 protected:
  CodeViewTest() {
    file_system_.Register(std::make_unique<gb::MemoryFileProtocol>());
  }

  // Creates the Ozzy with the debugger attached, and loads the program as the
  // module, with its map if `with_map`, starting core 0 on it.
  void Start(bool with_map = true) {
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
    std::shared_ptr<const ProgramMap> map;
    if (with_map) {
      map = std::make_shared<ProgramMap>(program_->GetMap());
    }
    ASSERT_TRUE(
        debugger_
            .AddModule(1, MakeDebugModule("TEST", program_->GetProgram(),
                                          *loader_->GetProgram(handle), map))
            .ok());
    CpuCore* const core = processor_->GetCore(0);
    std::unique_ptr<Lock> lock = core->RequestLock();
    ASSERT_TRUE(lock->IsLocked());
    core->Reset(*lock, loader_->GetResetParams(handle));
  }

  // Runs the processor until it stops at `location`, failing the test if it
  // doesn't, and shows the view, with source files if `with_source`.
  void RunTo(std::string_view location, bool with_source = true) {
    const absl::StatusOr<DebugLocation> parsed = ParseLocation(location);
    ASSERT_TRUE(parsed.ok()) << parsed.status();
    const absl::StatusOr<int> id = debugger_.AddBreakpoint(*parsed);
    ASSERT_TRUE(id.ok()) << id.status();
    processor_->Execute(kMaxCycles);
    ASSERT_FALSE(debugger_.GetStops().empty());
    debugger_.RemoveBreakpoint(*id);
    view_.Show(&debugger_, processor_, with_source ? &source_files_ : nullptr,
               0);
  }

  // Returns the address of `location`, which must be in one place.
  uint16_t GetAddress(std::string_view location) {
    const absl::StatusOr<std::vector<DebugAddress>> addresses =
        debugger_.Resolve(*ParseLocation(location));
    EXPECT_TRUE(addresses.ok() && addresses->size() == 1) << location;
    if (!addresses.ok() || addresses->size() != 1) {
      return 0;
    }
    return addresses->front().address;
  }

  // Returns the view's selected location, or nullopt if it has none.
  std::optional<DebugLocation> GetSelected() {
    absl::StatusOr<DebugLocation> location = view_.GetSelectedLocation();
    if (!location.ok()) {
      return std::nullopt;
    }
    return *std::move(location);
  }

  // Returns the view's rows, laid out at kSize, without trailing spaces.
  std::vector<std::string> GetText() {
    view_.Update();
    std::vector<std::string> rows = GetRows(view_.GetText(kSize));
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

  // Types `keys` in the view, which must take each, once it is laid out.
  void Type(std::vector<uint16_t> keys) {
    GetText();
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
  CodeView view_;
  ViewInSet in_set_{&view_};
};

TEST_F(CodeViewTest, ShowsNothingUntilShown) {
  EXPECT_FALSE(view_.TakesKeys());
  EXPECT_FALSE(view_.HandleKey(kKeyDown));
  EXPECT_EQ(GetSelected(), std::nullopt);
  view_.ShowAddress({.bank = 0, .address = 0});
  EXPECT_THAT(GetText(), ElementsAre("", "", "", "", "", "", ""));
}

TEST_F(CodeViewTest, PrefersItsColumnsAndEveryRow) {
  EXPECT_EQ(view_.GetPreferredTextSize({.columns = 100, .rows = 40}),
            (TextSize{.columns = CodeView::kPreferredColumns, .rows = 40}));
  EXPECT_EQ(view_.GetPreferredTextSize({.columns = 20, .rows = 10}),
            (TextSize{.columns = 20, .rows = 10}));
}

TEST_F(CodeViewTest, SourceAtAStop) {
  Start();
  RunTo("[MAIN]");
  EXPECT_TRUE(view_.TakesKeys());
  EXPECT_THAT(GetText(),
              ElementsAre("\"TEST\" main.oza",  //
                          "            .STACK 16",
                          "        MAIN:", Utf8(U" \u2192 1000     MVQ R0, 1"),
                          "   1001     CALL FUNC", "        ; Loops forever.",
                          "        STOP:"));

  // Lines that wrote nothing are faint, and the selected line is inverse.
  EXPECT_THAT(GetAttributes(),
              ElementsAre(0, kTextFaint, kTextFaint, kTextInverse, 0,
                          kTextFaint, kTextFaint));
  EXPECT_THAT(GetSelected(),
              Optional(VariantWith<DebugLine>(
                  DebugLine{.module = "TEST", .file = "main.oza", .line = 3})));
}

TEST_F(CodeViewTest, BreakpointsEnabledAndDisabled) {
  Start();
  RunTo("[MAIN]");
  const absl::StatusOr<int> call = debugger_.AddBreakpoint(
      DebugAddress{.bank = 0, .address = GetAddress("[MAIN+1]")});
  const absl::StatusOr<int> main =
      debugger_.AddBreakpoint(DebugLabel{.module = "TEST", .label = "MAIN"});
  ASSERT_TRUE(call.ok() && main.ok());
  debugger_.EnableBreakpoint(*call, false);
  EXPECT_THAT(GetText(),
              ElementsAre(_, _, _, Utf8(U"\u25CF\u2192 1000     MVQ R0, 1"),
                          Utf8(U"\u25CB  1001     CALL FUNC"), _, _));
  EXPECT_TRUE(in_set_.Changed());

  // A line with an enabled and a disabled breakpoint shows the enabled one.
  ASSERT_TRUE(debugger_
                  .AddBreakpoint(
                      DebugAddress{.bank = 0, .address = GetAddress("[MAIN]")})
                  .ok());
  debugger_.EnableBreakpoint(*main, false);
  EXPECT_THAT(
      GetText(),
      ElementsAre(_, _, _, Utf8(U"\u25CF\u2192 1000     MVQ R0, 1"), _, _, _));

  // Nothing changed since, so the view didn't.
  in_set_.Changed();
  view_.Update();
  EXPECT_FALSE(in_set_.Changed());
}

TEST_F(CodeViewTest, DisassemblyWithoutAMap) {
  Start(/*with_map=*/false);
  RunTo("\"TEST\"[0:1]");

  // Outside a map, it scrolls back a word at a time, past the module's start.
  EXPECT_THAT(
      GetText(),
      ElementsAre("\"TEST\" disassembly", "   0FFF NOP", "   1000 MVQ.LW R0, 1",
                  Utf8(U" \u2192 1001 CALL 0005h"), "   1003 JP 0003h",
                  "   1005 MOV.LW R1, 1234h", "   1007 RET"));
  EXPECT_THAT(GetSelected(), Optional(VariantWith<DebugAddress>(
                                 DebugAddress{.bank = 0, .address = 0x1001})));
}

TEST_F(CodeViewTest, DisassemblyWithAMapAndNoSource) {
  Start();
  RunTo("[MAIN]", /*with_source=*/false);
  EXPECT_THAT(
      GetText(),
      ElementsAre("\"TEST\" disassembly", "   0FFE       NOP",
                  "   0FFF       NOP", Utf8(U" \u2192 1000 MAIN: MVQ.LW R0, 1"),
                  "   1001       CALL 0005h", "   1003 STOP: JP 0003h",
                  "   1005 FUNC: MOV.LW R1, 1234h"));
  view_.HandleKey(kKeyDown);
  EXPECT_THAT(GetSelected(),
              Optional(VariantWith<DebugLabel>(
                  DebugLabel{.module = "TEST", .label = "MAIN", .offset = 1})));
}

TEST_F(CodeViewTest, KeysMoveThroughSource) {
  Start();
  RunTo("[MAIN]");
  const auto selected_line = [this] {
    const std::optional<DebugLocation> location = GetSelected();
    EXPECT_TRUE(location.has_value() &&
                std::holds_alternative<DebugLine>(*location));
    if (!location.has_value() ||
        !std::holds_alternative<DebugLine>(*location)) {
      return 0;
    }
    return std::get<DebugLine>(*location).line;
  };

  // Down past the bottom scrolls a line.
  Type({kKeyDown, kKeyDown, kKeyDown, kKeyDown});
  EXPECT_EQ(selected_line(), 7);
  EXPECT_THAT(GetText(), ElementsAre(_, "        MAIN:", _, _, _, _,
                                     "   1003     JP STOP"));
  Type({kKeyUp});
  EXPECT_EQ(selected_line(), 6);

  // The end and the start of the file. The last line, which is selected, has
  // no code at or after it, so it is no location.
  Type({kKeyEnd | kKeyCtrl});
  const auto selected_error = [this] {
    return std::string(view_.GetSelectedLocation().status().message());
  };
  EXPECT_EQ(selected_error(),
            "There is no code at or after the code view's selected line.");
  EXPECT_THAT(GetText(),
              ElementsAre(_, Utf8(U" \u2192 1000     MVQ R0, 1"), _, _, _, _,
                          "            .INCLUDE \"lib.oza\""));
  EXPECT_EQ(GetAttributes()[6], kTextFaint | kTextInverse);
  Type({kKeyDown});
  EXPECT_EQ(GetAttributes()[6], kTextFaint | kTextInverse);
  Type({kKeyHome | kKeyCtrl, kKeyUp});
  EXPECT_EQ(selected_line(), 1);

  // A page moves the selected line and the view.
  Type({kKeyPageDown});
  EXPECT_EQ(selected_line(), 6);
  Type({kKeyPageUp});
  EXPECT_EQ(selected_line(), 1);

  // Home goes back to the next instruction.
  Type({kKeyHome});
  EXPECT_EQ(selected_line(), 3);
  EXPECT_FALSE(view_.HandleKey('x'));
}

TEST_F(CodeViewTest, TabSwitchesBetweenSourceAndDisassembly) {
  Start();
  RunTo("[MAIN]");
  Type({kKeyDown, kKeyTab});
  EXPECT_THAT(GetSelected(),
              Optional(VariantWith<DebugLabel>(
                  DebugLabel{.module = "TEST", .label = "MAIN", .offset = 1})));
  EXPECT_THAT(GetText(),
              ElementsAre("\"TEST\" disassembly", "   0FFF       NOP",
                          Utf8(U" \u2192 1000 MAIN: MVQ.LW R0, 1"),
                          "   1001       CALL 0005h", _, _, _));
  Type({kKeyTab});
  EXPECT_THAT(GetSelected(),
              Optional(VariantWith<DebugLine>(
                  DebugLine{.module = "TEST", .file = "main.oza", .line = 4})));

  // A line that wrote nothing, faint and selected, switches at the next line
  // that wrote code.
  Type({kKeyDown});
  EXPECT_EQ(GetAttributes()[5], kTextFaint | kTextInverse);
  Type({kKeyTab});
  EXPECT_THAT(GetSelected(),
              Optional(VariantWith<DebugLabel>(
                  DebugLabel{.module = "TEST", .label = "STOP", .offset = 0})));
}

TEST_F(CodeViewTest, ModulesFilesInTurn) {
  Start();
  RunTo("[MAIN]");
  Type({kKeyRight | kKeyCtrl});
  EXPECT_THAT(GetText(), ElementsAre("\"TEST\" lib.oza", "        FUNC:",
                                     "   1005         MOV R1, 1234h",
                                     "   1007     RET", "", "", ""));
  EXPECT_THAT(GetSelected(),
              Optional(VariantWith<DebugLine>(
                  DebugLine{.module = "TEST", .file = "lib.oza", .line = 1})));

  // There is no file after the last, or before the first.
  Type({kKeyRight | kKeyCtrl});
  EXPECT_THAT(GetText(), Contains("\"TEST\" lib.oza"));
  Type({kKeyLeft | kKeyCtrl, kKeyLeft | kKeyCtrl});
  EXPECT_THAT(GetText(), Contains("\"TEST\" main.oza"));

  // From the disassembly, it is the file after the selected line's.
  Type({kKeyHome, kKeyTab, kKeyRight | kKeyCtrl});
  EXPECT_THAT(GetText(), Contains("\"TEST\" lib.oza"));
}

TEST_F(CodeViewTest, KeysMoveThroughDisassembly) {
  Start();
  RunTo("[FUNC]", /*with_source=*/false);
  const auto selected_address = [this] {
    view_.Update();
    const std::optional<DebugLocation> location = GetSelected();
    EXPECT_TRUE(location.has_value());
    if (!location.has_value()) {
      return std::string();
    }
    return FormatLocation(*location);
  };

  // Up goes back by the map's statements, which are two words before FUNC.
  Type({kKeyUp});
  EXPECT_EQ(selected_address(), "\"TEST\"[STOP]");
  Type({kKeyUp, kKeyUp});
  EXPECT_EQ(selected_address(), "\"TEST\"[MAIN]");
  EXPECT_THAT(GetText(),
              ElementsAre(_, "   1000 MAIN: MVQ.LW R0, 1", _, _, _, _, _));
  Type({kKeyDown, kKeyDown});
  EXPECT_EQ(selected_address(), "\"TEST\"[STOP]");

  // Down past the bottom scrolls, keeping the selected line in view.
  Type({kKeyDown, kKeyDown, kKeyDown, kKeyDown});
  EXPECT_EQ(selected_address(), "\"TEST\"[FUNC+4]");
  EXPECT_THAT(GetText(), ElementsAre(_, "   1001       CALL 0005h", _, _, _, _,
                                     "   1009       NOP"));

  // A page moves the selected line and the view.
  Type({kKeyPageUp});
  EXPECT_EQ(selected_address(), "\"TEST\"[MAIN+1]");
  EXPECT_THAT(GetText(), ElementsAre(_, "   0FFC       NOP", _, _, _,
                                     "   1000 MAIN: MVQ.LW R0, 1", _));
  Type({kKeyPageDown});
  EXPECT_EQ(selected_address(), "\"TEST\"[FUNC+4]");

  // The start and end of the segment.
  Type({kKeyEnd | kKeyCtrl});
  const DebugSegment& segment = debugger_.GetModule(1)->segments.front();
  EXPECT_EQ(selected_address(),
            absl::StrFormat("\"TEST\"[FUNC+%X]", segment.size - 6));
  Type({kKeyHome | kKeyCtrl});
  EXPECT_EQ(selected_address(), "\"TEST\"[MAIN]");

  // Home goes back to the next instruction.
  Type({kKeyHome});
  EXPECT_EQ(selected_address(), "\"TEST\"[FUNC]");
}

TEST_F(CodeViewTest, ShowFileAndAddress) {
  Start();
  RunTo("[MAIN]");
  EXPECT_TRUE(view_.ShowFile(1, 1, 2));
  EXPECT_THAT(GetSelected(),
              Optional(VariantWith<DebugLine>(
                  DebugLine{.module = "TEST", .file = "lib.oza", .line = 3})));
  EXPECT_FALSE(view_.ShowFile(1, 2, 0));
  EXPECT_FALSE(view_.ShowFile(2, 0, 0));
  view_.ShowAddress({.bank = 0, .address = GetAddress("[STOP]")});
  EXPECT_THAT(GetSelected(),
              Optional(VariantWith<DebugLine>(
                  DebugLine{.module = "TEST", .file = "main.oza", .line = 7})));
  view_.ShowAddress({.bank = 0, .address = 0x2000});
  EXPECT_THAT(GetText(),
              ElementsAre("Disassembly", _, _, Utf8(U"   2000 NOP"), _, _, _));
}

TEST_F(CodeViewTest, ModuleWithANewMapOrGoneShowsTheNextInstruction) {
  Start();
  RunTo("[MAIN]");
  Type({kKeyRight | kKeyCtrl});
  DebugModule module = *debugger_.GetModule(1);
  module.map = std::make_shared<ProgramMap>(*module.map);
  ASSERT_TRUE(debugger_.AddModule(1, std::move(module)).ok());
  EXPECT_THAT(GetText(), Contains("\"TEST\" main.oza"));
  EXPECT_THAT(GetSelected(),
              Optional(VariantWith<DebugLine>(
                  DebugLine{.module = "TEST", .file = "main.oza", .line = 3})));

  Type({kKeyRight | kKeyCtrl});
  debugger_.RemoveModule(1);
  EXPECT_THAT(GetText(),
              ElementsAre("Disassembly", _, _,
                          Utf8(U" \u2192 1000 MVQ.LW R0, 1"), _, _, _));
}

TEST_F(CodeViewTest, ModuleGivenAMapShowsItsLabels) {
  Start(/*with_map=*/false);
  RunTo("\"TEST\"[0:0]");
  GetText();
  DebugModule module = *debugger_.GetModule(1);
  module.map = std::make_shared<ProgramMap>(program_->GetMap());
  ASSERT_TRUE(debugger_.AddModule(1, std::move(module)).ok());
  EXPECT_THAT(GetText(), Contains(Utf8(U" \u2192 1000 MAIN: MVQ.LW R0, 1")));
}

TEST_F(CodeViewTest, SourceReadAgainWhenTheModulesChange) {
  Start();
  RunTo("[MAIN]");
  GetText();

  // The host forgets the files when a module is added with a map, which this
  // stands in for.
  ASSERT_TRUE(file_system_.WriteFile(
      "mem:/main.oza", absl::StrReplaceAll(kMainSource, {{"forever", "on"}})));
  source_files_.ForgetFiles();
  ASSERT_TRUE(debugger_
                  .AddModule(2, {.name = "OTHER",
                                 .segments = {{.address = 0x8000, .size = 1}}})
                  .ok());
  EXPECT_THAT(GetText(), Contains("        ; Loops on."));
}

TEST_F(CodeViewTest, KeyAfterTheFileNoLongerReadsShowsTheDisassembly) {
  Start();
  RunTo("[MAIN]");
  GetText();
  ASSERT_TRUE(file_system_.DeleteFile("mem:/main.oza"));
  source_files_.ForgetFiles();
  EXPECT_TRUE(view_.HandleKey(kKeyUp));

  // The disassembly is at the next instruction, and Up moved up from it.
  EXPECT_THAT(GetSelected(), Optional(VariantWith<DebugAddress>(
                                 DebugAddress{.bank = 0, .address = 0x0FFF})));
  EXPECT_THAT(GetText(),
              ElementsAre("Disassembly", _, "   0FFF       NOP",
                          Utf8(U" \u2192 1000 MAIN: MVQ.LW R0, 1"), _, _, _));
}

TEST_F(CodeViewTest, SelectedLocationInSeveralPlacesIsItsAddress) {
  Start();
  RunTo("[MAIN]");

  // The same program in another module of the same name.
  ASSERT_TRUE(
      debugger_
          .AddModule(2,
                     {.name = "TEST",
                      .segments = {{.address = 0x8000, .size = 0x10}},
                      .map = std::make_shared<ProgramMap>(program_->GetMap())})
          .ok());
  EXPECT_THAT(GetSelected(), Optional(VariantWith<DebugAddress>(
                                 DebugAddress{.bank = 0, .address = 0x1000})));
  Type({kKeyTab});
  EXPECT_THAT(GetSelected(), Optional(VariantWith<DebugAddress>(
                                 DebugAddress{.bank = 0, .address = 0x1000})));
}

TEST_F(CodeViewTest, SelectedFileIsNamedByAsMuchOfItsPathAsTakes) {
  ASSERT_TRUE(file_system_.CreateFolder("mem:/a"));
  ASSERT_TRUE(file_system_.CreateFolder("mem:/b"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/a/util.oza", "UTIL:\n    NOP\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/b/util.oza", "    HALT\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/main.oza",
                                     ".STACK 16\nMAIN:\n"
                                     "    .INCLUDE \"a/util.oza\"\n"
                                     "    .INCLUDE \"b/util.oza\"\n"));
  program_ =
      AssembleProgramFile(GetDefaultSyntax(), file_system_, "mem:/main.oza");
  ASSERT_NE(program_, nullptr);
  ozzy_ = CreateTestOzzy();
  ASSERT_NE(ozzy_, nullptr);
  processor_ = ozzy_->GetProcessor();
  debugger_.Attach(processor_,
                   {{.cores = kAllCores, .syntax = &GetDefaultSyntax()}});
  ASSERT_TRUE(
      debugger_
          .AddModule(1,
                     {.name = "TEST",
                      .segments = {{.address = 0x1000, .size = 0x10}},
                      .map = std::make_shared<ProgramMap>(program_->GetMap())})
          .ok());
  view_.Show(&debugger_, processor_, &source_files_, 0);
  ASSERT_TRUE(view_.ShowFile(1, 2, 0));
  EXPECT_THAT(GetSelected(),
              Optional(VariantWith<DebugLine>(DebugLine{
                  .module = "TEST", .file = "b/util.oza", .line = 1})));
}

TEST_F(CodeViewTest, ClearShowsNothing) {
  Start();
  RunTo("[MAIN]");
  view_.Clear();
  EXPECT_FALSE(view_.TakesKeys());
  EXPECT_EQ(GetSelected(), std::nullopt);
  EXPECT_THAT(GetText(), ElementsAre("", "", "", "", "", "", ""));
}

}  // namespace
}  // namespace oz3
