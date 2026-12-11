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
#include "absl/strings/str_cat.h"
#include "absl/strings/str_format.h"
#include "absl/strings/str_replace.h"
#include "gb/file/file_system.h"
#include "gb/file/memory_file_protocol.h"
#include "gb/parse/parse_error.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/asm/program_assembler.h"
#include "oz3/core/core_types.h"
#include "oz3/core/processor.h"
#include "oz3/debugger/debug_files.h"
#include "oz3/debugger/debug_location.h"
#include "oz3/debugger/debug_text.h"
#include "oz3/debugger/debugger.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/app/debug_target.h"
#include "oz3/ozzy/app/debug_view_testing.h"
#include "oz3/ozzy/machine/boot_rom.h"
#include "oz3/ozzy/machine/ozzy.h"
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
using ::testing::Not;
using ::testing::Optional;
using ::testing::VariantWith;

// The most cycles a test runs the processor for to reach a stop.
constexpr Cycles kMaxCycles = 10000;

// The size tests lay the view out at: a title and 6 lines.
constexpr TextSize kSize = {.columns = 48, .rows = 7};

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

// The program's second file, with tabs, one after a character of two bytes.
constexpr std::string_view kLibSource =
    "FUNC:\n"
    "\tMOV R1, 1234h ; a\t\xC3\xA9\tb\n"
    "    RET\n";

// A program with two labels at its first instruction, and one at each after.
constexpr std::string_view kLabelsSource = R"---(    .STACK 16
MAIN:
START:
    MVQ R0, 1
ONE:
    NOP
TWO:
    JP MAIN
)---";

// Returns the marks the view writes before a line's address: `breakpoint`
// and `next`, each a mark or a space, and a space.
std::string Marks(char32_t breakpoint, char32_t next) {
  return Utf8(std::u32string({breakpoint, next, U' '}));
}

// Tests of the code view, of an Ozzy whose debugger has a module, "TEST", for
// a program of kMainSource and kLibSource, on core 0.
class CodeViewTest : public DebugViewTest {
 protected:
  CodeViewTest() {
    file_system_.Register(std::make_unique<gb::MemoryFileProtocol>());
  }

  // Creates the view, with source files if `with_source`, the Ozzy with the
  // debugger attached, and loads the program as the module, with its map if
  // `with_map`, starting core 0 on it.
  void Start(bool with_map = true, bool with_source = true,
             std::string_view main_source = kMainSource) {
    SourceFiles* source_files = nullptr;
    if (with_source) {
      source_files = &source_files_;
    }
    view_ = std::make_unique<CodeView>(&target_, &debugger_, source_files);
    in_set_ = std::make_unique<ViewInSet>(view_.get());

    ASSERT_TRUE(file_system_.WriteFile("mem:/main.oza", main_source));
    ASSERT_TRUE(file_system_.WriteFile("mem:/lib.oza", kLibSource));
    std::vector<gb::ParseError> errors;
    program_ = AssembleProgramFile(GetDefaultSyntax(), file_system_,
                                   "mem:/main.oza", &errors);
    ASSERT_NE(program_, nullptr)
        << (errors.empty() ? "" : errors.front().FormatMessage());

    ASSERT_NO_FATAL_FAILURE(CreateOzzy());
    const ProgramLoader::Handle handle =
        AddModule(1, "TEST", *program_, with_map);
    ASSERT_NE(handle, ProgramLoader::kInvalidHandle);
    StartCore(0, handle);
  }

  // Runs the processor until it stops at `location`, failing the test if it
  // doesn't, and shows the stop (see ShowStopped).
  void RunTo(std::string_view location) {
    const absl::StatusOr<DebugLocation> parsed = ParseLocation(location);
    ASSERT_TRUE(parsed.ok()) << parsed.status();
    const absl::StatusOr<int> id = debugger_.AddBreakpoint(*parsed);
    ASSERT_TRUE(id.ok()) << id.status();
    processor_->Execute(kMaxCycles);
    ASSERT_FALSE(debugger_.GetStops().empty());
    debugger_.RemoveBreakpoint(*id);
    ShowStopped();
  }

  // Sets the target stopped, as the processor is, and shows the next
  // instruction, as a stop does.
  void ShowStopped() {
    target_.SetStopped(&debugger_, processor_, 0);
    view_->ShowNextInstruction();
    view_->Update();
  }

  // Each sets the target as DebugViewTest's of the same name do, and updates
  // the view.
  void ShowRunning() { DebugViewTest::ShowRunning(*view_); }
  void ShowEndStop() { DebugViewTest::ShowEndStop(*view_); }
  void ShowOff() { DebugViewTest::ShowOff(*view_); }

  // Returns the address of `location`, which must be in one place.
  DebugAddress GetAddress(std::string_view location) {
    const absl::StatusOr<std::vector<DebugAddress>> addresses =
        debugger_.Resolve(*ParseLocation(location));
    EXPECT_TRUE(addresses.ok() && addresses->size() == 1) << location;
    if (!addresses.ok() || addresses->size() != 1) {
      return {};
    }
    return addresses->front();
  }

  // Returns the view's rows, laid out at `size`, without trailing spaces.
  std::vector<std::string> GetText(TextSize size = kSize) {
    view_->Update();
    std::vector<std::string> rows = GetRows(view_->GetText(size));
    for (std::string& row : rows) {
      absl::StripTrailingAsciiWhitespace(&row);
    }
    return rows;
  }

  // Returns the attributes of the first cell of each row of the view, laid out
  // at `size`.
  std::vector<uint8_t> GetAttributes(TextSize size = kSize) {
    view_->Update();
    const TextContent& content = view_->GetText(size);
    std::vector<uint8_t> attributes;
    for (int row = 0; row < content.size.rows; ++row) {
      attributes.push_back(GetRowAttributes(content, row).front());
    }
    return attributes;
  }

  // Returns the view's selected location, or nullopt if it has none.
  std::optional<DebugLocation> GetSelected() {
    absl::StatusOr<DebugLocation> location = view_->GetSelectedLocation();
    if (!location.ok()) {
      return std::nullopt;
    }
    return *std::move(location);
  }

  // Returns the selected location as text, or empty if there is none.
  std::string GetSelectedText() {
    view_->Update();
    const std::optional<DebugLocation> location = GetSelected();
    if (!location.has_value()) {
      return std::string();
    }
    return FormatLocation(*location);
  }

  // Types `keys` in the view, which must take each, once it is laid out.
  void Type(std::vector<uint16_t> keys) {
    GetText();
    for (const uint16_t key : keys) {
      EXPECT_TRUE(view_->HandleKey(key)) << key;
    }
  }

  gb::FileSystem file_system_;
  SourceFiles source_files_{&file_system_, {}};
  std::unique_ptr<AsmProgram> program_;
  std::unique_ptr<CodeView> view_;
  std::unique_ptr<ViewInSet> in_set_;
};

TEST_F(CodeViewTest, NothingToShowBeforeAStop) {
  Start();
  EXPECT_THAT(GetText(), ElementsAre(DebugTarget::kNotStoppedText, "", "", "",
                                     "", "", ""));
  EXPECT_EQ(GetAttributes()[0], kTextFaint);

  // The next instruction needs a stop.
  ShowRunning();
  view_->ShowNextInstruction();
  EXPECT_THAT(GetText(), ElementsAre(DebugTarget::kNotStoppedText, "", "", "",
                                     "", "", ""));
}

TEST_F(CodeViewTest, SourceAtAStop) {
  Start();
  RunTo("[MAIN]");
  EXPECT_THAT(
      GetText(),
      ElementsAre("\"TEST\" main.oza", "            .STACK 16", "        MAIN:",
                  Marks(U' ', CodeView::kNextMark) + "1000     MVQ R0, 1",
                  "   1001     CALL FUNC", "        ; Loops forever.",
                  "        STOP:"));

  // Lines that wrote nothing are faint, and the selected line is inverse.
  EXPECT_THAT(GetAttributes(),
              ElementsAre(0, kTextFaint, kTextFaint, kTextInverse, 0,
                          kTextFaint, kTextFaint));
}

TEST_F(CodeViewTest, UpdateChangesNothingUnlessSomethingDid) {
  Start();
  RunTo("[MAIN]");
  GetText();
  in_set_->Changed();
  view_->Update();
  EXPECT_FALSE(in_set_->Changed());

  // Each of what it reads changes it.
  const absl::StatusOr<int> id =
      debugger_.AddBreakpoint(*ParseLocation("[STOP]"));
  ASSERT_TRUE(id.ok()) << id.status();
  view_->Update();
  EXPECT_TRUE(in_set_->Changed());
  source_files_.ForgetFiles();
  view_->Update();
  EXPECT_TRUE(in_set_->Changed());
  DebugModule module = *debugger_.GetModule(1);
  ASSERT_TRUE(debugger_.AddModule(1, std::move(module)).ok());
  view_->Update();
  EXPECT_TRUE(in_set_->Changed());
}

TEST_F(CodeViewTest, NoSourceHasItOnceItsFileReads) {
  Start();
  ShowRunning();
  ASSERT_TRUE(file_system_.DeleteFile("mem:/main.oza"));
  view_->ShowAddress(GetAddress("[MAIN]"));
  EXPECT_THAT(GetText(), Contains("No source at \"TEST\"[MAIN] (0:1000), "
                                  "main.oza:3."));

  // A file added, as the host's own are, is source from the next Update.
  source_files_.AddFile("mem:/main.oza", kMainSource);
  EXPECT_THAT(GetText(), Contains("\"TEST\" main.oza"));
}

TEST_F(CodeViewTest, BreakpointsEnabledAndDisabled) {
  Start();
  RunTo("[MAIN]");
  const absl::StatusOr<int> call =
      debugger_.AddBreakpoint(GetAddress("[MAIN+1]"));
  const absl::StatusOr<int> main =
      debugger_.AddBreakpoint(DebugLabel{.module = "TEST", .label = "MAIN"});
  ASSERT_TRUE(call.ok() && main.ok());
  debugger_.EnableBreakpoint(*call, false);
  EXPECT_THAT(
      GetText(),
      ElementsAre(_, _, _,
                  Marks(CodeView::kBreakpointMark, CodeView::kNextMark) +
                      "1000     MVQ R0, 1",
                  Marks(CodeView::kDisabledMark, U' ') + "1001     CALL FUNC",
                  _, _));
  EXPECT_TRUE(in_set_->Changed());

  // A line with an enabled and a disabled breakpoint shows the enabled one.
  ASSERT_TRUE(debugger_.AddBreakpoint(GetAddress("[MAIN]")).ok());
  debugger_.EnableBreakpoint(*main, false);
  EXPECT_THAT(GetText(), ElementsAre(_, _, _,
                                     Marks(CodeView::kBreakpointMark,
                                           CodeView::kNextMark) +
                                         "1000     MVQ R0, 1",
                                     _, _, _));

  // Nothing changed since, so the view didn't.
  in_set_->Changed();
  view_->Update();
  EXPECT_FALSE(in_set_->Changed());
}

TEST_F(CodeViewTest, DisassemblyWithoutAMap) {
  Start(/*with_map=*/false);
  RunTo("\"TEST\"[0:1]");

  // Outside a map, it scrolls back a word at a time, past the module's start.
  EXPECT_THAT(
      GetText(),
      ElementsAre("\"TEST\" disassembly", "   0FFF NOP", "   1000 MVQ.LW R0, 1",
                  Marks(U' ', CodeView::kNextMark) + "1001 CALL 0005h",
                  "   1003 JP 0003h", "   1005 MOV.LW R1, 1234h",
                  "   1007 RET"));
  EXPECT_EQ(GetAttributes()[3], kTextInverse);
}

TEST_F(CodeViewTest, WordPartwayThroughAnInstructionSelectsIt) {
  Start(/*with_map=*/false);
  RunTo("\"TEST\"[0:1]");

  // CALL's second word.
  view_->ShowAddress({.bank = 0, .address = 0x1002});
  EXPECT_THAT(GetText(),
              Contains(Marks(U' ', CodeView::kNextMark) + "1001 CALL 0005h"));
  EXPECT_EQ(GetAttributes()[3], kTextInverse);
}

TEST_F(CodeViewTest, DisassemblyWithAMapAndNoSource) {
  Start(/*with_map=*/true, /*with_source=*/false);
  RunTo("[MAIN]");

  // Each label is a faint line of its own above its instruction, with no
  // address or marks, and the instruction's line is selected.
  EXPECT_THAT(
      GetText(),
      ElementsAre(
          "\"TEST\" disassembly", "   0FFE NOP", "   0FFF NOP",
          "   MAIN:", Marks(U' ', CodeView::kNextMark) + "1000 MVQ.LW R0, 1",
          "   1001 CALL 0005h", "   STOP:"));
  EXPECT_THAT(GetAttributes(),
              ElementsAre(0, 0, 0, kTextFaint, kTextInverse, 0, kTextFaint));
}

TEST_F(CodeViewTest, AddressAndFileShown) {
  Start();
  RunTo("[MAIN]");
  EXPECT_TRUE(view_->ShowFile(1, 1, 2));
  EXPECT_THAT(GetText(),
              ElementsAre("\"TEST\" lib.oza", "        FUNC:",
                          "   1005     MOV R1, 1234h ; a   \xC3\xA9   b",
                          "   1007     RET", "", "", ""));
  EXPECT_EQ(GetAttributes()[3], kTextInverse);
  EXPECT_FALSE(view_->ShowFile(1, 2, 0));
  EXPECT_FALSE(view_->ShowFile(2, 0, 0));

  view_->ShowAddress(GetAddress("[STOP]"));
  EXPECT_THAT(GetText(), Contains("   1003     JP STOP"));
  view_->ShowAddress({.bank = 0, .address = 0x2000});
  EXPECT_THAT(GetText(),
              ElementsAre("Disassembly", _, _, "   2000 NOP", _, _, _));
}

TEST_F(CodeViewTest, SourceWhileTheOzzyRuns) {
  Start();
  RunTo("[MAIN]");
  ShowEndStop();

  // Source shows as it did, with no next instruction, and not faint.
  EXPECT_THAT(GetText(),
              ElementsAre(_, _, _, "   1000     MVQ R0, 1", _, _, _));
  EXPECT_EQ(GetAttributes()[3], kTextInverse);
  EXPECT_TRUE(view_->ShowFile(1, 1, 0));
  EXPECT_THAT(GetText(), Contains("\"TEST\" lib.oza"));
  view_->ShowAddress(GetAddress("[STOP]"));
  EXPECT_THAT(GetText(), Contains("   1003     JP STOP"));

  // Off, nothing of the Ozzy stays, though its module is still there.
  ShowOff();
  EXPECT_THAT(GetText(), ElementsAre(DebugTarget::kNotStoppedText, "", "", "",
                                     "", "", ""));
}

TEST_F(CodeViewTest, SourceBeforeAStop) {
  Start();
  ShowRunning();
  EXPECT_TRUE(view_->ShowFile(1, 0, 3));
  EXPECT_THAT(GetText(), ElementsAre("\"TEST\" main.oza", _, _, _,
                                     "   1001     CALL FUNC", _, _));
  EXPECT_EQ(GetAttributes()[4], kTextInverse);
}

TEST_F(CodeViewTest, RestartDropsTheOldOzzy) {
  // A restart is off and running again before the view set next updates the
  // view, so only the view's own Update at off is between them.
  Start();
  RunTo("[MAIN]");
  GetText();
  ShowOff();
  ShowRunning();
  EXPECT_THAT(GetText(), ElementsAre(DebugTarget::kNotStoppedText, "", "", "",
                                     "", "", ""));
}

TEST_F(CodeViewTest, DisassemblyWhileTheOzzyRuns) {
  Start(/*with_map=*/false);
  RunTo("\"TEST\"[0:1]");
  const std::vector<std::string> stopped = GetText();
  ShowEndStop();

  // The rows last read are kept, faint, with no next instruction.
  std::vector<std::string> frozen = stopped;
  frozen[3] = "   1001 CALL 0005h";
  EXPECT_EQ(GetText(), frozen);
  EXPECT_EQ(GetAttributes()[0], kTextFaint);
  EXPECT_EQ(GetAttributes()[3], kTextFaint | kTextInverse);

  // Read again at the next stop, and nothing off.
  ShowStopped();
  EXPECT_EQ(GetText(), stopped);
  EXPECT_EQ(GetAttributes()[3], kTextInverse);
  ShowOff();
  EXPECT_THAT(GetText(), ElementsAre(DebugTarget::kNotStoppedText, "", "", "",
                                     "", "", ""));
}

TEST_F(CodeViewTest, NoDisassemblyBeforeAStop) {
  Start(/*with_map=*/false);
  ShowRunning();
  view_->ShowAddress({.bank = 0, .address = 0x1001});
  EXPECT_THAT(GetText(), ElementsAre("No source at \"TEST\"[0:1] (0:1001).", "",
                                     "", "", "", "", ""));
}

TEST_F(CodeViewTest, RestartDropsTheDisassembly) {
  Start(/*with_map=*/false);
  RunTo("\"TEST\"[0:1]");
  GetText();
  ShowOff();
  ShowRunning();
  EXPECT_THAT(GetText(), ElementsAre(DebugTarget::kNotStoppedText, "", "", "",
                                     "", "", ""));
}

TEST_F(CodeViewTest, ModuleWithANewMapOrGone) {
  Start();
  RunTo("[MAIN]");
  EXPECT_TRUE(view_->ShowFile(1, 1, 0));
  GetText();

  // A new map shows the next instruction, at a stop.
  DebugModule module = *debugger_.GetModule(1);
  module.map = std::make_shared<ProgramMap>(*module.map);
  ASSERT_TRUE(debugger_.AddModule(1, std::move(module)).ok());
  EXPECT_THAT(GetText(), Contains(Marks(U' ', CodeView::kNextMark) +
                                  "1000     MVQ R0, 1"));

  // Gone, it shows the next instruction's disassembly.
  debugger_.RemoveModule(1);
  EXPECT_THAT(GetText(), ElementsAre("Disassembly", _, _,
                                     Marks(U' ', CodeView::kNextMark) +
                                         "1000 MVQ.LW R0, 1",
                                     _, _, _));
}

TEST_F(CodeViewTest, ModuleMovedWithTheSameMap) {
  Start();
  RunTo("[MAIN]");
  GetText();
  DebugModule module = *debugger_.GetModule(1);
  module.segments.front().address = 0x3000;
  ASSERT_TRUE(debugger_.AddModule(1, std::move(module)).ok());
  EXPECT_THAT(GetText(), Contains("   3001     CALL FUNC"));
}

TEST_F(CodeViewTest, StopReadsTheLinesCodeOnlyWhenTheModulesChange) {
  Start();
  RunTo("[MAIN]");
  GetText();

  // A stop in the same file, as a step makes, keeps the lines' code.
  ShowStopped();
  EXPECT_THAT(GetText(), Contains("   1001     CALL FUNC"));

  // A module moved between stops, before any Update reads it, is read at the
  // stop.
  DebugModule module = *debugger_.GetModule(1);
  module.segments.front().address = 0x3000;
  ASSERT_TRUE(debugger_.AddModule(1, std::move(module)).ok());
  target_.SetStopped(&debugger_, processor_, 0);
  view_->ShowAddress({.bank = 0, .address = 0x3001});
  EXPECT_THAT(GetText(), Contains(Marks(U' ', U' ') + "3001     CALL FUNC"));
}

TEST_F(CodeViewTest, EachLabelAtAnInstructionIsALine) {
  Start(/*with_map=*/true, /*with_source=*/false, kLabelsSource);
  RunTo("[MAIN]");
  ASSERT_TRUE(debugger_.AddBreakpoint(GetAddress("[MAIN]")).ok());

  // The marks are only on the instruction's line.
  EXPECT_THAT(GetText(), ElementsAre("\"TEST\" disassembly", "   0FFE NOP",
                                     "   0FFF NOP", "   MAIN:", "   START:",
                                     Marks(CodeView::kBreakpointMark,
                                           CodeView::kNextMark) +
                                         "1000 MVQ.LW R0, 1",
                                     "   ONE:"));
  EXPECT_THAT(GetAttributes(), ElementsAre(0, 0, 0, kTextFaint, kTextFaint,
                                           kTextInverse, kTextFaint));
}

TEST_F(CodeViewTest, LabelLinesPushTheSelectedInstructionDownInAView) {
  Start(/*with_map=*/true, /*with_source=*/false, kLabelsSource);
  RunTo("[MAIN]");

  // A title and two rows: the selected instruction's line, and as many of its
  // labels as fit above it.
  constexpr TextSize kSmall = {.columns = 48, .rows = 3};
  EXPECT_THAT(GetText(kSmall), ElementsAre(_, "   START:",
                                           Marks(U' ', CodeView::kNextMark) +
                                               "1000 MVQ.LW R0, 1"));
  EXPECT_THAT(GetAttributes(kSmall), ElementsAre(0, kTextFaint, kTextInverse));

  // Down and Up move an instruction at a time, past the label lines, and the
  // selected one stays in view.
  EXPECT_TRUE(view_->HandleKey(kKeyDown));
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[ONE]");
  EXPECT_THAT(GetText(kSmall), ElementsAre(_, "   ONE:", "   1001 NOP"));
  EXPECT_THAT(GetAttributes(kSmall), ElementsAre(0, kTextFaint, kTextInverse));
  EXPECT_TRUE(view_->HandleKey(kKeyDown));
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[TWO]");
  EXPECT_THAT(GetText(kSmall), ElementsAre(_, "   TWO:", "   1002 JP 0000h"));
  EXPECT_TRUE(view_->HandleKey(kKeyUp));
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[ONE]");
  EXPECT_THAT(GetText(kSmall), ElementsAre(_, "   ONE:", "   1001 NOP"));
  EXPECT_TRUE(view_->HandleKey(kKeyUp));
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[MAIN]");
  EXPECT_THAT(GetText(kSmall), ElementsAre(_, "   START:",
                                           Marks(U' ', CodeView::kNextMark) +
                                               "1000 MVQ.LW R0, 1"));
}

TEST_F(CodeViewTest, CodeShownBelowItsLabelsIsInViewWithCodeAfterIt) {
  std::string source = ".STACK 16\n";
  for (const char label : std::string_view("ABCDEFGH")) {
    absl::StrAppend(&source, std::string(1, label), ":\n    NOP\n");
  }
  absl::StrAppend(&source, "    JP A\n");
  Start(/*with_map=*/true, /*with_source=*/false, source);
  RunTo("[A]");
  GetText();

  // Label lines would push E below the rows from the top shown, which reading
  // counts, so E is a third of the way down, with what follows it in view, as
  // at each stop of a step.
  view_->ShowAddress(GetAddress("[E]"));
  EXPECT_THAT(GetText(), ElementsAre(_, "   D:", "   1003 NOP", "   E:",
                                     "   1004 NOP", "   F:", "   1005 NOP"));
  EXPECT_EQ(GetAttributes()[4], kTextInverse);
}

TEST_F(CodeViewTest, LHidesAndShowsTheLabels) {
  Start(/*with_map=*/true, /*with_source=*/false);
  RunTo("[MAIN]");
  const std::vector<std::string> shown = GetText();

  // Hidden, the instructions' lines are as they were, in the same columns,
  // with more of them in view.
  Type({'L'});
  EXPECT_THAT(
      GetText(),
      ElementsAre("\"TEST\" disassembly", "   0FFE NOP", "   0FFF NOP",
                  Marks(U' ', CodeView::kNextMark) + "1000 MVQ.LW R0, 1",
                  "   1001 CALL 0005h", "   1003 JP 0003h",
                  "   1005 MOV.LW R1, 1234h"));
  EXPECT_THAT(GetAttributes(), ElementsAre(0, 0, 0, kTextInverse, 0, 0, 0));

  // The title still names the module, and the letter in either case shows
  // them again, but not with Shift.
  EXPECT_EQ(GetText().front(), "\"TEST\" disassembly");
  Type({'l'});
  EXPECT_EQ(GetText(), shown);
  EXPECT_FALSE(view_->HandleKey('L' | kKeyShift));
  EXPECT_FALSE(view_->HandleKey('L' | kKeyCtrl));
  EXPECT_EQ(GetText(), shown);
}

TEST_F(CodeViewTest, LabelsHiddenStayHidden) {
  Start(/*with_map=*/true, /*with_source=*/false);
  RunTo("[MAIN]");
  Type({'L'});
  const std::vector<std::string> hidden = GetText();

  // While the Ozzy runs, L shows them on the faint rows.
  ShowEndStop();
  EXPECT_THAT(GetText(), Not(Contains("   MAIN:")));
  Type({'L'});
  EXPECT_THAT(GetText(), Contains("   MAIN:"));
  EXPECT_EQ(GetAttributes()[3], kTextFaint);
  Type({'L'});

  // A stop, and a restart, keep them hidden.
  ShowStopped();
  EXPECT_EQ(GetText(), hidden);
  ShowOff();
  ShowRunning();
  ShowStopped();
  EXPECT_EQ(GetText(), hidden);
}

TEST_F(CodeViewTest, LIsntTakenWithoutDisassembly) {
  Start();
  ShowRunning();
  EXPECT_FALSE(view_->HandleKey('L'));
  RunTo("[MAIN]");
  EXPECT_THAT(GetText(), Contains("\"TEST\" main.oza"));
  EXPECT_FALSE(view_->HandleKey('L'));
  EXPECT_FALSE(view_->HandleKey('l'));

  // It shows the labels in disassembly as before.
  Type({kKeyTab});
  EXPECT_THAT(GetText(), Contains("   MAIN:"));
}

TEST_F(CodeViewTest, DisassemblyAfterData) {
  // Data before MAIN decodes as instructions that pass over it.
  Start(/*with_map=*/true, /*with_source=*/false,
        "    .STACK 16\n"
        "    .DW 0FFFFh, 0FFFFh, 0FFFFh, 0FFFFh, 0FFFFh, 0FFFFh, 0FFFFh\n"
        "MAIN:\n"
        "    MVQ R0, 1\n"
        "    JP MAIN\n");
  RunTo("[MAIN]");
  EXPECT_THAT(GetText(),
              Contains(Marks(U' ', CodeView::kNextMark) + "1007 MVQ.LW R0, 1"));
}

TEST_F(CodeViewTest, BankThatIsNoMemoryBanksHasNoSource) {
  Start();
  RunTo("[MAIN]");
  view_->ShowAddress({.bank = kMaxMemoryBanks, .address = 0});
  EXPECT_THAT(GetText(), Contains("No source at 10:0000."));
}

TEST_F(CodeViewTest, DisassemblyGivesWayToSourceWhenGivenAMap) {
  Start(/*with_map=*/false);
  RunTo("\"TEST\"[0:1]");
  GetText();
  DebugModule module = *debugger_.GetModule(1);
  module.map = std::make_shared<ProgramMap>(program_->GetMap());
  ASSERT_TRUE(debugger_.AddModule(1, std::move(module)).ok());
  EXPECT_THAT(GetText(), Contains(Marks(U' ', CodeView::kNextMark) +
                                  "1001     CALL FUNC"));
}

TEST_F(CodeViewTest, NoSourceWhileTheOzzyRuns) {
  Start(/*with_map=*/false);
  RunTo("\"TEST\"[0:1]");
  ShowEndStop();

  // Code with no source needs a stop to disassemble.
  view_->ShowAddress({.bank = 0, .address = 0x1001});
  EXPECT_THAT(GetText(), ElementsAre("No source at \"TEST\"[0:1] (0:1001).", "",
                                     "", "", "", "", ""));

  // Given a map, the code has source.
  DebugModule module = *debugger_.GetModule(1);
  module.map = std::make_shared<ProgramMap>(program_->GetMap());
  ASSERT_TRUE(debugger_.AddModule(1, std::move(module)).ok());
  EXPECT_THAT(GetText(), Contains("   1001     CALL FUNC"));

  // Without one, it says so as the Ozzy runs, and off, there is nothing.
  view_->ShowAddress({.bank = 0, .address = 0x2000});
  EXPECT_THAT(GetText(), Contains("No source at 0:2000."));
  ShowOff();
  EXPECT_THAT(GetText(), ElementsAre(DebugTarget::kNotStoppedText, "", "", "",
                                     "", "", ""));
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

TEST_F(CodeViewTest, DisassemblyGivesWayToSourceOnceItsFileReads) {
  Start();
  ASSERT_TRUE(file_system_.DeleteFile("mem:/main.oza"));
  RunTo("[MAIN]");
  EXPECT_THAT(GetText(), Contains("\"TEST\" disassembly"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/main.oza", kMainSource));
  source_files_.ForgetFiles();
  EXPECT_THAT(GetText(), Contains("\"TEST\" main.oza"));
}

TEST_F(CodeViewTest, FileReadAgainShorterKeepsTheSelectionInIt) {
  Start();
  RunTo("[MAIN]");
  ASSERT_TRUE(view_->ShowFile(1, 1, 2));
  GetText();
  ASSERT_TRUE(file_system_.WriteFile("mem:/lib.oza", "FUNC:\n"));
  source_files_.ForgetFiles();
  EXPECT_THAT(GetText(), ElementsAre("\"TEST\" lib.oza", "        FUNC:", "",
                                     "", "", "", ""));
  EXPECT_EQ(GetAttributes()[1], kTextFaint | kTextInverse);
}

TEST_F(CodeViewTest, FileThatNoLongerReads) {
  Start();
  RunTo("[MAIN]");
  GetText();
  ASSERT_TRUE(file_system_.DeleteFile("mem:/main.oza"));
  source_files_.ForgetFiles();
  EXPECT_THAT(GetText(), ElementsAre("\"TEST\" disassembly", _, _, "   MAIN:",
                                     Marks(U' ', CodeView::kNextMark) +
                                         "1000 MVQ.LW R0, 1",
                                     _, _));
}

TEST_F(CodeViewTest, KeysDoNothingWithNothingShown) {
  Start();
  constexpr uint16_t kKeys[] = {
      kKeyUp,   kKeyDown,           kKeyPageDown,
      kKeyHome, kKeyEnd | kKeyCtrl, kKeyRight | kKeyCtrl,
      kKeyTab};
  for (const uint16_t key : kKeys) {
    EXPECT_FALSE(view_->HandleKey(key)) << key;
  }
  EXPECT_EQ(view_->GetSelectedLocation().status().message(),
            "The code view shows no code.");
}

TEST_F(CodeViewTest, SelectedModule) {
  Start();
  EXPECT_EQ(view_->GetSelectedModule(), std::nullopt);

  // In source, and in disassembly.
  RunTo("[MAIN]");
  EXPECT_EQ(view_->GetSelectedModule(), 1);
  Type({kKeyTab});
  EXPECT_THAT(GetText(), Contains("   MAIN:"));
  EXPECT_EQ(view_->GetSelectedModule(), 1);

  // No module holds the address.
  view_->ShowAddress({.bank = 3, .address = 0});
  EXPECT_EQ(view_->GetSelectedModule(), std::nullopt);

  // The source's module is gone, before the view reads the modules.
  view_->ShowAddress(GetAddress("[MAIN]"));
  EXPECT_EQ(view_->GetSelectedModule(), 1);
  debugger_.RemoveModule(1);
  EXPECT_EQ(view_->GetSelectedModule(), std::nullopt);
}

TEST_F(CodeViewTest, KeysMoveThroughSource) {
  Start();
  RunTo("[MAIN]");
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[\"main.oza\":3]");

  // Down past the bottom scrolls a line.
  Type({kKeyDown, kKeyDown, kKeyDown, kKeyDown});
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[\"main.oza\":7]");
  EXPECT_THAT(GetText(), ElementsAre(_, "        MAIN:", _, _, _, _,
                                     "   1003     JP STOP"));
  Type({kKeyUp});
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[\"main.oza\":6]");

  // The end of the file, whose last line has no code after it, so it is no
  // location, and its start.
  Type({kKeyEnd | kKeyCtrl, kKeyDown});
  EXPECT_EQ(GetAttributes()[6], kTextFaint | kTextInverse);
  EXPECT_EQ(view_->GetSelectedLocation().status().message(),
            "There is no code at or after the code view's selected line.");
  Type({kKeyHome | kKeyCtrl, kKeyUp});
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[\"main.oza\":1]");

  // A page moves the selected line and the view.
  Type({kKeyPageDown});
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[\"main.oza\":6]");
  Type({kKeyPageUp});
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[\"main.oza\":1]");

  // Home goes back to the next instruction.
  Type({kKeyHome});
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[\"main.oza\":3]");
  EXPECT_FALSE(view_->HandleKey('x'));
}

TEST_F(CodeViewTest, TabSwitchesBetweenSourceAndDisassembly) {
  Start();
  RunTo("[MAIN]");
  Type({kKeyDown, kKeyTab});
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[MAIN+1]");
  EXPECT_THAT(GetText(), ElementsAre("\"TEST\" disassembly", "   MAIN:",
                                     Marks(U' ', CodeView::kNextMark) +
                                         "1000 MVQ.LW R0, 1",
                                     "   1001 CALL 0005h", _, _, _));
  Type({kKeyTab});
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[\"main.oza\":4]");

  // A line that wrote nothing switches at the next line that wrote code.
  Type({kKeyDown, kKeyTab});
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[STOP]");
}

TEST_F(CodeViewTest, DisassemblyChosenWithTabStaysUntilTabOrAStop) {
  Start();
  RunTo("[MAIN]");
  Type({kKeyTab});
  EXPECT_THAT(GetText(), Contains("\"TEST\" disassembly"));

  // A module added, the source files forgotten, as the host does when a
  // module is added with a map, and a module given a new map, each keep the
  // disassembly.
  ASSERT_TRUE(debugger_
                  .AddModule(2, {.name = "OTHER",
                                 .segments = {{.address = 0x8000, .size = 1}}})
                  .ok());
  EXPECT_THAT(GetText(), Contains("\"TEST\" disassembly"));
  source_files_.ForgetFiles();
  EXPECT_THAT(GetText(), Contains("\"TEST\" disassembly"));
  DebugModule module = *debugger_.GetModule(1);
  module.map = std::make_shared<ProgramMap>(*module.map);
  ASSERT_TRUE(debugger_.AddModule(1, std::move(module)).ok());
  EXPECT_THAT(GetText(), Contains("\"TEST\" disassembly"));

  // Its labels are those of the modules there now.
  const DebugModule removed = *debugger_.GetModule(1);
  debugger_.RemoveModule(1);
  EXPECT_THAT(GetText(),
              Contains(Marks(U' ', CodeView::kNextMark) + "1000 MVQ.LW R0, 1"));

  // Tab, and a stop, show source.
  ASSERT_TRUE(debugger_.AddModule(1, removed).ok());
  EXPECT_THAT(GetText(), Contains("\"TEST\" disassembly"));
  Type({kKeyTab});
  EXPECT_THAT(GetText(), Contains("\"TEST\" main.oza"));
  Type({kKeyTab});
  EXPECT_THAT(GetText(), Contains("\"TEST\" disassembly"));
  ShowStopped();
  EXPECT_THAT(GetText(), Contains("\"TEST\" main.oza"));
}

TEST_F(CodeViewTest, DisassemblyChosenWithTabStaysAsItMoves) {
  Start();
  RunTo("[MAIN]");
  Type({kKeyTab, kKeyEnd | kKeyCtrl});
  ASSERT_TRUE(debugger_
                  .AddModule(2, {.name = "OTHER",
                                 .segments = {{.address = 0x8000, .size = 1}}})
                  .ok());
  EXPECT_THAT(GetText(), Contains("\"TEST\" disassembly"));
}

TEST_F(CodeViewTest, DisassemblyMovedWithNoSourceGivesWayToSource) {
  Start(/*with_map=*/false);
  RunTo("\"TEST\"[0:1]");
  Type({kKeyDown});
  DebugModule module = *debugger_.GetModule(1);
  module.map = std::make_shared<ProgramMap>(program_->GetMap());
  ASSERT_TRUE(debugger_.AddModule(1, std::move(module)).ok());
  EXPECT_THAT(GetText(), Contains("\"TEST\" main.oza"));
}

TEST_F(CodeViewTest, DisassemblyAtItsEndsWithNoSourceGivesWayToSource) {
  Start(/*with_map=*/false);
  RunTo("\"TEST\"[0:1]");
  Type({kKeyEnd | kKeyCtrl, kKeyHome | kKeyCtrl});
  DebugModule module = *debugger_.GetModule(1);
  module.map = std::make_shared<ProgramMap>(program_->GetMap());
  ASSERT_TRUE(debugger_.AddModule(1, std::move(module)).ok());
  EXPECT_THAT(GetText(), Contains("\"TEST\" main.oza"));
}

TEST_F(CodeViewTest, ModulesFilesInTurn) {
  Start();
  RunTo("[MAIN]");
  Type({kKeyRight | kKeyCtrl});
  EXPECT_THAT(GetText(),
              ElementsAre("\"TEST\" lib.oza", "        FUNC:",
                          "   1005     MOV R1, 1234h ; a   \xC3\xA9   b",
                          "   1007     RET", "", "", ""));
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[\"lib.oza\":1]");

  // There is no file after the last, or before the first.
  EXPECT_FALSE(view_->HandleKey(kKeyRight | kKeyCtrl));
  EXPECT_THAT(GetText(), Contains("\"TEST\" lib.oza"));
  Type({kKeyLeft | kKeyCtrl});
  EXPECT_FALSE(view_->HandleKey(kKeyLeft | kKeyCtrl));
  EXPECT_THAT(GetText(), Contains("\"TEST\" main.oza"));

  // From the disassembly, it is the file after the selected line's.
  Type({kKeyHome, kKeyTab, kKeyRight | kKeyCtrl});
  EXPECT_THAT(GetText(), Contains("\"TEST\" lib.oza"));
}

TEST_F(CodeViewTest, KeysMoveThroughDisassembly) {
  Start(/*with_map=*/true, /*with_source=*/false);
  RunTo("[FUNC]");

  // Up goes back by the map's statements, which are two words before FUNC.
  Type({kKeyUp});
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[STOP]");
  Type({kKeyUp, kKeyUp});
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[MAIN]");
  EXPECT_THAT(GetText(),
              ElementsAre(_, "   MAIN:", "   1000 MVQ.LW R0, 1", _, _, _, _));
  Type({kKeyDown, kKeyDown});
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[STOP]");

  // Down past the bottom scrolls an instruction at a time, with its labels,
  // keeping the selected line in view.
  Type({kKeyDown, kKeyDown, kKeyDown, kKeyDown});
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[FUNC+4]");
  EXPECT_THAT(GetText(),
              ElementsAre(_, "   FUNC:", _, "   1007 RET", "   1008 NOP",
                          "   1009 NOP", "   100A NOP"));
  EXPECT_EQ(GetAttributes()[5], kTextInverse);

  // A page moves the selected line and the view by the instructions shown, as
  // label lines take rows too.
  Type({kKeyPageUp});
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[STOP]");
  EXPECT_THAT(
      GetText(),
      ElementsAre(_, "   0FFF NOP", "   MAIN:", "   1000 MVQ.LW R0, 1",
                  "   1001 CALL 0005h", "   STOP:", "   1003 JP 0003h"));
  Type({kKeyPageDown});
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[FUNC+3]");

  // The start and end of the segment.
  Type({kKeyEnd | kKeyCtrl});
  const DebugSegment& segment = debugger_.GetModule(1)->segments.front();
  EXPECT_EQ(GetSelectedText(),
            absl::StrFormat("\"TEST\"[FUNC+%X]", segment.size - 6));
  Type({kKeyHome | kKeyCtrl});
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[MAIN]");

  // Home goes back to the next instruction.
  Type({kKeyHome});
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[FUNC]");
}

TEST_F(CodeViewTest, KeysWhileTheOzzyRuns) {
  Start();
  RunTo("[MAIN]");
  ShowEndStop();

  // Source moves and changes files, but has no next instruction to go to, and
  // no disassembly to switch to, so those keys do nothing.
  Type({kKeyDown});
  EXPECT_FALSE(view_->HandleKey(kKeyHome));
  EXPECT_FALSE(view_->HandleKey(kKeyTab));
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[\"main.oza\":4]");
  Type({kKeyRight | kKeyCtrl});
  EXPECT_THAT(GetText(), Contains("\"TEST\" lib.oza"));

  // Disassembly doesn't move, but switches to source.
  ShowStopped();
  Type({kKeyHome, kKeyTab});
  ShowEndStop();
  GetText();
  EXPECT_FALSE(view_->HandleKey(kKeyDown));
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[MAIN]");
  EXPECT_TRUE(view_->HandleKey(kKeyTab));
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[\"main.oza\":3]");
}

TEST_F(CodeViewTest, KeysBeforeAStopAndOff) {
  Start();
  ShowRunning();
  ASSERT_TRUE(view_->ShowFile(1, 0, 2));
  Type({kKeyDown});
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[\"main.oza\":4]");

  // Off, it shows nothing, so keys do nothing and it has no line.
  ShowOff();
  EXPECT_FALSE(view_->HandleKey(kKeyDown));
  EXPECT_EQ(view_->GetSelectedLocation().status().message(),
            "The code view shows no code.");
}

TEST_F(CodeViewTest, RestartDropsWhereTheViewWasScrolled) {
  Start(/*with_map=*/false);
  RunTo("\"TEST\"[0:1]");
  const std::vector<std::string> stopped = GetText();
  Type({kKeyUp, kKeyUp, kKeyUp});
  ASSERT_NE(GetText(), stopped);
  ShowOff();
  ShowRunning();
  ShowStopped();
  EXPECT_EQ(GetText(), stopped);
}

TEST_F(CodeViewTest, TabKeepsDisassemblyWithNoSourceWhileTheOzzyRuns) {
  Start(/*with_map=*/false);
  RunTo("\"TEST\"[0:1]");
  const std::vector<std::string> stopped = GetText();
  ShowEndStop();
  EXPECT_FALSE(view_->HandleKey(kKeyTab));
  EXPECT_EQ(GetText().front(), stopped.front());
}

TEST_F(CodeViewTest, KeysOnCodeWithNoSource) {
  Start(/*with_map=*/false);
  RunTo("\"TEST\"[0:1]");
  ShowEndStop();
  view_->ShowAddress({.bank = 0, .address = 0x1003});
  EXPECT_EQ(GetSelectedText(), "0:1003");

  // Stopped again, with the view left where it was, it is disassembled to move
  // through.
  target_.SetStopped(&debugger_, processor_, 0);
  Type({kKeyDown});
  EXPECT_EQ(GetSelectedText(), "\"TEST\"[0:5]");
  EXPECT_THAT(GetText(), Contains("\"TEST\" disassembly"));
}

TEST_F(CodeViewTest, SelectedDisassemblyInAModuleWhoseNameIsntPrintable) {
  Start(/*with_map=*/false);
  DebugModule module = *debugger_.GetModule(1);
  module.name = "A\nB";
  ASSERT_TRUE(debugger_.AddModule(1, std::move(module)).ok());
  RunTo("0:1001");

  // Its name couldn't be read back, so the location is the address.
  EXPECT_EQ(GetSelectedText(), "0:1001");
}

TEST_F(CodeViewTest, KeyThatDoesNothingLeavesCodeWithNoSource) {
  Start(/*with_map=*/false);
  RunTo("\"TEST\"[0:1]");
  ShowEndStop();
  view_->ShowAddress({.bank = 0, .address = 0x1003});
  target_.SetStopped(&debugger_, processor_, 0);
  EXPECT_FALSE(view_->HandleKey('x'));
  EXPECT_FALSE(view_->HandleKey(kKeyRight | kKeyCtrl));
  EXPECT_THAT(GetText(), Contains("No source at \"TEST\"[0:3] (0:1003)."));
}

TEST_F(CodeViewTest, LineShownOutOfViewIsCentredAfterAnother) {
  std::string source = ".STACK 16\nMAIN:\n";
  for (int i = 0; i < 30; ++i) {
    absl::StrAppend(&source, "    NOP\n");
  }
  absl::StrAppend(&source, "STOP:\n    JP STOP\n    .INCLUDE \"lib.oza\"\n");
  Start(/*with_map=*/true, /*with_source=*/true, source);
  RunTo("[MAIN]");

  // A page down keeps its top while lines are shown in view of it, and is left
  // once one is shown out of view, so a line shown in view of it again is a
  // third of the way down.
  Type({kKeyPageDown});
  ASSERT_TRUE(view_->ShowFile(1, 0, 30));
  GetText();
  ASSERT_TRUE(view_->ShowFile(1, 0, 8));
  EXPECT_THAT(GetText(),
              ElementsAre(_, "   1004     NOP", _, "   1006     NOP", _, _, _));
  EXPECT_EQ(GetAttributes()[3], kTextInverse);
}

TEST_F(CodeViewTest, AnotherFileStartsAtItsTop) {
  Start();
  RunTo("[MAIN]");
  Type({kKeyEnd | kKeyCtrl, kKeyRight | kKeyCtrl});
  EXPECT_THAT(GetText(), ElementsAre("\"TEST\" lib.oza", "        FUNC:", _, _,
                                     "", "", ""));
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

TEST_F(CodeViewTest, SelectedFileIsNamedByItsWholePathIfAnotherHasItsName) {
  ASSERT_TRUE(file_system_.CreateFolder("mem:/a"));
  ASSERT_TRUE(file_system_.CreateFolder("mem:/b"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/a/util.oza", "UTIL:\n    NOP\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/b/util.oza", "    HALT\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/two.oza",
                                     ".STACK 16\nMAIN:\n"
                                     "    .INCLUDE \"a/util.oza\"\n"
                                     "    .INCLUDE \"b/util.oza\"\n"));
  std::unique_ptr<AsmProgram> program =
      AssembleProgramFile(GetDefaultSyntax(), file_system_, "mem:/two.oza");
  ASSERT_NE(program, nullptr);
  Start();
  ASSERT_TRUE(
      debugger_
          .AddModule(2,
                     {.name = "TWO",
                      .segments = {{.address = 0x8000, .size = 0x10}},
                      .map = std::make_shared<ProgramMap>(program->GetMap())})
          .ok());
  ShowRunning();

  // "util.oza" names both files, so the whole path names the one shown.
  ASSERT_TRUE(view_->ShowFile(2, 2, 0));
  EXPECT_EQ(GetSelectedText(), "\"TWO\"[\"mem:/b/util.oza\":1]");
}

}  // namespace
}  // namespace oz3
