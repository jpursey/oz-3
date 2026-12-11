// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/memory_view.h"

#include <cstdint>
#include <memory>
#include <string>
#include <string_view>
#include <vector>

#include "absl/algorithm/container.h"
#include "absl/strings/str_format.h"
#include "absl/types/span.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/asm/program_assembler.h"
#include "oz3/core/core_types.h"
#include "oz3/core/cpu_core.h"
#include "oz3/core/lockable.h"
#include "oz3/core/memory_bank.h"
#include "oz3/core/processor.h"
#include "oz3/debugger/debug_location.h"
#include "oz3/debugger/debug_text.h"
#include "oz3/debugger/debugger.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/app/debug_target.h"
#include "oz3/ozzy/app/debug_view_testing.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/machine/ozzy_settings.h"
#include "oz3/ozzy/machine/ozzy_testing.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_testing.h"
#include "oz3/program/program_loader.h"
#include "oz3/program/program_map.h"

namespace oz3 {
namespace {

using ::testing::Each;
using ::testing::ElementsAre;
using ::testing::HasSubstr;
using ::testing::Not;
using ::testing::StartsWith;

// Words of single and packed characters, and labels, two at one word.
constexpr std::string_view kDataProgram = R"---(
    .STACK 0
    MAIN:
        .DW 'Hello', 0
    PACKED:
        .DW "Hello", 0
    OTHER:
    ALIAS:
        .DW 0FFFFh, 1Fh
)---";

// The words kDataProgram writes, which fill its segment's first 12 words.
constexpr int kDataWords = 12;

// The keys that go to where the current core's registers point.
constexpr char kRegisterKeys[] = {'C', 'D', 'E', 'S', 'F'};

// Tests of the memory view, of an Ozzy with two cores, whose bank 1 has no
// memory in its last page, and whose debugger has a module, "TEST", for
// kDataProgram.
class MemoryViewTest : public DebugViewTest {
 protected:
  void SetUp() override {
    OzzySettings settings;
    settings.cores = 2;
    settings.banks = {0x7FFE, 0x7FFF};
    ASSERT_NO_FATAL_FAILURE(CreateOzzy(settings));
    start_ = AddModule(1, "TEST", kDataProgram);
    ASSERT_FALSE(HasFailure());
  }

  // Assembles and loads `source`, and adds it to the debugger as module `id`,
  // `name`. Returns its first segment's address, or adds a test failure.
  DebugAddress AddModule(int id, std::string_view name,
                         std::string_view source) {
    const std::unique_ptr<AsmProgram>& program =
        programs_.emplace_back(AssembleTestProgram(source));
    if (program == nullptr) {
      ADD_FAILURE() << "The program didn't assemble";
      return {};
    }
    if (DebugViewTest::AddModule(id, name, *program) ==
        ProgramLoader::kInvalidHandle) {
      return {};
    }
    const DebugSegment& segment = debugger_.GetModule(id)->segments[0];
    return {.bank = segment.bank, .address = segment.address};
  }

  // Resets core `core` before an instruction with `params`, and then sets its
  // SP and FP to `sp` and `fp`.
  void SetCoreRegisters(int core, const CpuCore::ResetParams& params,
                        uint16_t sp, uint16_t fp) {
    CpuCore* const cpu_core = processor_->GetCore(core);
    const std::unique_ptr<Lock> lock = cpu_core->RequestLock();
    ASSERT_TRUE(lock->IsLocked());
    cpu_core->Reset(*lock, params);
    cpu_core->SetWordRegister(*lock, CpuCore::SP, sp);
    cpu_core->SetWordRegister(*lock, CpuCore::FP, fp);
  }

  // Sets core 0's registers to point into banks 1 to 4, a different one for
  // each of MB's banks: CODE 1:1234, DATA 3:2345, EXTRA 4:3456, and STACK 2,
  // from 4000, with SP 13 and FP F, neither on a row.
  void SetCore0Registers() {
    const CpuCore::Banks banks = {.code = 1, .stack = 2, .data = 3, .extra = 4};
    SetCoreRegisters(0,
                     {.mb = banks.ToWord(),
                      .bc = 0x1234,
                      .bs = 0x4000,
                      .bd = 0x2345,
                      .be = 0x3456},
                     /*sp=*/0x13, /*fp=*/0xF);
  }

  // Returns the attributes of every cell of `view`'s text at `size`.
  static std::vector<uint8_t> GetAttributes(const MemoryView& view,
                                            TextSize size) {
    const TextContent& content = view.GetText(size);
    std::vector<uint8_t> attributes;
    for (int row = 0; row < size.rows; ++row) {
      const std::vector<uint8_t> row_attributes =
          GetRowAttributes(content, row);
      attributes.insert(attributes.end(), row_attributes.begin(),
                        row_attributes.end());
    }
    return attributes;
  }

  // Returns the words of bank `bank` from `address`, which it must have.
  absl::Span<uint16_t> GetMem(int bank, int address, int size) {
    return processor_->GetMemory(bank)->GetMem(address, size);
  }

  // Returns the rows of `content`, without trailing spaces.
  static std::vector<std::string> GetTrimmedRows(const TextContent& content) {
    std::vector<std::string> rows = GetRows(content);
    for (std::string& row : rows) {
      row.erase(row.find_last_not_of(' ') + 1);
    }
    return rows;
  }

  // Returns the view's rows at 80 columns and `rows` rows, without trailing
  // spaces.
  static std::vector<std::string> GetText(const MemoryView& view,
                                          int rows = 6) {
    return GetTrimmedRows(view.GetText({.columns = 80, .rows = rows}));
  }

  // Returns a line of the cells of the row `row` of `content`, a "_" for each
  // underlined, without trailing spaces.
  static std::string GetUnderlines(const TextContent& content, int row) {
    std::string underlines;
    for (const uint8_t attributes : GetRowAttributes(content, row)) {
      underlines.push_back((attributes & kTextUnderline) != 0 ? '_' : ' ');
    }
    underlines.erase(underlines.find_last_not_of(' ') + 1);
    return underlines;
  }

  // Returns the address of the view's first row as text.
  static std::string GetAddressText(const MemoryView& view) {
    return FormatLocation(view.GetAddress());
  }

  std::vector<std::unique_ptr<AsmProgram>> programs_;
  DebugAddress start_;  // The module's segment.
};

TEST_F(MemoryViewTest, Properties) {
  MemoryView view(&target_);
  EXPECT_EQ(view.GetName(), "memory");
  EXPECT_EQ(view.GetBorder(), ViewBorder::kNone);
  EXPECT_FALSE(view.IsModal());
  EXPECT_EQ(view.GetPreferredTextSize({.columns = 80, .rows = 30}),
            (TextSize{.columns = 67, .rows = 10}));
  EXPECT_EQ(view.GetPreferredTextSize({.columns = 40, .rows = 6}),
            (TextSize{.columns = 40, .rows = 3}));
  EXPECT_EQ(view.GetPreferredTextSize({.columns = 80, .rows = 2}),
            (TextSize{.columns = 67, .rows = 2}));
  EXPECT_EQ(view.GetAddress(), DebugAddress());
}

TEST_F(MemoryViewTest, OffSaysItIsntStopped) {
  // Off, it says the Ozzy isn't stopped, faint, and its keys do nothing.
  MemoryView view(&target_);
  view.Update();
  EXPECT_THAT(GetText(view, 2), ElementsAre(DebugTarget::kNotStoppedText, ""));
  EXPECT_THAT(GetAttributes(view, {.columns = 23, .rows = 1}),
              Each(kTextFaint));
  EXPECT_FALSE(view.HandleKey(kKeyDown));
  EXPECT_EQ(GetAddressText(view), "0:0000");
}

TEST_F(MemoryViewTest, RunningBeforeAStopSaysItIsntStopped) {
  MemoryView view(&target_);
  ShowRunning(view);
  EXPECT_THAT(GetText(view, 1), ElementsAre(DebugTarget::kNotStoppedText));
  EXPECT_THAT(GetAttributes(view, {.columns = 23, .rows = 1}),
              Each(kTextFaint));
  EXPECT_FALSE(view.HandleKey(kKeyDown));
  EXPECT_EQ(GetAddressText(view), "0:0000");
}

TEST_F(MemoryViewTest, OffAfterAStopDropsItAndStartsAgain) {
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo({.bank = 1, .address = 0x2000});
  ShowEndStop(view);
  ShowOff(view);
  EXPECT_THAT(GetText(view, 1), ElementsAre(DebugTarget::kNotStoppedText));
  EXPECT_EQ(GetAddressText(view), "0:0000");

  // Home goes back to the start too.
  ShowStopped(view);
  EXPECT_TRUE(view.HandleKey(kKeyDown));
  EXPECT_TRUE(view.HandleKey(kKeyHome));
  EXPECT_EQ(GetAddressText(view), "0:0000");
}

TEST_F(MemoryViewTest, MovedWhileOffShowsItAtTheNextStop) {
  // Going off starts the view again, but staying off doesn't.
  MemoryView view(&target_);
  ShowOff(view);
  view.MoveTo({.bank = 1, .address = 0x2000});
  view.Update();
  ShowRunning(view);
  ShowStopped(view);
  EXPECT_THAT(GetText(view, 1)[0], StartsWith("1:2000 W  "));
}

TEST_F(MemoryViewTest, KeysWorkOnlyWhileTheOzzyIsStopped) {
  // From the stop, before the view's next Update, until it ends.
  MemoryView view(&target_);
  target_.SetStopped(&debugger_, processor_, 0);
  EXPECT_TRUE(view.HandleKey(kKeyDown));
  target_.EndStop();
  EXPECT_FALSE(view.HandleKey(kKeyDown));
  EXPECT_EQ(GetAddressText(view), "0:0008");
}

TEST_F(MemoryViewTest, LaidOutAtANewSizeAfterTheStopEndedKeepsItsLines) {
  // The stop ends before the view's next Update.
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo({.bank = 1, .address = 0x2000});
  const std::vector<std::string> stopped = GetText(view, 2);
  target_.EndStop();
  EXPECT_EQ(GetText(view, 3),
            std::vector<std::string>({stopped[0], stopped[1], ""}));

  // The next Update draws them faint.
  view.Update();
  EXPECT_THAT(GetAttributes(view, {.columns = 8, .rows = 2}), Each(kTextFaint));
}

TEST_F(MemoryViewTest, RestartDropsTheOldOzzy) {
  // A restart is off and running again before the view is next updated, so
  // only the view's own Update at off is between them.
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo({.bank = 1, .address = 0x2000});
  ShowOff(view);
  ShowRunning(view);
  EXPECT_THAT(GetText(view, 1), ElementsAre(DebugTarget::kNotStoppedText));
  EXPECT_EQ(GetAddressText(view), "0:0000");
}

TEST_F(MemoryViewTest, WordsCharactersAndLabels) {
  // Past the module's end, words the test sets, with no labels.
  const uint16_t after[] = {0x2041, 0x7E7F, 0x0000, 0x8020};
  absl::c_copy(after,
               GetMem(start_.bank, start_.address + kDataWords, 4).begin());
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo(start_);
  const int bank = start_.bank;
  const int address = start_.address;
  const TextContent& content = view.GetText({.columns = 80, .rows = 7});
  const std::vector<std::string> rows = GetTrimmedRows(content);
  EXPECT_THAT(
      rows,
      ElementsAre(
          absl::StrFormat("%X:%04X    MAIN:", bank, address),
          absl::StrFormat("%X:%04X    PACKED:", bank, address + 6),
          absl::StrFormat("%X:%04X W  0048 0065 006C 006C 006F 0000 6548 6C6C  "
                          "H.e.l.l.o...Hell",
                          bank, address),
          absl::StrFormat("%X:%04X    ALIAS:", bank, address + 10),
          absl::StrFormat("%X:%04X    OTHER:", bank, address + 10),
          absl::StrFormat("%X:%04X W  006F 0000 FFFF 001F 2041 7E7F 0000 8020  "
                          "o.......A .~.. .",
                          bank, address + 8),
          absl::StrFormat("%X:%04X W  0000 0000 0000 0000 0000 0000 0000 0000  "
                          "................",
                          bank, address + 16)));

  // Labels are faint, and so are the characters of bytes that aren't
  // printable. A word with a label is underlined, its digits and characters,
  // once however many labels it has.
  const std::vector<uint8_t> label = GetRowAttributes(content, 0);
  EXPECT_THAT(absl::MakeConstSpan(label).first(rows[0].size()),
              Each(kTextFaint));
  EXPECT_THAT(absl::MakeConstSpan(label).subspan(rows[0].size()), Each(0));
  EXPECT_EQ(GetUnderlines(content, 0), "");
  EXPECT_EQ(
      GetUnderlines(content, 2),
      //         0048 0065 006C 006C 006F 0000 6548 6C6C  H.e.l.l.o...Hell
      "          ____                          ____       __          __");
  EXPECT_EQ(GetUnderlines(content, 5),
            //         006F 0000 FFFF 001F 2041 7E7F 0000 8020  o.......A .~.. .
            "                    ____                               __");
  EXPECT_EQ(GetUnderlines(content, 6), "");
  const std::vector<uint8_t> words = GetRowAttributes(content, 2);
  EXPECT_THAT(absl::MakeConstSpan(words).first(10), Each(0));
  EXPECT_THAT(absl::MakeConstSpan(words).subspan(10, 5),
              ElementsAre(kTextUnderline, kTextUnderline, kTextUnderline,
                          kTextUnderline, 0));
  const uint8_t kFaintUnderline = kTextFaint | kTextUnderline;
  EXPECT_THAT(absl::MakeConstSpan(words).subspan(51, 16),
              ElementsAre(kTextUnderline, kFaintUnderline, 0, kTextFaint, 0,
                          kTextFaint, 0, kTextFaint, 0, kTextFaint, kTextFaint,
                          kTextFaint, kTextUnderline, kTextUnderline, 0, 0));
}

TEST_F(MemoryViewTest, LabelsOnTheLastWord) {
  // From the word before the module, MAIN is the second word, and PACKED the
  // last.
  ASSERT_GT(start_.address, 0);
  GetMem(start_.bank, start_.address - 1, 1)[0] = 0x3412;
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo({.bank = start_.bank,
               .address = static_cast<uint16_t>(start_.address - 1)});
  const TextContent& content = view.GetText({.columns = 80, .rows = 3});
  EXPECT_EQ(
      GetTrimmedRows(content)[2],
      absl::StrFormat("%X:%04X R  3412 0048 0065 006C 006C 006F 0000 6548  "
                      ".4H.e.l.l.o...He",
                      start_.bank, start_.address - 1));
  EXPECT_EQ(
      GetUnderlines(content, 2),
      //         3412 0048 0065 006C 006C 006F 0000 6548  .4H.e.l.l.o...He
      "               ____                          ____    __          __");
}

TEST_F(MemoryViewTest, LabelsOnWordsSideBySide) {
  // The space between the words' digits isn't underlined, so each is a mark of
  // its own.
  const DebugAddress start = AddModule(2, "PAIR", R"---(
    .STACK 0
    FIRST:
        .DW 4241h
    SECOND:
        .DW 4443h
)---");
  ASSERT_FALSE(HasFailure());
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo(start);
  const TextContent& content = view.GetText({.columns = 80, .rows = 3});
  EXPECT_THAT(GetTrimmedRows(content)[2],
              StartsWith(absl::StrFormat("%X:%04X W  4241 4443 ", start.bank,
                                         start.address)));
  EXPECT_EQ(GetUnderlines(content, 2),
            //         4241 4443 0000 0000 0000 0000 0000 0000  ABCD
            "          ____ ____                                ____");
}

TEST_F(MemoryViewTest, RunningOnKeepsTheUnderlines) {
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo(start_);
  GetText(view, 3);
  ShowEndStop(view);
  const TextContent& content = view.GetText({.columns = 80, .rows = 3});
  EXPECT_EQ(
      GetUnderlines(content, 2),
      "          ____                          ____       __          __");
  const std::vector<uint8_t> words = GetRowAttributes(content, 2);
  EXPECT_EQ(words[10], kTextFaint | kTextUnderline);
  EXPECT_EQ(words[14], kTextFaint);
  EXPECT_EQ(words[51], kTextFaint | kTextUnderline);
}

TEST_F(MemoryViewTest, LabelsCutOffAtTheLastRow) {
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo(start_);
  EXPECT_THAT(GetText(view, 1),
              ElementsAre(absl::StrFormat("%X:%04X    MAIN:", start_.bank,
                                          start_.address)));
}

TEST_F(MemoryViewTest, WordsWithNoMemory) {
  // Bank 1 has no memory in its last page, and the bank wraps to its first.
  const uint16_t words[] = {0x4241, 0x4443, 0x4645, 0x4847};
  absl::c_copy(words, GetMem(1, 0xEFFC, 4).begin());
  absl::c_copy(words, GetMem(1, 0x0000, 4).begin());
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo({.bank = 1, .address = 0xEFFC});
  EXPECT_THAT(GetText(view, 1),
              ElementsAre("1:EFFC W  4241 4443 4645 4847 ---- ---- ---- ----  "
                          "ABCDEFGH"));
  view.MoveTo({.bank = 1, .address = 0xFFFC});
  view.Update();
  EXPECT_THAT(GetText(view, 1),
              ElementsAre("1:FFFC -  ---- ---- ---- ---- 4241 4443 4645 4847  "
                          "        ABCDEFGH"));
}

TEST_F(MemoryViewTest, ScreenPageWordsAreFaint) {
  // Bank 0's last page is the screen's, whose first cells the test writes as
  // a program does, and the words before it are memory.
  const uint16_t memory[] = {0x3231, 0x3433, 0x3635, 0x3837};
  absl::c_copy(memory, GetMem(0, 0xEFFC, 4).begin());
  MemoryBank* const bank = processor_->GetMemory(0);
  {
    const std::unique_ptr<Lock> lock = bank->RequestLock();
    ASSERT_TRUE(lock->IsLocked());
    const uint16_t cells[] = {0x4241, 0x4443, 0x4645, 0x4847};
    bank->SetAddress(*lock, 0xF000);
    bank->WriteWords(*lock, cells);
  }
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo({.bank = 0, .address = 0xEFFC});
  const TextContent& content = view.GetText({.columns = 80, .rows = 1});
  EXPECT_THAT(GetTrimmedRows(content),
              ElementsAre("0:EFFC W  3231 3433 3635 3837 4241 4443 4645 4847  "
                          "12345678ABCDEFGH"));

  // The screen's words are faint, their digits and their characters.
  const std::vector<uint8_t> attributes = GetRowAttributes(content, 0);
  for (int word = 0; word < MemoryView::kRowWords; ++word) {
    const uint8_t expected = word < 4 ? 0 : kTextFaint;
    EXPECT_THAT(absl::MakeConstSpan(attributes).subspan(10 + word * 5, 4),
                Each(expected))
        << "Word " << word;
    EXPECT_THAT(absl::MakeConstSpan(attributes).subspan(51 + word * 2, 2),
                Each(expected))
        << "Word " << word;
  }
}

TEST_F(MemoryViewTest, ScreenPageShowsItsControlWords) {
  // The screen's columns and rows, near the end of its page.
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo({.bank = 0, .address = 0xFFEC});
  EXPECT_THAT(GetText(view, 1),
              ElementsAre("0:FFEC M  0000 0000 0000 0000 0050 0018 0000 0000  "
                          "........P......."));
}

TEST_F(MemoryViewTest, RowsSayTheirKindOfMemory) {
  // Bank 0 has the boot ROM in page 0, RAM, and the screen's page last, and
  // bank 1 has no memory in its last page.
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo({.bank = 0, .address = 0x0000});
  EXPECT_THAT(GetText(view, 1)[0], StartsWith("0:0000 R  "));
  view.MoveTo({.bank = 0, .address = 0x2000});
  view.Update();
  EXPECT_THAT(GetText(view, 1)[0], StartsWith("0:2000 W  "));
  view.MoveTo({.bank = 1, .address = 0xF000});
  view.Update();
  EXPECT_THAT(GetText(view, 1)[0], StartsWith("1:F000 -  ---- "));
  view.MoveTo({.bank = 0, .address = 0xF000});
  view.Update();
  const TextContent& content = view.GetText({.columns = 80, .rows = 1});
  EXPECT_THAT(GetTrimmedRows(content)[0], StartsWith("0:F000 M  "));

  // The letter is plain, though the mapped page's words are faint.
  const std::vector<uint8_t> attributes = GetRowAttributes(content, 0);
  EXPECT_EQ(attributes[7], 0);
  EXPECT_EQ(attributes[10], kTextFaint);
}

TEST_F(MemoryViewTest, RowAcrossPagesSaysItsFirstWordsKind) {
  // From the boot ROM's page to RAM, where the module is loaded first.
  ASSERT_EQ(FormatLocation(start_), "0:1000");
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo({.bank = 0, .address = 0x0FFC});
  EXPECT_THAT(GetText(view, 2),
              ElementsAre("0:1000    MAIN:", StartsWith("0:0FFC R  ")));

  // Wrapping at the bank's end, from the screen's page to the boot ROM's.
  view.MoveTo({.bank = 0, .address = 0xFFFC});
  view.Update();
  EXPECT_THAT(GetText(view, 1)[0], StartsWith("0:FFFC M  "));
}

TEST_F(MemoryViewTest, KeysScroll) {
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo({.bank = 1, .address = 0x1000});

  // A page is the rows laid out: 4, with no labels in bank 1.
  GetText(view, 4);
  EXPECT_TRUE(view.HandleKey(kKeyDown));
  EXPECT_EQ(GetAddressText(view), "1:1008");
  EXPECT_TRUE(view.HandleKey(kKeyUp));
  EXPECT_TRUE(view.HandleKey(kKeyUp));
  EXPECT_EQ(GetAddressText(view), "1:0FF8");
  EXPECT_TRUE(view.HandleKey(kKeyPageDown));
  EXPECT_EQ(GetAddressText(view), "1:1018");
  EXPECT_TRUE(view.HandleKey(kKeyPageUp));
  EXPECT_TRUE(view.HandleKey(kKeyPageUp));
  EXPECT_EQ(GetAddressText(view), "1:0FD8");
  EXPECT_TRUE(view.HandleKey(kKeyDown | kKeyCtrl));
  EXPECT_EQ(GetAddressText(view), "1:1FD8");
  EXPECT_TRUE(view.HandleKey(kKeyUp | kKeyCtrl));
  EXPECT_TRUE(view.HandleKey(kKeyUp | kKeyCtrl));
  EXPECT_EQ(GetAddressText(view), "1:FFD8");
  EXPECT_TRUE(view.HandleKey(kKeyRight | kKeyCtrl));
  EXPECT_EQ(GetAddressText(view), "2:FFD8");
  EXPECT_TRUE(view.HandleKey(kKeyLeft | kKeyCtrl));
  EXPECT_TRUE(view.HandleKey(kKeyLeft | kKeyCtrl));
  EXPECT_EQ(GetAddressText(view), "0:FFD8");
  EXPECT_TRUE(view.HandleKey(kKeyHome));
  EXPECT_EQ(GetAddressText(view), "1:1000");
  EXPECT_FALSE(view.HandleKey(kKeyEnd));
  EXPECT_FALSE(view.HandleKey(kKeyUp | kKeyShift));
  EXPECT_EQ(GetAddressText(view), "1:1000");
}

TEST_F(MemoryViewTest, CtrlPageKeysGoToMemoryPageBoundaries) {
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo({.bank = 1, .address = 0x0123});

  // Inside a page, and then on a boundary.
  EXPECT_TRUE(view.HandleKey(kKeyPageDown | kKeyCtrl));
  EXPECT_EQ(GetAddressText(view), "1:1000");
  EXPECT_TRUE(view.HandleKey(kKeyPageDown | kKeyCtrl));
  EXPECT_EQ(GetAddressText(view), "1:2000");
  view.MoveTo({.bank = 1, .address = 0x1123});
  EXPECT_TRUE(view.HandleKey(kKeyPageUp | kKeyCtrl));
  EXPECT_EQ(GetAddressText(view), "1:1000");
  EXPECT_TRUE(view.HandleKey(kKeyPageUp | kKeyCtrl));
  EXPECT_EQ(GetAddressText(view), "1:0000");

  // The last word of a page is still before the next boundary.
  view.MoveTo({.bank = 1, .address = 0x1FFF});
  EXPECT_TRUE(view.HandleKey(kKeyPageDown | kKeyCtrl));
  EXPECT_EQ(GetAddressText(view), "1:2000");
  view.MoveTo({.bank = 1, .address = 0x1001});
  EXPECT_TRUE(view.HandleKey(kKeyPageUp | kKeyCtrl));
  EXPECT_EQ(GetAddressText(view), "1:1000");
}

TEST_F(MemoryViewTest, CtrlPageKeysWrapInTheBank) {
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo({.bank = 2, .address = 0xF000});
  EXPECT_TRUE(view.HandleKey(kKeyPageDown | kKeyCtrl));
  EXPECT_EQ(GetAddressText(view), "2:0000");
  EXPECT_TRUE(view.HandleKey(kKeyPageUp | kKeyCtrl));
  EXPECT_EQ(GetAddressText(view), "2:F000");
  view.MoveTo({.bank = 2, .address = 0xF123});
  EXPECT_TRUE(view.HandleKey(kKeyPageDown | kKeyCtrl));
  EXPECT_EQ(GetAddressText(view), "2:0000");
  view.MoveTo({.bank = 2, .address = 0x0123});
  EXPECT_TRUE(view.HandleKey(kKeyPageUp | kKeyCtrl));
  EXPECT_EQ(GetAddressText(view), "2:0000");
}

TEST_F(MemoryViewTest, CtrlPageKeysDoNothingUnlessStopped) {
  MemoryView view(&target_);
  view.MoveTo({.bank = 1, .address = 0x1123});
  EXPECT_FALSE(view.HandleKey(kKeyPageDown | kKeyCtrl));
  EXPECT_FALSE(view.HandleKey(kKeyPageUp | kKeyCtrl));
  ShowRunning(view);
  EXPECT_FALSE(view.HandleKey(kKeyPageDown | kKeyCtrl));
  EXPECT_FALSE(view.HandleKey(kKeyPageUp | kKeyCtrl));
  EXPECT_EQ(GetAddressText(view), "1:1123");
}

TEST_F(MemoryViewTest, HomeGoesBackAfterCtrlPageKeys) {
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo({.bank = 1, .address = 0x1123});
  EXPECT_TRUE(view.HandleKey(kKeyPageDown | kKeyCtrl));
  EXPECT_TRUE(view.HandleKey(kKeyPageDown | kKeyCtrl));
  EXPECT_TRUE(view.HandleKey(kKeyPageUp | kKeyCtrl));
  EXPECT_EQ(GetAddressText(view), "1:2000");
  EXPECT_TRUE(view.HandleKey(kKeyHome));
  EXPECT_EQ(GetAddressText(view), "1:1123");
}

TEST_F(MemoryViewTest, PageIsTheRowsOfWordsLaidOut) {
  // The labels take 4 of the 6 lines.
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo(start_);
  GetText(view, 6);
  EXPECT_TRUE(view.HandleKey(kKeyPageDown));
  EXPECT_EQ(view.GetAddress().address, start_.address + 16);
}

TEST_F(MemoryViewTest, ScrollingWrapsInTheBankAndStopsAtTheBanks) {
  MemoryView view(&target_);
  ShowStopped(view);
  EXPECT_TRUE(view.HandleKey(kKeyUp));
  EXPECT_EQ(GetAddressText(view), "0:FFF8");
  EXPECT_TRUE(view.HandleKey(kKeyDown));
  EXPECT_TRUE(view.HandleKey(kKeyLeft | kKeyCtrl));
  EXPECT_EQ(GetAddressText(view), "0:0000");
  view.MoveTo({.bank = kMaxMemoryBanks - 1, .address = 0xFFF8});
  EXPECT_TRUE(view.HandleKey(kKeyRight | kKeyCtrl));
  EXPECT_TRUE(view.HandleKey(kKeyDown | kKeyCtrl));
  EXPECT_EQ(GetAddressText(view), "F:0FF8");
}

TEST_F(MemoryViewTest, AddressKeptThroughStops) {
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo({.bank = 1, .address = 0x2000});
  EXPECT_TRUE(view.HandleKey(kKeyDown));
  ShowEndStop(view);
  ShowStopped(view);
  EXPECT_EQ(GetAddressText(view), "1:2008");
  EXPECT_THAT(GetText(view, 1)[0], StartsWith("1:2008 W  "));
  EXPECT_TRUE(view.HandleKey(kKeyHome));
  EXPECT_EQ(GetAddressText(view), "1:2000");
}

TEST_F(MemoryViewTest, RunningOnKeepsTheStopFaint) {
  MemoryView view(&target_);
  ViewInSet in_set(&view);
  ShowStopped(view);
  view.MoveTo({.bank = 1, .address = 0x2000});
  const std::vector<std::string> stopped = GetText(view, 3);
  EXPECT_THAT(GetAttributes(view, {.columns = 8, .rows = 3}), Each(0));
  in_set.Changed();

  // Running on, the lines stay as they were, faint, though memory changes, and
  // its keys do nothing.
  ShowEndStop(view);
  EXPECT_TRUE(in_set.Changed());
  GetMem(1, 0x2000, 1)[0] = 0x1234;
  view.Update();
  EXPECT_FALSE(in_set.Changed());
  EXPECT_EQ(GetText(view, 3), stopped);
  EXPECT_THAT(GetAttributes(view, {.columns = 80, .rows = 3}),
              Each(kTextFaint));
  EXPECT_FALSE(view.HandleKey(kKeyDown));
  EXPECT_EQ(GetAddressText(view), "1:2000");

  // The next stop reads it again, not faint.
  ShowStopped(view);
  EXPECT_TRUE(in_set.Changed());
  EXPECT_THAT(GetText(view, 1)[0], StartsWith("1:2000 W  1234 "));
  EXPECT_THAT(GetAttributes(view, {.columns = 8, .rows = 1}), Each(0));
  EXPECT_TRUE(view.HandleKey(kKeyDown));
}

TEST_F(MemoryViewTest, RunningOnBeforeItWasDrawnKeepsTheStop) {
  MemoryView view(&target_);
  view.MoveTo({.bank = 1, .address = 0x2000});
  GetMem(1, 0x2000, 1)[0] = 0x4241;
  ShowStopped(view);
  ShowEndStop(view);
  GetMem(1, 0x2000, 1)[0] = 0;
  EXPECT_THAT(GetText(view, 1)[0], StartsWith("1:2000 W  4241 "));
}

TEST_F(MemoryViewTest, ChangesOnlyWhenWhatItShowsChanges) {
  MemoryView view(&target_);
  ViewInSet in_set(&view);
  ShowStopped(view);
  view.MoveTo({.bank = 1, .address = 0x2000});
  GetText(view, 2);
  in_set.Changed();

  view.Update();
  EXPECT_FALSE(in_set.Changed());

  // A word shown changes at a stop, and then one that isn't.
  GetMem(1, 0x2008, 1)[0] = 0x1234;
  ShowStopped(view);
  EXPECT_TRUE(in_set.Changed());
  EXPECT_EQ(GetText(view, 2)[1].substr(0, 14), "1:2008 W  1234");
  GetMem(1, 0x2010, 1)[0] = 0x1234;
  ShowStopped(view);
  EXPECT_FALSE(in_set.Changed());

  // Keys that move it change it, and those that don't move it don't.
  EXPECT_TRUE(view.HandleKey(kKeyDown));
  EXPECT_TRUE(in_set.Changed());
  EXPECT_TRUE(view.HandleKey(kKeyLeft | kKeyCtrl));
  EXPECT_TRUE(view.HandleKey(kKeyLeft | kKeyCtrl));
  in_set.Changed();
  EXPECT_TRUE(view.HandleKey(kKeyLeft | kKeyCtrl));
  EXPECT_FALSE(in_set.Changed());
}

TEST_F(MemoryViewTest, ReadsOnlyWhenTheStopTheAddressTheSizeOrModulesChange) {
  const DebugModule module = *debugger_.GetModule(1);
  debugger_.RemoveModule(1);
  MemoryView view(&target_);
  ViewInSet in_set(&view);
  view.MoveTo({.bank = 1, .address = 0x2000});
  ShowStopped(view);
  GetText(view, 2);
  in_set.Changed();

  // Memory that changes within a stop isn't read again: the view shows what
  // was read at the stop.
  GetMem(1, 0x2000, 1)[0] = 0x1111;
  view.Update();
  EXPECT_FALSE(in_set.Changed());
  EXPECT_THAT(GetText(view, 2)[0], StartsWith("1:2000 W  0000 "));

  // A new stop reads it again.
  ShowStopped(view);
  EXPECT_TRUE(in_set.Changed());
  EXPECT_THAT(GetText(view, 2)[0], StartsWith("1:2000 W  1111 "));

  // So does a move.
  GetMem(1, 0x2000, 1)[0] = 0x2222;
  ASSERT_TRUE(view.HandleKey(kKeyDown));
  view.Update();
  ASSERT_TRUE(view.HandleKey(kKeyUp));
  view.Update();
  EXPECT_THAT(GetText(view, 2)[0], StartsWith("1:2000 W  2222 "));

  // So does a new size, which the next Update keeps.
  GetMem(1, 0x2000, 1)[0] = 0x3333;
  EXPECT_THAT(GetText(view, 3)[0], StartsWith("1:2000 W  3333 "));
  in_set.Changed();
  view.Update();
  EXPECT_FALSE(in_set.Changed());

  // So does a module added, whose labels it shows.
  view.MoveTo(start_);
  view.Update();
  EXPECT_THAT(GetText(view, 3)[0], Not(HasSubstr("MAIN:")));
  ASSERT_TRUE(debugger_.AddModule(1, module).ok());
  view.Update();
  EXPECT_THAT(GetText(view, 3)[0], HasSubstr("MAIN:"));
}

TEST_F(MemoryViewTest, LHidesAndShowsTheLabels) {
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo(start_);
  const std::vector<std::string> shown = GetText(view, 7);
  ASSERT_THAT(shown[0], HasSubstr("MAIN:"));

  // Hidden, every row is a row of words, with no underlines.
  EXPECT_TRUE(view.HandleKey('L'));
  view.Update();
  const TextContent& content = view.GetText({.columns = 80, .rows = 7});
  const std::vector<std::string> hidden = GetTrimmedRows(content);
  EXPECT_THAT(hidden[0], StartsWith(FormatLocation(start_) + " W  0048 "));
  EXPECT_THAT(hidden[6], StartsWith(absl::StrFormat("%X:%04X W  ", start_.bank,
                                                    start_.address + 48)));
  for (int row = 0; row < 7; ++row) {
    EXPECT_EQ(GetUnderlines(content, row), "");
    EXPECT_THAT(hidden[row], Not(HasSubstr(":  ")));
  }

  // Shown again, it is as it was, with either case of the letter.
  EXPECT_TRUE(view.HandleKey('L'));
  view.Update();
  EXPECT_EQ(GetText(view, 7), shown);
  EXPECT_TRUE(view.HandleKey('l'));
  EXPECT_TRUE(view.HandleKey('L'));
  view.Update();
  EXPECT_EQ(GetText(view, 7), shown);
}

TEST_F(MemoryViewTest, LTakesNoOtherModifier) {
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo(start_);
  EXPECT_FALSE(view.HandleKey('L' | kKeyShift));
  EXPECT_FALSE(view.HandleKey('l' | kKeyShift));
  EXPECT_FALSE(view.HandleKey('L' | kKeyCtrl));
  EXPECT_FALSE(view.HandleKey('L' | kKeyCtrl | kKeyAlt));
  EXPECT_FALSE(view.HandleKey('L' | kKeyAlt));
  EXPECT_FALSE(view.HandleKey('K'));
  EXPECT_THAT(GetText(view, 1)[0], HasSubstr("MAIN:"));
}

TEST_F(MemoryViewTest, LIsTakenOnlyWhileTheOzzyIsStopped) {
  MemoryView view(&target_);
  EXPECT_FALSE(view.HandleKey('L'));
  ShowStopped(view);
  view.MoveTo(start_);
  ShowRunning(view);
  EXPECT_FALSE(view.HandleKey('L'));
  ShowStopped(view);
  EXPECT_THAT(GetText(view, 1)[0], HasSubstr("MAIN:"));
}

TEST_F(MemoryViewTest, HiddenLabelsStayHiddenThroughEverything) {
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo(start_);
  ASSERT_TRUE(view.HandleKey('L'));
  // A label's line is the only kind of line that ends in a colon.
  const auto no_labels = [&] {
    for (const std::string& row : GetText(view, 8)) {
      if (row.back() == ':') {
        return false;
      }
    }
    return true;
  };
  view.Update();
  EXPECT_TRUE(no_labels());

  // A new stop, `mem`, Home, and the Ozzy running on.
  ShowStopped(view);
  EXPECT_TRUE(no_labels());
  view.MoveTo({.bank = start_.bank, .address = start_.address});
  view.Update();
  EXPECT_TRUE(no_labels());
  EXPECT_TRUE(view.HandleKey(kKeyDown));
  EXPECT_TRUE(view.HandleKey(kKeyHome));
  view.Update();
  EXPECT_TRUE(no_labels());
  ShowEndStop(view);
  EXPECT_TRUE(no_labels());

  // Off and on, and hidden and shown as a view.
  ShowOff(view);
  ShowRunning(view);
  ShowStopped(view);
  view.MoveTo(start_);
  view.Update();
  EXPECT_TRUE(no_labels());
  ASSERT_TRUE(view.HandleKey('L'));
  view.Update();
  EXPECT_THAT(GetText(view, 1)[0], HasSubstr("MAIN:"));
}

TEST_F(MemoryViewTest, PagesByTheRowsShownWithLabelsHidden) {
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo(start_);
  ASSERT_TRUE(view.HandleKey('L'));
  view.Update();
  GetText(view, 6);
  EXPECT_TRUE(view.HandleKey(kKeyPageDown));
  EXPECT_EQ(view.GetAddress().address, start_.address + 48);
}

TEST_F(MemoryViewTest, OneLIsOneChange) {
  MemoryView view(&target_);
  ViewInSet in_set(&view);
  view.MoveTo(start_);
  ShowStopped(view);
  GetText(view, 6);
  ASSERT_TRUE(view.HandleKey('L'));
  view.Update();
  GetText(view, 6);
  in_set.Changed();
  const std::vector<std::string> hidden = GetText(view, 6);

  // One L is a change, once.
  ASSERT_TRUE(view.HandleKey('L'));
  EXPECT_TRUE(in_set.Changed());
  view.Update();
  EXPECT_TRUE(in_set.Changed());
  EXPECT_THAT(GetText(view, 6)[0], HasSubstr("MAIN:"));
  in_set.Changed();
  view.Update();
  EXPECT_FALSE(in_set.Changed());
  EXPECT_NE(GetText(view, 6), hidden);
}

TEST_F(MemoryViewTest, LaidOutAtNoRowsReadsNothingMore) {
  MemoryView view(&target_);
  ViewInSet in_set(&view);
  ShowStopped(view);
  view.GetText({.columns = 80, .rows = 0});
  view.Update();
  in_set.Changed();
  view.GetText({.columns = 80, .rows = 0});
  view.Update();
  EXPECT_FALSE(in_set.Changed());
}

TEST_F(MemoryViewTest, RegisterKeysGoWhereTheCoresRegistersPoint) {
  SetCore0Registers();
  MemoryView view(&target_);
  ShowStopped(view);

  // C, D, and E go to their registers' addresses; S and F to the stack's
  // address, BS + SP or BS + FP, in the STACK bank, each exactly, on a row or
  // not. Each in either case.
  struct KeyAddress {
    char key;
    std::string_view address;
  };
  for (const KeyAddress expected :
       {KeyAddress{'C', "1:1234"}, KeyAddress{'D', "3:2345"},
        KeyAddress{'E', "4:3456"}, KeyAddress{'S', "2:4013"},
        KeyAddress{'F', "2:400F"}}) {
    for (const char key :
         {expected.key, static_cast<char>(expected.key - 'A' + 'a')}) {
      view.MoveTo({});
      EXPECT_TRUE(view.HandleKey(key)) << key;
      EXPECT_EQ(GetAddressText(view), expected.address) << key;
    }
  }
}

TEST_F(MemoryViewTest, RegisterKeysShowTheMemoryThere) {
  SetCore0Registers();
  GetMem(1, 0x1234, 1)[0] = 0xABCD;
  MemoryView view(&target_);
  ShowStopped(view);
  ASSERT_TRUE(view.HandleKey('C'));
  view.Update();
  EXPECT_THAT(GetText(view, 1)[0], StartsWith("1:1234 W  ABCD 0000"));
}

TEST_F(MemoryViewTest, StackKeysWrapInTheBank) {
  SetCoreRegisters(0, {.bs = 0xFFF8}, /*sp=*/0xB, /*fp=*/0x7);
  MemoryView view(&target_);
  ShowStopped(view);
  ASSERT_TRUE(view.HandleKey('S'));
  EXPECT_EQ(GetAddressText(view), "0:0003");
  ASSERT_TRUE(view.HandleKey('F'));
  EXPECT_EQ(GetAddressText(view), "0:FFFF");
}

TEST_F(MemoryViewTest, RegisterKeysGoByTheCurrentCore) {
  SetCore0Registers();
  const CpuCore::Banks banks = {.code = 5, .stack = 6, .data = 7, .extra = 8};
  SetCoreRegisters(1,
                   {.mb = banks.ToWord(),
                    .bc = 0x1111,
                    .bs = 0x4440,
                    .bd = 0x2222,
                    .be = 0x3333},
                   /*sp=*/0x8, /*fp=*/0x0);
  MemoryView view(&target_);
  ShowStopped(view, 1);
  ASSERT_TRUE(view.HandleKey('C'));
  EXPECT_EQ(GetAddressText(view), "5:1111");
  ASSERT_TRUE(view.HandleKey('S'));
  EXPECT_EQ(GetAddressText(view), "6:4448");

  // Core 0, once `core` makes it current.
  target_.SetCore(0);
  ASSERT_TRUE(view.HandleKey('C'));
  EXPECT_EQ(GetAddressText(view), "1:1234");
}

TEST_F(MemoryViewTest, RegisterKeysTakeNoOtherModifier) {
  SetCore0Registers();
  MemoryView view(&target_);
  ShowStopped(view);
  for (const char letter : kRegisterKeys) {
    const char lower = static_cast<char>(letter - 'A' + 'a');
    EXPECT_FALSE(view.HandleKey(letter | kKeyShift)) << letter;
    EXPECT_FALSE(view.HandleKey(lower | kKeyShift)) << letter;
    EXPECT_FALSE(view.HandleKey(letter | kKeyCtrl)) << letter;
    EXPECT_FALSE(view.HandleKey(letter | kKeyAlt)) << letter;
    EXPECT_FALSE(view.HandleKey(letter | kKeyCtrl | kKeyAlt)) << letter;
  }
  EXPECT_EQ(GetAddressText(view), "0:0000");
}

TEST_F(MemoryViewTest, HomeGoesBackToMemAfterARegisterKey) {
  SetCore0Registers();
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo(start_);
  ASSERT_TRUE(view.HandleKey('D'));
  ASSERT_EQ(GetAddressText(view), "3:2345");
  ASSERT_TRUE(view.HandleKey('S'));
  ASSERT_EQ(GetAddressText(view), "2:4013");
  EXPECT_TRUE(view.HandleKey(kKeyHome));
  EXPECT_EQ(view.GetAddress(), start_);
}

TEST_F(MemoryViewTest, RegisterKeysDoNothingUnlessStopped) {
  SetCore0Registers();
  MemoryView view(&target_);
  for (const char key : kRegisterKeys) {
    EXPECT_FALSE(view.HandleKey(key)) << key;
  }
  ShowRunning(view);
  for (const char key : kRegisterKeys) {
    EXPECT_FALSE(view.HandleKey(key)) << key;
  }
  EXPECT_EQ(GetAddressText(view), "0:0000");
}

TEST_F(MemoryViewTest, RegisterKeysGoNowhereFromACoreNotBetweenInstructions) {
  // A core with an enabled interrupt pending starts it before its next
  // instruction, so it isn't between instructions.
  SetCore0Registers();
  CpuCore* const core = processor_->GetCore(0);
  {
    const std::unique_ptr<Lock> lock = core->RequestLock();
    ASSERT_TRUE(lock->IsLocked());
    core->SetWordRegister(*lock, CpuCore::ST, CpuCore::I);
  }
  core->RaiseInterrupt(0);
  ASSERT_FALSE(IsBetweenInstructions(*core));
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo(start_);
  for (const char key : kRegisterKeys) {
    EXPECT_TRUE(view.HandleKey(key)) << key;
  }
  EXPECT_EQ(view.GetAddress(), start_);
}

TEST_F(MemoryViewTest, ShiftLeftAndRightMoveByAWordAndWrapInTheBank) {
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo({.bank = 1, .address = 0x1000});
  EXPECT_TRUE(view.HandleKey(kKeyRight | kKeyShift));
  EXPECT_EQ(GetAddressText(view), "1:1001");
  EXPECT_TRUE(view.HandleKey(kKeyRight | kKeyShift));
  EXPECT_EQ(GetAddressText(view), "1:1002");
  EXPECT_TRUE(view.HandleKey(kKeyLeft | kKeyShift));
  EXPECT_EQ(GetAddressText(view), "1:1001");

  // Each row starts a word on, so a row is the address and the 7 after it.
  view.Update();
  EXPECT_THAT(GetText(view, 2),
              ElementsAre(StartsWith("1:1001 "), StartsWith("1:1009 ")));

  // At the bank's start and end, they wrap around it, in the same bank.
  view.MoveTo({.bank = 1, .address = 0x0000});
  EXPECT_TRUE(view.HandleKey(kKeyLeft | kKeyShift));
  EXPECT_EQ(GetAddressText(view), "1:FFFF");
  EXPECT_TRUE(view.HandleKey(kKeyRight | kKeyShift));
  EXPECT_EQ(GetAddressText(view), "1:0000");

  // Home goes back to where `mem` last put it.
  view.MoveTo({.bank = 1, .address = 0x1000});
  EXPECT_TRUE(view.HandleKey(kKeyRight | kKeyShift));
  EXPECT_TRUE(view.HandleKey(kKeyHome));
  EXPECT_EQ(GetAddressText(view), "1:1000");
}

TEST_F(MemoryViewTest, ShiftLeftAndRightTakeNoOtherModifier) {
  MemoryView view(&target_);
  ShowStopped(view);
  view.MoveTo({.bank = 1, .address = 0x1000});
  for (const uint16_t key : {kKeyLeft, kKeyRight}) {
    EXPECT_FALSE(view.HandleKey(key | kKeyShift | kKeyAlt));
    EXPECT_FALSE(view.HandleKey(key | kKeyShift | kKeyCtrl));
    EXPECT_FALSE(view.HandleKey(key | kKeyShift | kKeyCtrl | kKeyAlt));
  }
  EXPECT_EQ(GetAddressText(view), "1:1000");
}

TEST_F(MemoryViewTest, ShiftLeftAndRightDoNothingUnlessStopped) {
  MemoryView view(&target_);
  EXPECT_FALSE(view.HandleKey(kKeyRight | kKeyShift));
  ShowRunning(view);
  EXPECT_FALSE(view.HandleKey(kKeyRight | kKeyShift));
  EXPECT_FALSE(view.HandleKey(kKeyLeft | kKeyShift));
  EXPECT_EQ(GetAddressText(view), "0:0000");
}

}  // namespace
}  // namespace oz3
