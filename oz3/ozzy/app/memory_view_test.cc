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
#include "oz3/core/memory_bank.h"
#include "oz3/core/processor.h"
#include "oz3/debugger/debug_location.h"
#include "oz3/debugger/debug_text.h"
#include "oz3/debugger/debugger.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/app/debug_target.h"
#include "oz3/ozzy/machine/boot_rom.h"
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

// Tests of the memory view, of an Ozzy whose bank 0 has no memory in its first
// page, and whose debugger has a module, "TEST", for kDataProgram.
class MemoryViewTest : public ::testing::Test {
 protected:
  void SetUp() override {
    OzzySettings settings;
    settings.banks = {0x7FFE, 0xFFFF};
    ozzy_ = CreateTestOzzy(settings);
    ASSERT_NE(ozzy_, nullptr);
    processor_ = ozzy_->GetProcessor();
    debugger_.Attach(processor_,
                     {{.cores = kAllCores, .syntax = &GetDefaultSyntax()}});
    program_ = AssembleTestProgram(kDataProgram);
    ASSERT_NE(program_, nullptr);
    loader_ = std::make_unique<ProgramLoader>(processor_);
    const ProgramLoader::Handle handle = loader_->Load(program_->GetProgram());
    ASSERT_NE(handle, ProgramLoader::kInvalidHandle);
    ASSERT_TRUE(
        debugger_
            .AddModule(1, MakeDebugModule(
                              "TEST", program_->GetProgram(),
                              *loader_->GetProgram(handle),
                              std::make_shared<ProgramMap>(program_->GetMap())))
            .ok());
    const DebugSegment& segment = debugger_.GetModule(1)->segments[0];
    start_ = {.bank = segment.bank, .address = segment.address};
  }

  // Sets the target live, as the processor is stopped, and updates `view`.
  void ShowLive(MemoryView& view) {
    target_.SetLive(&debugger_, processor_, 0);
    view.Update();
  }

  // Sets the target frozen, as the processor runs on, and updates `view`.
  void ShowFrozen(MemoryView& view) {
    target_.Freeze();
    view.Update();
  }

  // Sets the target to none, and updates `view`.
  void ShowNone(MemoryView& view) {
    target_.Clear();
    view.Update();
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

  // Returns the address of the view's first row as text.
  static std::string GetAddressText(const MemoryView& view) {
    return FormatLocation(view.GetAddress());
  }

  Debugger debugger_;
  std::unique_ptr<Ozzy> ozzy_;
  Processor* processor_ = nullptr;
  std::unique_ptr<AsmProgram> program_;
  std::unique_ptr<ProgramLoader> loader_;
  DebugAddress start_;  // The module's segment.
  DebugTarget target_;
};

TEST_F(MemoryViewTest, Properties) {
  MemoryView view(&target_);
  EXPECT_EQ(view.GetName(), "memory");
  EXPECT_EQ(view.GetBorder(), ViewBorder::kNone);
  EXPECT_FALSE(view.IsModal());
  EXPECT_EQ(view.GetPreferredTextSize({.columns = 80, .rows = 30}),
            (TextSize{.columns = 65, .rows = 10}));
  EXPECT_EQ(view.GetPreferredTextSize({.columns = 40, .rows = 6}),
            (TextSize{.columns = 40, .rows = 3}));
  EXPECT_EQ(view.GetPreferredTextSize({.columns = 80, .rows = 2}),
            (TextSize{.columns = 65, .rows = 2}));
  EXPECT_EQ(view.GetAddress(), DebugAddress());
}

TEST_F(MemoryViewTest, NoStopSaysSo) {
  // With no stop, it says so in one line, and takes no keys.
  MemoryView view(&target_);
  EXPECT_THAT(GetText(view, 2), ElementsAre("The Ozzy isn't stopped.", ""));
  EXPECT_FALSE(view.TakesKeys());
  EXPECT_FALSE(view.HandleKey(kKeyDown));
  EXPECT_EQ(GetAddressText(view), "0:0000");

  // And again once the Ozzy is gone, not faint.
  ShowLive(view);
  ShowFrozen(view);
  ShowNone(view);
  const TextContent& content = view.GetText({.columns = 23, .rows = 1});
  EXPECT_THAT(GetTrimmedRows(content), ElementsAre("The Ozzy isn't stopped."));
  EXPECT_THAT(GetRowAttributes(content, 0), Each(0));
  EXPECT_FALSE(view.TakesKeys());
}

TEST_F(MemoryViewTest, WordsCharactersAndLabels) {
  // Past the module's end, words the test sets, with no labels.
  const uint16_t after[] = {0x2041, 0x7E7F, 0x0000, 0x8020};
  absl::c_copy(after,
               GetMem(start_.bank, start_.address + kDataWords, 4).begin());
  MemoryView view(&target_);
  ShowLive(view);
  view.MoveTo(start_);
  const int bank = start_.bank;
  const int address = start_.address;
  const TextContent& content = view.GetText({.columns = 80, .rows = 7});
  const std::vector<std::string> rows = GetTrimmedRows(content);
  EXPECT_THAT(
      rows,
      ElementsAre(
          absl::StrFormat("%X:%04X  MAIN:", bank, address),
          absl::StrFormat("%X:%04X  PACKED:", bank, address + 6),
          absl::StrFormat("%X:%04X  0048 0065 006C 006C 006F 0000 6548 6C6C  "
                          "H.e.l.l.o...Hell",
                          bank, address),
          absl::StrFormat("%X:%04X  ALIAS:", bank, address + 10),
          absl::StrFormat("%X:%04X  OTHER:", bank, address + 10),
          absl::StrFormat("%X:%04X  006F 0000 FFFF 001F 2041 7E7F 0000 8020  "
                          "o.......A .~.. .",
                          bank, address + 8),
          absl::StrFormat("%X:%04X  0000 0000 0000 0000 0000 0000 0000 0000  "
                          "................",
                          bank, address + 16)));

  // Labels are faint, and so are the characters of bytes that aren't
  // printable.
  const std::vector<uint8_t> label = GetRowAttributes(content, 0);
  EXPECT_THAT(absl::MakeConstSpan(label).first(rows[0].size()),
              Each(kTextFaint));
  EXPECT_THAT(absl::MakeConstSpan(label).subspan(rows[0].size()), Each(0));
  const std::vector<uint8_t> words = GetRowAttributes(content, 2);
  EXPECT_THAT(absl::MakeConstSpan(words).first(49), Each(0));
  EXPECT_THAT(
      absl::MakeConstSpan(words).subspan(49, 16),
      ElementsAre(0, kTextFaint, 0, kTextFaint, 0, kTextFaint, 0, kTextFaint, 0,
                  kTextFaint, kTextFaint, kTextFaint, 0, 0, 0, 0));
}

TEST_F(MemoryViewTest, LabelsCutOffAtTheLastRow) {
  MemoryView view(&target_);
  ShowLive(view);
  view.MoveTo(start_);
  EXPECT_THAT(GetText(view, 1),
              ElementsAre(absl::StrFormat("%X:%04X  MAIN:", start_.bank,
                                          start_.address)));
}

TEST_F(MemoryViewTest, WordsWithNoMemory) {
  // Bank 0 has no memory in its last page.
  const uint16_t words[] = {0x4241, 0x4443, 0x4645, 0x4847};
  absl::c_copy(words, GetMem(0, 0xEFFC, 4).begin());
  MemoryView view(&target_);
  ShowLive(view);
  view.MoveTo({.bank = 0, .address = 0xEFFC});
  EXPECT_THAT(GetText(view, 1),
              ElementsAre("0:EFFC  4241 4443 4645 4847 ---- ---- ---- ----  "
                          "ABCDEFGH"));
}

TEST_F(MemoryViewTest, KeysScroll) {
  MemoryView view(&target_);
  ShowLive(view);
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

TEST_F(MemoryViewTest, PageIsTheRowsOfWordsLaidOut) {
  // The labels take 4 of the 6 lines.
  MemoryView view(&target_);
  ShowLive(view);
  view.MoveTo(start_);
  GetText(view, 6);
  EXPECT_TRUE(view.HandleKey(kKeyPageDown));
  EXPECT_EQ(view.GetAddress().address, start_.address + 16);
}

TEST_F(MemoryViewTest, ScrollingWrapsInTheBankAndStopsAtTheBanks) {
  MemoryView view(&target_);
  ShowLive(view);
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
  ShowLive(view);
  view.MoveTo({.bank = 1, .address = 0x2000});
  EXPECT_TRUE(view.HandleKey(kKeyDown));
  ShowFrozen(view);
  ShowNone(view);
  ShowLive(view);
  EXPECT_EQ(GetAddressText(view), "1:2008");
  EXPECT_THAT(GetText(view, 1)[0], StartsWith("1:2008  "));
  EXPECT_TRUE(view.HandleKey(kKeyHome));
  EXPECT_EQ(GetAddressText(view), "1:2000");
}

TEST_F(MemoryViewTest, FrozenKeepsTheStopFaint) {
  MemoryView view(&target_);
  ViewInSet in_set(&view);
  ShowLive(view);
  view.MoveTo({.bank = 1, .address = 0x2000});
  const std::vector<std::string> stopped = GetText(view, 3);
  in_set.Changed();

  // Frozen, the lines stay as they were, faint, though memory changes, and it
  // takes no keys.
  ShowFrozen(view);
  EXPECT_TRUE(in_set.Changed());
  GetMem(1, 0x2000, 1)[0] = 0x1234;
  view.Update();
  EXPECT_FALSE(in_set.Changed());
  EXPECT_EQ(GetText(view, 3), stopped);
  const TextContent& content = view.GetText({.columns = 65, .rows = 3});
  for (int row = 0; row < content.size.rows; ++row) {
    EXPECT_THAT(GetRowAttributes(content, row), Each(kTextFaint)) << row;
  }
  EXPECT_FALSE(view.TakesKeys());
  EXPECT_FALSE(view.HandleKey(kKeyDown));
  EXPECT_EQ(GetAddressText(view), "1:2000");

  // The next stop is live again, and not faint.
  ShowLive(view);
  EXPECT_TRUE(in_set.Changed());
  EXPECT_THAT(GetText(view, 1)[0], StartsWith("1:2000  1234 "));
  EXPECT_THAT(GetRowAttributes(view.GetText({.columns = 8, .rows = 1}), 0),
              Each(0));
  EXPECT_TRUE(view.TakesKeys());
}

TEST_F(MemoryViewTest, FrozenBeforeItWasDrawnKeepsTheStop) {
  MemoryView view(&target_);
  view.MoveTo({.bank = 1, .address = 0x2000});
  GetMem(1, 0x2000, 1)[0] = 0x4241;
  ShowLive(view);
  ShowFrozen(view);
  GetMem(1, 0x2000, 1)[0] = 0;
  EXPECT_THAT(GetText(view, 1)[0], StartsWith("1:2000  4241 "));
}

TEST_F(MemoryViewTest, ChangesOnlyWhenWhatItShowsChanges) {
  MemoryView view(&target_);
  ViewInSet in_set(&view);
  ShowLive(view);
  view.MoveTo({.bank = 1, .address = 0x2000});
  GetText(view, 2);
  in_set.Changed();

  view.Update();
  EXPECT_FALSE(in_set.Changed());

  // A word shown changes, and then one that isn't.
  GetMem(1, 0x2008, 1)[0] = 0x1234;
  view.Update();
  EXPECT_TRUE(in_set.Changed());
  EXPECT_EQ(GetText(view, 2)[1].substr(0, 12), "1:2008  1234");
  GetMem(1, 0x2010, 1)[0] = 0x1234;
  view.Update();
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

}  // namespace
}  // namespace oz3
