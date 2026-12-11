// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/machine_view.h"

#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

#include "absl/strings/str_format.h"
#include "absl/time/time.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/devices/screen/screen.h"
#include "oz3/ozzy/app/debug_target.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/machine/ozzy_settings.h"
#include "oz3/ozzy/machine/ozzy_testing.h"
#include "oz3/ozzy/ui/image_content.h"
#include "oz3/ozzy/ui/keys.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_set.h"
#include "oz3/ozzy/ui/view_testing.h"

namespace oz3 {
namespace {

using ::testing::Each;
using ::testing::ElementsAre;
using ::testing::HasSubstr;
using ::testing::IsEmpty;

//==============================================================================
// Helpers
//==============================================================================

// Returns whether `content` is all spaces with no attributes or cursor.
bool IsBlank(const TextContent& content) {
  return content == MakeContent(content.size);
}

// Long enough for the screen to refresh, at 30 a second.
constexpr absl::Duration kRefreshTime = absl::Milliseconds(50);

// The size of the screen in the tests' Ozzy.
constexpr TextSize kScreenSize = {.columns = 4, .rows = 2};

// Returns the settings of an Ozzy with a screen of kScreenSize, which draws
// its pixels if `draw_pixels`.
OzzySettings GetScreenSettings(bool draw_pixels = false) {
  OzzySettings settings;
  settings.screen->columns = kScreenSize.columns;
  settings.screen->rows = kScreenSize.rows;
  settings.screen->draw_pixels = draw_pixels;
  return settings;
}

// A program for core 0 (see LoadOnCore0) that writes the screen's cells:
// "Ab" then character C0h (a horizontal line) inverse, and a blinking
// underline cursor at column 1 of row 1, and halts.
constexpr std::string_view kWriteScreenProgram = R"---(
    .STACK 0
    MVQ R3, 0                   ; The EXTRA bank is the screen's page
    MOV R7, 0F000h
    RST SELF, EXTRA
    MOV E(0), 2041h             ; A with the bottom line
    MOV E(1), 'b'
    MOV E(2), 01C0h             ; C0h inverse
    MOV E(0FF5h), 1             ; The cursor's column, row, and mode
    MOV E(0FF6h), 1
    MOV E(0FF7h), 000Ah         ; Slow blink, underline
    HALT
)---";

// Returns an Ozzy with `settings` that ran kWriteScreenProgram, and a refresh
// after it, or null after failing the test.
std::unique_ptr<Ozzy> CreateWrittenOzzy(
    const OzzySettings& settings = GetScreenSettings()) {
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy(settings);
  if (ozzy == nullptr || !LoadOnCore0(*ozzy, kWriteScreenProgram) ||
      !RunUntilCore0Halts(*ozzy)) {
    return nullptr;
  }
  ozzy->Run(kRefreshTime);
  return ozzy;
}

// The rows kWriteScreenProgram writes. The rest of the screen is character 0,
// a rectangle.
const std::vector<std::string>& GetWrittenRows() {
  static const std::vector<std::string> s_rows = {
      Utf8(U"Ab\u2500\u25AF"), Utf8(U"\u25AF\u25AF\u25AF\u25AF")};
  return s_rows;
}

//==============================================================================
// Text
//==============================================================================

TEST(MachineViewTest, Properties) {
  DebugTarget target;
  MachineView view(&target);
  EXPECT_EQ(view.GetName(), "machine");
  EXPECT_EQ(view.GetBorder(), ViewBorder::kNone);
  EXPECT_FALSE(view.IsModal());
}

TEST(MachineViewTest, OffWithNoOzzy) {
  DebugTarget target;
  MachineView view(&target);
  EXPECT_THAT(GetRows(view.GetText({.columns = 29, .rows = 4})),
              ElementsAre("                             ",
                          "      The Ozzy is off.       ",
                          " Ctrl+Alt+P opens the panel. ",
                          "                             "));
  EXPECT_EQ(view.GetText({.columns = 29, .rows = 4}).cursor_mode,
            TextCursorMode::kNone);
  EXPECT_FALSE(view.TakesKeys());
  EXPECT_EQ(view.GetImage(), nullptr);
}

TEST(MachineViewTest, ScreenCellsAfterARefresh) {
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy(GetScreenSettings());
  ASSERT_NE(ozzy, nullptr);
  DebugTarget target;
  MachineView view(&target);
  view.Attach(ozzy.get());

  // Nothing is shown before the first refresh.
  view.Update();
  EXPECT_TRUE(IsBlank(view.GetText(kScreenSize)));

  ASSERT_TRUE(LoadOnCore0(*ozzy, kWriteScreenProgram));
  ASSERT_TRUE(RunUntilCore0Halts(*ozzy));
  ozzy->Run(kRefreshTime);

  // The cells are those of the last refresh noted in Update.
  EXPECT_TRUE(IsBlank(view.GetText(kScreenSize)));
  view.Update();
  const TextContent& content = view.GetText(kScreenSize);
  EXPECT_EQ(GetRows(content), GetWrittenRows());
  EXPECT_THAT(GetRowAttributes(content, 0),
              ElementsAre(kTextUnderline, 0, kTextInverse, 0));
  EXPECT_THAT(GetRowAttributes(content, 1), ElementsAre(0, 0, 0, 0));
  EXPECT_EQ(content.cursor_mode, TextCursorMode::kCustom);
  EXPECT_EQ(content.cursor, (TextPosition{.column = 1, .row = 1}));
  EXPECT_EQ(content.cursor_style, ScreenCursorStyle::kUnderline);
}

TEST(MachineViewTest, SteadyCursor) {
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy(GetScreenSettings());
  ASSERT_NE(ozzy, nullptr);
  ASSERT_TRUE(LoadOnCore0(*ozzy, R"---(
      .STACK 0
      MVQ R3, 0
      MOV R7, 0F000h
      RST SELF, EXTRA
      MOV E(0FF7h), 0005h       ; On, inverse
      HALT
  )---"));
  ASSERT_TRUE(RunUntilCore0Halts(*ozzy));
  ozzy->Run(kRefreshTime);
  DebugTarget target;
  MachineView view(&target);
  view.Attach(ozzy.get());
  view.Update();
  const TextContent& content = view.GetText(kScreenSize);
  EXPECT_EQ(content.cursor_mode, TextCursorMode::kCustom);
  EXPECT_EQ(content.cursor, (TextPosition{.column = 0, .row = 0}));
  EXPECT_EQ(content.cursor_style, ScreenCursorStyle::kInverse);
}

// Returns an Ozzy with a screen whose cursor the program set to `cursor` (the
// cursor word: its mode and style), with `settings`, or null after failing the
// test.
std::unique_ptr<Ozzy> CreateCursorOzzy(
    uint16_t cursor, const OzzySettings& settings = GetScreenSettings()) {
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy(settings);
  if (ozzy == nullptr ||
      !LoadOnCore0(*ozzy, absl::StrFormat(R"---(
          .STACK 0
          MVQ R3, 0
          MOV R7, 0F000h
          RST SELF, EXTRA
          MOV E(0FF7h), %d
          HALT
      )---",
                                          cursor)) ||
      !RunUntilCore0Halts(*ozzy)) {
    ADD_FAILURE() << "The program didn't run";
    return nullptr;
  }
  return ozzy;
}

TEST(MachineViewTest, CursorBlinksAsTheScreenDrawsIt) {
  // A fast blinking block, refreshed frame by frame: the cursor is custom
  // while the screen draws it, and there is none between.
  std::unique_ptr<Ozzy> ozzy = CreateCursorOzzy(0x0003);
  ASSERT_NE(ozzy, nullptr);
  Screen* const screen = ozzy->GetScreen();
  DebugTarget target;
  MachineView view(&target);
  view.Attach(ozzy.get());
  std::string modes;
  for (int frame = 0; frame < 30; ++frame) {
    const int64_t frame_count = screen->GetFrameCount();
    while (screen->GetFrameCount() == frame_count) {
      ozzy->Run(absl::Milliseconds(1));
    }
    view.Update();
    const TextContent& content = view.GetText(kScreenSize);
    ASSERT_EQ(content.cursor_mode, screen->IsCursorOn()
                                       ? TextCursorMode::kCustom
                                       : TextCursorMode::kNone);
    modes += content.cursor_mode == TextCursorMode::kCustom ? '1' : '0';
  }
  EXPECT_THAT(modes, HasSubstr("10"));
  EXPECT_THAT(modes, HasSubstr("01"));
}

TEST(MachineViewTest, CursorOffIsNone) {
  std::unique_ptr<Ozzy> ozzy = CreateCursorOzzy(0x0000);
  ASSERT_NE(ozzy, nullptr);
  ozzy->Run(kRefreshTime);
  DebugTarget target;
  MachineView view(&target);
  view.Attach(ozzy.get());
  view.Update();
  EXPECT_EQ(view.GetText(kScreenSize).cursor_mode, TextCursorMode::kNone);
}

TEST(MachineViewTest, CursorWithoutAKeyboard) {
  OzzySettings settings = GetScreenSettings();
  settings.keyboard = false;
  std::unique_ptr<Ozzy> ozzy = CreateCursorOzzy(0x0001, settings);
  ASSERT_NE(ozzy, nullptr);
  ozzy->Run(kRefreshTime);
  DebugTarget target;
  MachineView view(&target);
  view.Attach(ozzy.get());
  view.Update();
  EXPECT_FALSE(view.TakesKeys());
  const TextContent& content = view.GetText(kScreenSize);
  EXPECT_EQ(content.cursor_mode, TextCursorMode::kCustom);
  EXPECT_EQ(content.cursor_style, ScreenCursorStyle::kBlock);
}

// Returns `count` cells of the machine view's surround.
std::string Surround(int count) {
  return Utf8(std::u32string(count, MachineView::kSurround));
}

TEST(MachineViewTest, ScreenCenteredInItsSurround) {
  std::unique_ptr<Ozzy> ozzy = CreateWrittenOzzy();
  ASSERT_NE(ozzy, nullptr);
  DebugTarget target;
  MachineView view(&target);
  view.Attach(ozzy.get());
  view.Update();

  // Every cell around the screen is the surround, faint, and any odd cell is
  // on the right and the bottom.
  const TextContent& content = view.GetText({.columns = 7, .rows = 5});
  EXPECT_THAT(
      GetRows(content),
      ElementsAre(Surround(7), Surround(1) + GetWrittenRows()[0] + Surround(2),
                  Surround(1) + GetWrittenRows()[1] + Surround(2), Surround(7),
                  Surround(7)));
  EXPECT_THAT(GetRowAttributes(content, 1),
              ElementsAre(kTextFaint, kTextUnderline, 0, kTextInverse, 0,
                          kTextFaint, kTextFaint));
  EXPECT_THAT(GetRowAttributes(content, 0), Each(kTextFaint));
  EXPECT_EQ(content.cursor, (TextPosition{.column = 2, .row = 2}));
}

TEST(MachineViewTest, ScreenCenteredAcrossOrDown) {
  std::unique_ptr<Ozzy> ozzy = CreateWrittenOzzy();
  ASSERT_NE(ozzy, nullptr);
  DebugTarget target;
  MachineView view(&target);
  view.Attach(ozzy.get());
  view.Update();

  // Room across, and only the screen's rows down.
  EXPECT_THAT(GetRows(view.GetText({.columns = 8, .rows = 3})),
              ElementsAre(Surround(2) + GetWrittenRows()[0] + Surround(2),
                          Surround(2) + GetWrittenRows()[1] + Surround(2),
                          Surround(8)));

  // Room down, and only the screen's columns across.
  const TextContent& content = view.GetText({.columns = 4, .rows = 4});
  EXPECT_THAT(GetRows(content), ElementsAre(Surround(4), GetWrittenRows()[0],
                                            GetWrittenRows()[1], Surround(4)));
  EXPECT_EQ(content.cursor, (TextPosition{.column = 1, .row = 2}));

  // Exactly the screen's size has no surround.
  EXPECT_THAT(GetRows(view.GetText({.columns = 4, .rows = 2})),
              ElementsAre(GetWrittenRows()[0], GetWrittenRows()[1]));
}

TEST(MachineViewTest, MessageWhereTheScreenDoesNotFit) {
  OzzySettings settings = GetScreenSettings();
  settings.screen->columns = 40;
  settings.screen->rows = 10;
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy(settings);
  ASSERT_NE(ozzy, nullptr);
  ozzy->Run(kRefreshTime);
  DebugTarget target;
  MachineView view(&target);
  view.Attach(ozzy.get());
  view.Update();

  // Too narrow.
  const TextContent& narrow = view.GetText({.columns = 39, .rows = 6});
  EXPECT_THAT(GetRows(narrow),
              ElementsAre(std::string(39, ' '),
                          "      There is room for 39 by 6,       ",
                          "      but the screen is 40 by 10.      ",
                          "        Make the console bigger        ",
                          "          to see the screen.           ",
                          std::string(39, ' ')));
  EXPECT_EQ(narrow.cursor_mode, TextCursorMode::kNone);

  // Too short.
  EXPECT_EQ(GetRowText(view.GetText({.columns = 50, .rows = 9}), 2),
            "            There is room for 50 by 9,            ");
}

TEST(MachineViewTest, TeletypeLines) {
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy(GetTeletypeSettings(9600));
  ASSERT_NE(ozzy, nullptr);
  ASSERT_TRUE(LoadOnCore0(*ozzy, R"---(
      .STACK 0
    w1:
      OUTS.IW 2, "ab"           ; Each retried until the teletype takes it
      JC NS, w1
    w2:
      OUTS.IW 2, "c"
      JC NS, w2
    w3:
      OUTS.IW 2, 0A0Dh          ; CR LF
      JC NS, w3
    w4:
      OUTS.IW 2, "d"
      JC NS, w4
      HALT
  )---"));
  ASSERT_TRUE(RunUntilCore0Halts(*ozzy));
  ozzy->Run(absl::Milliseconds(100));
  DebugTarget target;
  MachineView view(&target);
  view.Attach(ozzy.get());
  view.Update();

  // The lines are laid out again at each size.
  TextContent content = view.GetText({.columns = 4, .rows = 3});
  EXPECT_THAT(GetRows(content), ElementsAre("    ", "abc ", "d   "));
  EXPECT_EQ(content.cursor_mode, TextCursorMode::kFocus);
  EXPECT_EQ(content.cursor, (TextPosition{.column = 1, .row = 2}));
  content = view.GetText({.columns = 2, .rows = 3});
  EXPECT_THAT(GetRows(content), ElementsAre("ab", "c ", "d "));
  EXPECT_EQ(content.cursor, (TextPosition{.column = 1, .row = 2}));
  EXPECT_THAT(GetRows(view.GetText({.columns = 3, .rows = 1})),
              ElementsAre("d  "));
  EXPECT_EQ(view.GetImage(), nullptr);
}

TEST(MachineViewTest, NeitherScreenNorTeletype) {
  OzzySettings settings;
  settings.screen.reset();
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy(settings);
  ASSERT_NE(ozzy, nullptr);
  DebugTarget target;
  MachineView view(&target);
  view.Attach(ozzy.get());
  view.Update();
  EXPECT_THAT(GetRows(view.GetText({.columns = 48, .rows = 1})),
              ElementsAre(" This Ozzy has neither a screen nor a teletype. "));
}

TEST(MachineViewTest, DetachShowsOff) {
  std::unique_ptr<Ozzy> ozzy = CreateWrittenOzzy();
  ASSERT_NE(ozzy, nullptr);
  DebugTarget target;
  MachineView view(&target);
  view.Attach(ozzy.get());
  view.Update();
  view.Detach();
  EXPECT_EQ(GetRowText(view.GetText({.columns = 16, .rows = 1}), 0),
            "The Ozzy is off.");
  EXPECT_EQ(view.GetText({.columns = 16, .rows = 1}).cursor_mode,
            TextCursorMode::kNone);

  // A detached view can be attached again, and shows nothing until a refresh
  // is noted.
  view.Attach(ozzy.get());
  EXPECT_TRUE(IsBlank(view.GetText(kScreenSize)));
  view.Update();
  EXPECT_EQ(GetRows(view.GetText(kScreenSize)), GetWrittenRows());
}

TEST(MachineViewDeathTest, AttachWhileAttached) {
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy(GetScreenSettings());
  ASSERT_NE(ozzy, nullptr);
  DebugTarget target;
  MachineView view(&target);
  view.Attach(ozzy.get());
  EXPECT_DEATH_IF_SUPPORTED(view.Attach(ozzy.get()), "already attached");
}

TEST(MachineViewDeathTest, DetachWithNoneAttached) {
  DebugTarget target;
  MachineView view(&target);
  EXPECT_DEATH_IF_SUPPORTED(view.Detach(), "No Ozzy is attached");
}

//==============================================================================
// Preferred size
//==============================================================================

// A console larger than any screen.
constexpr TextSize kLargeMax = {.columns = 200, .rows = 60};

TEST(MachineViewTest, PrefersTheScreensSize) {
  // The size is the screen's before its first refresh, so the layout doesn't
  // move when it comes.
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy();
  ASSERT_NE(ozzy, nullptr);
  DebugTarget target;
  MachineView view(&target);
  view.Attach(ozzy.get());
  const ScreenSettings screen;
  EXPECT_EQ(view.GetPreferredTextSize(kLargeMax),
            (TextSize{.columns = screen.columns, .rows = screen.rows}));
  EXPECT_EQ(view.GetPreferredTextSize({.columns = 60, .rows = 30}),
            (TextSize{.columns = 60, .rows = screen.rows}));
  EXPECT_EQ(view.GetPreferredTextSize({.columns = 100, .rows = 10}),
            (TextSize{.columns = screen.columns, .rows = 10}));
  view.Detach();

  std::unique_ptr<Ozzy> small_ozzy = CreateTestOzzy(GetScreenSettings());
  ASSERT_NE(small_ozzy, nullptr);
  view.Attach(small_ozzy.get());
  EXPECT_EQ(view.GetPreferredTextSize(kLargeMax), kScreenSize);
  EXPECT_EQ(view.GetPreferredTextSize({.columns = 3, .rows = 1}),
            (TextSize{.columns = 3, .rows = 1}));
}

TEST(MachineViewTest, PrefersAllWithoutAScreen) {
  DebugTarget target;
  MachineView view(&target);
  EXPECT_EQ(view.GetPreferredTextSize(kLargeMax), kLargeMax);

  std::unique_ptr<Ozzy> teletype_ozzy =
      CreateTestOzzy(GetTeletypeSettings(9600));
  ASSERT_NE(teletype_ozzy, nullptr);
  view.Attach(teletype_ozzy.get());
  EXPECT_EQ(view.GetPreferredTextSize(kLargeMax), kLargeMax);
  view.Detach();

  OzzySettings settings;
  settings.screen.reset();
  std::unique_ptr<Ozzy> bare_ozzy = CreateTestOzzy(settings);
  ASSERT_NE(bare_ozzy, nullptr);
  view.Attach(bare_ozzy.get());
  EXPECT_EQ(view.GetPreferredTextSize(kLargeMax), kLargeMax);
}

TEST(MachineViewTest, PreferredSizeKeptWhileDetached) {
  // Off keeps the last Ozzy's size, so the layout stays through a restart, and
  // the next Ozzy attached sets its own.
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy(GetScreenSettings());
  ASSERT_NE(ozzy, nullptr);
  DebugTarget target;
  MachineView view(&target);
  view.Attach(ozzy.get());
  view.Detach();
  EXPECT_EQ(view.GetPreferredTextSize(kLargeMax), kScreenSize);

  std::unique_ptr<Ozzy> teletype_ozzy =
      CreateTestOzzy(GetTeletypeSettings(9600));
  ASSERT_NE(teletype_ozzy, nullptr);
  view.Attach(teletype_ozzy.get());
  view.Detach();
  EXPECT_EQ(view.GetPreferredTextSize(kLargeMax), kLargeMax);
}

//==============================================================================
// Changes
//==============================================================================

TEST(MachineViewTest, RefreshesAndOutputStampAChange) {
  DebugTarget target;
  MachineView view(&target);
  ViewInSet in_set(&view);
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy(GetScreenSettings());
  ASSERT_NE(ozzy, nullptr);
  in_set.Changed();

  view.Attach(ozzy.get());
  EXPECT_TRUE(in_set.Changed());

  // No refresh is no change.
  view.Update();
  EXPECT_FALSE(in_set.Changed());
  ozzy->Run(kRefreshTime);
  view.Update();
  EXPECT_TRUE(in_set.Changed());
  view.Update();
  EXPECT_FALSE(in_set.Changed());

  view.Detach();
  EXPECT_TRUE(in_set.Changed());

  // The teletype's output stamps a change when it changes the lines.
  std::unique_ptr<Ozzy> teletype_ozzy =
      CreateTestOzzy(GetTeletypeSettings(9600));
  ASSERT_NE(teletype_ozzy, nullptr);
  view.Attach(teletype_ozzy.get());
  in_set.Changed();
  view.Update();
  EXPECT_FALSE(in_set.Changed());
  ASSERT_TRUE(LoadOnCore0(*teletype_ozzy, R"---(
      .STACK 0
      OUTS.IW 2, "a"
      HALT
  )---"));
  ASSERT_TRUE(RunUntilCore0Halts(*teletype_ozzy));
  teletype_ozzy->Run(absl::Milliseconds(10));
  view.Update();
  EXPECT_TRUE(in_set.Changed());
  view.Detach();
}

TEST(MachineViewTest, TeletypeBell) {
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy(GetTeletypeSettings(9600));
  ASSERT_NE(ozzy, nullptr);
  ASSERT_TRUE(LoadOnCore0(*ozzy, R"---(
      .STACK 0
      OUTS.IW 2, 7
      HALT
  )---"));
  DebugTarget target;
  MachineView view(&target);
  view.Attach(ozzy.get());
  EXPECT_FALSE(view.TakeBell());
  ASSERT_TRUE(RunUntilCore0Halts(*ozzy));
  ozzy->Run(absl::Milliseconds(10));
  view.Update();
  EXPECT_TRUE(view.TakeBell());
  EXPECT_FALSE(view.TakeBell());
}

TEST(MachineViewTest, TeletypeBellAtDetach) {
  // A bell printed in the Ozzy's last run, and not yet taken by Update, still
  // rings once it is detached.
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy(GetTeletypeSettings(9600));
  ASSERT_NE(ozzy, nullptr);
  ASSERT_TRUE(LoadOnCore0(*ozzy, R"---(
      .STACK 0
      OUTS.IW 2, 7
      HALT
  )---"));
  DebugTarget target;
  MachineView view(&target);
  view.Attach(ozzy.get());
  ASSERT_TRUE(RunUntilCore0Halts(*ozzy));
  ozzy->Run(absl::Milliseconds(10));
  view.Detach();
  EXPECT_TRUE(view.TakeBell());
  EXPECT_FALSE(view.TakeBell());
}

//==============================================================================
// Keys
//==============================================================================

// A program for core 0 that reads the keys held in the keyboard's first key
// state port into R0, and its first two typed keys into R1 and R2, waiting for
// them.
constexpr std::string_view kReadKeysProgram = R"---(
    .STACK 0
  wait1:
    INS 1, R1
    JC NS, wait1
  wait2:
    INS 1, R2
    JC NS, wait2
    IN 6, R0
    HALT
)---";

TEST(MachineViewTest, KeysGoToTheKeyboard) {
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy(GetScreenSettings());
  ASSERT_NE(ozzy, nullptr);
  ASSERT_TRUE(LoadOnCore0(*ozzy, kReadKeysProgram));
  DebugTarget target;
  MachineView view(&target);
  view.Attach(ozzy.get());
  EXPECT_TRUE(view.TakesKeys());
  EXPECT_TRUE(view.HandleKey('x'));
  EXPECT_TRUE(view.HandleKey(kKeyEnter));
  EXPECT_TRUE(view.HandleKeyChange({.key = 2, .held = true}));
  ASSERT_TRUE(RunUntilCore0Halts(*ozzy));
  const CpuCore::Registers registers = GetRegisters(*ozzy);
  EXPECT_EQ(registers[CpuCore::R0] & 0x0004, 0x0004);
  EXPECT_EQ(registers[CpuCore::R1], 'x');
  EXPECT_EQ(registers[CpuCore::R2], kKeyEnter);
}

TEST(MachineViewTest, NoKeysWithoutAKeyboard) {
  OzzySettings settings = GetScreenSettings();
  settings.keyboard = false;
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy(settings);
  ASSERT_NE(ozzy, nullptr);
  DebugTarget target;
  MachineView view(&target);
  view.Attach(ozzy.get());
  EXPECT_FALSE(view.TakesKeys());
  EXPECT_FALSE(view.HandleKey('x'));
  EXPECT_FALSE(view.HandleKeyChange({.key = 2, .held = true}));
}

TEST(MachineViewTest, KeysReleasedWhenNoLongerTheInputView) {
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy(GetScreenSettings());
  ASSERT_NE(ozzy, nullptr);
  ASSERT_TRUE(LoadOnCore0(*ozzy, kReadKeysProgram));
  DebugTarget target;
  MachineView view(&target);
  ViewSet set;
  ViewRegistration registration = set.Add(&view, {.area = ViewArea::kMain});
  set.SetShown(&view, true);
  set.SetFocus(&view);
  view.Attach(ozzy.get());
  EXPECT_TRUE(set.HandleKey('x'));
  EXPECT_TRUE(set.HandleKey('y'));
  EXPECT_TRUE(set.HandleKeyChange({.key = 1, .held = true}));
  EXPECT_TRUE(set.HandleKeyChange({.key = 2, .held = true}));
  EXPECT_TRUE(set.HandleKeyChange({.key = 2, .held = false}));
  EXPECT_TRUE(set.HandleKeyChange({.key = 3, .held = true}));
  set.SetFocus(nullptr);
  ASSERT_TRUE(RunUntilCore0Halts(*ozzy));

  // Key state ports show what is held: none.
  EXPECT_EQ(GetRegisters(*ozzy)[CpuCore::R0], 0);
}

TEST(MachineViewTest, PausedTakesNoKeysAndReleasesThem) {
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy(GetScreenSettings());
  ASSERT_NE(ozzy, nullptr);
  ASSERT_TRUE(LoadOnCore0(*ozzy, kReadKeysProgram));
  DebugTarget target;
  MachineView view(&target);
  view.Attach(ozzy.get());
  EXPECT_TRUE(view.HandleKeyChange({.key = 2, .held = true}));
  view.SetPaused(true);
  EXPECT_FALSE(view.TakesKeys());
  EXPECT_FALSE(view.HandleKey('x'));
  EXPECT_FALSE(view.HandleKeyChange({.key = 3, .held = true}));

  // It stays paused through attaching again, until it resumes.
  view.Detach();
  view.Attach(ozzy.get());
  EXPECT_FALSE(view.TakesKeys());
  view.SetPaused(false);
  EXPECT_TRUE(view.TakesKeys());
  EXPECT_TRUE(view.HandleKey('y'));
  EXPECT_TRUE(view.HandleKey(kKeyEnter));
  ASSERT_TRUE(RunUntilCore0Halts(*ozzy));
  const CpuCore::Registers registers = GetRegisters(*ozzy);
  EXPECT_EQ(registers[CpuCore::R0], 0);
  EXPECT_EQ(registers[CpuCore::R1], 'y');
}

//==============================================================================
// Image
//==============================================================================

TEST(MachineViewTest, ImageIsTheScreensPixels) {
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy(GetScreenSettings(true));
  ASSERT_NE(ozzy, nullptr);
  DebugTarget target;
  MachineView view(&target);
  view.Attach(ozzy.get());
  view.Update();
  EXPECT_EQ(view.GetImage(), nullptr);

  ASSERT_TRUE(LoadOnCore0(*ozzy, kWriteScreenProgram));
  ASSERT_TRUE(RunUntilCore0Halts(*ozzy));
  ozzy->Run(kRefreshTime);
  view.Update();
  const ImageContent* image = view.GetImage();
  ASSERT_NE(image, nullptr);
  const ScreenPicture& picture = ozzy->GetScreen()->GetPicture();
  EXPECT_EQ(image->width, kScreenSize.columns * kScreenGlyphWidth);
  EXPECT_EQ(image->height, kScreenSize.rows * kScreenGlyphHeight);
  EXPECT_EQ(image->pixel_aspect, 2.0f);
  ASSERT_EQ(image->levels.size(), picture.pixels.size());
  bool bright = false;
  for (int index = 0; index < static_cast<int>(picture.pixels.size());
       ++index) {
    const uint8_t expected = picture.pixels[index] == kScreenPixelOff   ? 0
                             : picture.pixels[index] == kScreenPixelDim ? 128
                                                                        : 255;
    ASSERT_EQ(image->levels[index], expected) << index;
    bright = bright || expected == 255;
  }
  EXPECT_TRUE(bright);

  // The image is the view's, updated in place.
  ozzy->Run(kRefreshTime);
  view.Update();
  EXPECT_EQ(view.GetImage(), image);

  view.Detach();
  EXPECT_EQ(view.GetImage(), nullptr);
}

TEST(MachineViewTest, NoImageWithoutPixels) {
  std::unique_ptr<Ozzy> ozzy = CreateWrittenOzzy();
  ASSERT_NE(ozzy, nullptr);
  DebugTarget target;
  MachineView view(&target);
  view.Attach(ozzy.get());
  view.Update();
  EXPECT_EQ(view.GetImage(), nullptr);
}

}  // namespace
}  // namespace oz3
