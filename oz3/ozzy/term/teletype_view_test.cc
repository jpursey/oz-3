// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/term/teletype_view.h"

#include <cstdint>
#include <string>
#include <string_view>
#include <vector>

#include "absl/strings/str_cat.h"
#include "gtest/gtest.h"
#include "oz3/devices/screen/screen.h"
#include "oz3/ozzy/term/console.h"
#include "oz3/ozzy/term/console_text.h"

namespace oz3 {
namespace {

// Returns the picture of a view of `size` showing `rows`, from the top, each
// padded with spaces to the width, with the cursor at `cursor_column` and
// `cursor_row`, or off if `cursor_row` is -1.
ScreenPicture MakeView(ConsoleSize size, const std::vector<std::string>& rows,
                       int cursor_column, int cursor_row) {
  ScreenPicture picture = {
      .columns = size.columns,
      .rows = size.rows,
      .cells = std::vector<uint16_t>(size.columns * size.rows, ' '),
  };
  for (int row = 0; row < static_cast<int>(rows.size()); ++row) {
    for (int column = 0; column < static_cast<int>(rows[row].size());
         ++column) {
      picture.cells[row * size.columns + column] = rows[row][column];
    }
  }
  if (cursor_row >= 0) {
    picture.cursor_column = cursor_column;
    picture.cursor_row = cursor_row;
    picture.cursor_mode = ScreenCursorMode::kSlowBlink;
  }
  return picture;
}

// Returns what a view drawn first in a console of `size` draws after printing
// `output`.
std::string DrawFirst(std::string_view output, ConsoleSize size) {
  TeletypeView view;
  view.Print(output);
  return view.Draw(size);
}

TEST(TeletypeViewTest, NothingPrintedHasTheCursorAtTheBottom) {
  EXPECT_EQ(DrawFirst("", {.columns = 5, .rows = 2}),
            DrawConsoleText(MakeView({5, 2}, {}, 0, 1), nullptr));
}

TEST(TeletypeViewTest, LinesScrollUpFromTheBottom) {
  EXPECT_EQ(DrawFirst("a\r\nb", {.columns = 5, .rows = 3}),
            DrawConsoleText(MakeView({5, 3}, {"", "a", "b"}, 1, 2), nullptr));
  EXPECT_EQ(DrawFirst("a\r\nb\r\nc\r\nd", {.columns = 5, .rows = 3}),
            DrawConsoleText(MakeView({5, 3}, {"b", "c", "d"}, 1, 2), nullptr));
}

TEST(TeletypeViewTest, LinesWrapAtTheWidth) {
  EXPECT_EQ(DrawFirst("abcdefg\r\nh", {.columns = 3, .rows = 4}),
            DrawConsoleText(MakeView({3, 4}, {"abc", "def", "g", "h"}, 1, 3),
                            nullptr));
}

TEST(TeletypeViewTest, CursorPastAFullRowIsOnTheNext) {
  EXPECT_EQ(DrawFirst("abc", {.columns = 3, .rows = 2}),
            DrawConsoleText(MakeView({3, 2}, {"abc"}, 0, 1), nullptr));
}

TEST(TeletypeViewTest, CursorAboveTheViewIsOff) {
  EXPECT_EQ(DrawFirst("abcdef\r", {.columns = 3, .rows = 1}),
            DrawConsoleText(MakeView({3, 1}, {"def"}, 0, -1), nullptr));
}

TEST(TeletypeViewTest, LineFeedKeepsTheColumn) {
  EXPECT_EQ(DrawFirst("ab\ncd", {.columns = 5, .rows = 2}),
            DrawConsoleText(MakeView({5, 2}, {"ab", "  cd"}, 4, 1), nullptr));
}

TEST(TeletypeViewTest, CarriageReturnPrintsOver) {
  EXPECT_EQ(DrawFirst("abc\rX", {.columns = 5, .rows = 1}),
            DrawConsoleText(MakeView({5, 1}, {"Xbc"}, 1, 0), nullptr));
}

TEST(TeletypeViewTest, BackspaceAndTabMove) {
  EXPECT_EQ(DrawFirst("\bab\bX\tY\t", {.columns = 20, .rows = 1}),
            DrawConsoleText(MakeView({20, 1}, {"aX      Y"}, 16, 0), nullptr));
}

TEST(TeletypeViewTest, OtherCharactersAreDropped) {
  EXPECT_EQ(DrawFirst(std::string_view("a\x1B[2J\x00\x01\x0B\x0C\x7F\xC1", 12),
                      {.columns = 8, .rows = 1}),
            DrawConsoleText(MakeView({8, 1}, {"a[2J"}, 4, 0), nullptr));
}

TEST(TeletypeViewTest, MarginPrintsOverTheLastColumn) {
  constexpr int kColumns = TeletypeView::kMaxColumns;
  const std::string line(kColumns + 2, 'a');
  EXPECT_EQ(
      DrawFirst(absl::StrCat(line, "b"), {.columns = kColumns, .rows = 1}),
      DrawConsoleText(
          MakeView({kColumns, 1},
                   {absl::StrCat(line.substr(0, kColumns - 1), "b")},
                   kColumns - 1, 0),
          nullptr));
  EXPECT_EQ(
      DrawFirst(absl::StrCat(line, "\tb"), {.columns = kColumns, .rows = 1}),
      DrawConsoleText(
          MakeView({kColumns, 1},
                   {absl::StrCat(line.substr(0, kColumns - 1), "b")},
                   kColumns - 1, 0),
          nullptr));
}

TEST(TeletypeViewTest, OldestLinesAreDropped) {
  constexpr int kRows = TeletypeView::kMaxLines + 1;
  std::string output = "first\r\n";
  std::vector<std::string> rows = {"", "x"};
  for (int i = 2; i < TeletypeView::kMaxLines; ++i) {
    absl::StrAppend(&output, "x\r\n");
    rows.push_back("x");
  }
  absl::StrAppend(&output, "x\r\n");
  rows.push_back("");
  ASSERT_EQ(static_cast<int>(rows.size()), kRows);
  EXPECT_EQ(DrawFirst(output, {.columns = 5, .rows = kRows}),
            DrawConsoleText(MakeView({5, kRows}, rows, 0, kRows - 1), nullptr));
}

TEST(TeletypeViewTest, OnlyChangesAreDrawn) {
  TeletypeView view;
  view.Print("ab\r\ncd");
  view.Draw({.columns = 5, .rows = 2});
  EXPECT_EQ(view.Draw({.columns = 5, .rows = 2}), "");

  view.Print("e");
  const ScreenPicture last = MakeView({5, 2}, {"ab", "cd"}, 2, 1);
  EXPECT_EQ(view.Draw({.columns = 5, .rows = 2}),
            DrawConsoleText(MakeView({5, 2}, {"ab", "cde"}, 3, 1), &last));
}

TEST(TeletypeViewTest, DrawnWholeWhenTheSizeChanges) {
  TeletypeView view;
  view.Print("abcdef");
  EXPECT_EQ(view.Draw({.columns = 5, .rows = 2}),
            DrawConsoleText(MakeView({5, 2}, {"abcde", "f"}, 1, 1), nullptr));
  EXPECT_EQ(view.Draw({.columns = 4, .rows = 2}),
            DrawConsoleText(MakeView({4, 2}, {"abcd", "ef"}, 2, 1), nullptr));
}

TEST(TeletypeViewTest, BellRingsAtTheNextDraw) {
  TeletypeView view;
  view.Draw({.columns = 5, .rows = 1});
  view.Print("\a\a");
  EXPECT_EQ(view.Draw({.columns = 5, .rows = 1}), "\a");
  EXPECT_EQ(view.Draw({.columns = 5, .rows = 1}), "");

  view.Print("a\a");
  const ScreenPicture last = MakeView({5, 1}, {}, 0, 0);
  EXPECT_EQ(view.Draw({.columns = 5, .rows = 1}),
            absl::StrCat(
                "\a", DrawConsoleText(MakeView({5, 1}, {"a"}, 1, 0), &last)));
}

TEST(TeletypeViewTest, EmptyConsoleDrawsNothing) {
  TeletypeView view;
  view.Print("a\a");
  EXPECT_EQ(view.Draw({.columns = 0, .rows = 0}), "\a");
  EXPECT_EQ(view.Draw({.columns = 5, .rows = 0}), "");

  // It is drawn whole once the console has a size.
  EXPECT_EQ(view.Draw({.columns = 5, .rows = 1}),
            DrawConsoleText(MakeView({5, 1}, {"a"}, 1, 0), nullptr));
}

}  // namespace
}  // namespace oz3
