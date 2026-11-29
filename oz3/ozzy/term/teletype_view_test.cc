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

// Returns the picture at `size` of a view that printed `output`.
ScreenPicture GetPrinted(std::string_view output, ConsoleSize size) {
  TeletypeView view;
  view.Print(output);
  return view.GetPicture(size);
}

TEST(TeletypeViewTest, NothingPrintedHasTheCursorAtTheBottom) {
  EXPECT_EQ(GetPrinted("", {.columns = 5, .rows = 2}),
            MakeView({5, 2}, {}, 0, 1));
}

TEST(TeletypeViewTest, LinesScrollUpFromTheBottom) {
  EXPECT_EQ(GetPrinted("a\r\nb", {.columns = 5, .rows = 3}),
            MakeView({5, 3}, {"", "a", "b"}, 1, 2));
  EXPECT_EQ(GetPrinted("a\r\nb\r\nc\r\nd", {.columns = 5, .rows = 3}),
            MakeView({5, 3}, {"b", "c", "d"}, 1, 2));
}

TEST(TeletypeViewTest, LinesWrapAtTheWidth) {
  EXPECT_EQ(GetPrinted("abcdefg\r\nh", {.columns = 3, .rows = 4}),
            MakeView({3, 4}, {"abc", "def", "g", "h"}, 1, 3));

  // The same view is wrapped again at another width.
  TeletypeView view;
  view.Print("abcdef");
  EXPECT_EQ(view.GetPicture({.columns = 5, .rows = 2}),
            MakeView({5, 2}, {"abcde", "f"}, 1, 1));
  EXPECT_EQ(view.GetPicture({.columns = 4, .rows = 2}),
            MakeView({4, 2}, {"abcd", "ef"}, 2, 1));
}

TEST(TeletypeViewTest, CursorPastAFullRowIsOnTheNext) {
  EXPECT_EQ(GetPrinted("abc", {.columns = 3, .rows = 2}),
            MakeView({3, 2}, {"abc"}, 0, 1));
}

TEST(TeletypeViewTest, CursorAboveTheViewIsOff) {
  EXPECT_EQ(GetPrinted("abcdef\r", {.columns = 3, .rows = 1}),
            MakeView({3, 1}, {"def"}, 0, -1));
}

TEST(TeletypeViewTest, LineFeedKeepsTheColumn) {
  EXPECT_EQ(GetPrinted("ab\ncd", {.columns = 5, .rows = 2}),
            MakeView({5, 2}, {"ab", "  cd"}, 4, 1));
}

TEST(TeletypeViewTest, CarriageReturnPrintsOver) {
  EXPECT_EQ(GetPrinted("abc\rX", {.columns = 5, .rows = 1}),
            MakeView({5, 1}, {"Xbc"}, 1, 0));
}

TEST(TeletypeViewTest, BackspaceAndTabMove) {
  EXPECT_EQ(GetPrinted("\bab\bX\tY\t", {.columns = 20, .rows = 1}),
            MakeView({20, 1}, {"aX      Y"}, 16, 0));
}

TEST(TeletypeViewTest, OtherCharactersAreDropped) {
  EXPECT_EQ(GetPrinted(std::string_view("a\x1B[2J\x00\x01\x0B\x0C\x7F\xC1", 12),
                       {.columns = 8, .rows = 1}),
            MakeView({8, 1}, {"a[2J"}, 4, 0));
}

TEST(TeletypeViewTest, MarginPrintsOverTheLastColumn) {
  constexpr int kColumns = TeletypeView::kMaxColumns;
  const std::string line(kColumns + 2, 'a');
  const ScreenPicture expected =
      MakeView({kColumns, 1}, {absl::StrCat(line.substr(0, kColumns - 1), "b")},
               kColumns - 1, 0);
  EXPECT_EQ(
      GetPrinted(absl::StrCat(line, "b"), {.columns = kColumns, .rows = 1}),
      expected);
  EXPECT_EQ(
      GetPrinted(absl::StrCat(line, "\tb"), {.columns = kColumns, .rows = 1}),
      expected);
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
  EXPECT_EQ(GetPrinted(output, {.columns = 5, .rows = kRows}),
            MakeView({5, kRows}, rows, 0, kRows - 1));
}

TEST(TeletypeViewTest, ChangeCountCountsWhatChangedTheView) {
  TeletypeView view;
  EXPECT_EQ(view.GetChangeCount(), 0);
  view.Print("");
  EXPECT_EQ(view.GetChangeCount(), 0);
  view.Print(std::string_view("\a\x01\x00", 3));
  EXPECT_EQ(view.GetChangeCount(), 0);

  // A carriage return or backspace at the line's start moves nothing.
  view.Print("\r\b");
  EXPECT_EQ(view.GetChangeCount(), 0);
  view.Print("a\r\n\b\t");
  EXPECT_EQ(view.GetChangeCount(), 4);

  // At the margin, only a different character changes the line, and a tab
  // moves nothing.
  view.Print(std::string(TeletypeView::kMaxColumns, 'x'));
  const int64_t count = view.GetChangeCount();
  view.Print("x\t");
  EXPECT_EQ(view.GetChangeCount(), count);
  view.Print("y");
  EXPECT_EQ(view.GetChangeCount(), count + 1);

  // A tab to the margin leaves the line short, so a character there changes
  // it.
  view.Print("\r\n");
  view.Print(std::string(TeletypeView::kMaxColumns / 8 + 1, '\t'));
  const int64_t tabbed_count = view.GetChangeCount();
  view.Print("x");
  EXPECT_EQ(view.GetChangeCount(), tabbed_count + 1);
}

TEST(TeletypeViewTest, BellIsTakenOnce) {
  TeletypeView view;
  EXPECT_FALSE(view.TakeBell());
  view.Print("\aa\a");
  EXPECT_TRUE(view.TakeBell());
  EXPECT_FALSE(view.TakeBell());
}

}  // namespace
}  // namespace oz3
