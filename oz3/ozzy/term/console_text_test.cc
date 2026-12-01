// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/term/console_text.h"

#include <cstdint>
#include <string>
#include <string_view>
#include <vector>

#include "absl/strings/str_cat.h"
#include "gb/base/unicode.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/devices/screen/screen.h"

namespace oz3 {
namespace {

//==============================================================================
// Helpers
//==============================================================================

// Returns a control sequence: `sequence`, after the escape and '['.
std::string Csi(std::string_view sequence) {
  return absl::StrCat("\x1B[", sequence);
}

// Returns a picture of `rows` of plain characters, all the same width, with
// the cursor off.
ScreenPicture MakePicture(const std::vector<std::string_view>& rows) {
  ScreenPicture picture;
  picture.columns = static_cast<int>(rows[0].size());
  picture.rows = static_cast<int>(rows.size());
  for (std::string_view row : rows) {
    for (char character : row) {
      picture.cells.push_back(static_cast<uint8_t>(character));
    }
  }
  return picture;
}

// The sequence that hides the cursor.
constexpr std::string_view kHideCursor = "\x1B[?25l";

// Returns the text that draws `rows` of plain text from the top, and then
// `cursor`, as DrawConsoleText does when it draws every row.
std::string DrawAll(const std::vector<std::string_view>& rows,
                    std::string_view cursor = kHideCursor) {
  std::string text = absl::StrCat(kHideCursor, Csi("2J"));
  for (int row = 0; row < static_cast<int>(rows.size()); ++row) {
    absl::StrAppend(&text, Csi(absl::StrCat(row + 1, ";1H")), rows[row]);
  }
  absl::StrAppend(&text, cursor);
  return text;
}

//==============================================================================
// Drawing rows
//==============================================================================

TEST(ConsoleTextTest, DrawsEveryRowFirst) {
  const ScreenPicture picture = MakePicture({"ab", "cd"});
  EXPECT_EQ(DrawConsoleText(picture, nullptr), DrawAll({"ab", "cd"}));
}

TEST(ConsoleTextTest, DrawsCharactersAsText) {
  ScreenPicture picture = MakePicture({"ab"});
  picture.cells = {0xC0, 0x81};
  EXPECT_EQ(DrawConsoleText(picture, nullptr),
            DrawAll({gb::ToUtf8(U"\u2500\U0001FB00")}));
}

TEST(ConsoleTextTest, Attributes) {
  struct Case {
    uint16_t attributes;
    std::string_view style;
  };
  const Case kCases[] = {
      {kScreenInverse, "0;7m"},
      {kScreenHalfIntensity, "0;2m"},
      {kScreenBlink, "0;5m"},
      {kScreenLineBottom, "0;4m"},
      {kScreenLineTop, "0;53m"},
      {kScreenInverse | kScreenHalfIntensity | kScreenBlink |
           kScreenLineBottom | kScreenLineTop,
       "0;7;2;5;4;53m"},
  };
  for (const Case& test_case : kCases) {
    SCOPED_TRACE(test_case.style);
    ScreenPicture picture = MakePicture({"ab"});
    picture.cells[0] |= test_case.attributes;
    EXPECT_EQ(
        DrawConsoleText(picture, nullptr),
        absl::StrCat(Csi("?25l"), Csi("2J"), Csi("1;1H"), Csi(test_case.style),
                     "a", Csi("0m"), "b", Csi("?25l")));
  }
}

TEST(ConsoleTextTest, AttributesTextCantShow) {
  // The left and right lines, and the alternate character set, draw as plain
  // characters.
  ScreenPicture picture = MakePicture({"abc"});
  picture.cells[0] |= kScreenLineLeft;
  picture.cells[1] |= kScreenLineRight;
  picture.cells[2] |= kScreenAlternate;
  EXPECT_EQ(DrawConsoleText(picture, nullptr), DrawAll({"abc"}));
}

TEST(ConsoleTextTest, RunsShareTheirStyle) {
  // Each run of cells with the same attributes sets them once, and each row
  // ends in the default style.
  ScreenPicture picture = MakePicture({"abcd", "efgh"});
  picture.cells[1] |= kScreenInverse;
  picture.cells[2] |= kScreenInverse;
  picture.cells[3] |= kScreenBlink;
  picture.cells[4] |= kScreenBlink;
  picture.cells[5] |= kScreenBlink;
  EXPECT_EQ(DrawConsoleText(picture, nullptr),
            absl::StrCat(Csi("?25l"), Csi("2J"), Csi("1;1H"), "a", Csi("0;7m"),
                         "bc", Csi("0;5m"), "d", Csi("0m"), Csi("2;1H"),
                         Csi("0;5m"), "ef", Csi("0m"), "gh", Csi("?25l")));
}

TEST(ConsoleTextTest, DrawsOnlyChangedRows) {
  const ScreenPicture last = MakePicture({"ab", "cd", "ef"});
  ScreenPicture picture = MakePicture({"ab", "xd", "ef"});
  EXPECT_EQ(DrawConsoleText(picture, &last),
            absl::StrCat(Csi("?25l"), Csi("2;1H"), "xd", Csi("?25l")));

  // A change of attributes alone is a change.
  picture = last;
  picture.cells[5] |= kScreenInverse;
  EXPECT_EQ(DrawConsoleText(picture, &last),
            absl::StrCat(Csi("?25l"), Csi("3;1H"), "e", Csi("0;7m"), "f",
                         Csi("0m"), Csi("?25l")));
}

TEST(ConsoleTextTest, NothingChanged) {
  ScreenPicture picture = MakePicture({"ab", "cd"});
  picture.cursor_mode = ScreenCursorMode::kOn;
  EXPECT_EQ(DrawConsoleText(picture, &picture), "");

  // The pixels aren't drawn, so they make no difference.
  ScreenPicture last = picture;
  last.pixels = {kScreenPixelBright};
  EXPECT_EQ(DrawConsoleText(picture, &last), "");
}

TEST(ConsoleTextTest, DifferentSizeDrawsEveryRow) {
  const ScreenPicture picture = MakePicture({"ab", "cd"});
  const ScreenPicture wider = MakePicture({"abc", "cde"});
  EXPECT_EQ(DrawConsoleText(picture, &wider), DrawAll({"ab", "cd"}));
  const ScreenPicture taller = MakePicture({"ab", "cd", "ef"});
  EXPECT_EQ(DrawConsoleText(picture, &taller), DrawAll({"ab", "cd"}));
}

//==============================================================================
// The cursor
//==============================================================================

TEST(ConsoleTextTest, CursorShapes) {
  struct Case {
    ScreenCursorMode mode;
    ScreenCursorStyle style;
    std::string_view shape;
  };
  const Case kCases[] = {
      {ScreenCursorMode::kSlowBlink, ScreenCursorStyle::kBlock, "1 q"},
      {ScreenCursorMode::kOn, ScreenCursorStyle::kBlock, "2 q"},
      {ScreenCursorMode::kFastBlink, ScreenCursorStyle::kInverse, "1 q"},
      {ScreenCursorMode::kOn, ScreenCursorStyle::kInverse, "2 q"},
      {ScreenCursorMode::kSlowBlink, ScreenCursorStyle::kUnderline, "3 q"},
      {ScreenCursorMode::kOn, ScreenCursorStyle::kUnderline, "4 q"},
      {ScreenCursorMode::kFastBlink, ScreenCursorStyle::kLeftEdge, "5 q"},
      {ScreenCursorMode::kOn, ScreenCursorStyle::kLeftEdge, "6 q"},
  };
  for (const Case& test_case : kCases) {
    SCOPED_TRACE(test_case.shape);
    ScreenPicture picture = MakePicture({"abcd", "efgh"});
    picture.cursor_column = 3;
    picture.cursor_row = 1;
    picture.cursor_mode = test_case.mode;
    picture.cursor_style = test_case.style;
    EXPECT_EQ(
        DrawConsoleText(picture, nullptr),
        DrawAll({"abcd", "efgh"},
                absl::StrCat(Csi("2;4H"), Csi(test_case.shape), Csi("?25h"))));
  }
}

TEST(ConsoleTextTest, CursorChangedAlone) {
  // The cursor moves, or hides, without drawing any rows.
  ScreenPicture last = MakePicture({"ab", "cd"});
  last.cursor_mode = ScreenCursorMode::kOn;
  ScreenPicture picture = last;
  picture.cursor_column = 1;
  EXPECT_EQ(DrawConsoleText(picture, &last),
            absl::StrCat(Csi("1;2H"), Csi("2 q"), Csi("?25h")));

  picture = last;
  picture.cursor_mode = ScreenCursorMode::kOff;
  EXPECT_EQ(DrawConsoleText(picture, &last), Csi("?25l"));
}

TEST(ConsoleTextTest, CursorShownAfterChangedRows) {
  // Drawing rows moves the console's cursor, so it is put back, even where the
  // picture's cursor didn't change.
  ScreenPicture last = MakePicture({"ab", "cd"});
  last.cursor_mode = ScreenCursorMode::kSlowBlink;
  last.cursor_style = ScreenCursorStyle::kUnderline;
  ScreenPicture picture = last;
  picture.cells[0] = 'x';
  EXPECT_EQ(DrawConsoleText(picture, &last),
            absl::StrCat(Csi("?25l"), Csi("1;1H"), "xb", Csi("1;1H"),
                         Csi("3 q"), Csi("?25h")));
}

TEST(ConsoleTextTest, LinesDrawnFromTheTopLeft) {
  EXPECT_EQ(DrawConsoleLines({"one", "two"}),
            absl::StrCat(Csi("?25l"), Csi("2J"), Csi("H"), "one\r\ntwo"));
  EXPECT_EQ(DrawConsoleLines({}),
            absl::StrCat(Csi("?25l"), Csi("2J"), Csi("H")));
}

}  // namespace
}  // namespace oz3
