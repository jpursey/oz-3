// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/term/console_text.h"

#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/strings/str_cat.h"
#include "gb/base/unicode.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/devices/screen/screen.h"
#include "oz3/ozzy/term/console.h"
#include "oz3/ozzy/term/console_layout.h"
#include "oz3/ozzy/ui/fake_view.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_set.h"

namespace oz3 {
namespace {

using ::testing::Each;
using ::testing::ElementsAre;

//==============================================================================
// Helpers
//==============================================================================

// Returns a control sequence: `sequence`, after the escape and '['.
std::string Csi(std::string_view sequence) {
  return absl::StrCat("\x1B[", sequence);
}

// Returns a picture of `rows` of plain characters, all the same width, with
// no cursor.
TextContent MakePicture(const std::vector<std::string_view>& rows) {
  TextContent picture;
  ResetTextContent(picture, {.columns = static_cast<int>(rows[0].size()),
                             .rows = static_cast<int>(rows.size())});
  for (int row = 0; row < static_cast<int>(rows.size()); ++row) {
    WriteText(picture, {.row = row}, rows[row]);
  }
  return picture;
}

// Returns the text of each row of `picture`.
std::vector<std::string> GetRows(const TextContent& picture) {
  std::vector<std::string> rows;
  for (int row = 0; row < picture.size.rows; ++row) {
    std::string text;
    for (int column = 0; column < picture.size.columns; ++column) {
      gb::AppendUtf8(
          &text, picture.cells[row * picture.size.columns + column].code_point);
    }
    rows.push_back(std::move(text));
  }
  return rows;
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
  const TextContent picture = MakePicture({"ab", "cd"});
  EXPECT_EQ(DrawConsoleText(picture, nullptr), DrawAll({"ab", "cd"}));
}

TEST(ConsoleTextTest, DrawsCharactersAsText) {
  TextContent picture = MakePicture({"ab"});
  picture.cells[0].code_point = U'\u2500';
  picture.cells[1].code_point = U'\U0001FB00';
  EXPECT_EQ(DrawConsoleText(picture, nullptr),
            DrawAll({gb::ToUtf8(U"\u2500\U0001FB00")}));
}

TEST(ConsoleTextTest, Attributes) {
  struct Case {
    uint8_t attributes;
    std::string_view style;
  };
  const Case kCases[] = {
      {kTextInverse, "0;7m"},
      {kTextFaint, "0;2m"},
      {kTextBlink, "0;5m"},
      {kTextUnderline, "0;4m"},
      {kTextOverline, "0;53m"},
      {kTextInverse | kTextFaint | kTextBlink | kTextUnderline | kTextOverline,
       "0;7;2;5;4;53m"},
  };
  for (const Case& test_case : kCases) {
    SCOPED_TRACE(test_case.style);
    TextContent picture = MakePicture({"ab"});
    picture.cells[0].attributes = test_case.attributes;
    EXPECT_EQ(
        DrawConsoleText(picture, nullptr),
        absl::StrCat(Csi("?25l"), Csi("2J"), Csi("1;1H"), Csi(test_case.style),
                     "a", Csi("0m"), "b", Csi("?25l")));
  }
}

TEST(ConsoleTextTest, AttributesTextCantShow) {
  // A screen's left and right lines, and its alternate character set, draw as
  // plain characters.
  TextContent picture = MakePicture({"abc"});
  picture.cells[0].attributes = kScreenLineLeft >> 8;
  picture.cells[1].attributes = kScreenLineRight >> 8;
  picture.cells[2].attributes = kScreenAlternate >> 8;
  EXPECT_EQ(DrawConsoleText(picture, nullptr), DrawAll({"abc"}));
}

TEST(ConsoleTextTest, RunsShareTheirStyle) {
  // Each run of cells with the same attributes sets them once, and each row
  // ends in the default style.
  TextContent picture = MakePicture({"abcd", "efgh"});
  picture.cells[1].attributes = kTextInverse;
  picture.cells[2].attributes = kTextInverse;
  picture.cells[3].attributes = kTextBlink;
  picture.cells[4].attributes = kTextBlink;
  picture.cells[5].attributes = kTextBlink;
  EXPECT_EQ(DrawConsoleText(picture, nullptr),
            absl::StrCat(Csi("?25l"), Csi("2J"), Csi("1;1H"), "a", Csi("0;7m"),
                         "bc", Csi("0;5m"), "d", Csi("0m"), Csi("2;1H"),
                         Csi("0;5m"), "ef", Csi("0m"), "gh", Csi("?25l")));
}

TEST(ConsoleTextTest, DrawsOnlyChangedRows) {
  const TextContent last = MakePicture({"ab", "cd", "ef"});
  TextContent picture = MakePicture({"ab", "xd", "ef"});
  EXPECT_EQ(DrawConsoleText(picture, &last),
            absl::StrCat(Csi("?25l"), Csi("2;1H"), "xd", Csi("?25l")));

  // A change of attributes alone is a change.
  picture = last;
  picture.cells[5].attributes = kTextInverse;
  EXPECT_EQ(DrawConsoleText(picture, &last),
            absl::StrCat(Csi("?25l"), Csi("3;1H"), "e", Csi("0;7m"), "f",
                         Csi("0m"), Csi("?25l")));
}

TEST(ConsoleTextTest, OnlyAFocusCursorIsShown) {
  // A picture's custom cursor is already in its cells.
  TextContent picture = MakePicture({"ab"});
  picture.cursor_mode = TextCursorMode::kCustom;
  EXPECT_EQ(DrawConsoleText(picture, nullptr), DrawAll({"ab"}));
}

TEST(ConsoleTextTest, NothingChanged) {
  TextContent picture = MakePicture({"ab", "cd"});
  picture.cursor_mode = TextCursorMode::kFocus;
  picture.cursor = TextPosition{.column = 1, .row = 1};
  EXPECT_EQ(DrawConsoleText(picture, &picture), "");
}

TEST(ConsoleTextTest, DifferentSizeDrawsEveryRow) {
  const TextContent picture = MakePicture({"ab", "cd"});
  const TextContent wider = MakePicture({"abc", "cde"});
  EXPECT_EQ(DrawConsoleText(picture, &wider), DrawAll({"ab", "cd"}));
  const TextContent taller = MakePicture({"ab", "cd", "ef"});
  EXPECT_EQ(DrawConsoleText(picture, &taller), DrawAll({"ab", "cd"}));
}

//==============================================================================
// The cursor
//==============================================================================

TEST(ConsoleTextTest, CursorShapes) {
  struct Case {
    bool blinks;
    ScreenCursorStyle style;
    std::string_view shape;
  };
  const Case kCases[] = {
      {true, ScreenCursorStyle::kBlock, "1 q"},
      {false, ScreenCursorStyle::kBlock, "2 q"},
      {true, ScreenCursorStyle::kInverse, "1 q"},
      {false, ScreenCursorStyle::kInverse, "2 q"},
      {true, ScreenCursorStyle::kUnderline, "3 q"},
      {false, ScreenCursorStyle::kUnderline, "4 q"},
      {true, ScreenCursorStyle::kLeftEdge, "5 q"},
      {false, ScreenCursorStyle::kLeftEdge, "6 q"},
  };
  for (const Case& test_case : kCases) {
    SCOPED_TRACE(test_case.shape);
    TextContent picture = MakePicture({"abcd", "efgh"});
    picture.cursor_mode = TextCursorMode::kFocus;
    picture.cursor = TextPosition{.column = 3, .row = 1};
    picture.cursor_blinks = test_case.blinks;
    picture.cursor_style = test_case.style;
    EXPECT_EQ(
        DrawConsoleText(picture, nullptr),
        DrawAll({"abcd", "efgh"},
                absl::StrCat(Csi("2;4H"), Csi(test_case.shape), Csi("?25h"))));
  }
}

TEST(ConsoleTextTest, CursorChangedAlone) {
  // The cursor moves, or hides, without drawing any rows.
  TextContent last = MakePicture({"ab", "cd"});
  last.cursor_mode = TextCursorMode::kFocus;
  last.cursor = TextPosition{.column = 0, .row = 0};
  last.cursor_blinks = false;
  TextContent picture = last;
  picture.cursor.column = 1;
  EXPECT_EQ(DrawConsoleText(picture, &last),
            absl::StrCat(Csi("1;2H"), Csi("2 q"), Csi("?25h")));

  picture = last;
  picture.cursor_style = ScreenCursorStyle::kUnderline;
  EXPECT_EQ(DrawConsoleText(picture, &last),
            absl::StrCat(Csi("1;1H"), Csi("4 q"), Csi("?25h")));

  picture = last;
  picture.cursor_mode = TextCursorMode::kNone;
  EXPECT_EQ(DrawConsoleText(picture, &last), Csi("?25l"));
  EXPECT_EQ(DrawConsoleText(last, &picture),
            absl::StrCat(Csi("1;1H"), Csi("2 q"), Csi("?25h")));
}

TEST(ConsoleTextTest, CursorShownAfterChangedRows) {
  // Drawing rows moves the console's cursor, so it is put back, even where the
  // picture's cursor didn't change.
  TextContent last = MakePicture({"ab", "cd"});
  last.cursor_mode = TextCursorMode::kFocus;
  last.cursor = TextPosition{.column = 0, .row = 0};
  last.cursor_style = ScreenCursorStyle::kUnderline;
  TextContent picture = last;
  picture.cells[0].code_point = U'x';
  EXPECT_EQ(DrawConsoleText(picture, &last),
            absl::StrCat(Csi("?25l"), Csi("1;1H"), "xb", Csi("1;1H"),
                         Csi("3 q"), Csi("?25h")));
}

//==============================================================================
// Composing views
//==============================================================================

// Views as the app's panel has them, bottom up, in a set, so their cursors
// can be the focused view's.
class ComposeConsoleTextTest : public ::testing::Test {
 protected:
  ComposeConsoleTextTest() {
    log_.SetFill(U'l');
    log_.SetPreferredSize(TextSize{.columns = 100, .rows = 1});
    error_.SetFill(U'e', kTextInverse);
    error_.SetPreferredSize(TextSize{.columns = 2, .rows = 1});
    set_.SetToolViewsShown(true);
  }

  // Returns the focus cursor of the console's picture of `size` with the shown
  // views, if it has one.
  std::optional<TextPosition> ComposeFocusCursor(ConsoleSize size) {
    const TextContent picture = Compose(size);
    if (picture.cursor_mode != TextCursorMode::kFocus) {
      return std::nullopt;
    }
    return picture.cursor;
  }

  // Returns the console's picture of `size` with the shown views.
  TextContent Compose(ConsoleSize size) {
    const std::vector<const View*> shown = set_.GetDrawn();
    TextContent picture;
    ComposeConsoleText(LayOutConsole(shown, size), set_.GetKeyFocus(), size,
                       picture);
    return picture;
  }

  FakeView machine_{"machine", ViewPlacement::kMain};
  FakeView log_{"log", ViewPlacement::kBelow, ViewBorder::kNormal};
  FakeView error_{"error", ViewPlacement::kFloating, ViewBorder::kBold,
                  ViewInput::kModal};
  ViewSet set_;
  ViewRegistration machine_registration_ = set_.Add(&machine_);
  ViewRegistration log_registration_ = set_.Add(&log_);
  ViewRegistration error_registration_ = set_.Add(&error_);
};

TEST_F(ComposeConsoleTextTest, ViewsBottomUpWithBorders) {
  set_.SetShown(&machine_, true);
  set_.SetShown(&log_, true);
  set_.SetShown(&error_, true);
  const TextContent picture = Compose({.columns = 8, .rows = 8});
  EXPECT_THAT(
      GetRows(picture),
      ElementsAre(
          "........", "........", gb::ToUtf8(U"..\u2554\u2550\u2550\u2557.."),
          gb::ToUtf8(U"..\u2551ee\u2551.."),
          gb::ToUtf8(U"..\u255A\u2550\u2550\u255D.."),
          gb::ToUtf8(U"\u250C\u2500\u2500\u2500\u2500\u2500\u2500\u2510"),
          gb::ToUtf8(U"\u2502llllll\u2502"),
          gb::ToUtf8(U"\u2514\u2500\u2500\u2500\u2500\u2500\u2500\u2518")));

  // A view's attributes are its own, and a border has none.
  EXPECT_EQ(picture.cells[3 * 8 + 3].attributes, kTextInverse);
  EXPECT_EQ(picture.cells[3 * 8 + 2].attributes, 0);
  EXPECT_EQ(picture.cells[0].attributes, 0);
}

TEST_F(ComposeConsoleTextTest, CursorIsTheInputViews) {
  machine_.SetCursor(TextPosition{.column = 1, .row = 2});
  log_.SetCursor(TextPosition{.column = 3, .row = 0});
  set_.SetShown(&machine_, true);
  set_.SetShown(&log_, true);
  set_.SetFocus(&log_);
  EXPECT_EQ(ComposeFocusCursor({.columns = 8, .rows = 8}),
            (TextPosition{.column = 4, .row = 6}));
  set_.SetFocus(&machine_);
  EXPECT_EQ(ComposeFocusCursor({.columns = 8, .rows = 8}),
            (TextPosition{.column = 1, .row = 2}));

  // A modal view without a cursor takes the keys, so none is shown.
  set_.SetShown(&error_, true);
  EXPECT_EQ(ComposeFocusCursor({.columns = 8, .rows = 8}), std::nullopt);
}

TEST_F(ComposeConsoleTextTest, CursorCoveredByALaterViewIsHidden) {
  // The machine's cursor is in the middle, where a floating view that isn't
  // modal covers it.
  FakeView watch("watch", ViewPlacement::kFloating, ViewBorder::kNormal);
  watch.SetPreferredSize(TextSize{.columns = 2, .rows = 1});
  const ViewRegistration watch_registration = set_.Add(&watch);
  machine_.SetCursor(TextPosition{.column = 2, .row = 2});
  set_.SetShown(&machine_, true);
  set_.SetFocus(&machine_);
  EXPECT_EQ(ComposeFocusCursor({.columns = 6, .rows = 5}),
            (TextPosition{.column = 2, .row = 2}));
  set_.SetShown(&watch, true);
  EXPECT_EQ(ComposeFocusCursor({.columns = 6, .rows = 5}), std::nullopt);

  // Its border covers the cell too.
  machine_.SetCursor(TextPosition{.column = 1, .row = 1});
  EXPECT_EQ(ComposeFocusCursor({.columns = 6, .rows = 5}), std::nullopt);
  machine_.SetCursor(TextPosition{.column = 0, .row = 0});
  EXPECT_EQ(ComposeFocusCursor({.columns = 6, .rows = 5}),
            (TextPosition{.column = 0, .row = 0}));
}

TEST_F(ComposeConsoleTextTest, CustomCursorDrawnInEachStyle) {
  // The machine's custom cursor is drawn though the log has focus, and shows
  // whatever the cell's attributes are.
  struct Case {
    ScreenCursorStyle style;
    uint8_t fill_attributes;
    uint8_t attributes;
  };
  const Case kCases[] = {
      {ScreenCursorStyle::kBlock, 0, kTextInverse},
      {ScreenCursorStyle::kBlock, kTextInverse, 0},
      {ScreenCursorStyle::kInverse, 0, kTextInverse},
      {ScreenCursorStyle::kInverse, kTextInverse, 0},
      {ScreenCursorStyle::kUnderline, 0, kTextUnderline},
      {ScreenCursorStyle::kUnderline, kTextUnderline,
       kTextUnderline | kTextInverse},
      {ScreenCursorStyle::kLeftEdge, kTextFaint, kTextFaint | kTextInverse},
      // The cursor's cell doesn't blink.
      {ScreenCursorStyle::kBlock, kTextBlink, kTextInverse},
  };
  set_.SetShown(&machine_, true);
  set_.SetShown(&log_, true);
  set_.SetFocus(&log_);
  for (const Case& test_case : kCases) {
    SCOPED_TRACE(static_cast<int>(test_case.style));
    machine_.SetFill(U'.', test_case.fill_attributes);
    machine_.SetCursor(TextPosition{.column = 1, .row = 2},
                       TextCursorMode::kCustom, test_case.style);
    const TextContent picture = Compose({.columns = 8, .rows = 8});
    EXPECT_EQ(picture.cells[2 * 8 + 1].attributes, test_case.attributes);
    EXPECT_EQ(picture.cells[2 * 8 + 2].attributes, test_case.fill_attributes);
    EXPECT_EQ(picture.cursor_mode, TextCursorMode::kNone);
  }
}

TEST_F(ComposeConsoleTextTest, CustomCursorCoveredByALaterView) {
  // The error's border covers the machine's cursor.
  machine_.SetCursor(TextPosition{.column = 2, .row = 1},
                     TextCursorMode::kCustom);
  set_.SetShown(&machine_, true);
  TextContent picture = Compose({.columns = 6, .rows = 5});
  EXPECT_EQ(picture.cells[1 * 6 + 2].attributes, kTextInverse);
  set_.SetShown(&error_, true);
  picture = Compose({.columns = 6, .rows = 5});
  EXPECT_EQ(picture.cells[1 * 6 + 2],
            (TextCell{.code_point = U'\u2550', .attributes = 0}));
}

TEST_F(ComposeConsoleTextTest, CursorOutsideItsViewIsNotShown) {
  set_.SetShown(&machine_, true);
  set_.SetFocus(&machine_);
  for (const TextPosition cursor : {TextPosition{.column = 6, .row = 0},
                                    TextPosition{.column = 0, .row = 5},
                                    TextPosition{.column = -1, .row = 0}}) {
    machine_.SetCursor(cursor, TextCursorMode::kCustom);
    TextContent picture = Compose({.columns = 6, .rows = 5});
    EXPECT_THAT(picture.cells, Each(TextCell{.code_point = U'.'}));
    machine_.SetCursor(cursor, TextCursorMode::kFocus);
    picture = Compose({.columns = 6, .rows = 5});
    EXPECT_EQ(picture.cursor_mode, TextCursorMode::kNone);
  }
}

TEST_F(ComposeConsoleTextTest, StorageIsReused) {
  set_.SetShown(&machine_, true);
  TextContent picture;
  ComposeConsoleText(LayOutConsole(set_.GetDrawn(), {.columns = 8, .rows = 7}),
                     nullptr, {.columns = 8, .rows = 7}, picture);
  const TextCell* const cells = picture.cells.data();
  ComposeConsoleText(LayOutConsole(set_.GetDrawn(), {.columns = 7, .rows = 8}),
                     nullptr, {.columns = 7, .rows = 8}, picture);
  EXPECT_EQ(picture.cells.data(), cells);
  EXPECT_THAT(GetRows(picture), Each(std::string(7, '.')));
}

TEST_F(ComposeConsoleTextTest, HiddenFloatingViewRedrawsTheViewsBelowIt) {
  set_.SetShown(&machine_, true);
  set_.SetShown(&error_, true);
  const TextContent with_error = Compose({.columns = 6, .rows = 5});
  set_.SetShown(&error_, false);
  const TextContent without_error = Compose({.columns = 6, .rows = 5});
  EXPECT_THAT(GetRows(without_error), Each(std::string(6, '.')));

  // Only the rows the error and its border covered are drawn.
  EXPECT_EQ(DrawConsoleText(without_error, &with_error),
            absl::StrCat(kHideCursor, Csi("2;1H"), "......", Csi("3;1H"),
                         "......", Csi("4;1H"), "......", kHideCursor));
}

}  // namespace
}  // namespace oz3
