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

// Returns the text of each row of `picture`, with each box character as an
// ASCII stand-in: '-' and '|' for single lines, '=' and 'H' for double lines,
// and '+' and '#' for single and double corners and junctions. Tests check the
// exact character of a corner or junction where it matters.
std::vector<std::string> GetArt(const TextContent& picture) {
  std::vector<std::string> rows;
  for (int row = 0; row < picture.size.rows; ++row) {
    std::string text;
    for (int column = 0; column < picture.size.columns; ++column) {
      const char32_t code_point =
          picture.cells[row * picture.size.columns + column].code_point;
      if (code_point == U'\u2500') {
        text += '-';
      } else if (code_point == U'\u2502') {
        text += '|';
      } else if (code_point == U'\u2550') {
        text += '=';
      } else if (code_point == U'\u2551') {
        text += 'H';
      } else if (code_point >= U'\u250C' && code_point <= U'\u253C') {
        text += '+';
      } else if (code_point >= U'\u2552' && code_point <= U'\u256C') {
        text += '#';
      } else {
        gb::AppendUtf8(&text, code_point);
      }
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
// can be the focused view's. The tool views are hidden at first, so the
// machine has the whole console, unframed.
class ComposeConsoleTextTest : public ::testing::Test {
 protected:
  ComposeConsoleTextTest() {
    log_.SetFill(U'l');
    log_.SetPreferredSize(TextSize{.columns = 100, .rows = 1});
    error_.SetFill(U'e', kTextInverse);
    error_.SetPreferredSize(TextSize{.columns = 2, .rows = 1});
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
    TextContent picture;
    ComposeConsoleText(LayOutConsole(set_, size), set_.GetKeyFocus(), size,
                       picture);
    return picture;
  }

  FakeView machine_{"machine"};
  FakeView log_{"log"};
  FakeView error_{"error", ViewBorder::kBold, ViewInput::kModal};
  ViewSet set_;
  ViewRegistration machine_registration_ =
      set_.Add(&machine_, {.area = ViewArea::kMain});
  ViewRegistration log_registration_ =
      set_.Add(&log_, {.area = ViewArea::kBottom, .tab = "Log"});
  ViewRegistration error_registration_ =
      set_.Add(&error_, {.area = ViewArea::kFloating});
};

TEST_F(ComposeConsoleTextTest, FramesThenViewsBottomUp) {
  set_.SetToolViewsShown(true);
  set_.SetShown(&machine_, true);
  set_.SetShown(&log_, true);
  set_.SetShown(&error_, true);
  const TextContent picture = Compose({.columns = 8, .rows = 8});
  EXPECT_THAT(GetArt(picture),
              ElementsAre("+------+", "|......|", "|.#==#.|", "|.HeeH.|",
                          "|.#==#.|", "+ Log -+", "|llllll|", "+------+"));
  EXPECT_EQ(picture.cells[0].code_point, U'\u250C');
  EXPECT_EQ(picture.cells[5 * 8].code_point, U'\u251C');
  EXPECT_EQ(picture.cells[5 * 8 + 7].code_point, U'\u2524');
  EXPECT_EQ(picture.cells[7 * 8 + 7].code_point, U'\u2518');
  EXPECT_EQ(picture.cells[2 * 8 + 2].code_point, U'\u2554');

  // A view's attributes are its own, and a frame and its title have none.
  EXPECT_EQ(picture.cells[3 * 8 + 3].attributes, kTextInverse);
  EXPECT_EQ(picture.cells[3 * 8 + 2].attributes, 0);
  EXPECT_EQ(picture.cells[0].attributes, 0);
  EXPECT_EQ(picture.cells[5 * 8 + 2].attributes, 0);
}

TEST_F(ComposeConsoleTextTest, CursorIsTheInputViews) {
  machine_.SetCursor(TextPosition{.column = 1, .row = 2});
  log_.SetCursor(TextPosition{.column = 3, .row = 0});
  set_.SetToolViewsShown(true);
  set_.SetShown(&machine_, true);
  set_.SetShown(&log_, true);
  set_.SetFocus(&log_);
  EXPECT_EQ(ComposeFocusCursor({.columns = 8, .rows = 8}),
            (TextPosition{.column = 4, .row = 6}));
  set_.SetFocus(&machine_);
  EXPECT_EQ(ComposeFocusCursor({.columns = 8, .rows = 8}),
            (TextPosition{.column = 2, .row = 3}));

  // A modal view without a cursor takes the keys, so none is shown.
  set_.SetShown(&error_, true);
  EXPECT_EQ(ComposeFocusCursor({.columns = 8, .rows = 8}), std::nullopt);
}

TEST_F(ComposeConsoleTextTest, CursorCoveredByALaterViewIsHidden) {
  // The machine's cursor is in the middle, where a floating view that isn't
  // modal covers it.
  FakeView watch("watch", ViewBorder::kNormal);
  watch.SetPreferredSize(TextSize{.columns = 2, .rows = 1});
  const ViewRegistration watch_registration =
      set_.Add(&watch, {.area = ViewArea::kFloating});
  machine_.SetCursor(TextPosition{.column = 2, .row = 2});
  set_.SetToolViewsShown(true);
  set_.SetShown(&machine_, true);
  set_.SetFocus(&machine_);
  EXPECT_EQ(ComposeFocusCursor({.columns = 8, .rows = 7}),
            (TextPosition{.column = 3, .row = 3}));
  set_.SetShown(&watch, true);
  EXPECT_EQ(ComposeFocusCursor({.columns = 8, .rows = 7}), std::nullopt);

  // Its border covers the cell too.
  machine_.SetCursor(TextPosition{.column = 1, .row = 1});
  EXPECT_EQ(ComposeFocusCursor({.columns = 8, .rows = 7}), std::nullopt);
  machine_.SetCursor(TextPosition{.column = 0, .row = 0});
  EXPECT_EQ(ComposeFocusCursor({.columns = 8, .rows = 7}),
            (TextPosition{.column = 1, .row = 1}));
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
  set_.SetToolViewsShown(true);
  set_.SetShown(&machine_, true);
  set_.SetShown(&log_, true);
  set_.SetFocus(&log_);
  for (const Case& test_case : kCases) {
    SCOPED_TRACE(static_cast<int>(test_case.style));
    machine_.SetFill(U'.', test_case.fill_attributes);
    machine_.SetCursor(TextPosition{.column = 1, .row = 2},
                       TextCursorMode::kCustom, test_case.style);
    const TextContent picture = Compose({.columns = 8, .rows = 8});
    EXPECT_EQ(picture.cells[3 * 8 + 2].attributes, test_case.attributes);
    EXPECT_EQ(picture.cells[3 * 8 + 3].attributes, test_case.fill_attributes);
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
  ComposeConsoleText(LayOutConsole(set_, {.columns = 8, .rows = 7}), nullptr,
                     {.columns = 8, .rows = 7}, picture);
  const TextCell* const cells = picture.cells.data();
  ComposeConsoleText(LayOutConsole(set_, {.columns = 7, .rows = 8}), nullptr,
                     {.columns = 7, .rows = 8}, picture);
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

//==============================================================================
// Composing frames
//==============================================================================

// A main view and a view in each of the left, right, and bottom, each filled
// with its first letter, in a console of 14 by 8. The left and right are 3
// columns wide, and the bottom 1 row tall.
class ComposeConsoleFramesTest : public ::testing::Test {
 protected:
  ComposeConsoleFramesTest() {
    main_.SetFill(U'm');
    left_.SetFill(U'l');
    left_.SetPreferredSize(TextSize{.columns = 3, .rows = 100});
    right_.SetFill(U'r');
    right_.SetPreferredSize(TextSize{.columns = 3, .rows = 100});
    bottom_.SetFill(U'b');
    bottom_.SetPreferredSize(TextSize{.columns = 100, .rows = 1});
    set_.SetToolViewsShown(true);
  }

  // Returns the console's picture with the shown views.
  TextContent Compose() {
    TextContent picture;
    ComposeConsoleText(LayOutConsole(set_, kSize), set_.GetKeyFocus(), kSize,
                       picture);
    return picture;
  }

  // Returns the code point of `picture`'s cell at `column` and `row`.
  static char32_t GetCodePoint(const TextContent& picture, int column,
                               int row) {
    return picture.cells[row * picture.size.columns + column].code_point;
  }

  // Shows `view` in the set at `placement`.
  ViewRegistration AddShown(FakeView* view, ViewPlacement placement) {
    ViewRegistration registration = set_.Add(view, std::move(placement));
    set_.SetShown(view, true);
    return registration;
  }

  static constexpr ConsoleSize kSize = {.columns = 14, .rows = 8};

  FakeView main_{"main"};
  FakeView left_{"left"};
  FakeView right_{"right"};
  FakeView bottom_{"bottom"};
  ViewSet set_;
  ViewRegistration main_registration_ =
      AddShown(&main_, {.area = ViewArea::kMain});
  ViewRegistration left_registration_ =
      AddShown(&left_, {.area = ViewArea::kLeft, .tab = "L"});
  ViewRegistration right_registration_ =
      AddShown(&right_, {.area = ViewArea::kRight, .tab = "R"});
  ViewRegistration bottom_registration_ =
      AddShown(&bottom_, {.area = ViewArea::kBottom, .tab = "B"});
};

TEST_F(ComposeConsoleFramesTest, Full) {
  // Areas side by side share their lines, which join where they meet, and
  // the bottom's title covers a junction.
  const TextContent picture = Compose();
  EXPECT_THAT(GetArt(picture),
              ElementsAre("+ L +----+ R +", "|lll|mmmm|rrr|", "|lll|mmmm|rrr|",
                          "|lll|mmmm|rrr|", "|lll|mmmm|rrr|", "+ B +----+---+",
                          "|bbbbbbbbbbbb|", "+------------+"));
  EXPECT_EQ(GetCodePoint(picture, 4, 0), U'\u252C');
  EXPECT_EQ(GetCodePoint(picture, 4, 5), U'\u2534');
  EXPECT_EQ(GetCodePoint(picture, 0, 5), U'\u251C');
  EXPECT_EQ(GetCodePoint(picture, 13, 5), U'\u2524');
}

TEST_F(ComposeConsoleFramesTest, Between) {
  set_.SetBottomLayout(ViewBottomLayout::kBetween);
  const TextContent picture = Compose();
  EXPECT_THAT(GetArt(picture),
              ElementsAre("+ L +----+ R +", "|lll|mmmm|rrr|", "|lll|mmmm|rrr|",
                          "|lll|mmmm|rrr|", "|lll|mmmm|rrr|", "|lll+ B -+rrr|",
                          "|lll|bbbb|rrr|", "+---+----+---+"));
  EXPECT_EQ(GetCodePoint(picture, 4, 5), U'\u251C');
  EXPECT_EQ(GetCodePoint(picture, 9, 5), U'\u2524');
  EXPECT_EQ(GetCodePoint(picture, 4, 7), U'\u2534');
}

TEST_F(ComposeConsoleFramesTest, HiddenAreas) {
  set_.SetAreaShown(ViewArea::kLeft, false);
  set_.SetAreaShown(ViewArea::kBottom, false);
  EXPECT_THAT(GetArt(Compose()),
              ElementsAre("+--------+ R +", "|mmmmmmmm|rrr|", "|mmmmmmmm|rrr|",
                          "|mmmmmmmm|rrr|", "|mmmmmmmm|rrr|", "|mmmmmmmm|rrr|",
                          "|mmmmmmmm|rrr|", "+--------+---+"));
}

TEST_F(ComposeConsoleFramesTest, FocusedFrameIsADoubleBox) {
  // The focused area's frame is a whole double box, the lines it shares
  // included, and the single lines that reach it stop short of it.
  set_.SetFocus(&main_);
  TextContent picture = Compose();
  EXPECT_THAT(GetArt(picture),
              ElementsAre("+ L #====# R +", "|lllHmmmmHrrr|", "|lllHmmmmHrrr|",
                          "|lllHmmmmHrrr|", "|lllHmmmmHrrr|", "+ B #====#---+",
                          "|bbbbbbbbbbbb|", "+------------+"));
  EXPECT_EQ(GetCodePoint(picture, 4, 0), U'\u2554');
  EXPECT_EQ(GetCodePoint(picture, 9, 0), U'\u2557');
  EXPECT_EQ(GetCodePoint(picture, 4, 5), U'\u255A');
  EXPECT_EQ(GetCodePoint(picture, 9, 5), U'\u255D');
  EXPECT_EQ(GetCodePoint(picture, 10, 5), U'\u2500');

  set_.SetFocus(&left_);
  picture = Compose();
  EXPECT_THAT(GetArt(picture),
              ElementsAre("# L #----+ R +", "HlllHmmmm|rrr|", "HlllHmmmm|rrr|",
                          "HlllHmmmm|rrr|", "HlllHmmmm|rrr|", "# B #----+---+",
                          "|bbbbbbbbbbbb|", "+------------+"));
  EXPECT_EQ(GetCodePoint(picture, 4, 0), U'\u2557');
  EXPECT_EQ(GetCodePoint(picture, 5, 0), U'\u2500');
  EXPECT_EQ(GetCodePoint(picture, 0, 5), U'\u255A');
  EXPECT_EQ(GetCodePoint(picture, 0, 6), U'\u2502');

  set_.SetFocus(&bottom_);
  picture = Compose();
  EXPECT_THAT(GetArt(picture),
              ElementsAre("+ L +----+ R +", "|lll|mmmm|rrr|", "|lll|mmmm|rrr|",
                          "|lll|mmmm|rrr|", "|lll|mmmm|rrr|", "# B =========#",
                          "HbbbbbbbbbbbbH", "#============#"));
  EXPECT_EQ(GetCodePoint(picture, 0, 5), U'\u2554');
  EXPECT_EQ(GetCodePoint(picture, 4, 4), U'\u2502');
}

TEST_F(ComposeConsoleFramesTest, Tabs) {
  // With several tabs, the selected tab's name is inverse, and the others
  // aren't.
  FakeView memory("memory");
  memory.SetFill(U'n');
  memory.SetPreferredSize(TextSize{.columns = 100, .rows = 1});
  const ViewRegistration registration =
      AddShown(&memory, {.area = ViewArea::kBottom, .tab = "Mem", .order = 1});
  set_.SelectTab(ViewArea::kBottom, "Mem");
  const TextContent picture = Compose();
  EXPECT_THAT(GetArt(picture),
              ElementsAre("+ L +----+ R +", "|lll|mmmm|rrr|", "|lll|mmmm|rrr|",
                          "|lll|mmmm|rrr|", "|lll|mmmm|rrr|", "+ B + Mem ---+",
                          "|nnnnnnnnnnnn|", "+------------+"));
  for (int column = 1; column < 4; ++column) {
    EXPECT_EQ(picture.cells[5 * 14 + column].attributes, 0);
  }
  for (int column = 5; column < 10; ++column) {
    EXPECT_EQ(picture.cells[5 * 14 + column].attributes, kTextInverse);
  }
  EXPECT_EQ(picture.cells[5 * 14 + 10].attributes, 0);

  // A title is plain.
  EXPECT_EQ(picture.cells[1].attributes, 0);
}

TEST_F(ComposeConsoleFramesTest, TabsCutAtTheCorner) {
  FakeView other("other");
  const ViewRegistration registration =
      AddShown(&other, {.area = ViewArea::kRight, .tab = "Other", .order = 1});
  set_.SetPlacement(&right_, {.area = ViewArea::kRight, .tab = "Registers"});
  const TextContent picture = Compose();
  EXPECT_EQ(GetArt(picture)[0], "+ L +----+ Re+");
}

TEST_F(ComposeConsoleFramesTest, Splits) {
  // The lines between views stacked in the right, and side by side in the
  // bottom, join a single frame. The double box is around the focused view
  // only, the line below it included.
  FakeView right_2("right 2");
  right_2.SetFill(U's');
  right_2.SetPreferredSize(TextSize{.columns = 3, .rows = 100});
  FakeView bottom_2("bottom 2");
  bottom_2.SetFill(U'c');
  bottom_2.SetPreferredSize(TextSize{.columns = 100, .rows = 1});
  const ViewRegistration right_registration =
      AddShown(&right_2, {.area = ViewArea::kRight, .tab = "R", .order = 1});
  const ViewRegistration bottom_registration =
      AddShown(&bottom_2, {.area = ViewArea::kBottom, .tab = "B", .order = 1});
  set_.SetFocus(&right_);
  TextContent picture = Compose();
  EXPECT_THAT(GetArt(picture),
              ElementsAre("+ L +----# R #", "|lll|mmmmHrrrH", "|lll|mmmmHrrrH",
                          "|lll|mmmm#===#", "|lll|mmmm|sss|", "+ B +--+-+---+",
                          "|bbbbbb|ccccc|", "+------+-----+"));
  EXPECT_EQ(GetCodePoint(picture, 9, 3), U'\u255A');
  EXPECT_EQ(GetCodePoint(picture, 13, 3), U'\u255D');
  EXPECT_EQ(GetCodePoint(picture, 9, 4), U'\u2502');
  EXPECT_EQ(GetCodePoint(picture, 7, 5), U'\u252C');
  EXPECT_EQ(GetCodePoint(picture, 7, 7), U'\u2534');

  // The view below it, with the line above it.
  set_.SetFocus(&right_2);
  picture = Compose();
  EXPECT_THAT(GetArt(picture),
              ElementsAre("+ L +----+ R +", "|lll|mmmm|rrr|", "|lll|mmmm|rrr|",
                          "|lll|mmmm#===#", "|lll|mmmmHsssH", "+ B +--+-#===#",
                          "|bbbbbb|ccccc|", "+------+-----+"));
  EXPECT_EQ(GetCodePoint(picture, 9, 3), U'\u2554');
  EXPECT_EQ(GetCodePoint(picture, 9, 2), U'\u2502');

  // One of the views side by side, with the line beside it.
  set_.SetFocus(&bottom_2);
  picture = Compose();
  EXPECT_THAT(GetArt(picture),
              ElementsAre("+ L +----+ R +", "|lll|mmmm|rrr|", "|lll|mmmm|rrr|",
                          "|lll|mmmm+---+", "|lll|mmmm|sss|", "+ B +--#=====#",
                          "|bbbbbbHcccccH", "+------#=====#"));
}

TEST_F(ComposeConsoleFramesTest, SplitTitles) {
  // A view stacked below another has its title in the line between them, cut
  // at the frame's corner, plain, whichever has focus. A view beside another
  // has no line across to show one.
  FakeView right_2("right 2");
  right_2.SetFill(U's');
  FakeView bottom_2("bottom 2");
  bottom_2.SetFill(U'c');
  bottom_2.SetPreferredSize(TextSize{.columns = 100, .rows = 1});
  const ViewRegistration right_registration = AddShown(
      &right_2,
      {.area = ViewArea::kRight, .tab = "R", .order = 1, .title = "Regs"});
  const ViewRegistration bottom_registration = AddShown(
      &bottom_2,
      {.area = ViewArea::kBottom, .tab = "B", .order = 1, .title = "Two"});
  TextContent picture = Compose();
  EXPECT_THAT(GetArt(picture),
              ElementsAre("+ L +----+ R +", "|lll|mmmm|rrr|", "|lll|mmmm|rrr|",
                          "|lll|mmmm+ Re+", "|lll|mmmm|sss|", "+ B +--+-+---+",
                          "|bbbbbb|ccccc|", "+------+-----+"));
  EXPECT_EQ(picture.cells[3 * 14 + 11].attributes, 0);

  set_.SetFocus(&right_2);
  picture = Compose();
  EXPECT_THAT(GetArt(picture),
              ElementsAre("+ L +----+ R +", "|lll|mmmm|rrr|", "|lll|mmmm|rrr|",
                          "|lll|mmmm# Re#", "|lll|mmmmHsssH", "+ B +--+-#===#",
                          "|bbbbbb|ccccc|", "+------+-----+"));
}

}  // namespace
}  // namespace oz3
