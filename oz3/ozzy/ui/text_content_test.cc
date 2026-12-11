// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/ui/text_content.h"

#include <cstdint>
#include <string>

#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/devices/screen/screen.h"
#include "oz3/ozzy/ui/view_testing.h"

namespace oz3 {
namespace {

using ::testing::ElementsAre;
using ::testing::IsEmpty;

//==============================================================================
// Writing text content
//==============================================================================

TEST(TextContentTest, AttributesAreScreenCellHighByte) {
  EXPECT_EQ(kTextInverse << 8, kScreenInverse);
  EXPECT_EQ(kTextFaint << 8, kScreenHalfIntensity);
  EXPECT_EQ(kTextBlink << 8, kScreenBlink);
  EXPECT_EQ(kTextUnderline << 8, kScreenLineBottom);
  EXPECT_EQ(kTextOverline << 8, kScreenLineTop);
}

TEST(TextContentTest, ResetTextContent) {
  TextContent content;
  ResetTextContent(content, {.columns = 3, .rows = 2});
  EXPECT_EQ(content.size, (TextSize{.columns = 3, .rows = 2}));
  EXPECT_THAT(GetRows(content), ElementsAre("   ", "   "));
  EXPECT_EQ(content.cells.size(), 6);
  for (const TextCell& cell : content.cells) {
    EXPECT_EQ(cell, (TextCell{.code_point = U' ', .attributes = 0}));
  }
  EXPECT_EQ(content.cursor_mode, TextCursorMode::kNone);
  EXPECT_EQ(content.cursor, TextPosition());

  // Resetting written content clears it, and its cursor, reusing its storage.
  WriteText(content, {}, "abc", kTextInverse);
  content.cursor_mode = TextCursorMode::kCustom;
  content.cursor = TextPosition{.column = 1, .row = 1};
  content.cursor_style = ScreenCursorStyle::kLeftEdge;
  content.cursor_blinks = false;
  const TextCell* cells = content.cells.data();
  ResetTextContent(content, {.columns = 2, .rows = 2});
  EXPECT_EQ(content.cells.data(), cells);
  EXPECT_EQ(content, MakeContent({.columns = 2, .rows = 2}));
  EXPECT_EQ(content.cursor_mode, TextCursorMode::kNone);
  EXPECT_EQ(content.cursor, TextPosition());
  EXPECT_EQ(content.cursor_style, ScreenCursorStyle::kBlock);
  EXPECT_TRUE(content.cursor_blinks);

  ResetTextContent(content, {});
  EXPECT_THAT(content.cells, IsEmpty());
}

TEST(TextContentTest, GetTextCellCount) {
  EXPECT_EQ(GetTextCellCount(""), 0);
  EXPECT_EQ(GetTextCellCount("abc"), 3);
  EXPECT_EQ(GetTextCellCount(Utf8(U"a\u00E9\u2500\U0001F600")), 4);
  EXPECT_EQ(GetTextCellCount("a\xFF\xFE"
                             "b"),
            4);
}

TEST(TextContentTest, GetTextCells) {
  EXPECT_EQ(GetTextCells("", 2), "");
  EXPECT_EQ(GetTextCells("abc", 0), "");
  EXPECT_EQ(GetTextCells("abc", 2), "ab");
  EXPECT_EQ(GetTextCells("abc", 5), "abc");
  const std::string text = Utf8(U"\u00E9\u2500\U0001F600x");
  EXPECT_EQ(GetTextCells(text, 1), Utf8(U"\u00E9"));
  EXPECT_EQ(GetTextCells(text, 3), Utf8(U"\u00E9\u2500\U0001F600"));
  EXPECT_EQ(GetTextCells("\xFF\xFE"
                         "b",
                         2),
            "\xFF\xFE");
}

TEST(TextContentTest, ExpandTabs) {
  EXPECT_EQ(ExpandTabs("", 4), "");
  EXPECT_EQ(ExpandTabs("abc", 4), "abc");
  EXPECT_EQ(ExpandTabs("\t", 4), "    ");
  EXPECT_EQ(ExpandTabs("a\tb\t\tc", 4), "a   b       c");
  EXPECT_EQ(ExpandTabs("abcd\te", 4), "abcd    e");
  EXPECT_EQ(ExpandTabs("ab\tc", 3), "ab c");

  // Tab stops count cells, not bytes.
  EXPECT_EQ(ExpandTabs(Utf8(U"\u00E9\tx"), 4), Utf8(U"\u00E9   x"));
}

TEST(TextContentTest, WriteText) {
  TextContent content = MakeContent({.columns = 6, .rows = 2});
  WriteText(content, {.column = 1, .row = 1}, "abc", kTextInverse);
  EXPECT_THAT(GetRows(content), ElementsAre("      ", " abc  "));
  EXPECT_THAT(GetRowAttributes(content, 1),
              ElementsAre(0, kTextInverse, kTextInverse, kTextInverse, 0, 0));
}

TEST(TextContentTest, WriteTextCutAtEachEdge) {
  TextContent content = MakeContent({.columns = 4, .rows = 2});
  WriteText(content, {.column = 2, .row = 0}, "abcd");
  WriteText(content, {.column = -2, .row = 1}, "wxyz");
  WriteText(content, {.column = 0, .row = -1}, "above");
  WriteText(content, {.column = 0, .row = 2}, "below");
  WriteText(content, {.column = 4, .row = 0}, "right");
  WriteText(content, {.column = -5, .row = 0}, "left");
  EXPECT_THAT(GetRows(content), ElementsAre("  ab", "yz  "));
}

TEST(TextContentTest, WriteTextCodePointPerCell) {
  TextContent content = MakeContent({.columns = 5, .rows = 1});

  // A 2, 3, and 4 byte UTF-8 code point (e acute, a box line, and an emoji),
  // then one cut off at the right edge.
  WriteText(content, {.column = 1, .row = 0},
            Utf8(U"\u00E9\u2500\U0001F600ab"));
  ASSERT_EQ(content.cells.size(), 5);
  EXPECT_EQ(content.cells[0].code_point, U' ');
  EXPECT_EQ(content.cells[1].code_point, U'\u00E9');
  EXPECT_EQ(content.cells[2].code_point, U'\u2500');
  EXPECT_EQ(content.cells[3].code_point, U'\U0001F600');
  EXPECT_EQ(content.cells[4].code_point, U'a');

  // Cut off at the left edge, a code point at a time.
  WriteText(content, {.column = -2, .row = 0}, Utf8(U"\u00E9\u2500\U0001F600"));
  EXPECT_EQ(GetRowText(content, 0), Utf8(U"\U0001F600\u00E9\u2500\U0001F600a"));
}

TEST(TextContentTest, WriteTextInvalidUtf8) {
  TextContent content = MakeContent({.columns = 4, .rows = 1});
  WriteText(content, {}, "a\xFF\xC3z");
  EXPECT_EQ(GetRowText(content, 0), Utf8(U"a\uFFFD\uFFFDz"));
}

TEST(TextContentTest, WriteCenteredText) {
  TextContent content = MakeContent({.columns = 6, .rows = 4});

  // Even and odd space left over: any odd cell is on the right.
  WriteCenteredText(content, 0, "ab");
  WriteCenteredText(content, 1, "abc", kTextFaint);
  WriteCenteredText(content, 2, Utf8(U"\u00E9\u2500\U0001F600"));
  EXPECT_THAT(GetRows(content),
              ElementsAre("  ab  ", " abc  ",
                          Utf8(U" \u00E9\u2500\U0001F600  "), "      "));
  EXPECT_THAT(GetRowAttributes(content, 1),
              ElementsAre(0, kTextFaint, kTextFaint, kTextFaint, 0, 0));

  // Wider than the content shows its middle.
  content = MakeContent({.columns = 4, .rows = 2});
  WriteCenteredText(content, 0, "abcdef");
  WriteCenteredText(content, 1, "abcdefg");
  EXPECT_THAT(GetRows(content), ElementsAre("bcde", "bcde"));

  // A row outside the content writes nothing.
  WriteCenteredText(content, 2, "x");
  WriteCenteredText(content, -1, "x");
  EXPECT_THAT(GetRows(content), ElementsAre("bcde", "bcde"));
}

TEST(TextContentTest, SetTextAttributes) {
  TextContent content = MakeContent({.columns = 3, .rows = 3});
  WriteText(content, {.column = 0, .row = 1}, "abc", kTextFaint);
  SetTextAttributes(content, 1, kTextInverse | kTextUnderline);
  SetTextAttributes(content, 3, kTextInverse);
  SetTextAttributes(content, -1, kTextInverse);
  EXPECT_THAT(GetRows(content), ElementsAre("   ", "abc", "   "));
  EXPECT_THAT(GetRowAttributes(content, 0), ElementsAre(0, 0, 0));
  const uint8_t set = kTextInverse | kTextUnderline;
  EXPECT_THAT(GetRowAttributes(content, 1), ElementsAre(set, set, set));
  EXPECT_THAT(GetRowAttributes(content, 2), ElementsAre(0, 0, 0));
}

TEST(TextContentTest, WriteTextFrameNormal) {
  TextContent content = MakeContent({.columns = 5, .rows = 4});
  WriteText(content, {.column = 0, .row = 0}, "xxxxx", kTextInverse);
  WriteTextFrame(content, {.column = 1, .row = 1}, {.columns = 2, .rows = 2},
                 ViewBorder::kNormal);
  EXPECT_THAT(GetRows(content),
              ElementsAre(Utf8(U"\u250C\u2500\u2500\u2510x"),
                          Utf8(U"\u2502  \u2502 "), Utf8(U"\u2502  \u2502 "),
                          Utf8(U"\u2514\u2500\u2500\u2518 ")));

  // The frame's cells have no attributes.
  EXPECT_THAT(GetRowAttributes(content, 0),
              ElementsAre(0, 0, 0, 0, kTextInverse));
}

TEST(TextContentTest, WriteTextFrameBold) {
  TextContent content = MakeContent({.columns = 5, .rows = 3});
  WriteTextFrame(content, {.column = 1, .row = 1}, {.columns = 3, .rows = 1},
                 ViewBorder::kBold);
  EXPECT_THAT(GetRows(content),
              ElementsAre(Utf8(U"\u2554\u2550\u2550\u2550\u2557"),
                          Utf8(U"\u2551   \u2551"),
                          Utf8(U"\u255A\u2550\u2550\u2550\u255D")));
}

TEST(TextContentTest, WriteTextFrameNone) {
  TextContent content = MakeContent({.columns = 4, .rows = 3});
  WriteTextFrame(content, {.column = 1, .row = 1}, {.columns = 2, .rows = 1},
                 ViewBorder::kNone);
  EXPECT_EQ(content, MakeContent({.columns = 4, .rows = 3}));
}

TEST(TextContentTest, WriteTextFrameCutAtEdges) {
  // An area that is the whole content has its frame wholly outside it.
  TextContent content = MakeContent({.columns = 3, .rows = 2});
  WriteTextFrame(content, {}, content.size, ViewBorder::kNormal);
  EXPECT_EQ(content, MakeContent({.columns = 3, .rows = 2}));

  // An area at the top left shows only its bottom and right edges.
  content = MakeContent({.columns = 4, .rows = 3});
  WriteTextFrame(content, {}, {.columns = 2, .rows = 1}, ViewBorder::kBold);
  EXPECT_THAT(
      GetRows(content),
      ElementsAre(Utf8(U"  \u2551 "), Utf8(U"\u2550\u2550\u255D "), "    "));

  // An area past the bottom right shows only its top and left edges.
  content = MakeContent({.columns = 4, .rows = 3});
  WriteTextFrame(content, {.column = 2, .row = 2}, {.columns = 3, .rows = 2},
                 ViewBorder::kNormal);
  EXPECT_THAT(
      GetRows(content),
      ElementsAre("    ", Utf8(U" \u250C\u2500\u2500"), Utf8(U" \u2502  ")));
}

}  // namespace
}  // namespace oz3
