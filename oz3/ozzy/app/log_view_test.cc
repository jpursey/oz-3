// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/log_view.h"

#include <string>

#include "absl/strings/str_cat.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_testing.h"

namespace oz3 {
namespace {

using ::testing::ElementsAre;

// Returns the lines "a", "b", ... with `count` letters, as one text.
std::string Letters(int count) {
  std::string text;
  for (int i = 0; i < count; ++i) {
    absl::StrAppend(&text, std::string(1, static_cast<char>('a' + i)), "\n");
  }
  return text;
}

TEST(LogViewTest, Properties) {
  LogView log;
  EXPECT_EQ(log.GetName(), "log");
  EXPECT_EQ(log.GetBorder(), ViewBorder::kNone);
  EXPECT_FALSE(log.IsModal());
}

TEST(LogViewTest, PreferredSizeIsAThirdAtLeastThreeRows) {
  LogView log;
  EXPECT_EQ(log.GetPreferredTextSize({.columns = 80, .rows = 30}),
            (TextSize{.columns = 80, .rows = 10}));
  EXPECT_EQ(log.GetPreferredTextSize({.columns = 80, .rows = 32}),
            (TextSize{.columns = 80, .rows = 10}));
  EXPECT_EQ(log.GetPreferredTextSize({.columns = 40, .rows = 6}),
            (TextSize{.columns = 40, .rows = 3}));
  EXPECT_EQ(log.GetPreferredTextSize({.columns = 40, .rows = 2}),
            (TextSize{.columns = 40, .rows = 2}));
}

TEST(LogViewTest, EmptyLog) {
  LogView log;
  EXPECT_THAT(GetRows(log.GetText({.columns = 3, .rows = 2})),
              ElementsAre("   ", "   "));
  EXPECT_THAT(GetRows(log.GetText({.columns = 0, .rows = 0})), ElementsAre());
}

TEST(LogViewTest, NewestLinesAtBottom) {
  LogView log;
  log.AddLines("one\ntwo");
  EXPECT_THAT(GetRows(log.GetText({.columns = 5, .rows = 3})),
              ElementsAre("     ", "one  ", "two  "));
  log.AddLines("three\n");
  log.AddLines("");
  EXPECT_THAT(GetRows(log.GetText({.columns = 5, .rows = 3})),
              ElementsAre("two  ", "three", "     "));
  EXPECT_THAT(GetRows(log.GetText({.columns = 4, .rows = 5})),
              ElementsAre("one ", "two ", "thre", "e   ", "    "));
}

TEST(LogViewTest, LinesWrapAtWidth) {
  LogView log;
  log.AddLines("abcdefg\nhi");
  EXPECT_THAT(GetRows(log.GetText({.columns = 3, .rows = 4})),
              ElementsAre("abc", "def", "g  ", "hi "));
  EXPECT_THAT(GetRows(log.GetText({.columns = 4, .rows = 4})),
              ElementsAre("    ", "abcd", "efg ", "hi  "));
  EXPECT_THAT(GetRows(log.GetText({.columns = 3, .rows = 2})),
              ElementsAre("g  ", "hi "));
  EXPECT_THAT(GetRows(log.GetText({.columns = 1, .rows = 3})),
              ElementsAre("g", "h", "i"));
}

TEST(LogViewTest, WrapsByCodePoint) {
  LogView log;
  log.AddLines(Utf8(U"\u00E9\u00E8\u2500x"));
  EXPECT_THAT(GetRows(log.GetText({.columns = 2, .rows = 2})),
              ElementsAre(Utf8(U"\u00E9\u00E8"), Utf8(U"\u2500x")));
}

TEST(LogViewTest, KeepsLastLines) {
  LogView log;
  for (int i = 0; i < LogView::kMaxLines + 5; ++i) {
    log.AddLines(absl::StrCat("line ", i));
  }
  const TextSize size = {.columns = 9, .rows = 2};
  EXPECT_THAT(GetRows(log.GetText(size)),
              ElementsAre("line 1003", "line 1004"));
  EXPECT_TRUE(log.HandleKey(kKeyHome));
  EXPECT_THAT(GetRows(log.GetText(size)),
              ElementsAre("line 5   ", "line 6   "));
}

TEST(LogViewTest, ScrollKeys) {
  LogView log;
  ViewInSet in_set(&log);
  log.AddLines(Letters(10));
  const TextSize size = {.columns = 1, .rows = 3};
  EXPECT_THAT(GetRows(log.GetText(size)), ElementsAre("h", "i", "j"));
  in_set.Changed();

  EXPECT_TRUE(log.HandleKey(kKeyUp));
  EXPECT_TRUE(in_set.Changed());
  EXPECT_THAT(GetRows(log.GetText(size)), ElementsAre("g", "h", "i"));

  // A page is the rows shown, less one.
  EXPECT_TRUE(log.HandleKey(kKeyPageUp));
  EXPECT_THAT(GetRows(log.GetText(size)), ElementsAre("e", "f", "g"));

  EXPECT_TRUE(log.HandleKey(kKeyHome));
  EXPECT_THAT(GetRows(log.GetText(size)), ElementsAre("a", "b", "c"));
  in_set.Changed();
  EXPECT_TRUE(log.HandleKey(kKeyUp));
  EXPECT_TRUE(log.HandleKey(kKeyPageUp));
  EXPECT_FALSE(in_set.Changed());

  EXPECT_TRUE(log.HandleKey(kKeyDown));
  EXPECT_THAT(GetRows(log.GetText(size)), ElementsAre("b", "c", "d"));
  EXPECT_TRUE(log.HandleKey(kKeyPageDown));
  EXPECT_THAT(GetRows(log.GetText(size)), ElementsAre("d", "e", "f"));

  EXPECT_TRUE(log.HandleKey(kKeyEnd));
  EXPECT_THAT(GetRows(log.GetText(size)), ElementsAre("h", "i", "j"));
  in_set.Changed();
  EXPECT_TRUE(log.HandleKey(kKeyDown));
  EXPECT_TRUE(log.HandleKey(kKeyPageDown));
  EXPECT_TRUE(log.HandleKey(kKeyEnd));
  EXPECT_FALSE(in_set.Changed());
}

TEST(LogViewTest, OtherKeysAreNotTaken) {
  LogView log;
  log.AddLines(Letters(10));
  log.GetText({.columns = 1, .rows = 3});
  EXPECT_FALSE(log.HandleKey('a'));
  EXPECT_FALSE(log.HandleKey(kKeyEnter));
  EXPECT_FALSE(log.HandleKey(kKeyF1));
  EXPECT_FALSE(log.HandleKey(kKeyLeft));

  // A scroll key with a modifier is another key, as in the other views.
  ViewInSet in_set(&log);
  in_set.Changed();
  EXPECT_FALSE(log.HandleKey(kKeyUp | kKeyShift));
  EXPECT_FALSE(log.HandleKey(kKeyPageUp | kKeyCtrl));
  EXPECT_FALSE(log.HandleKey(kKeyHome | kKeyAlt));
  EXPECT_FALSE(in_set.Changed());
}

TEST(LogViewTest, AddedLineScrollsToBottom) {
  LogView log;
  ViewInSet in_set(&log);
  log.AddLines(Letters(10));
  const TextSize size = {.columns = 1, .rows = 3};
  log.GetText(size);
  log.HandleKey(kKeyPageUp);
  EXPECT_THAT(GetRows(log.GetText(size)), ElementsAre("f", "g", "h"));
  in_set.Changed();
  log.AddLines("k");
  EXPECT_TRUE(in_set.Changed());
  EXPECT_THAT(GetRows(log.GetText(size)), ElementsAre("i", "j", "k"));
}

TEST(LogViewTest, ScrollIsKeptInLinesAcrossResize) {
  LogView log;
  log.AddLines(Letters(10));
  log.GetText({.columns = 1, .rows = 3});
  log.HandleKey(kKeyUp);
  log.HandleKey(kKeyUp);
  EXPECT_THAT(GetRows(log.GetText({.columns = 1, .rows = 5})),
              ElementsAre("d", "e", "f", "g", "h"));

  // Scrolled back further than a larger view can be, the view stays full.
  log.HandleKey(kKeyHome);
  EXPECT_THAT(GetRows(log.GetText({.columns = 1, .rows = 5})),
              ElementsAre("a", "b", "c", "d", "e"));
  EXPECT_THAT(GetRows(log.GetText({.columns = 1, .rows = 8})),
              ElementsAre("a", "b", "c", "d", "e", "f", "g", "h"));
  EXPECT_THAT(
      GetRows(log.GetText({.columns = 1, .rows = 12})),
      ElementsAre(" ", " ", "a", "b", "c", "d", "e", "f", "g", "h", "i", "j"));
}

TEST(LogViewTest, ScrollsWrappedLinesByLine) {
  LogView log;
  log.AddLines("abcd\nef\nghij");
  const TextSize size = {.columns = 2, .rows = 3};
  EXPECT_THAT(GetRows(log.GetText(size)), ElementsAre("ef", "gh", "ij"));
  log.HandleKey(kKeyUp);
  EXPECT_THAT(GetRows(log.GetText(size)), ElementsAre("ab", "cd", "ef"));
  log.HandleKey(kKeyUp);
  EXPECT_THAT(GetRows(log.GetText(size)), ElementsAre("ab", "cd", "ef"));
}

TEST(LogViewTest, NoCursor) {
  LogView log;
  log.AddLines("text");
  EXPECT_EQ(log.GetText({.columns = 5, .rows = 2}).cursor_mode,
            TextCursorMode::kNone);
}

}  // namespace
}  // namespace oz3
