// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/panel_views.h"

#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

#include "absl/strings/str_cat.h"
#include "gb/base/unicode.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/app/view.h"

namespace oz3 {
namespace {

using ::testing::Each;
using ::testing::ElementsAre;
using ::testing::Optional;

//==============================================================================
// Helpers
//==============================================================================

// Returns `text` as UTF-8, so tests can write any code point in ASCII source.
std::string Utf8(std::u32string_view text) { return gb::ToUtf8(text); }

// Returns the text of every row of `content`.
std::vector<std::string> GetRows(const TextContent& content) {
  std::vector<std::string> rows;
  for (int row = 0; row < content.size.rows; ++row) {
    std::string text;
    for (int column = 0; column < content.size.columns; ++column) {
      gb::AppendUtf8(
          &text, content.cells[row * content.size.columns + column].code_point);
    }
    rows.push_back(std::move(text));
  }
  return rows;
}

// Returns the attributes of `row` of `content`.
std::vector<uint8_t> GetRowAttributes(const TextContent& content, int row) {
  std::vector<uint8_t> attributes;
  for (int column = 0; column < content.size.columns; ++column) {
    attributes.push_back(
        content.cells[row * content.size.columns + column].attributes);
  }
  return attributes;
}

// A view in a set, so its changes are stamped.
class ViewInSet {
 public:
  explicit ViewInSet(View* view) : registration_(set_.Add(view)) {}

  // Returns whether the view changed since the last call.
  bool Changed() {
    const int64_t stamp = set_.GetStamp();
    const bool changed = stamp != last_stamp_;
    last_stamp_ = stamp;
    return changed;
  }

 private:
  ViewSet set_;
  ViewRegistration registration_;
  int64_t last_stamp_ = 0;
};

//==============================================================================
// LogView
//==============================================================================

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
  EXPECT_EQ(log.GetPlacement(), ViewPlacement::kBelow);
  EXPECT_EQ(log.GetBorder(), ViewBorder::kNormal);
  EXPECT_FALSE(log.IsModal());
  EXPECT_TRUE(log.TakesKeys());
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

  // Modifiers don't change what the keys do.
  EXPECT_TRUE(log.HandleKey(kKeyUp | kKeyShift));
  EXPECT_THAT(GetRows(log.GetText(size)), ElementsAre("g", "h", "i"));
}

TEST(LogViewTest, OtherKeysAreNotTaken) {
  LogView log;
  log.AddLines(Letters(10));
  log.GetText({.columns = 1, .rows = 3});
  EXPECT_FALSE(log.HandleKey('a'));
  EXPECT_FALSE(log.HandleKey(kKeyEnter));
  EXPECT_FALSE(log.HandleKey(kKeyF1));
  EXPECT_FALSE(log.HandleKey(kKeyLeft));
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
  EXPECT_EQ(log.GetText({.columns = 5, .rows = 2}).cursor, std::nullopt);
}

//==============================================================================
// PromptView
//==============================================================================

TEST(PromptViewTest, Properties) {
  PromptView prompt;
  EXPECT_EQ(prompt.GetName(), "prompt");
  EXPECT_EQ(prompt.GetPlacement(), ViewPlacement::kBelow);
  EXPECT_EQ(prompt.GetBorder(), ViewBorder::kNone);
  EXPECT_FALSE(prompt.IsModal());
  EXPECT_TRUE(prompt.TakesKeys());
  EXPECT_EQ(prompt.GetPreferredTextSize({.columns = 80, .rows = 25}),
            (TextSize{.columns = 80, .rows = 1}));
  EXPECT_EQ(prompt.GetPreferredTextSize({.columns = 80, .rows = 0}),
            (TextSize{.columns = 80, .rows = 0}));
}

TEST(PromptViewTest, HintWhileEmpty) {
  PromptView prompt;
  const int hint_columns = static_cast<int>(PromptView::kHint.size());
  const TextContent& text =
      prompt.GetText({.columns = hint_columns + 4, .rows = 1});
  EXPECT_THAT(GetRows(text),
              ElementsAre(absl::StrCat("> ", PromptView::kHint, "  ")));
  std::vector<uint8_t> attributes(hint_columns + 4, kTextFaint);
  attributes[0] = attributes[1] = 0;
  attributes[hint_columns + 2] = attributes[hint_columns + 3] = 0;
  EXPECT_EQ(GetRowAttributes(text, 0), attributes);
  EXPECT_EQ(text.cursor, (TextPosition{.column = 2, .row = 0}));

  // The hint is cut at the view's width.
  EXPECT_THAT(GetRows(prompt.GetText({.columns = 6, .rows = 1})),
              ElementsAre("> help"));
}

TEST(PromptViewTest, TypedCharacters) {
  PromptView prompt;
  ViewInSet in_set(&prompt);
  EXPECT_TRUE(prompt.HandleKey('a'));
  EXPECT_TRUE(in_set.Changed());
  EXPECT_TRUE(prompt.HandleKey('B' | kKeyShift));
  EXPECT_TRUE(prompt.HandleKey(' '));
  EXPECT_TRUE(prompt.HandleKey('~'));
  EXPECT_TRUE(prompt.HandleKey('@' | kKeyCtrl | kKeyAlt));  // AltGr
  const TextContent& text = prompt.GetText({.columns = 10, .rows = 1});
  EXPECT_THAT(GetRows(text), ElementsAre("> aB ~@   "));
  EXPECT_THAT(GetRowAttributes(text, 0), Each(0));
  EXPECT_EQ(text.cursor, (TextPosition{.column = 7, .row = 0}));
}

TEST(PromptViewTest, OtherKeysAreNotTaken) {
  PromptView prompt;
  ViewInSet in_set(&prompt);
  in_set.Changed();
  EXPECT_FALSE(prompt.HandleKey('a' | kKeyCtrl));
  EXPECT_FALSE(prompt.HandleKey('a' | kKeyAlt));
  EXPECT_FALSE(prompt.HandleKey(('L' - 'A' + 1) | kKeyCtrl));
  EXPECT_FALSE(prompt.HandleKey(kKeyBackspace | kKeyCtrl));  // Ctrl+H
  EXPECT_FALSE(prompt.HandleKey(kKeyTab));
  EXPECT_FALSE(prompt.HandleKey(kKeyDelete));
  EXPECT_FALSE(prompt.HandleKey(kKeyUp));
  EXPECT_FALSE(prompt.HandleKey(kKeyF1));
  EXPECT_FALSE(in_set.Changed());
  EXPECT_THAT(GetRows(prompt.GetText({.columns = 6, .rows = 1})),
              ElementsAre("> help"));
}

TEST(PromptViewTest, BackspaceAndEscape) {
  PromptView prompt;
  ViewInSet in_set(&prompt);
  const TextSize size = {.columns = 6, .rows = 1};
  prompt.HandleKey('a');
  prompt.HandleKey('b');
  prompt.HandleKey('c');
  in_set.Changed();
  EXPECT_TRUE(prompt.HandleKey(kKeyBackspace));
  EXPECT_TRUE(in_set.Changed());
  EXPECT_THAT(GetRows(prompt.GetText(size)), ElementsAre("> ab  "));
  EXPECT_TRUE(prompt.HandleKey(kKeyEscape));
  EXPECT_TRUE(in_set.Changed());
  EXPECT_THAT(GetRows(prompt.GetText(size)), ElementsAre("> help"));

  // Taken with nothing to change.
  EXPECT_TRUE(prompt.HandleKey(kKeyBackspace));
  EXPECT_TRUE(prompt.HandleKey(kKeyEscape));
  EXPECT_FALSE(in_set.Changed());
}

TEST(PromptViewTest, EnterTakesLine) {
  PromptView prompt;
  ViewInSet in_set(&prompt);
  EXPECT_EQ(prompt.TakeLine(), std::nullopt);
  for (char c : std::string_view(" on ")) {
    prompt.HandleKey(c);
  }
  in_set.Changed();
  EXPECT_TRUE(prompt.HandleKey(kKeyEnter));
  EXPECT_TRUE(in_set.Changed());
  EXPECT_THAT(prompt.TakeLine(), Optional(std::string(" on ")));
  EXPECT_EQ(prompt.TakeLine(), std::nullopt);
  EXPECT_THAT(GetRows(prompt.GetText({.columns = 6, .rows = 1})),
              ElementsAre("> help"));
}

TEST(PromptViewTest, EnterWithBlankLineTakesNoLine) {
  PromptView prompt;
  EXPECT_TRUE(prompt.HandleKey(kKeyEnter));
  EXPECT_EQ(prompt.TakeLine(), std::nullopt);
  prompt.HandleKey(' ');
  prompt.HandleKey(' ');
  EXPECT_TRUE(prompt.HandleKey(kKeyEnter));
  EXPECT_EQ(prompt.TakeLine(), std::nullopt);
  EXPECT_THAT(GetRows(prompt.GetText({.columns = 6, .rows = 1})),
              ElementsAre("> help"));
}

TEST(PromptViewTest, LineHasMaxSize) {
  PromptView prompt;
  for (int i = 0; i < PromptView::kMaxLineSize + 5; ++i) {
    EXPECT_TRUE(prompt.HandleKey('x'));
  }
  prompt.HandleKey(kKeyEnter);
  EXPECT_THAT(prompt.TakeLine(),
              Optional(std::string(PromptView::kMaxLineSize, 'x')));
}

TEST(PromptViewTest, ShowsEndOfWideLine) {
  PromptView prompt;
  for (char c : std::string_view("abcdefgh")) {
    prompt.HandleKey(c);
  }
  const TextContent* text = &prompt.GetText({.columns = 8, .rows = 1});
  EXPECT_THAT(GetRows(*text), ElementsAre("> defgh "));
  EXPECT_EQ(text->cursor, (TextPosition{.column = 7, .row = 0}));

  text = &prompt.GetText({.columns = 12, .rows = 1});
  EXPECT_THAT(GetRows(*text), ElementsAre("> abcdefgh  "));
  EXPECT_EQ(text->cursor, (TextPosition{.column = 10, .row = 0}));

  text = &prompt.GetText({.columns = 11, .rows = 1});
  EXPECT_THAT(GetRows(*text), ElementsAre("> abcdefgh "));
  EXPECT_EQ(text->cursor, (TextPosition{.column = 10, .row = 0}));

  // With no room for the line, there is still the cursor.
  text = &prompt.GetText({.columns = 3, .rows = 1});
  EXPECT_THAT(GetRows(*text), ElementsAre(">  "));
  EXPECT_EQ(text->cursor, (TextPosition{.column = 2, .row = 0}));

  // With no room for the cursor, there is none.
  text = &prompt.GetText({.columns = 2, .rows = 1});
  EXPECT_THAT(GetRows(*text), ElementsAre("> "));
  EXPECT_EQ(text->cursor, std::nullopt);
  text = &prompt.GetText({.columns = 8, .rows = 0});
  EXPECT_EQ(text->cursor, std::nullopt);
}

//==============================================================================
// StatusView
//==============================================================================

TEST(StatusViewTest, Properties) {
  StatusView status;
  EXPECT_EQ(status.GetName(), "status");
  EXPECT_EQ(status.GetPlacement(), ViewPlacement::kAbove);
  EXPECT_EQ(status.GetBorder(), ViewBorder::kNone);
  EXPECT_FALSE(status.IsModal());
  EXPECT_FALSE(status.TakesKeys());
  EXPECT_EQ(status.GetPreferredTextSize({.columns = 80, .rows = 25}),
            (TextSize{.columns = 80, .rows = 1}));
}

TEST(StatusViewTest, TextOnLeftInInverse) {
  StatusView status;
  const TextContent* text = &status.GetText({.columns = 4, .rows = 1});
  EXPECT_THAT(GetRows(*text), ElementsAre("    "));
  EXPECT_THAT(GetRowAttributes(*text, 0), Each(kTextInverse));

  status.SetText("Ozzy: on");
  text = &status.GetText({.columns = 12, .rows = 1});
  EXPECT_THAT(GetRows(*text), ElementsAre("Ozzy: on    "));
  EXPECT_THAT(GetRowAttributes(*text, 0), Each(kTextInverse));
  EXPECT_EQ(text->cursor, std::nullopt);

  text = &status.GetText({.columns = 4, .rows = 1});
  EXPECT_THAT(GetRows(*text), ElementsAre("Ozzy"));
  EXPECT_THAT(GetRowAttributes(*text, 0), Each(kTextInverse));
}

TEST(StatusViewTest, StampsOnlyWhenTextDiffers) {
  StatusView status;
  ViewInSet in_set(&status);
  in_set.Changed();
  status.SetText("");
  EXPECT_FALSE(in_set.Changed());
  status.SetText("on");
  EXPECT_TRUE(in_set.Changed());
  status.SetText("on");
  EXPECT_FALSE(in_set.Changed());
  status.SetText("off");
  EXPECT_TRUE(in_set.Changed());
  EXPECT_THAT(GetRows(status.GetText({.columns = 4, .rows = 1})),
              ElementsAre("off "));
}

//==============================================================================
// ErrorView
//==============================================================================

TEST(ErrorViewTest, Properties) {
  ErrorView error;
  EXPECT_EQ(error.GetName(), "error");
  EXPECT_EQ(error.GetPlacement(), ViewPlacement::kFloating);
  EXPECT_EQ(error.GetBorder(), ViewBorder::kBold);
  EXPECT_TRUE(error.IsModal());
  EXPECT_TRUE(error.TakesKeys());
}

TEST(ErrorViewTest, PreferredSizeFitsMessage) {
  ErrorView error;
  const TextSize max = {.columns = 80, .rows = 25};
  error.SetMessage("Failed.");
  EXPECT_EQ(error.GetPreferredTextSize(max),
            (TextSize{.columns = 7, .rows = 1}));
  error.SetMessage("Failed.\nThe second line is longer.");
  EXPECT_EQ(error.GetPreferredTextSize(max),
            (TextSize{.columns = 26, .rows = 2}));
  error.SetMessage(Utf8(U"\u00E9\u00E8"));
  EXPECT_EQ(error.GetPreferredTextSize(max),
            (TextSize{.columns = 2, .rows = 1}));

  // Wrapped at most at the maximum width, or narrower within `max`, and cut
  // at its rows.
  std::string message;
  for (int i = 0; i < 20; ++i) {
    absl::StrAppend(&message, "word ");
  }
  error.SetMessage(message);
  EXPECT_EQ(error.GetPreferredTextSize(max),
            (TextSize{.columns = 59, .rows = 2}));
  EXPECT_EQ(error.GetPreferredTextSize({.columns = 20, .rows = 25}),
            (TextSize{.columns = 19, .rows = 5}));
  EXPECT_EQ(error.GetPreferredTextSize({.columns = 20, .rows = 3}),
            (TextSize{.columns = 19, .rows = 3}));
}

TEST(ErrorViewTest, WrapsBetweenWords) {
  ErrorView error;
  error.SetMessage("aaa bbb ccc");
  EXPECT_THAT(GetRows(error.GetText({.columns = 7, .rows = 2})),
              ElementsAre("aaa bbb", "  ccc  "));
  EXPECT_THAT(GetRows(error.GetText({.columns = 3, .rows = 3})),
              ElementsAre("aaa", "bbb", "ccc"));
  EXPECT_THAT(GetRows(error.GetText({.columns = 5, .rows = 3})),
              ElementsAre(" aaa ", " bbb ", " ccc "));

  // Spaces at a break are dropped.
  error.SetMessage("aaa   bbb");
  EXPECT_THAT(GetRows(error.GetText({.columns = 4, .rows = 2})),
              ElementsAre("aaa ", "bbb "));

  // A word wider than the view is broken within it.
  error.SetMessage("abcdefghij k");
  EXPECT_THAT(GetRows(error.GetText({.columns = 4, .rows = 4})),
              ElementsAre("abcd", "efgh", "ij k", "    "));

  // Code points are cells.
  error.SetMessage(Utf8(U"\u00E9\u00E8 \u2500"));
  EXPECT_THAT(GetRows(error.GetText({.columns = 2, .rows = 2})),
              ElementsAre(Utf8(U"\u00E9\u00E8"), Utf8(U"\u2500 ")));
}

TEST(ErrorViewTest, LinesCentered) {
  ErrorView error;
  error.SetMessage("Failed.\nThe disk is full");
  const TextSize size = error.GetPreferredTextSize({.columns = 80, .rows = 25});
  const TextContent& text = error.GetText(size);
  EXPECT_THAT(GetRows(text),
              ElementsAre("    Failed.     ", "The disk is full"));
  EXPECT_EQ(text.cursor, std::nullopt);
}

TEST(ErrorViewTest, TakesEveryKeyAndEnterOrEscapeDismisses) {
  ErrorView error;
  ViewInSet in_set(&error);
  error.SetMessage("Failed.");
  in_set.Changed();
  EXPECT_FALSE(error.TakeDismissed());
  EXPECT_TRUE(error.HandleKey('x'));
  EXPECT_TRUE(error.HandleKey(kKeyF6));
  EXPECT_TRUE(error.HandleKey(('L' - 'A' + 1) | kKeyCtrl));
  EXPECT_FALSE(error.TakeDismissed());

  EXPECT_TRUE(error.HandleKey(kKeyEnter));
  EXPECT_TRUE(error.TakeDismissed());
  EXPECT_FALSE(error.TakeDismissed());
  EXPECT_TRUE(error.HandleKey(kKeyEscape));
  EXPECT_TRUE(error.TakeDismissed());
  EXPECT_FALSE(error.TakeDismissed());

  // Dismissing doesn't change what it shows.
  EXPECT_FALSE(in_set.Changed());
}

TEST(ErrorViewTest, StampsOnlyWhenMessageDiffers) {
  ErrorView error;
  ViewInSet in_set(&error);
  in_set.Changed();
  error.SetMessage("Failed.");
  EXPECT_TRUE(in_set.Changed());
  error.SetMessage("Failed.");
  EXPECT_FALSE(in_set.Changed());
  error.SetMessage("Failed again.");
  EXPECT_TRUE(in_set.Changed());
  EXPECT_THAT(GetRows(error.GetText({.columns = 13, .rows = 1})),
              ElementsAre("Failed again."));
}

}  // namespace
}  // namespace oz3
