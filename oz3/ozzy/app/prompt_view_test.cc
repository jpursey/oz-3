// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/prompt_view.h"

#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

#include "absl/strings/str_cat.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_testing.h"

namespace oz3 {
namespace {

using ::testing::Each;
using ::testing::ElementsAre;
using ::testing::Optional;

// Types each character of `text` at `prompt`.
void Type(PromptView& prompt, std::string_view text) {
  for (const char c : text) {
    prompt.HandleKey(static_cast<uint8_t>(c));
  }
}

// Types `text` at `prompt`, and enters it.
void Enter(PromptView& prompt, std::string_view text) {
  Type(prompt, text);
  prompt.HandleKey(kKeyEnter);
  prompt.TakeLine();
}

// A row a prompt shows, and its cursor's column, or -1 for none.
struct Shown {
  std::string row;
  int cursor = -1;

  bool operator==(const Shown&) const = default;
};

// Returns what `prompt` shows, `columns` wide.
Shown GetShown(const PromptView& prompt, int columns) {
  const TextContent& text = prompt.GetText({.columns = columns, .rows = 1});
  return {.row = GetRows(text).front(),
          .cursor = text.cursor_mode == TextCursorMode::kFocus
                        ? text.cursor.column
                        : -1};
}

TEST(PromptViewTest, Properties) {
  PromptView prompt;
  EXPECT_EQ(prompt.GetName(), "prompt");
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
  EXPECT_EQ(text.cursor_mode, TextCursorMode::kFocus);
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
  EXPECT_EQ(text.cursor_mode, TextCursorMode::kFocus);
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
  EXPECT_FALSE(prompt.HandleKey(kKeyLeft | kKeyAlt));
  EXPECT_FALSE(prompt.HandleKey(kKeyLeft | kKeyCtrl | kKeyAlt));
  EXPECT_FALSE(prompt.HandleKey(kKeyUp | kKeyAlt));
  EXPECT_FALSE(prompt.HandleKey(kKeyPageUp));
  EXPECT_FALSE(prompt.HandleKey(kKeyInsert));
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
  Type(prompt, " on ");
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
  Type(prompt, "abcdefgh");
  const TextContent* text = &prompt.GetText({.columns = 8, .rows = 1});
  EXPECT_THAT(GetRows(*text), ElementsAre("> defgh "));
  EXPECT_EQ(text->cursor_mode, TextCursorMode::kFocus);
  EXPECT_EQ(text->cursor, (TextPosition{.column = 7, .row = 0}));

  text = &prompt.GetText({.columns = 12, .rows = 1});
  EXPECT_THAT(GetRows(*text), ElementsAre("> abcdefgh  "));
  EXPECT_EQ(text->cursor_mode, TextCursorMode::kFocus);
  EXPECT_EQ(text->cursor, (TextPosition{.column = 10, .row = 0}));

  text = &prompt.GetText({.columns = 11, .rows = 1});
  EXPECT_THAT(GetRows(*text), ElementsAre("> abcdefgh "));
  EXPECT_EQ(text->cursor_mode, TextCursorMode::kFocus);
  EXPECT_EQ(text->cursor, (TextPosition{.column = 10, .row = 0}));

  // With no room for the line, there is still the cursor.
  text = &prompt.GetText({.columns = 3, .rows = 1});
  EXPECT_THAT(GetRows(*text), ElementsAre(">  "));
  EXPECT_EQ(text->cursor_mode, TextCursorMode::kFocus);
  EXPECT_EQ(text->cursor, (TextPosition{.column = 2, .row = 0}));

  // With no room for the cursor, there is none.
  text = &prompt.GetText({.columns = 2, .rows = 1});
  EXPECT_THAT(GetRows(*text), ElementsAre("> "));
  EXPECT_EQ(text->cursor_mode, TextCursorMode::kNone);
  text = &prompt.GetText({.columns = 8, .rows = 0});
  EXPECT_EQ(text->cursor_mode, TextCursorMode::kNone);
}

TEST(PromptViewTest, CursorMovesWithinLine) {
  PromptView prompt;
  ViewInSet in_set(&prompt);
  Type(prompt, "abc");
  EXPECT_EQ(GetShown(prompt, 10), (Shown{"> abc     ", 5}));
  in_set.Changed();
  EXPECT_TRUE(prompt.HandleKey(kKeyLeft));
  EXPECT_TRUE(in_set.Changed());
  EXPECT_EQ(GetShown(prompt, 10), (Shown{"> abc     ", 4}));
  EXPECT_TRUE(prompt.HandleKey(kKeyHome));
  EXPECT_EQ(GetShown(prompt, 10), (Shown{"> abc     ", 2}));
  EXPECT_TRUE(prompt.HandleKey(kKeyRight | kKeyShift));
  EXPECT_EQ(GetShown(prompt, 10), (Shown{"> abc     ", 3}));
  EXPECT_TRUE(prompt.HandleKey(kKeyEnd));
  EXPECT_EQ(GetShown(prompt, 10), (Shown{"> abc     ", 5}));

  // Taken with nowhere to move.
  in_set.Changed();
  EXPECT_TRUE(prompt.HandleKey(kKeyRight));
  EXPECT_TRUE(prompt.HandleKey(kKeyEnd));
  EXPECT_FALSE(in_set.Changed());
  prompt.HandleKey(kKeyHome);
  in_set.Changed();
  EXPECT_TRUE(prompt.HandleKey(kKeyLeft));
  EXPECT_TRUE(prompt.HandleKey(kKeyHome));
  EXPECT_FALSE(in_set.Changed());
}

TEST(PromptViewTest, CtrlLeftAndRightMoveByWord) {
  PromptView prompt;
  ViewInSet in_set(&prompt);
  Type(prompt, "bp set \"a.oza\":12  x_1");
  // The line's words start and end at columns 2-4 (bp), 5-8 (set), 10-11 (a),
  // 12-15 (oza), 17-19 (12), and 21-24 (x_1).
  EXPECT_EQ(GetShown(prompt, 30).cursor, 24);
  in_set.Changed();
  EXPECT_TRUE(prompt.HandleKey(kKeyLeft | kKeyCtrl));
  EXPECT_TRUE(in_set.Changed());
  EXPECT_EQ(GetShown(prompt, 30).cursor, 21);  // x_1
  EXPECT_TRUE(prompt.HandleKey(kKeyLeft | kKeyCtrl | kKeyShift));
  EXPECT_EQ(GetShown(prompt, 30).cursor, 17);  // 12
  EXPECT_TRUE(prompt.HandleKey(kKeyLeft | kKeyCtrl));
  EXPECT_EQ(GetShown(prompt, 30).cursor, 12);  // oza
  EXPECT_TRUE(prompt.HandleKey(kKeyLeft | kKeyCtrl));
  EXPECT_EQ(GetShown(prompt, 30).cursor, 10);  // a
  EXPECT_TRUE(prompt.HandleKey(kKeyLeft | kKeyCtrl));
  EXPECT_EQ(GetShown(prompt, 30).cursor, 5);  // set
  EXPECT_TRUE(prompt.HandleKey(kKeyLeft | kKeyCtrl));
  EXPECT_EQ(GetShown(prompt, 30).cursor, 2);  // bp
  in_set.Changed();
  EXPECT_TRUE(prompt.HandleKey(kKeyLeft | kKeyCtrl));
  EXPECT_FALSE(in_set.Changed());

  EXPECT_TRUE(prompt.HandleKey(kKeyRight | kKeyCtrl));
  EXPECT_EQ(GetShown(prompt, 30).cursor, 4);  // bp
  EXPECT_TRUE(prompt.HandleKey(kKeyRight | kKeyCtrl | kKeyShift));
  EXPECT_EQ(GetShown(prompt, 30).cursor, 8);  // set
  EXPECT_TRUE(prompt.HandleKey(kKeyRight | kKeyCtrl));
  EXPECT_EQ(GetShown(prompt, 30).cursor, 11);  // a
  EXPECT_TRUE(prompt.HandleKey(kKeyRight | kKeyCtrl));
  EXPECT_EQ(GetShown(prompt, 30).cursor, 15);  // oza
  EXPECT_TRUE(prompt.HandleKey(kKeyRight | kKeyCtrl));
  EXPECT_EQ(GetShown(prompt, 30).cursor, 19);  // 12
  EXPECT_TRUE(prompt.HandleKey(kKeyRight | kKeyCtrl));
  EXPECT_EQ(GetShown(prompt, 30).cursor, 24);  // x_1
  in_set.Changed();
  EXPECT_TRUE(prompt.HandleKey(kKeyRight | kKeyCtrl));
  EXPECT_FALSE(in_set.Changed());

  // Past what isn't a word to either end.
  prompt.HandleKey(kKeyEscape);
  Type(prompt, " ::");
  EXPECT_TRUE(prompt.HandleKey(kKeyLeft | kKeyCtrl));
  EXPECT_EQ(GetShown(prompt, 30).cursor, 2);
  EXPECT_TRUE(prompt.HandleKey(kKeyRight | kKeyCtrl));
  EXPECT_EQ(GetShown(prompt, 30).cursor, 5);
}

TEST(PromptViewTest, TypesAtCursor) {
  PromptView prompt;
  Type(prompt, "ac");
  prompt.HandleKey(kKeyLeft);
  Type(prompt, "b");
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> abc   ", 4}));
  prompt.HandleKey(kKeyHome);
  Type(prompt, "> ");
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> > abc ", 4}));
  prompt.HandleKey(kKeyEnter);
  EXPECT_THAT(prompt.TakeLine(), Optional(std::string("> abc")));
}

TEST(PromptViewTest, BackspaceAndDeleteAtCursor) {
  PromptView prompt;
  ViewInSet in_set(&prompt);
  Type(prompt, "abcd");
  prompt.HandleKey(kKeyLeft);
  prompt.HandleKey(kKeyLeft);
  in_set.Changed();
  EXPECT_TRUE(prompt.HandleKey(kKeyBackspace));
  EXPECT_TRUE(in_set.Changed());
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> acd   ", 3}));
  EXPECT_TRUE(prompt.HandleKey(kKeyDelete));
  EXPECT_TRUE(in_set.Changed());
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> ad    ", 3}));
  EXPECT_TRUE(prompt.HandleKey(kKeyDelete | kKeyShift));
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> a     ", 3}));

  // Taken with nothing after the cursor, or before it.
  in_set.Changed();
  EXPECT_TRUE(prompt.HandleKey(kKeyDelete));
  EXPECT_FALSE(in_set.Changed());
  prompt.HandleKey(kKeyHome);
  in_set.Changed();
  EXPECT_TRUE(prompt.HandleKey(kKeyBackspace));
  EXPECT_FALSE(in_set.Changed());
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> a     ", 2}));
}

TEST(PromptViewTest, MaxSizeHoldsAtCursor) {
  PromptView prompt;
  for (int i = 0; i < PromptView::kMaxLineSize; ++i) {
    prompt.HandleKey('x');
  }
  prompt.HandleKey(kKeyHome);
  EXPECT_TRUE(prompt.HandleKey('y'));
  prompt.HandleKey(kKeyDelete);
  EXPECT_TRUE(prompt.HandleKey('y'));
  prompt.HandleKey(kKeyEnter);
  EXPECT_THAT(prompt.TakeLine(),
              Optional(absl::StrCat(
                  "y", std::string(PromptView::kMaxLineSize - 1, 'x'))));
}

TEST(PromptViewTest, UpAndDownGoThroughHistory) {
  PromptView prompt;
  ViewInSet in_set(&prompt);

  // With nothing entered, there is nowhere to go.
  in_set.Changed();
  EXPECT_TRUE(prompt.HandleKey(kKeyUp));
  EXPECT_TRUE(prompt.HandleKey(kKeyDown));
  EXPECT_FALSE(in_set.Changed());

  Enter(prompt, "one");
  Enter(prompt, "two");
  Type(prompt, "thr");
  prompt.HandleKey(kKeyLeft);
  in_set.Changed();
  EXPECT_TRUE(prompt.HandleKey(kKeyUp));
  EXPECT_TRUE(in_set.Changed());
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> two   ", 5}));
  EXPECT_TRUE(prompt.HandleKey(kKeyUp | kKeyShift));
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> one   ", 5}));

  // There is nothing before the first.
  in_set.Changed();
  EXPECT_TRUE(prompt.HandleKey(kKeyUp));
  EXPECT_FALSE(in_set.Changed());
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> one   ", 5}));

  // Down past the last gives back the line being typed.
  EXPECT_TRUE(prompt.HandleKey(kKeyDown));
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> two   ", 5}));
  EXPECT_TRUE(prompt.HandleKey(kKeyDown));
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> thr   ", 5}));
  in_set.Changed();
  EXPECT_TRUE(prompt.HandleKey(kKeyDown));
  EXPECT_FALSE(in_set.Changed());
}

TEST(PromptViewTest, EnteringRecalledLineAddsItAgain) {
  PromptView prompt;
  Enter(prompt, "one");
  Enter(prompt, "two");

  // An edited line from the history is entered as it is, and the history
  // keeps the line as it was entered.
  prompt.HandleKey(kKeyUp);
  prompt.HandleKey(kKeyUp);
  Type(prompt, "!");
  prompt.HandleKey(kKeyEnter);
  EXPECT_THAT(prompt.TakeLine(), Optional(std::string("one!")));
  prompt.HandleKey(kKeyUp);
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> one!  ", 6}));
  prompt.HandleKey(kKeyUp);
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> two   ", 5}));
  prompt.HandleKey(kKeyUp);
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> one   ", 5}));

  // Entering it moves back to the line being typed, as Escape does.
  prompt.HandleKey(kKeyEnter);
  prompt.HandleKey(kKeyUp);
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> one   ", 5}));
  prompt.HandleKey(kKeyUp);
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> one!  ", 6}));
  prompt.HandleKey(kKeyEscape);
  EXPECT_EQ(GetShown(prompt, 6), (Shown{"> help", 2}));
  prompt.HandleKey(kKeyUp);
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> one   ", 5}));
  prompt.HandleKey(kKeyDown);
  EXPECT_EQ(GetShown(prompt, 6), (Shown{"> help", 2}));
}

TEST(PromptViewTest, HistoryKeepsEachLineOnceInARow) {
  PromptView prompt;
  Enter(prompt, "one");
  Enter(prompt, "two");
  Enter(prompt, "two");
  Enter(prompt, "  ");
  prompt.HandleKey(kKeyUp);
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> two   ", 5}));
  prompt.HandleKey(kKeyUp);
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> one   ", 5}));
}

TEST(PromptViewTest, HistoryHasMaxSize) {
  PromptView prompt;
  for (int i = 0; i <= PromptView::kMaxHistorySize; ++i) {
    Enter(prompt, absl::StrCat(i));
  }
  for (int i = 0; i < PromptView::kMaxHistorySize + 5; ++i) {
    prompt.HandleKey(kKeyUp);
  }
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> 1     ", 3}));
}

TEST(PromptViewTest, ShowsPartAroundCursor) {
  PromptView prompt;

  // Eight columns show six cells of the line, the last of them the cursor's
  // while it is at the end.
  GetShown(prompt, 8);
  Type(prompt, "abcdefghij");
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> fghij ", 7}));

  // The view scrolls only once the cursor leaves it.
  for (int i = 0; i < 5; ++i) {
    prompt.HandleKey(kKeyLeft);
  }
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> fghij ", 2}));
  prompt.HandleKey(kKeyLeft);
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> efghij", 2}));
  prompt.HandleKey(kKeyHome);
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> abcdef", 2}));
  for (int i = 0; i < 5; ++i) {
    prompt.HandleKey(kKeyRight);
  }
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> abcdef", 7}));
  prompt.HandleKey(kKeyRight);
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> bcdefg", 7}));

  // Deleting near the end shows as much of the line as fits.
  prompt.HandleKey(kKeyEnd);
  prompt.HandleKey(kKeyBackspace);
  prompt.HandleKey(kKeyBackspace);
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> defgh ", 7}));

  // A wider view shows more, from where the cursor is.
  prompt.HandleKey(kKeyLeft);
  EXPECT_EQ(GetShown(prompt, 12), (Shown{"> abcdefgh  ", 9}));
}

}  // namespace
}  // namespace oz3
