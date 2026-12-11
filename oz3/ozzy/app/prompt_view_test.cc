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
  EXPECT_FALSE(prompt.HandleKey(kKeyUp));
  EXPECT_FALSE(prompt.HandleKey(kKeyPageDown));
  EXPECT_FALSE(prompt.HandleKey(kKeyInsert));
  EXPECT_FALSE(prompt.HandleKey(kKeyHome | kKeyCtrl));
  EXPECT_FALSE(prompt.HandleKey(kKeyLeft | kKeyAlt));
  EXPECT_FALSE(prompt.HandleKey(kKeyLeft | kKeyCtrl | kKeyAlt));
  EXPECT_FALSE(prompt.HandleKey(kKeyDelete | kKeyCtrl));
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

// Types `text` at the prompt's cursor.
void Type(PromptView& prompt, std::string_view text) {
  for (char c : text) {
    prompt.HandleKey(c);
  }
}

// Returns the prompt's cursor column, laid out `columns` wide.
int GetCursorColumn(PromptView& prompt, int columns) {
  return prompt.GetText({.columns = columns, .rows = 1}).cursor.column;
}

TEST(PromptViewTest, LeftAndRightMoveCursor) {
  PromptView prompt;
  ViewInSet in_set(&prompt);
  Type(prompt, "abc");
  EXPECT_EQ(GetCursorColumn(prompt, 10), 5);
  in_set.Changed();
  EXPECT_TRUE(prompt.HandleKey(kKeyLeft));
  EXPECT_TRUE(in_set.Changed());
  EXPECT_EQ(GetCursorColumn(prompt, 10), 4);
  EXPECT_TRUE(prompt.HandleKey(kKeyLeft | kKeyShift));
  EXPECT_EQ(GetCursorColumn(prompt, 10), 3);
  EXPECT_TRUE(prompt.HandleKey(kKeyLeft));
  EXPECT_TRUE(in_set.Changed());

  // Taken at the start, with nothing to change.
  EXPECT_TRUE(prompt.HandleKey(kKeyLeft));
  EXPECT_FALSE(in_set.Changed());
  EXPECT_EQ(GetCursorColumn(prompt, 10), 2);

  EXPECT_TRUE(prompt.HandleKey(kKeyRight));
  EXPECT_TRUE(in_set.Changed());
  EXPECT_EQ(GetCursorColumn(prompt, 10), 3);
  EXPECT_TRUE(prompt.HandleKey(kKeyRight));
  EXPECT_TRUE(prompt.HandleKey(kKeyRight));
  EXPECT_EQ(GetCursorColumn(prompt, 10), 5);
  in_set.Changed();

  // Taken at the end, with nothing to change.
  EXPECT_TRUE(prompt.HandleKey(kKeyRight));
  EXPECT_FALSE(in_set.Changed());
  EXPECT_EQ(GetCursorColumn(prompt, 10), 5);
  EXPECT_THAT(GetRows(prompt.GetText({.columns = 10, .rows = 1})),
              ElementsAre("> abc     "));
}

TEST(PromptViewTest, HomeAndEndMoveCursor) {
  PromptView prompt;
  ViewInSet in_set(&prompt);
  Type(prompt, "abc");
  in_set.Changed();
  EXPECT_TRUE(prompt.HandleKey(kKeyHome));
  EXPECT_TRUE(in_set.Changed());
  EXPECT_EQ(GetCursorColumn(prompt, 10), 2);
  EXPECT_TRUE(prompt.HandleKey(kKeyHome));
  EXPECT_FALSE(in_set.Changed());
  EXPECT_TRUE(prompt.HandleKey(kKeyEnd));
  EXPECT_TRUE(in_set.Changed());
  EXPECT_EQ(GetCursorColumn(prompt, 10), 5);
  EXPECT_TRUE(prompt.HandleKey(kKeyEnd));
  EXPECT_FALSE(in_set.Changed());
  EXPECT_TRUE(prompt.HandleKey(kKeyHome | kKeyShift));
  EXPECT_EQ(GetCursorColumn(prompt, 10), 2);
  EXPECT_TRUE(prompt.HandleKey(kKeyEnd | kKeyShift));
  EXPECT_EQ(GetCursorColumn(prompt, 10), 5);
}

TEST(PromptViewTest, CtrlLeftAndRightMoveByWord) {
  PromptView prompt;
  constexpr int kColumns = 30;
  Type(prompt, "  ab cd  ef  ");  // Line positions 0 to 13.

  // Ctrl+Left moves to the start of the word before the cursor.
  EXPECT_TRUE(prompt.HandleKey(kKeyLeft | kKeyCtrl));
  EXPECT_EQ(GetCursorColumn(prompt, kColumns), 2 + 9);
  EXPECT_TRUE(prompt.HandleKey(kKeyLeft | kKeyCtrl | kKeyShift));
  EXPECT_EQ(GetCursorColumn(prompt, kColumns), 2 + 5);
  prompt.HandleKey(kKeyRight);
  EXPECT_TRUE(prompt.HandleKey(kKeyLeft | kKeyCtrl));
  EXPECT_EQ(GetCursorColumn(prompt, kColumns), 2 + 5);
  EXPECT_TRUE(prompt.HandleKey(kKeyLeft | kKeyCtrl));
  EXPECT_EQ(GetCursorColumn(prompt, kColumns), 2 + 2);
  EXPECT_TRUE(prompt.HandleKey(kKeyLeft | kKeyCtrl));
  EXPECT_EQ(GetCursorColumn(prompt, kColumns), 2);
  EXPECT_TRUE(prompt.HandleKey(kKeyLeft | kKeyCtrl));
  EXPECT_EQ(GetCursorColumn(prompt, kColumns), 2);

  // Ctrl+Right moves to the start of the word after the cursor.
  EXPECT_TRUE(prompt.HandleKey(kKeyRight | kKeyCtrl));
  EXPECT_EQ(GetCursorColumn(prompt, kColumns), 2 + 2);
  prompt.HandleKey(kKeyRight);
  EXPECT_TRUE(prompt.HandleKey(kKeyRight | kKeyCtrl));
  EXPECT_EQ(GetCursorColumn(prompt, kColumns), 2 + 5);
  EXPECT_TRUE(prompt.HandleKey(kKeyRight | kKeyCtrl | kKeyShift));
  EXPECT_EQ(GetCursorColumn(prompt, kColumns), 2 + 9);
  EXPECT_TRUE(prompt.HandleKey(kKeyRight | kKeyCtrl));
  EXPECT_EQ(GetCursorColumn(prompt, kColumns), 2 + 13);
  EXPECT_TRUE(prompt.HandleKey(kKeyRight | kKeyCtrl));
  EXPECT_EQ(GetCursorColumn(prompt, kColumns), 2 + 13);
}

TEST(PromptViewTest, TypingInsertsAtCursor) {
  PromptView prompt;
  ViewInSet in_set(&prompt);
  const TextSize size = {.columns = 10, .rows = 1};
  Type(prompt, "ad");
  prompt.HandleKey(kKeyLeft);
  in_set.Changed();
  Type(prompt, "bc");
  EXPECT_TRUE(in_set.Changed());
  const TextContent* text = &prompt.GetText(size);
  EXPECT_THAT(GetRows(*text), ElementsAre("> abcd    "));
  EXPECT_EQ(text->cursor, (TextPosition{.column = 5, .row = 0}));
  prompt.HandleKey(kKeyHome);
  Type(prompt, "_");
  text = &prompt.GetText(size);
  EXPECT_THAT(GetRows(*text), ElementsAre("> _abcd   "));
  EXPECT_EQ(text->cursor, (TextPosition{.column = 3, .row = 0}));
}

TEST(PromptViewTest, BackspaceAndDeleteAtCursor) {
  PromptView prompt;
  ViewInSet in_set(&prompt);
  const TextSize size = {.columns = 10, .rows = 1};
  Type(prompt, "abcde");
  prompt.HandleKey(kKeyLeft);
  prompt.HandleKey(kKeyLeft);
  in_set.Changed();

  // Backspace deletes the character before the cursor.
  EXPECT_TRUE(prompt.HandleKey(kKeyBackspace));
  EXPECT_TRUE(in_set.Changed());
  const TextContent* text = &prompt.GetText(size);
  EXPECT_THAT(GetRows(*text), ElementsAre("> abde    "));
  EXPECT_EQ(text->cursor, (TextPosition{.column = 4, .row = 0}));

  // Delete deletes the character at the cursor.
  EXPECT_TRUE(prompt.HandleKey(kKeyDelete));
  EXPECT_TRUE(in_set.Changed());
  text = &prompt.GetText(size);
  EXPECT_THAT(GetRows(*text), ElementsAre("> abe     "));
  EXPECT_EQ(text->cursor, (TextPosition{.column = 4, .row = 0}));
  EXPECT_TRUE(prompt.HandleKey(kKeyDelete | kKeyShift));
  EXPECT_THAT(GetRows(prompt.GetText(size)), ElementsAre("> ab      "));
  in_set.Changed();

  // Delete is taken at the end, with nothing to change, as Backspace is at the
  // start.
  EXPECT_TRUE(prompt.HandleKey(kKeyDelete));
  EXPECT_FALSE(in_set.Changed());
  prompt.HandleKey(kKeyHome);
  in_set.Changed();
  EXPECT_TRUE(prompt.HandleKey(kKeyBackspace));
  EXPECT_FALSE(in_set.Changed());
  EXPECT_TRUE(prompt.HandleKey(kKeyDelete));
  EXPECT_TRUE(prompt.HandleKey(kKeyDelete));
  text = &prompt.GetText({.columns = 6, .rows = 1});
  EXPECT_THAT(GetRows(*text), ElementsAre("> help"));
  EXPECT_EQ(text->cursor, (TextPosition{.column = 2, .row = 0}));
}

TEST(PromptViewTest, EscapeMovesCursorToStart) {
  PromptView prompt;
  Type(prompt, "abc");
  prompt.HandleKey(kKeyLeft);
  prompt.HandleKey(kKeyEscape);
  Type(prompt, "x");
  const TextContent& text = prompt.GetText({.columns = 6, .rows = 1});
  EXPECT_THAT(GetRows(text), ElementsAre("> x   "));
  EXPECT_EQ(text.cursor, (TextPosition{.column = 3, .row = 0}));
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
  prompt.HandleKey(kKeyHome);
  EXPECT_TRUE(prompt.HandleKey('y'));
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

TEST(PromptViewTest, WideLineScrollsToCursor) {
  PromptView prompt;
  const TextSize size = {.columns = 8, .rows = 1};
  Type(prompt, "abcdefgh");
  EXPECT_THAT(GetRows(prompt.GetText(size)), ElementsAre("> defgh "));

  // Moving left within the view doesn't scroll it.
  for (int i = 0; i < 5; ++i) {
    prompt.HandleKey(kKeyLeft);
  }
  const TextContent* text = &prompt.GetText(size);
  EXPECT_THAT(GetRows(*text), ElementsAre("> defgh "));
  EXPECT_EQ(text->cursor, (TextPosition{.column = 2, .row = 0}));

  // Moving left past it scrolls it a character at a time.
  prompt.HandleKey(kKeyLeft);
  text = &prompt.GetText(size);
  EXPECT_THAT(GetRows(*text), ElementsAre("> cdefgh"));
  EXPECT_EQ(text->cursor, (TextPosition{.column = 2, .row = 0}));
  prompt.HandleKey(kKeyHome);
  text = &prompt.GetText(size);
  EXPECT_THAT(GetRows(*text), ElementsAre("> abcdef"));
  EXPECT_EQ(text->cursor, (TextPosition{.column = 2, .row = 0}));

  // Moving right within the view doesn't scroll it, and past it does.
  for (int i = 0; i < 5; ++i) {
    prompt.HandleKey(kKeyRight);
  }
  text = &prompt.GetText(size);
  EXPECT_THAT(GetRows(*text), ElementsAre("> abcdef"));
  EXPECT_EQ(text->cursor, (TextPosition{.column = 7, .row = 0}));
  prompt.HandleKey(kKeyRight);
  text = &prompt.GetText(size);
  EXPECT_THAT(GetRows(*text), ElementsAre("> bcdefg"));
  EXPECT_EQ(text->cursor, (TextPosition{.column = 7, .row = 0}));

  // Deleting with the start of the line hidden shows more of it, rather than
  // leaving the view's end empty.
  prompt.HandleKey(kKeyEnd);
  prompt.HandleKey(kKeyBackspace);
  prompt.HandleKey(kKeyBackspace);
  text = &prompt.GetText(size);
  EXPECT_THAT(GetRows(*text), ElementsAre("> bcdef "));
  EXPECT_EQ(text->cursor, (TextPosition{.column = 7, .row = 0}));
  prompt.HandleKey(kKeyLeft);
  prompt.HandleKey(kKeyDelete);
  text = &prompt.GetText(size);
  EXPECT_THAT(GetRows(*text), ElementsAre("> abcde "));
  EXPECT_EQ(text->cursor, (TextPosition{.column = 7, .row = 0}));

  // A wider view shows all the line.
  prompt.HandleKey(kKeyHome);
  text = &prompt.GetText({.columns = 12, .rows = 1});
  EXPECT_THAT(GetRows(*text), ElementsAre("> abcde     "));
  EXPECT_EQ(text->cursor, (TextPosition{.column = 2, .row = 0}));
}

}  // namespace
}  // namespace oz3
