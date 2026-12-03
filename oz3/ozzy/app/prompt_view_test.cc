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

}  // namespace
}  // namespace oz3
