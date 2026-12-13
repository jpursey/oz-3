// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/prompt_view.h"

#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

#include "absl/status/statusor.h"
#include "absl/strings/ascii.h"
#include "absl/strings/str_cat.h"
#include "absl/types/span.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/app/log_view.h"
#include "oz3/ozzy/ui/command_registry.h"
#include "oz3/ozzy/ui/completer.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_testing.h"

namespace oz3 {
namespace {

using ::testing::Each;
using ::testing::ElementsAre;
using ::testing::IsEmpty;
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
  CommandRegistry commands;
  LogView log;
  PromptView prompt(&commands, &log);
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
  CommandRegistry commands;
  LogView log;
  PromptView prompt(&commands, &log);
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
  CommandRegistry commands;
  LogView log;
  PromptView prompt(&commands, &log);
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
  CommandRegistry commands;
  LogView log;
  PromptView prompt(&commands, &log);
  ViewInSet in_set(&prompt);
  in_set.Changed();
  EXPECT_FALSE(prompt.HandleKey('a' | kKeyCtrl));
  EXPECT_FALSE(prompt.HandleKey('a' | kKeyAlt));
  EXPECT_FALSE(prompt.HandleKey(('L' - 'A' + 1) | kKeyCtrl));
  EXPECT_FALSE(prompt.HandleKey(kKeyBackspace | kKeyCtrl));  // Ctrl+H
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
  CommandRegistry commands;
  LogView log;
  PromptView prompt(&commands, &log);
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
  CommandRegistry commands;
  LogView log;
  PromptView prompt(&commands, &log);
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
  CommandRegistry commands;
  LogView log;
  PromptView prompt(&commands, &log);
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
  CommandRegistry commands;
  LogView log;
  PromptView prompt(&commands, &log);
  for (int i = 0; i < PromptView::kMaxLineSize + 5; ++i) {
    EXPECT_TRUE(prompt.HandleKey('x'));
  }
  prompt.HandleKey(kKeyEnter);
  EXPECT_THAT(prompt.TakeLine(),
              Optional(std::string(PromptView::kMaxLineSize, 'x')));
}

TEST(PromptViewTest, ShowsEndOfWideLine) {
  CommandRegistry commands;
  LogView log;
  PromptView prompt(&commands, &log);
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
  CommandRegistry commands;
  LogView log;
  PromptView prompt(&commands, &log);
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
  CommandRegistry commands;
  LogView log;
  PromptView prompt(&commands, &log);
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
  CommandRegistry commands;
  LogView log;
  PromptView prompt(&commands, &log);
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
  CommandRegistry commands;
  LogView log;
  PromptView prompt(&commands, &log);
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
  CommandRegistry commands;
  LogView log;
  PromptView prompt(&commands, &log);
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
  CommandRegistry commands;
  LogView log;
  PromptView prompt(&commands, &log);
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
  CommandRegistry commands;
  LogView log;
  PromptView prompt(&commands, &log);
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
  CommandRegistry commands;
  LogView log;
  PromptView prompt(&commands, &log);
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
  CommandRegistry commands;
  LogView log;
  PromptView prompt(&commands, &log);
  for (int i = 0; i <= PromptView::kMaxHistorySize; ++i) {
    Enter(prompt, absl::StrCat(i));
  }
  for (int i = 0; i < PromptView::kMaxHistorySize + 5; ++i) {
    prompt.HandleKey(kKeyUp);
  }
  EXPECT_EQ(GetShown(prompt, 8), (Shown{"> 1     ", 3}));
}

TEST(PromptViewTest, ShowsPartAroundCursor) {
  CommandRegistry commands;
  LogView log;
  PromptView prompt(&commands, &log);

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

// Tests of Tab, with commands to complete from.
class PromptViewTabTest : public ::testing::Test {
 protected:
  // Registers a command named `name` that completes every argument, after its
  // first `skip` characters, to those of `words` that begin with the rest.
  CommandRegistration Register(std::string_view name,
                               std::vector<std::string> words, int skip = 0) {
    const Completer* const completer =
        completers_.emplace_back(std::make_unique<WordCompleter>(words)).get();
    auto def = std::make_unique<CommandDef>();
    def->name = std::string(name);
    def->args = "[$where=Text]";
    def->run = [](const CommandArgs&) -> absl::StatusOr<std::string> {
      return std::string();
    };
    def->complete = [completer, skip](
                        absl::Span<const std::string_view>,
                        std::string_view word) -> CompletionRequest {
      return {.completer = completer,
              .prefix = word.substr(std::min<int>(skip, word.size()))};
    };
    return commands_.Register(std::move(def));
  }

  // Returns the log's lines, oldest first.
  std::vector<std::string> GetLog() {
    std::vector<std::string> lines;
    for (const std::string& row :
         GetRows(log_.GetText({.columns = 80, .rows = 10}))) {
      const std::string_view line = absl::StripTrailingAsciiWhitespace(row);
      if (!line.empty()) {
        lines.emplace_back(line);
      }
    }
    return lines;
  }

  std::vector<std::unique_ptr<WordCompleter>> completers_;
  CommandRegistry commands_;
  LogView log_;
  PromptView prompt_{&commands_, &log_};
};

TEST_F(PromptViewTabTest, TabCompletesOnlyWord) {
  ViewInSet in_set(&prompt_);
  CommandRegistration insert = Register("insert", {"A:", "B:"});

  // The word is completed, with a space after it.
  Type(prompt_, "ins");
  in_set.Changed();
  EXPECT_TRUE(prompt_.HandleKey(kKeyTab));
  EXPECT_TRUE(in_set.Changed());
  EXPECT_EQ(GetShown(prompt_, 16), (Shown{"> insert        ", 9}));
  Type(prompt_, "b");
  EXPECT_TRUE(prompt_.HandleKey(kKeyTab | kKeyShift));
  EXPECT_EQ(GetShown(prompt_, 16), (Shown{"> insert B:     ", 12}));
  EXPECT_THAT(GetLog(), IsEmpty());

  // A word already whole gets its space, or where one follows, the cursor goes
  // past it.
  prompt_.HandleKey(kKeyBackspace);
  prompt_.HandleKey(kKeyTab);
  EXPECT_EQ(GetShown(prompt_, 16), (Shown{"> insert B:     ", 12}));
  prompt_.HandleKey(kKeyHome);
  for (int i = 0; i < 6; ++i) {
    prompt_.HandleKey(kKeyRight);
  }
  EXPECT_TRUE(prompt_.HandleKey(kKeyTab));
  EXPECT_EQ(GetShown(prompt_, 16), (Shown{"> insert B:     ", 9}));
  prompt_.HandleKey(kKeyLeft);

  // The word before the cursor is completed, in the middle of the line, where
  // a space follows.
  prompt_.HandleKey(kKeyBackspace);
  prompt_.HandleKey(kKeyBackspace);
  prompt_.HandleKey(kKeyTab);
  EXPECT_EQ(GetShown(prompt_, 16), (Shown{"> insert B:     ", 9}));
}

TEST_F(PromptViewTabTest, TabCompletesCommonStartThenLists) {
  ViewInSet in_set(&prompt_);
  CommandRegistration insert =
      Register("insert", {"\"Disks/", "\"disks/a\"", "\"dog\""});

  // A Tab that can't complete further lists the words in the log, without
  // changing the line.
  Type(prompt_, "insert a: \"d");
  in_set.Changed();
  EXPECT_TRUE(prompt_.HandleKey(kKeyTab));
  EXPECT_FALSE(in_set.Changed());
  EXPECT_EQ(GetShown(prompt_, 24), (Shown{"> insert a: \"d          ", 14}));
  EXPECT_THAT(GetLog(), ElementsAre(R"("Disks/  "disks/a"  "dog")"));

  // Words that agree, ignoring case, complete as far as they do, as the first
  // has it, and then list.
  Type(prompt_, "i");
  prompt_.HandleKey(kKeyTab);
  EXPECT_EQ(GetShown(prompt_, 24), (Shown{"> insert a: \"Disks/     ", 19}));
  EXPECT_THAT(GetLog(), ElementsAre(R"("Disks/  "disks/a"  "dog")"));
  prompt_.HandleKey(kKeyTab);
  EXPECT_THAT(GetLog(), ElementsAre(R"("Disks/  "disks/a"  "dog")",
                                    R"("Disks/  "disks/a")"));

  // The only word replaces what is typed, as it has it.
  Type(prompt_, "a");
  prompt_.HandleKey(kKeyTab);
  EXPECT_EQ(GetShown(prompt_, 24), (Shown{"> insert a: \"disks/a\"   ", 22}));
}

TEST_F(PromptViewTabTest, TabLeavesStringOpen) {
  CommandRegistration insert = Register("insert", {"\"disks/"});
  Type(prompt_, "insert a: \"");
  prompt_.HandleKey(kKeyTab);
  EXPECT_EQ(GetShown(prompt_, 24), (Shown{"> insert a: \"disks/     ", 19}));
}

TEST_F(PromptViewTabTest, TabCompletesOverClosingQuote) {
  CommandRegistration insert = Register("insert", {"\"a.ozd\""});
  Type(prompt_, "insert a: \"\"");
  prompt_.HandleKey(kKeyLeft);
  prompt_.HandleKey(kKeyTab);
  EXPECT_EQ(GetShown(prompt_, 24), (Shown{"> insert a: \"a.ozd\"     ", 20}));

  // A space after the quote stays the only one.
  prompt_.HandleKey(kKeyEscape);
  Type(prompt_, "insert a: \"\" ");
  prompt_.HandleKey(kKeyLeft);
  prompt_.HandleKey(kKeyLeft);
  prompt_.HandleKey(kKeyTab);
  EXPECT_EQ(GetShown(prompt_, 24), (Shown{"> insert a: \"a.ozd\"     ", 20}));
}

TEST_F(PromptViewTabTest, TabClosesStringOfWordCompletedInPart) {
  // Only the end of the word is completed, after its opening quote, and the
  // line before it says the string is closed.
  CommandRegistration insert = Register("insert", {"a.ozd\""}, 1);
  Type(prompt_, "insert a: \"a");
  prompt_.HandleKey(kKeyTab);
  EXPECT_EQ(GetShown(prompt_, 24), (Shown{"> insert a: \"a.ozd\"     ", 20}));
}

TEST_F(PromptViewTabTest, TabWithNothingToCompleteIsTaken) {
  ViewInSet in_set(&prompt_);
  Type(prompt_, "x");
  in_set.Changed();
  EXPECT_TRUE(prompt_.HandleKey(kKeyTab));
  EXPECT_FALSE(in_set.Changed());
  EXPECT_THAT(GetLog(), IsEmpty());
}

TEST_F(PromptViewTabTest, TabCompletionHoldsMaxSize) {
  CommandRegistration insert = Register("insert", {"long_word"});
  Type(prompt_, "insert ");
  for (int i = 7; i < PromptView::kMaxLineSize - 5; ++i) {
    prompt_.HandleKey(' ');
  }
  Type(prompt_, "lo");

  // A word too long for the line is listed instead.
  prompt_.HandleKey(kKeyTab);
  EXPECT_THAT(GetLog(), ElementsAre("long_word"));
  prompt_.HandleKey(kKeyEnter);
  EXPECT_THAT(
      prompt_.TakeLine(),
      Optional(absl::StrCat(
          "insert ", std::string(PromptView::kMaxLineSize - 12, ' '), "lo")));
}

}  // namespace
}  // namespace oz3
