// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_PROMPT_VIEW_H_
#define OZ3_OZZY_APP_PROMPT_VIEW_H_

#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

#include "oz3/ozzy/ui/command_registry.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"

namespace oz3 {

// The prompt ("prompt"): one row where commands are typed, edited as in a
// shell, with a history of the lines entered (the keys are in the manual's
// panel section and help), and Tab completes the word before the cursor from
// its commands. TakeLine returns each line entered, and TakeListedWords the
// words a Tab lists.
class PromptView final : public View {
 public:
  // The most characters a line holds.
  static constexpr int kMaxLineSize = 1000;

  // The most lines entered before that Up goes back through. Once there are
  // more, the oldest is forgotten.
  static constexpr int kMaxHistorySize = 100;

  // The hint shown while the line is empty.
  static constexpr std::string_view kHint = "help (Ctrl+H) lists the commands";

  // Creates the prompt, which completes words from `commands`, which must
  // outlive it.
  explicit PromptView(CommandRegistry* commands);

  // Returns the line last entered with Enter, if one was since the last call,
  // and forgets it. A blank line isn't entered, nor kept for Up, and a line
  // the same as the one entered before it is kept for Up only once.
  std::optional<std::string> TakeLine();

  // Returns the words that Tab last listed, if it did since the last call, and
  // forgets them, or none.
  std::vector<std::string> TakeListedWords();

  bool TakesKeys() const override;
  bool HandleKey(uint16_t key) override;

  // One row, as wide as `max`.
  TextSize GetPreferredTextSize(TextSize max) const override;

 protected:
  void LayOutText(TextContent& content) const override;

 private:
  // Clears the line, going back to the line being typed from the history.
  void ClearLine();

  // Completes the word before the cursor (see CommandRegistry::Complete): to
  // the only word it may be, taking the place of its string's closing quote if
  // one follows, followed by a space unless it leaves a string open or a space
  // follows already (the cursor then going past it); or else as far as the
  // words it may be agree, ignoring case. Where that completes nothing more, or
  // would make the line too long, it lists the words instead.
  void CompleteWord();

  // Sets the line to `line`, with the cursor at its end.
  void SetLine(std::string_view line);

  // Moves the cursor to `cursor`, kept within the line, scrolling the view as
  // far as it needs to keep it in view.
  void MoveCursor(int cursor);

  // Shows the line entered `index` lines from the oldest kept, or the line
  // being typed, kept as Up first left it, for history_.size().
  void ShowHistory(int index);

  // Adds `line`, just entered, to the history.
  void AddHistory(std::string_view line);

  // Returns the column of the line at the start of the view, `columns` wide
  // after the prompt, which keeps the cursor in view: `first_column_` if it
  // does, scrolled the least that does otherwise.
  int GetFirstColumn(int columns) const;

  CommandRegistry* const commands_;

  std::string line_;
  int cursor_ = 0;

  // The column of the line the view started at as last laid out, kept in view
  // of the cursor at each change, so the view scrolls only as far as the cursor
  // needs.
  int first_column_ = 0;

  // The lines entered, oldest first.
  std::vector<std::string> history_;

  // The line of the history shown, or history_.size() for the line being
  // typed.
  int history_index_ = 0;

  // The line being typed, as Up first left it.
  std::string typed_line_;

  std::optional<std::string> entered_;
  std::vector<std::string> listed_words_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_PROMPT_VIEW_H_
