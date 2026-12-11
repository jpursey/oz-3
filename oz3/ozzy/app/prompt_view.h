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

#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"

namespace oz3 {

// The prompt ("prompt"), in one row: `> ` and the line being typed, with the
// cursor in it, or a faint hint while it is empty. A line wider than the view
// scrolls to keep the cursor in view.
//
// While it has focus, a printable character (20h to 7Eh) is inserted at the
// cursor, Backspace deletes the character before the cursor, and Delete the
// one at it. Left and Right move the cursor a character, Ctrl+Left and
// Ctrl+Right to the start of the previous or next word (a run of characters
// other than spaces), and Home and End to the start or end of the line.
// Escape clears the line, and Enter enters it and clears it.
class PromptView final : public View {
 public:
  // The most characters a line holds.
  static constexpr int kMaxLineSize = 1000;

  // The hint shown while the line is empty.
  static constexpr std::string_view kHint = "help (Ctrl+H) lists the commands";

  PromptView();

  // Returns the line last entered with Enter, if one was since the last call,
  // and forgets it. A blank line isn't entered.
  std::optional<std::string> TakeLine();

  bool TakesKeys() const override;
  bool HandleKey(uint16_t key) override;

  // One row, as wide as `max`.
  TextSize GetPreferredTextSize(TextSize max) const override;

 protected:
  void LayOutText(TextContent& content) const override;

 private:
  // Moves the cursor to `position`, kept within the line, scrolling the line
  // to keep it in view.
  void MoveCursor(int position);

  void ClearLine();

  // Returns the first character of the line shown in a view `columns` wide,
  // which keeps the cursor in view.
  int GetFirstShown(int columns) const;

  std::string line_;
  int cursor_ = 0;
  int first_shown_ = 0;
  std::optional<std::string> entered_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_PROMPT_VIEW_H_
