// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/prompt_view.h"

#include <algorithm>
#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <utility>

#include "absl/strings/ascii.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/ui/movement.h"

namespace oz3 {

namespace {

// The low byte of a typed key event, without its modifiers.
int GetKeyCode(uint16_t key) { return key & 0xFF; }

// The prompt before the line.
constexpr std::string_view kPromptText = "> ";
constexpr int kPromptColumns = static_cast<int>(kPromptText.size());

// Returns whether `key` types its character: with no modifiers but Shift, or
// with both Ctrl and Alt, as AltGr types some characters.
bool TypesCharacter(uint16_t key) {
  const int code = GetKeyCode(key);
  const uint16_t ctrl_alt = key & (kKeyCtrl | kKeyAlt);
  return code >= 0x20 && code <= 0x7E &&
         (ctrl_alt == 0 || ctrl_alt == (kKeyCtrl | kKeyAlt));
}

// Returns the start of the word before `position` in `line`, or the start of
// the line. A word is a run of characters other than spaces.
int GetPreviousWordStart(std::string_view line, int position) {
  while (position > 0 && line[position - 1] == ' ') {
    --position;
  }
  while (position > 0 && line[position - 1] != ' ') {
    --position;
  }
  return position;
}

// Returns the start of the word after `position` in `line`, or the end of the
// line.
int GetNextWordStart(std::string_view line, int position) {
  const int size = static_cast<int>(line.size());
  while (position < size && line[position] != ' ') {
    ++position;
  }
  while (position < size && line[position] == ' ') {
    ++position;
  }
  return position;
}

}  // namespace

PromptView::PromptView() : View("prompt") {}

std::optional<std::string> PromptView::TakeLine() {
  return std::exchange(entered_, std::nullopt);
}

bool PromptView::TakesKeys() const { return true; }

bool PromptView::HandleKey(uint16_t key) {
  const int size = static_cast<int>(line_.size());
  if (TypesCharacter(key)) {
    if (size < kMaxLineSize) {
      line_.insert(line_.begin() + cursor_, static_cast<char>(GetKeyCode(key)));
      Changed();
      MoveCursor(cursor_ + 1);
    }
    return true;
  }
  switch (key & ~kKeyShift) {
    case kKeyBackspace:
      if (cursor_ > 0) {
        line_.erase(cursor_ - 1, 1);
        Changed();
        MoveCursor(cursor_ - 1);
      }
      return true;
    case kKeyDelete:
      if (cursor_ < size) {
        line_.erase(cursor_, 1);
        Changed();
      }
      return true;
    case kKeyLeft:
      MoveCursor(cursor_ - 1);
      return true;
    case kKeyRight:
      MoveCursor(cursor_ + 1);
      return true;
    case kKeyLeft | kKeyCtrl:
      MoveCursor(GetPreviousWordStart(line_, cursor_));
      return true;
    case kKeyRight | kKeyCtrl:
      MoveCursor(GetNextWordStart(line_, cursor_));
      return true;
    case kKeyHome:
      MoveCursor(0);
      return true;
    case kKeyEnd:
      MoveCursor(size);
      return true;
    case kKeyEscape:
      ClearLine();
      return true;
    case kKeyEnter:
      if (!absl::StripAsciiWhitespace(line_).empty()) {
        entered_ = line_;
      }
      ClearLine();
      return true;
    default:
      return false;
  }
}

TextSize PromptView::GetPreferredTextSize(TextSize max) const {
  return {.columns = max.columns, .rows = std::min(max.rows, 1)};
}

void PromptView::MoveCursor(int position) {
  position = std::clamp(position, 0, static_cast<int>(line_.size()));
  if (position != cursor_) {
    cursor_ = position;
    first_shown_ = GetFirstShown(GetLaidOutSize().columns);
    Changed();
  }
}

void PromptView::ClearLine() {
  cursor_ = 0;
  first_shown_ = 0;
  if (!line_.empty()) {
    line_.clear();
    Changed();
  }
}

int PromptView::GetFirstShown(int columns) const {
  // The cursor may be after the last character, so it is one more position
  // than the line has characters.
  return KeepInView(first_shown_, cursor_, columns - kPromptColumns,
                    static_cast<int>(line_.size()) + 1);
}

void PromptView::LayOutText(TextContent& content) const {
  WriteText(content, {}, kPromptText);
  int cursor_column = kPromptColumns;
  if (line_.empty()) {
    WriteText(content, {.column = kPromptColumns}, kHint, kTextFaint);
  } else {
    // Typed characters are ASCII, so each is a byte and a cell.
    const int first = GetFirstShown(content.size.columns);
    const int room = std::max(content.size.columns - kPromptColumns, 0);
    WriteText(content, {.column = kPromptColumns},
              std::string_view(line_).substr(first, room));
    cursor_column += cursor_ - first;
  }
  if (cursor_column < content.size.columns && content.size.rows > 0) {
    content.cursor_mode = TextCursorMode::kFocus;
    content.cursor = {.column = cursor_column, .row = 0};
  }
}

}  // namespace oz3
