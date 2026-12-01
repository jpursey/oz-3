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

}  // namespace

PromptView::PromptView()
    : View("prompt", ViewPlacement::kBelow, ViewBorder::kNone) {}

std::optional<std::string> PromptView::TakeLine() {
  return std::exchange(entered_, std::nullopt);
}

bool PromptView::TakesKeys() const { return true; }

bool PromptView::HandleKey(uint16_t key) {
  if (TypesCharacter(key)) {
    if (static_cast<int>(line_.size()) < kMaxLineSize) {
      line_.push_back(static_cast<char>(GetKeyCode(key)));
      Changed();
    }
    return true;
  }
  switch (key & ~kKeyShift) {
    case kKeyBackspace:
      if (!line_.empty()) {
        line_.pop_back();
        Changed();
      }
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

void PromptView::ClearLine() {
  if (!line_.empty()) {
    line_.clear();
    Changed();
  }
}

void PromptView::LayOutText(TextContent& content) const {
  WriteText(content, {}, kPromptText);
  int cursor_column = kPromptColumns;
  if (line_.empty()) {
    WriteText(content, {.column = kPromptColumns}, kHint, kTextFaint);
  } else {
    // Typed characters are ASCII, so each is a byte and a cell. The end of the
    // line is shown, leaving a cell for the cursor after it.
    const int room = std::max(content.size.columns - kPromptColumns - 1, 0);
    const int size = static_cast<int>(line_.size());
    const std::string_view shown =
        std::string_view(line_).substr(size - std::min(size, room));
    WriteText(content, {.column = kPromptColumns}, shown);
    cursor_column += static_cast<int>(shown.size());
  }
  if (cursor_column < content.size.columns && content.size.rows > 0) {
    content.cursor_mode = TextCursorMode::kFocus;
    content.cursor = {.column = cursor_column, .row = 0};
  }
}

}  // namespace oz3
