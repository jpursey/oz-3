// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/panel_views.h"

#include <algorithm>
#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/strings/ascii.h"
#include "absl/strings/str_split.h"
#include "oz3/devices/keyboard/keyboard.h"

namespace oz3 {

namespace {

// The low byte of a typed key event, without its modifiers.
int GetKeyCode(uint16_t key) { return key & 0xFF; }

// Returns the rows `line` takes wrapped at `columns`, at least one.
int GetWrappedRows(std::string_view line, int columns) {
  return std::max((GetTextCellCount(line) + columns - 1) / columns, 1);
}

// Returns the lines of `text` (split at newlines) wrapped at `columns`,
// between words where a line has a space to break at, and otherwise within a
// word. Spaces at the end of a line are dropped.
std::vector<std::string_view> WrapWords(std::string_view text, int columns) {
  std::vector<std::string_view> lines;
  if (columns <= 0) {
    return lines;
  }
  for (std::string_view rest : absl::StrSplit(text, '\n')) {
    do {
      const std::string_view fit = GetTextCells(rest, columns);
      if (fit.size() == rest.size()) {
        lines.push_back(absl::StripTrailingAsciiWhitespace(rest));
        break;
      }

      // Break at the last space that fits, or at a space just after them.
      // Spaces are single bytes in UTF-8, so the search can't match within a
      // code point.
      std::string_view line = fit;
      const int space =
          static_cast<int>(rest.substr(0, fit.size() + 1).rfind(' '));
      if (space >= 0) {
        line = absl::StripTrailingAsciiWhitespace(rest.substr(0, space));
        if (line.empty()) {
          line = fit;
        }
      }
      lines.push_back(line);
      rest = absl::StripLeadingAsciiWhitespace(rest.substr(line.size()));
    } while (!rest.empty());
  }
  return lines;
}

// Returns one row, as wide as `max`.
TextSize GetOneRow(TextSize max) {
  return {.columns = max.columns, .rows = std::min(max.rows, 1)};
}

}  // namespace

//==============================================================================
// LogView
//==============================================================================

LogView::LogView() : View("log", ViewPlacement::kBelow, ViewBorder::kNormal) {}

void LogView::AddLines(std::string_view text) {
  // A newline at the end ends the last line, rather than starting another.
  if (text.ends_with('\n')) {
    text.remove_suffix(1);
  }
  for (std::string_view line : absl::StrSplit(text, '\n')) {
    lines_.emplace_back(line);
  }
  while (static_cast<int>(lines_.size()) > kMaxLines) {
    lines_.pop_front();
  }
  scroll_ = 0;
  Changed();
}

bool LogView::TakesKeys() const { return true; }

bool LogView::HandleKey(uint16_t key) {
  // Keys scroll the log as it was last laid out, which is what was shown.
  const TextSize size = GetLaidOutSize();
  const int max_scroll = GetMaxScroll(size);
  const int page = std::max(size.rows - 1, 1);
  int scroll = scroll_;
  switch (GetKeyCode(key)) {
    case kKeyUp:
      ++scroll;
      break;
    case kKeyDown:
      --scroll;
      break;
    case kKeyPageUp:
      scroll += page;
      break;
    case kKeyPageDown:
      scroll -= page;
      break;
    case kKeyHome:
      scroll = max_scroll;
      break;
    case kKeyEnd:
      scroll = 0;
      break;
    default:
      return false;
  }
  scroll = std::clamp(scroll, 0, max_scroll);
  if (scroll != scroll_) {
    scroll_ = scroll;
    Changed();
  }
  return true;
}

TextSize LogView::GetPreferredTextSize(TextSize max) const {
  return {.columns = max.columns,
          .rows = std::min(std::max(max.rows / 3, 3), max.rows)};
}

int LogView::GetMaxScroll(TextSize size) const {
  if (size.columns <= 0 || size.rows <= 0) {
    return 0;
  }

  // The view is full from the oldest line through the first line that fills
  // it, so scrolling back stops with that line at the bottom.
  const int count = static_cast<int>(lines_.size());
  int filled = 0;
  for (int index = 0; index < count; ++index) {
    filled += GetWrappedRows(lines_[index], size.columns);
    if (filled >= size.rows) {
      return count - 1 - index;
    }
  }
  return 0;
}

void LogView::LayOutText(TextContent& content) const {
  const int columns = content.size.columns;
  if (columns <= 0) {
    return;
  }

  // Lines from the bottom up, each written a row at a time from its top row.
  const int count = static_cast<int>(lines_.size());
  int bottom = content.size.rows - 1;
  for (int index = count - 1 - std::min(scroll_, GetMaxScroll(content.size));
       index >= 0 && bottom >= 0; --index) {
    std::string_view rest = lines_[index];
    const int top = bottom - GetWrappedRows(rest, columns) + 1;
    for (int row = top; row <= bottom; ++row) {
      const std::string_view cells = GetTextCells(rest, columns);
      WriteText(content, {.row = row}, cells);
      rest.remove_prefix(cells.size());
    }
    bottom = top - 1;
  }
}

//==============================================================================
// PromptView
//==============================================================================

namespace {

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
  return GetOneRow(max);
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
    content.cursor = {.column = cursor_column, .row = 0};
  }
}

//==============================================================================
// StatusView
//==============================================================================

StatusView::StatusView()
    : View("status", ViewPlacement::kAbove, ViewBorder::kNone) {}

void StatusView::SetText(std::string_view text) {
  if (text != text_) {
    text_ = text;
    Changed();
  }
}

TextSize StatusView::GetPreferredTextSize(TextSize max) const {
  return GetOneRow(max);
}

void StatusView::LayOutText(TextContent& content) const {
  WriteText(content, {}, text_);
  SetTextAttributes(content, 0, kTextInverse);
}

//==============================================================================
// ErrorView
//==============================================================================

ErrorView::ErrorView()
    : View("error", ViewPlacement::kFloating, ViewBorder::kBold,
           ViewInput::kModal) {}

void ErrorView::SetMessage(std::string_view message) {
  if (message != message_) {
    message_ = message;
    Changed();
  }
}

bool ErrorView::TakeDismissed() { return std::exchange(dismissed_, false); }

bool ErrorView::TakesKeys() const { return true; }

bool ErrorView::HandleKey(uint16_t key) {
  const int code = GetKeyCode(key);
  if (code == kKeyEnter || code == kKeyEscape) {
    dismissed_ = true;
  }
  return true;
}

TextSize ErrorView::GetPreferredTextSize(TextSize max) const {
  TextSize size;
  for (std::string_view line :
       WrapWords(message_, std::min(max.columns, kMaxColumns))) {
    size.columns = std::max(size.columns, GetTextCellCount(line));
    ++size.rows;
  }
  size.rows = std::min(size.rows, max.rows);
  return size;
}

void ErrorView::LayOutText(TextContent& content) const {
  int row = 0;
  for (std::string_view line :
       WrapWords(message_, std::min(content.size.columns, kMaxColumns))) {
    if (row >= content.size.rows) {
      break;
    }
    WriteCenteredText(content, row++, line);
  }
}

}  // namespace oz3
