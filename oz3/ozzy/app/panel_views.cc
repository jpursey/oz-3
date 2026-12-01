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
    while (true) {
      const std::string_view fit = GetTextCells(rest, columns);
      if (fit.size() == rest.size()) {
        lines.push_back(absl::StripTrailingAsciiWhitespace(rest));
        break;
      }

      // Break at the last space that fits, or at a space just after them.
      // Spaces are single bytes in UTF-8, so the search can't match within a
      // code point.
      std::string_view line = fit;
      const size_t space = rest.substr(0, fit.size() + 1).rfind(' ');
      if (space != std::string_view::npos) {
        line = absl::StripTrailingAsciiWhitespace(rest.substr(0, space));
        if (line.empty()) {
          line = fit;
        }
      }
      lines.push_back(line);
      rest = absl::StripLeadingAsciiWhitespace(rest.substr(line.size()));
      if (rest.empty()) {
        break;
      }
    }
  }
  return lines;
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
  const int page = std::max(page_rows_ - 1, 1);
  switch (GetKeyCode(key)) {
    case kKeyUp:
      SetScroll(scroll_ + 1);
      return true;
    case kKeyDown:
      SetScroll(scroll_ - 1);
      return true;
    case kKeyPageUp:
      SetScroll(scroll_ + page);
      return true;
    case kKeyPageDown:
      SetScroll(scroll_ - page);
      return true;
    case kKeyHome:
      SetScroll(max_scroll_);
      return true;
    case kKeyEnd:
      SetScroll(0);
      return true;
    default:
      return false;
  }
}

TextSize LogView::GetPreferredTextSize(TextSize max) const {
  return {.columns = max.columns,
          .rows = std::min(std::max(max.rows / 3, 3), max.rows)};
}

void LogView::SetScroll(int scroll) {
  scroll = std::clamp(scroll, 0, max_scroll_);
  if (scroll != scroll_) {
    scroll_ = scroll;
    Changed();
  }
}

void LogView::LayOutText(TextContent& content) const {
  const int columns = content.size.columns;
  const int rows = content.size.rows;
  page_rows_ = rows;
  max_scroll_ = 0;
  if (columns <= 0 || rows <= 0 || lines_.empty()) {
    return;
  }
  const int count = static_cast<int>(lines_.size());

  // The view is full from the oldest line through the first line that fills
  // it, so scrolling back stops with that line at the bottom.
  int filled = 0;
  int first_full = 0;
  for (; first_full < count; ++first_full) {
    filled += GetWrappedRows(lines_[first_full], columns);
    if (filled >= rows) {
      break;
    }
  }
  if (first_full < count) {
    max_scroll_ = count - 1 - first_full;
  }

  // Each line's wrapped rows, from the bottom up. A row of a line is written
  // from the line's start, at a column to the left that cuts off the rows
  // before it.
  int row = rows - 1;
  for (int index = count - 1 - std::min(scroll_, max_scroll_);
       index >= 0 && row >= 0; --index) {
    const std::string& line = lines_[index];
    for (int part = GetWrappedRows(line, columns) - 1; part >= 0 && row >= 0;
         --part, --row) {
      WriteText(content, {.column = -part * columns, .row = row}, line);
    }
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
      SetLine(line_ + static_cast<char>(GetKeyCode(key)));
    }
    return true;
  }
  switch (key & ~kKeyShift) {
    case kKeyBackspace:
      if (!line_.empty()) {
        SetLine(line_.substr(0, line_.size() - 1));
      }
      return true;
    case kKeyEscape:
      SetLine({});
      return true;
    case kKeyEnter:
      if (!absl::StripAsciiWhitespace(line_).empty()) {
        entered_ = line_;
      }
      SetLine({});
      return true;
    default:
      return false;
  }
}

TextSize PromptView::GetPreferredTextSize(TextSize max) const {
  return {.columns = max.columns, .rows = std::min(max.rows, 1)};
}

void PromptView::SetLine(std::string line) {
  if (line != line_) {
    line_ = std::move(line);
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
    const std::string_view shown = std::string_view(line_).substr(
        line_.size() - std::min<size_t>(line_.size(), room));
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
  return {.columns = max.columns, .rows = std::min(max.rows, 1)};
}

void StatusView::LayOutText(TextContent& content) const {
  WriteText(content, {}, text_, kTextInverse);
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
