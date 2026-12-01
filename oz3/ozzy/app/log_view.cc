// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/log_view.h"

#include <algorithm>
#include <cstdint>
#include <string>
#include <string_view>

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

}  // namespace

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

}  // namespace oz3
