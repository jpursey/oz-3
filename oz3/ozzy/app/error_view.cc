// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/error_view.h"

#include <algorithm>
#include <cstdint>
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

}  // namespace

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
