// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/term/teletype_view.h"

#include <algorithm>
#include <cstdint>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/strings/str_cat.h"
#include "oz3/devices/screen/screen.h"
#include "oz3/ozzy/term/console.h"
#include "oz3/ozzy/term/console_text.h"

namespace oz3 {

TeletypeView::TeletypeView() { lines_.emplace_back(); }

void TeletypeView::Print(std::string_view output) {
  for (const char character : output) {
    switch (character) {
      case '\a':
        bell_ = true;
        continue;
      case '\b':
        column_ = std::max(column_ - 1, 0);
        break;
      case '\t':
        column_ = std::min((column_ / 8 + 1) * 8, kMaxColumns - 1);
        break;
      case '\n':
        lines_.emplace_back();
        if (static_cast<int>(lines_.size()) > kMaxLines) {
          lines_.pop_front();
        }
        break;
      case '\r':
        column_ = 0;
        break;
      default: {
        if (character < 0x20 || character >= 0x7F) {
          continue;
        }
        std::string& line = lines_.back();
        if (static_cast<int>(line.size()) <= column_) {
          line.resize(column_ + 1, ' ');
        }
        line[column_] = character;
        column_ = std::min(column_ + 1, kMaxColumns - 1);
        break;
      }
    }
    changed_ = true;
  }
}

std::string TeletypeView::Draw(ConsoleSize size) {
  std::string text;
  if (bell_) {
    text = "\a";
    bell_ = false;
  }
  if (size.columns <= 0 || size.rows <= 0) {
    return text;
  }
  if (!changed_ && size.columns == last_.columns && size.rows == last_.rows) {
    return text;
  }
  ScreenPicture picture = MakePicture(size);
  absl::StrAppend(&text, DrawConsoleText(picture, &last_));
  last_ = std::move(picture);
  changed_ = false;
  return text;
}

ScreenPicture TeletypeView::MakePicture(ConsoleSize size) const {
  ScreenPicture picture = {
      .columns = size.columns,
      .rows = size.rows,
      .cells = std::vector<uint16_t>(size.columns * size.rows, ' '),
  };

  // Lines fill the rows from the bottom up, from the last line back, each in
  // as many rows as it wraps to. The last line's rows reach the print
  // position, even past what it holds, so the cursor has a row.
  int row = size.rows;
  const int last_index = static_cast<int>(lines_.size()) - 1;
  for (int index = last_index; index >= 0 && row > 0; --index) {
    const std::string& line = lines_[index];
    int length = static_cast<int>(line.size());
    if (index == last_index) {
      length = std::max(length, column_ + 1);
    }
    const int line_rows =
        std::max((length + size.columns - 1) / size.columns, 1);
    if (index == last_index) {
      picture.cursor_row = row - line_rows + column_ / size.columns;
      picture.cursor_column = column_ % size.columns;
      if (picture.cursor_row >= 0) {
        picture.cursor_mode = ScreenCursorMode::kSlowBlink;
      }
    }
    for (int part = line_rows - 1; part >= 0 && row > 0; --part) {
      --row;
      const int start = part * size.columns;
      const int end =
          std::min(start + size.columns, static_cast<int>(line.size()));
      std::copy(line.begin() + std::min(start, end), line.begin() + end,
                picture.cells.begin() + row * size.columns);
    }
  }
  return picture;
}

}  // namespace oz3
