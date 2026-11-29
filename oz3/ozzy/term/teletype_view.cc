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

#include "absl/log/check.h"
#include "oz3/devices/screen/screen.h"
#include "oz3/ozzy/term/console.h"

namespace oz3 {

TeletypeView::TeletypeView() { lines_.emplace_back(); }

void TeletypeView::Print(std::string_view output) {
  // Each character that changes neither the lines nor the print position
  // continues, so only changes are counted.
  for (const char character : output) {
    switch (character) {
      case '\a':
        bell_ = true;
        continue;
      case '\b':
        if (column_ == 0) {
          continue;
        }
        --column_;
        break;
      case '\t': {
        const int column = std::min((column_ / 8 + 1) * 8, kMaxColumns - 1);
        if (column == column_) {
          continue;
        }
        column_ = column;
        break;
      }
      case '\n':
        lines_.emplace_back();
        if (static_cast<int>(lines_.size()) > kMaxLines) {
          lines_.pop_front();
        }
        break;
      case '\r':
        if (column_ == 0) {
          continue;
        }
        column_ = 0;
        break;
      default: {
        if (character < 0x20 || character >= 0x7F) {
          continue;
        }
        std::string& line = lines_.back();
        const int next_column = std::min(column_ + 1, kMaxColumns - 1);
        if (next_column == column_ && column_ < static_cast<int>(line.size()) &&
            line[column_] == character) {
          continue;
        }
        if (static_cast<int>(line.size()) <= column_) {
          line.resize(column_ + 1, ' ');
        }
        line[column_] = character;
        column_ = next_column;
        break;
      }
    }
    ++change_count_;
  }
}

bool TeletypeView::TakeBell() { return std::exchange(bell_, false); }

ScreenPicture TeletypeView::GetPicture(ConsoleSize size) const {
  CHECK(size.columns > 0 && size.rows > 0) << "The view is empty";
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
    const int line_length = static_cast<int>(line.size());
    const int length =
        index == last_index ? std::max(line_length, column_ + 1) : line_length;
    const int line_rows =
        std::max((length + size.columns - 1) / size.columns, 1);
    if (index == last_index) {
      const int cursor_row = row - line_rows + column_ / size.columns;
      if (cursor_row >= 0) {
        picture.cursor_column = column_ % size.columns;
        picture.cursor_row = cursor_row;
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
