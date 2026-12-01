// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/teletype_view.h"

#include <algorithm>
#include <cstdint>
#include <string>
#include <string_view>
#include <utility>

#include "oz3/ozzy/app/view.h"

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

void TeletypeView::LayOut(TextContent& content) const {
  const TextSize size = content.size;
  if (size.columns <= 0 || size.rows <= 0) {
    return;
  }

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
        content.cursor = {.column = column_ % size.columns, .row = cursor_row};
      }
    }
    for (int part = line_rows - 1; part >= 0 && row > 0; --part) {
      --row;
      const int start = std::min(part * size.columns, line_length);
      const int end = std::min(start + size.columns, line_length);
      TextCell* const cells = &content.cells[row * size.columns];
      for (int column = start; column < end; ++column) {
        cells[column - start].code_point = static_cast<uint8_t>(line[column]);
      }
    }
  }
}

}  // namespace oz3
