// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/ui/text_content.h"

#include <cstdint>
#include <limits>
#include <optional>
#include <string>
#include <string_view>

#include "absl/log/check.h"
#include "absl/strings/str_cat.h"
#include "absl/strings/str_split.h"
#include "gb/base/unicode.h"

namespace oz3 {

namespace {

// The code point of a byte that isn't valid UTF-8: the replacement character.
constexpr char32_t kReplacementCodePoint = U'\uFFFD';

// The box characters of a frame, for kNormal and kBold.
struct FrameCodePoints {
  char32_t top_left;
  char32_t top_right;
  char32_t bottom_left;
  char32_t bottom_right;
  char32_t horizontal;
  char32_t vertical;
};

// Box drawing light corners (top left, top right, bottom left, bottom right),
// then the light horizontal and vertical lines.
constexpr FrameCodePoints kNormalFrame = {U'\u250C', U'\u2510', U'\u2514',
                                          U'\u2518', U'\u2500', U'\u2502'};

// The same in double lines.
constexpr FrameCodePoints kBoldFrame = {U'\u2554', U'\u2557', U'\u255A',
                                        U'\u255D', U'\u2550', U'\u2551'};

// Removes the first cell's code point from the front of `text`, and returns
// it: the replacement character for a byte that isn't valid UTF-8.
char32_t ConsumeCellCodePoint(std::string_view* text) {
  if (std::optional<char32_t> code_point = gb::ConsumeCodePoint(text);
      code_point.has_value()) {
    return *code_point;
  }
  text->remove_prefix(1);
  return kReplacementCodePoint;
}

// Returns the cell at `position`, or null if it is outside the content.
TextCell* GetCell(TextContent& content, TextPosition position) {
  if (position.column < 0 || position.column >= content.size.columns ||
      position.row < 0 || position.row >= content.size.rows) {
    return nullptr;
  }
  DCHECK_EQ(static_cast<int>(content.cells.size()),
            content.size.columns * content.size.rows);
  return &content.cells[position.row * content.size.columns + position.column];
}

// Sets the cell at `position`, if it is inside the content.
void SetCell(TextContent& content, TextPosition position, char32_t code_point,
             uint8_t attributes) {
  TextCell* cell = GetCell(content, position);
  if (cell != nullptr) {
    *cell = {.code_point = code_point, .attributes = attributes};
  }
}

}  // namespace

//==============================================================================
// Writing text content
//==============================================================================

void ResetTextContent(TextContent& content, TextSize size) {
  CHECK(size.columns >= 0 && size.rows >= 0);
  CHECK_LE(int64_t{size.columns} * size.rows, std::numeric_limits<int>::max());
  content.size = size;
  content.cells.assign(size.columns * size.rows, TextCell());
  content.cursor_mode = TextCursorMode::kNone;
  content.cursor = {};
  content.cursor_style = ScreenCursorStyle::kBlock;
  content.cursor_blinks = true;
}

int GetTextCellCount(std::string_view text) {
  int count = 0;
  while (!text.empty()) {
    ConsumeCellCodePoint(&text);
    ++count;
  }
  return count;
}

std::string_view GetTextCells(std::string_view text, int cells) {
  std::string_view rest = text;
  for (; cells > 0 && !rest.empty(); --cells) {
    ConsumeCellCodePoint(&rest);
  }
  return text.substr(0, text.size() - rest.size());
}

std::string ExpandTabs(std::string_view text, int tab_cells) {
  CHECK_GT(tab_cells, 0);
  std::string expanded;
  expanded.reserve(text.size());
  int cells = 0;
  bool first = true;
  for (const std::string_view part : absl::StrSplit(text, '\t')) {
    if (!first) {
      const int spaces = tab_cells - cells % tab_cells;
      expanded.append(spaces, ' ');
      cells += spaces;
    }
    first = false;
    absl::StrAppend(&expanded, part);
    cells += GetTextCellCount(part);
  }
  return expanded;
}

void WriteText(TextContent& content, TextPosition position,
               std::string_view text, uint8_t attributes) {
  if (position.row < 0 || position.row >= content.size.rows) {
    return;
  }
  for (; !text.empty() && position.column < content.size.columns;
       ++position.column) {
    SetCell(content, position, ConsumeCellCodePoint(&text), attributes);
  }
}

void WriteCenteredText(TextContent& content, int row, std::string_view text,
                       uint8_t attributes) {
  const int column = (content.size.columns - GetTextCellCount(text)) / 2;
  WriteText(content, {.column = column, .row = row}, text, attributes);
}

void SetTextAttributes(TextContent& content, int row, uint8_t attributes) {
  if (row < 0 || row >= content.size.rows) {
    return;
  }
  DCHECK_EQ(static_cast<int>(content.cells.size()),
            content.size.columns * content.size.rows);
  const int start = row * content.size.columns;
  for (int column = 0; column < content.size.columns; ++column) {
    content.cells[start + column].attributes = attributes;
  }
}

void WriteTextFrame(TextContent& content, TextPosition position, TextSize size,
                    ViewBorder border) {
  if (border == ViewBorder::kNone) {
    return;
  }
  const FrameCodePoints& frame =
      (border == ViewBorder::kBold ? kBoldFrame : kNormalFrame);
  const int left = position.column - 1;
  const int right = position.column + size.columns;
  const int top = position.row - 1;
  const int bottom = position.row + size.rows;
  SetCell(content, {left, top}, frame.top_left, 0);
  SetCell(content, {right, top}, frame.top_right, 0);
  SetCell(content, {left, bottom}, frame.bottom_left, 0);
  SetCell(content, {right, bottom}, frame.bottom_right, 0);
  for (int column = position.column; column < right; ++column) {
    SetCell(content, {column, top}, frame.horizontal, 0);
    SetCell(content, {column, bottom}, frame.horizontal, 0);
  }
  for (int row = position.row; row < bottom; ++row) {
    SetCell(content, {left, row}, frame.vertical, 0);
    SetCell(content, {right, row}, frame.vertical, 0);
  }
}

}  // namespace oz3
