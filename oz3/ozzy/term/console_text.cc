// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/term/console_text.h"

#include <algorithm>
#include <cstdint>
#include <string>
#include <string_view>
#include <vector>

#include "absl/strings/str_cat.h"
#include "absl/types/span.h"
#include "gb/base/unicode.h"
#include "oz3/devices/screen/screen.h"
#include "oz3/ozzy/term/console.h"
#include "oz3/ozzy/term/console_layout.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"

namespace oz3 {

namespace {

//==============================================================================
// Virtual terminal sequences
//==============================================================================

// The start of a control sequence.
constexpr std::string_view kCsi = "\x1B[";

// The attributes text can show, each with its style's parameter.
struct ShownAttribute {
  uint8_t attribute;
  std::string_view parameter;
};
constexpr ShownAttribute kShownAttributes[] = {
    {kTextInverse, "7"},   {kTextFaint, "2"},     {kTextBlink, "5"},
    {kTextUnderline, "4"}, {kTextOverline, "53"},
};

// Returns the attributes of `cell` that text can show.
uint8_t GetShownAttributes(const TextCell& cell) {
  uint8_t attributes = 0;
  for (const ShownAttribute& shown : kShownAttributes) {
    attributes |= cell.attributes & shown.attribute;
  }
  return attributes;
}

// Appends the sequence that sets the console's style to `attributes`, from
// the default.
void AppendStyle(uint8_t attributes, std::string& text) {
  absl::StrAppend(&text, kCsi, "0");
  for (const ShownAttribute& shown : kShownAttributes) {
    if ((attributes & shown.attribute) != 0) {
      absl::StrAppend(&text, ";", shown.parameter);
    }
  }
  absl::StrAppend(&text, "m");
}

// Appends the sequence that moves the console's cursor to `column` and `row`,
// from 0.
void AppendMove(int column, int row, std::string& text) {
  absl::StrAppend(&text, kCsi, row + 1, ";", column + 1, "H");
}

// Returns whether `a` and `b` have the same cursor.
bool IsSameCursor(const TextContent& a, const TextContent& b) {
  const bool a_shown = a.cursor_mode == TextCursorMode::kFocus;
  const bool b_shown = b.cursor_mode == TextCursorMode::kFocus;
  if (!a_shown || !b_shown) {
    return a_shown == b_shown;
  }
  return a.cursor == b.cursor && a.cursor_style == b.cursor_style &&
         a.cursor_blinks == b.cursor_blinks;
}

// Appends the sequences that put the console's cursor where `picture`'s is,
// with its shape and blinking, or hide it.
void AppendCursor(const TextContent& picture, std::string& text) {
  if (picture.cursor_mode != TextCursorMode::kFocus) {
    absl::StrAppend(&text, kCsi, "?25l");
    return;
  }
  AppendMove(picture.cursor.column, picture.cursor.row, text);

  // The cursor shapes, each blinking and then steady. The console has no
  // inverse cursor, so it is a block.
  int shape = 1;
  if (picture.cursor_style == ScreenCursorStyle::kUnderline) {
    shape = 3;
  } else if (picture.cursor_style == ScreenCursorStyle::kLeftEdge) {
    shape = 5;
  }
  if (!picture.cursor_blinks) {
    ++shape;
  }
  absl::StrAppend(&text, kCsi, shape, " q", kCsi, "?25h");
}

// Returns whether `place`, with its border, covers `cell`.
bool Covers(const ConsoleViewPlace& place, TextPosition cell) {
  const int border = place.border == ViewBorder::kNone ? 0 : 1;
  return cell.column >= place.position.column - border &&
         cell.column < place.position.column + place.size.columns + border &&
         cell.row >= place.position.row - border &&
         cell.row < place.position.row + place.size.rows + border;
}

// Draws a custom cursor of `style` in `cell` with its attributes, so it shows
// whatever the cell's are: an underline as underline, unless the cell is
// underlined already, and the others (as the console can't draw a left edge)
// by inverting the cell. The cell doesn't blink, as the cursor blinks only as
// its view changes it.
void DrawCustomCursor(ScreenCursorStyle style, TextCell& cell) {
  cell.attributes &= ~kTextBlink;
  if (style == ScreenCursorStyle::kUnderline &&
      (cell.attributes & kTextUnderline) == 0) {
    cell.attributes |= kTextUnderline;
  } else {
    cell.attributes ^= kTextInverse;
  }
}

//==============================================================================
// Frames
//==============================================================================

// The lines out of each cell of a picture, toward each side: two bits each,
// a weight of 0 for none, 1 for single, and 2 for double.
using CellLines = std::vector<uint8_t>;
constexpr int kLeftLine = 0;
constexpr int kRightLine = 2;
constexpr int kUpLine = 4;
constexpr int kDownLine = 6;

// Returns the weight of `cell_lines`' line at `side` (one of the k*Line
// constants).
int GetLine(uint8_t cell_lines, int side) { return (cell_lines >> side) & 3; }

// Adds a line of `weight` out of the cell at `position` toward `side`, unless
// the cell is outside `size`. A line already there keeps the greater weight.
void AddLineSide(ConsoleSize size, TextPosition position, int side, int weight,
                 CellLines& lines) {
  if (position.column < 0 || position.column >= size.columns ||
      position.row < 0 || position.row >= size.rows) {
    return;
  }
  uint8_t& cell_lines = lines[position.row * size.columns + position.column];
  if (weight > GetLine(cell_lines, side)) {
    cell_lines =
        static_cast<uint8_t>((cell_lines & ~(3 << side)) | (weight << side));
  }
}

// Adds a line of `weight` from the cell at `from` to the cell `length` cells
// right of it if `across`, or else below it.
void AddLine(ConsoleSize size, TextPosition from, int length, bool across,
             int weight, CellLines& lines) {
  for (int index = 0; index <= length; ++index) {
    TextPosition position = from;
    (across ? position.column : position.row) += index;
    if (index > 0) {
      AddLineSide(size, position, across ? kLeftLine : kUpLine, weight, lines);
    }
    if (index < length) {
      AddLineSide(size, position, across ? kRightLine : kDownLine, weight,
                  lines);
    }
  }
}

// The box characters for the sides a cell's lines go toward, by a mask of 1
// for left, 2 for right, 4 for up, and 8 for down. Each has four: single
// lines, double along the row only, double along the column only, and double
// lines.
constexpr char32_t kBoxCharacters[16][4] = {
    {U' ', U' ', U' ', U' '},
    {U'\u2500', U'\u2550', U'\u2500', U'\u2550'},  // Left.
    {U'\u2500', U'\u2550', U'\u2500', U'\u2550'},  // Right.
    {U'\u2500', U'\u2550', U'\u2500', U'\u2550'},  // Left and right.
    {U'\u2502', U'\u2502', U'\u2551', U'\u2551'},  // Up.
    {U'\u2518', U'\u255B', U'\u255C', U'\u255D'},  // Up and left.
    {U'\u2514', U'\u2558', U'\u2559', U'\u255A'},  // Up and right.
    {U'\u2534', U'\u2567', U'\u2568', U'\u2569'},  // Up and across.
    {U'\u2502', U'\u2502', U'\u2551', U'\u2551'},  // Down.
    {U'\u2510', U'\u2555', U'\u2556', U'\u2557'},  // Down and left.
    {U'\u250C', U'\u2552', U'\u2553', U'\u2554'},  // Down and right.
    {U'\u252C', U'\u2564', U'\u2565', U'\u2566'},  // Down and across.
    {U'\u2502', U'\u2502', U'\u2551', U'\u2551'},  // Up and down.
    {U'\u2524', U'\u2561', U'\u2562', U'\u2563'},  // Down, up, and left.
    {U'\u251C', U'\u255E', U'\u255F', U'\u2560'},  // Down, up, and right.
    {U'\u253C', U'\u256A', U'\u256B', U'\u256C'},  // All four.
};

// Returns the box character that draws `cell_lines`, which aren't none.
char32_t GetBoxCharacter(uint8_t cell_lines) {
  const int left = GetLine(cell_lines, kLeftLine);
  const int right = GetLine(cell_lines, kRightLine);
  const int up = GetLine(cell_lines, kUpLine);
  const int down = GetLine(cell_lines, kDownLine);
  const int sides = (left > 0 ? 1 : 0) | (right > 0 ? 2 : 0) |
                    (up > 0 ? 4 : 0) | (down > 0 ? 8 : 0);
  const int weights =
      (std::max(left, right) == 2 ? 1 : 0) | (std::max(up, down) == 2 ? 2 : 0);
  return kBoxCharacters[sides][weights];
}

// Writes `frame`'s tabs' names in its top line (see ComposeConsoleText).
void WriteTabs(const ConsoleFrame& frame, TextContent& picture) {
  const int end = frame.position.column + frame.size.columns;
  const int row = frame.position.row - 1;
  const bool titled = frame.tabs.size() == 1;
  int column = frame.position.column;
  for (const std::string_view tab : frame.tabs) {
    if (tab.empty()) {
      continue;
    }
    const std::string text = absl::StrCat(" ", tab, " ");
    const int cells = std::min(GetTextCellCount(text), end - column);
    if (cells <= 0) {
      return;
    }
    WriteText(picture, {.column = column, .row = row},
              GetTextCells(text, cells),
              !titled && tab == frame.selected_tab ? kTextInverse : 0);
    column += cells + 1;
  }
}

// Draws `frames` in `picture` (see ComposeConsoleText), which is `size`.
void DrawFrames(absl::Span<const ConsoleFrame> frames, ConsoleSize size,
                TextContent& picture) {
  CellLines lines(size.columns * size.rows);
  for (const ConsoleFrame& frame : frames) {
    const int weight = frame.focused ? 2 : 1;
    const TextPosition top_left = {.column = frame.position.column - 1,
                                   .row = frame.position.row - 1};
    const int width = frame.size.columns + 1;
    const int height = frame.size.rows + 1;
    AddLine(size, top_left, width, /*across=*/true, weight, lines);
    AddLine(size, {.column = top_left.column, .row = top_left.row + height},
            width, /*across=*/true, weight, lines);
    AddLine(size, top_left, height, /*across=*/false, weight, lines);
    AddLine(size, {.column = top_left.column + width, .row = top_left.row},
            height, /*across=*/false, weight, lines);
    const bool side_by_side = frame.area == ViewArea::kBottom;
    for (const int split : frame.splits) {
      if (side_by_side) {
        AddLine(size, {.column = split, .row = top_left.row}, height,
                /*across=*/false, 1, lines);
      } else {
        AddLine(size, {.column = top_left.column, .row = split}, width,
                /*across=*/true, 1, lines);
      }
    }
  }
  for (int index = 0; index < static_cast<int>(lines.size()); ++index) {
    if (lines[index] != 0) {
      picture.cells[index] = {.code_point = GetBoxCharacter(lines[index])};
    }
  }
  for (const ConsoleFrame& frame : frames) {
    WriteTabs(frame, picture);
  }
}

}  // namespace

//==============================================================================
// Console text
//==============================================================================

void ComposeConsoleText(const ConsoleLayout& layout, const View* key_focus,
                        ConsoleSize size, TextContent& picture) {
  ResetTextContent(picture, {.columns = size.columns, .rows = size.rows});
  DrawFrames(layout.frames, size, picture);
  for (const ConsoleViewPlace& place : layout.places) {
    const TextContent& text = place.view->GetText(place.size);
    for (int row = 0; row < place.size.rows; ++row) {
      const auto first = text.cells.begin() + row * place.size.columns;
      std::copy(first, first + place.size.columns,
                picture.cells.begin() +
                    (place.position.row + row) * size.columns +
                    place.position.column);
    }
    WriteTextFrame(picture, place.position, place.size, place.border);
    if (picture.cursor_mode == TextCursorMode::kFocus &&
        Covers(place, picture.cursor)) {
      picture.cursor_mode = TextCursorMode::kNone;
    }

    // A custom cursor is drawn in the cells, so a view placed later covers it
    // as it does the rest of them.
    if (text.cursor_mode == TextCursorMode::kNone ||
        (text.cursor_mode == TextCursorMode::kFocus &&
         place.view != key_focus) ||
        text.cursor.column < 0 || text.cursor.column >= place.size.columns ||
        text.cursor.row < 0 || text.cursor.row >= place.size.rows) {
      continue;
    }
    const TextPosition cursor = {
        .column = place.position.column + text.cursor.column,
        .row = place.position.row + text.cursor.row};
    if (text.cursor_mode == TextCursorMode::kCustom) {
      DrawCustomCursor(
          text.cursor_style,
          picture.cells[cursor.row * size.columns + cursor.column]);
    } else {
      picture.cursor_mode = TextCursorMode::kFocus;
      picture.cursor = cursor;
      picture.cursor_style = text.cursor_style;
      picture.cursor_blinks = text.cursor_blinks;
    }
  }
}

std::string DrawConsoleText(const TextContent& picture,
                            const TextContent* last) {
  const bool draw_all = last == nullptr || last->size != picture.size;
  const int columns = picture.size.columns;

  // The cursor is hidden while the rows are drawn, so it doesn't flicker
  // across them, and then put where it belongs.
  std::string text;
  if (draw_all) {
    absl::StrAppend(&text, kCsi, "?25l", kCsi, "2J");
  }
  for (int row = 0; row < picture.size.rows; ++row) {
    const auto first = picture.cells.begin() + row * columns;
    const auto end = first + columns;
    if (!draw_all &&
        std::equal(first, end, last->cells.begin() + row * columns)) {
      continue;
    }
    if (text.empty()) {
      absl::StrAppend(&text, kCsi, "?25l");
    }

    // The console's style is the default between rows, and after the text.
    AppendMove(0, row, text);
    uint8_t style = 0;
    for (auto cell = first; cell != end; ++cell) {
      const uint8_t attributes = GetShownAttributes(*cell);
      if (attributes != style) {
        AppendStyle(attributes, text);
        style = attributes;
      }
      gb::AppendUtf8(&text, cell->code_point);
    }
    if (style != 0) {
      AppendStyle(0, text);
    }
  }
  if (text.empty() && IsSameCursor(picture, *last)) {
    return text;
  }
  AppendCursor(picture, text);
  return text;
}

}  // namespace oz3
