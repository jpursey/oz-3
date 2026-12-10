// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/term/console_text.h"

#include <algorithm>
#include <array>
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

// The sides of a cell a line goes toward.
enum CellSide { kLeft, kRight, kUp, kDown };

// The weights of the lines out of a cell of a picture, by side: 0 for none, 1
// for single, and 2 for double.
using CellLines = std::array<int, 4>;

// Adds a line of `weight` out of the cell at `position` toward `side`, unless
// the cell is outside `size`. A line already there keeps the greater weight.
void AddLineSide(ConsoleSize size, TextPosition position, CellSide side,
                 int weight, std::vector<CellLines>& lines) {
  if (position.column < 0 || position.column >= size.columns ||
      position.row < 0 || position.row >= size.rows) {
    return;
  }
  int& line = lines[position.row * size.columns + position.column][side];
  line = std::max(line, weight);
}

// Adds a line of `weight` from the cell at `from` to the cell `length` cells
// right of it if `across`, or else below it.
void AddLine(ConsoleSize size, TextPosition from, int length, bool across,
             int weight, std::vector<CellLines>& lines) {
  for (int index = 0; index <= length; ++index) {
    TextPosition position = from;
    if (across) {
      position.column += index;
    } else {
      position.row += index;
    }
    if (index > 0) {
      AddLineSide(size, position, across ? kLeft : kUp, weight, lines);
    }
    if (index < length) {
      AddLineSide(size, position, across ? kRight : kDown, weight, lines);
    }
  }
}

// The box characters for the sides a cell's lines go toward, by a mask of 1
// for left, 2 for right, 4 for up, and 8 for down: single, and double.
constexpr char32_t kBoxCharacters[16][2] = {
    {U' ', U' '},           {U'\u2500', U'\u2550'},  // Left.
    {U'\u2500', U'\u2550'},                          // Right.
    {U'\u2500', U'\u2550'},                          // Left and right.
    {U'\u2502', U'\u2551'},                          // Up.
    {U'\u2518', U'\u255D'},                          // Up and left.
    {U'\u2514', U'\u255A'},                          // Up and right.
    {U'\u2534', U'\u2569'},                          // Up and across.
    {U'\u2502', U'\u2551'},                          // Down.
    {U'\u2510', U'\u2557'},                          // Down and left.
    {U'\u250C', U'\u2554'},                          // Down and right.
    {U'\u252C', U'\u2566'},                          // Down and across.
    {U'\u2502', U'\u2551'},                          // Up and down.
    {U'\u2524', U'\u2563'},                          // Down, up, and left.
    {U'\u251C', U'\u2560'},                          // Down, up, and right.
    {U'\u253C', U'\u256C'},                          // All four.
};

// Returns whether the cell at `position` of `lines`, which is `size`, is on a
// double line.
bool IsDoubleCell(absl::Span<const CellLines> lines, ConsoleSize size,
                  TextPosition position) {
  if (position.column < 0 || position.column >= size.columns ||
      position.row < 0 || position.row >= size.rows) {
    return false;
  }
  for (const int weight :
       lines[position.row * size.columns + position.column]) {
    if (weight == 2) {
      return true;
    }
  }
  return false;
}

// Returns the box character for the cell at `position` of `lines`, which is
// `size`, or a space for none. A cell on a double line draws only its double
// lines, so a double box stays whole, and a single line stops short of a
// double one rather than joining it, as Unicode's characters that mix them
// don't join well.
char32_t GetBoxCharacter(absl::Span<const CellLines> lines, ConsoleSize size,
                         TextPosition position) {
  const CellLines& cell = lines[position.row * size.columns + position.column];
  const bool is_double = IsDoubleCell(lines, size, position);
  const TextPosition neighbors[] = {
      {.column = position.column - 1, .row = position.row},
      {.column = position.column + 1, .row = position.row},
      {.column = position.column, .row = position.row - 1},
      {.column = position.column, .row = position.row + 1}};
  int sides = 0;
  for (const CellSide side : {kLeft, kRight, kUp, kDown}) {
    bool drawn = false;
    if (is_double) {
      // Only the double lines, so the double box stays whole.
      drawn = cell[side] == 2;
    } else if (cell[side] == 1) {
      // A single line stops short of a double one.
      drawn = !IsDoubleCell(lines, size, neighbors[side]);
    }
    if (drawn) {
      sides |= 1 << side;
    }
  }
  const int weight = is_double ? 1 : 0;
  return kBoxCharacters[sides][weight];
}

// Writes `name` in a frame's line, with a space either side, from `at` to at
// most the column `end`. Returns the cells written, none if it has no room.
int WriteFrameName(std::string_view name, TextPosition at, int end,
                   uint8_t attributes, TextContent& picture) {
  const std::string text = absl::StrCat(" ", name, " ");
  const int cells = std::min(GetTextCellCount(text), end - at.column);
  if (cells <= 0) {
    return 0;
  }
  WriteText(picture, at, GetTextCells(text, cells), attributes);
  return cells;
}

// Writes `frame`'s tabs' names in its top line, each with a space either side
// and a line between, cut off at its right corner. With more than one tab, the
// selected tab's name is inverse.
void WriteTabs(const ConsoleFrame& frame, TextContent& picture) {
  const int end = frame.position.column + frame.size.columns;
  const bool titled = frame.tabs.size() == 1;
  int column = frame.position.column;
  for (const std::string_view tab : frame.tabs) {
    if (tab.empty()) {
      continue;
    }
    uint8_t attributes = 0;
    if (!titled && tab == frame.selected_tab) {
      attributes = kTextInverse;
    }
    const int cells =
        WriteFrameName(tab, {.column = column, .row = frame.position.row - 1},
                       end, attributes, picture);
    if (cells == 0) {
      return;
    }
    column += cells + 1;
  }
}

// Writes the titles of `frame`'s splits in their lines, as a tab's name is
// written.
void WriteSplitTitles(const ConsoleFrame& frame, TextContent& picture) {
  const int end = frame.position.column + frame.size.columns;
  for (const ConsoleSplit& split : frame.splits) {
    if (!split.title.empty()) {
      WriteFrameName(split.title,
                     {.column = frame.position.column, .row = split.at}, end, 0,
                     picture);
    }
  }
}

// Adds the four lines of `weight` around the cells at `position` of `inside`.
void AddBox(ConsoleSize size, TextPosition position, TextSize inside,
            int weight, std::vector<CellLines>& lines) {
  const TextPosition top_left = {.column = position.column - 1,
                                 .row = position.row - 1};
  const int width = inside.columns + 1;
  const int height = inside.rows + 1;
  AddLine(size, top_left, width, /*across=*/true, weight, lines);
  AddLine(size, {.column = top_left.column, .row = top_left.row + height},
          width, /*across=*/true, weight, lines);
  AddLine(size, top_left, height, /*across=*/false, weight, lines);
  AddLine(size, {.column = top_left.column + width, .row = top_left.row},
          height, /*across=*/false, weight, lines);
}

// Adds the double box of `frame`'s focused part: the cells between the splits
// either side of it, or the frame's own lines.
void AddFocusBox(ConsoleSize size, const ConsoleFrame& frame,
                 std::vector<CellLines>& lines) {
  TextPosition position = frame.position;
  TextSize inside = frame.size;
  if (frame.focus_part >= 0) {
    int begin = frame.side_by_side ? position.column : position.row;
    int end = begin + (frame.side_by_side ? inside.columns : inside.rows);
    if (frame.focus_part > 0) {
      begin = frame.splits[frame.focus_part - 1].at + 1;
    }
    if (frame.focus_part < static_cast<int>(frame.splits.size())) {
      end = frame.splits[frame.focus_part].at;
    }
    if (frame.side_by_side) {
      position.column = begin;
      inside.columns = end - begin;
    } else {
      position.row = begin;
      inside.rows = end - begin;
    }
  }
  AddBox(size, position, inside, 2, lines);
}

// Draws `frames` in `picture`, which is `size`: single lines joined where they
// meet, and the focused part of the focused area a whole double box, including
// the lines it shares (see GetBoxCharacter). The other lines between an area's
// views are single.
void DrawFrames(absl::Span<const ConsoleFrame> frames, ConsoleSize size,
                TextContent& picture) {
  std::vector<CellLines> lines(size.columns * size.rows);
  for (const ConsoleFrame& frame : frames) {
    AddBox(size, frame.position, frame.size, 1, lines);
    for (const ConsoleSplit& split : frame.splits) {
      if (frame.side_by_side) {
        AddLine(size, {.column = split.at, .row = frame.position.row - 1},
                frame.size.rows + 1, /*across=*/false, 1, lines);
      } else {
        AddLine(size, {.column = frame.position.column - 1, .row = split.at},
                frame.size.columns + 1, /*across=*/true, 1, lines);
      }
    }
    if (frame.focused) {
      AddFocusBox(size, frame, lines);
    }
  }
  for (int row = 0; row < size.rows; ++row) {
    for (int column = 0; column < size.columns; ++column) {
      const char32_t code_point =
          GetBoxCharacter(lines, size, {.column = column, .row = row});
      if (code_point != U' ') {
        picture.cells[row * size.columns + column] = {.code_point = code_point};
      }
    }
  }
  for (const ConsoleFrame& frame : frames) {
    WriteTabs(frame, picture);
    WriteSplitTitles(frame, picture);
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
