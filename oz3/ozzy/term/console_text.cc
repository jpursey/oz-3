// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/term/console_text.h"

#include <algorithm>
#include <cstdint>
#include <string>
#include <string_view>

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
  const int border = place.view->GetBorder() == ViewBorder::kNone ? 0 : 1;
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

}  // namespace

//==============================================================================
// Console text
//==============================================================================

void ComposeConsoleText(absl::Span<const ConsoleViewPlace> places,
                        const View* key_focus, ConsoleSize size,
                        TextContent& picture) {
  ResetTextContent(picture, {.columns = size.columns, .rows = size.rows});
  for (const ConsoleViewPlace& place : places) {
    const TextContent& text = place.view->GetText(place.size);
    for (int row = 0; row < place.size.rows; ++row) {
      const auto first = text.cells.begin() + row * place.size.columns;
      std::copy(first, first + place.size.columns,
                picture.cells.begin() +
                    (place.position.row + row) * size.columns +
                    place.position.column);
    }
    WriteTextFrame(picture, place.position, place.size,
                   place.view->GetBorder());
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
