// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_UI_TEXT_CONTENT_H_
#define OZ3_OZZY_UI_TEXT_CONTENT_H_

#include <cstdint>
#include <string>
#include <string_view>
#include <vector>

#include "oz3/devices/screen/screen.h"

namespace oz3 {

//==============================================================================
// Text content
//==============================================================================

// A size, and a position from the top left, in cells.
struct TextSize {
  bool operator==(const TextSize&) const = default;

  int columns = 0;
  int rows = 0;
};
struct TextPosition {
  bool operator==(const TextPosition&) const = default;

  int column = 0;
  int row = 0;
};

// The attributes of a text cell, which are a screen cell's high byte (see
// screen.h), so a screen's cells keep theirs. These are the ones text shows;
// a frontend leaves out the rest (the alternate glyphs, and the left and right
// lines).
inline constexpr uint8_t kTextInverse = kScreenInverse >> 8;
inline constexpr uint8_t kTextFaint = kScreenHalfIntensity >> 8;
inline constexpr uint8_t kTextBlink = kScreenBlink >> 8;
inline constexpr uint8_t kTextUnderline = kScreenLineBottom >> 8;
inline constexpr uint8_t kTextOverline = kScreenLineTop >> 8;

// A cell of text content: one code point (a Unicode scalar value, as the
// writing functions always give), and its attributes (the kText constants
// above). A frontend encodes the code point as it draws it.
struct TextCell {
  bool operator==(const TextCell&) const = default;

  char32_t code_point = U' ';
  uint8_t attributes = 0;
};
static_assert(sizeof(TextCell) <= 8, "A text cell is small, with no heap");

// How text content's cursor is shown.
enum class TextCursorMode {
  // No cursor.
  kNone,

  // Where typing goes, which a frontend shows with its own cursor (such as the
  // terminal's), only while the view is focused and takes keys (see
  // ViewSet::GetKeyFocus). It blinks if `cursor_blinks`.
  kFocus,

  // Part of what the view shows, which a frontend draws in the view's cells
  // in its style, whatever has focus. It never blinks by itself: a view blinks
  // it by changing between kNone and kCustom.
  kCustom,
};

// A view's content as text at a size: size.columns * size.rows cells, row by
// row, and its cursor, if it has one where it is shown. Content is kept and
// written in place (see ResetTextContent), so its cells' storage is reused
// from one layout to the next.
struct TextContent {
  bool operator==(const TextContent&) const = default;

  TextSize size;
  std::vector<TextCell> cells;

  // The cursor: its position, style, and whether it blinks, which have no
  // meaning while its mode is kNone, and whether it blinks only for kFocus.
  TextCursorMode cursor_mode = TextCursorMode::kNone;
  TextPosition cursor;
  ScreenCursorStyle cursor_style = ScreenCursorStyle::kBlock;
  bool cursor_blinks = true;
};

//==============================================================================
// Writing text content
//==============================================================================

// Functions that views lay out their text with. Each code point of `text`
// (UTF-8) is one cell, and a byte that isn't valid UTF-8 is one cell of
// U+FFFD. Whatever falls outside the content is cut off.

// Makes `content` of `size`, with every cell a space with no attributes, and
// no cursor (kNone, with the default position and style). Its cells' storage is
// reused, so it allocates only to grow.
void ResetTextContent(TextContent& content, TextSize size);

// Returns the number of cells `text` takes.
int GetTextCellCount(std::string_view text);

// Returns the start of `text` that takes its first `cells` cells, or all of it
// if it takes fewer.
std::string_view GetTextCells(std::string_view text, int cells);

// Returns `text` with each tab as the spaces to the next tab stop, one every
// `tab_cells` cells, which must be at least 1, counting cells as
// GetTextCellCount does.
std::string ExpandTabs(std::string_view text, int tab_cells);

// Writes `text` from `position` rightward, with `attributes` on each of its
// cells.
void WriteText(TextContent& content, TextPosition position,
               std::string_view text, uint8_t attributes = 0);

// Writes `text` on `row`, centered in the content's width, with any odd cell
// on the right. Text wider than the content shows its middle.
void WriteCenteredText(TextContent& content, int row, std::string_view text,
                       uint8_t attributes = 0);

// Sets the attributes of every cell on `row` to `attributes`.
void SetTextAttributes(TextContent& content, int row, uint8_t attributes);

// How a frontend frames a view, outside its size: none, single-line, or
// double-line box characters.
enum class ViewBorder { kNone, kNormal, kBold };

// Writes a frame of box characters (single-line for kNormal, double-line for
// kBold, and none for kNone) around the area at `position` of `size`, in the
// cells just outside it, with no attributes.
void WriteTextFrame(TextContent& content, TextPosition position, TextSize size,
                    ViewBorder border);

}  // namespace oz3

#endif  // OZ3_OZZY_UI_TEXT_CONTENT_H_
