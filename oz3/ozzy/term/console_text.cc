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
#include "absl/strings/str_join.h"
#include "absl/types/span.h"
#include "gb/base/unicode.h"
#include "oz3/devices/screen/screen.h"
#include "oz3/ozzy/app/character_code_point.h"

namespace oz3 {

namespace {

//==============================================================================
// Virtual terminal sequences
//==============================================================================

// The start of a control sequence.
constexpr std::string_view kCsi = "\x1B[";

// The attributes text can show, each with its style's parameter.
struct ShownAttribute {
  uint16_t attribute;
  std::string_view parameter;
};
constexpr ShownAttribute kShownAttributes[] = {
    {kScreenInverse, "7"},    {kScreenHalfIntensity, "2"}, {kScreenBlink, "5"},
    {kScreenLineBottom, "4"}, {kScreenLineTop, "53"},
};

// Returns the attributes of `cell` that text can show.
uint16_t GetShownAttributes(uint16_t cell) {
  uint16_t attributes = 0;
  for (const ShownAttribute& shown : kShownAttributes) {
    attributes |= cell & shown.attribute;
  }
  return attributes;
}

// Appends the sequence that sets the console's style to `attributes`, from
// the default.
void AppendStyle(uint16_t attributes, std::string& text) {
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
bool IsSameCursor(const ScreenPicture& a, const ScreenPicture& b) {
  return a.cursor_column == b.cursor_column && a.cursor_row == b.cursor_row &&
         a.cursor_mode == b.cursor_mode && a.cursor_style == b.cursor_style;
}

// Appends the sequences that put the console's cursor where `picture`'s is,
// with its shape and blinking, or hide it.
void AppendCursor(const ScreenPicture& picture, std::string& text) {
  if (picture.cursor_mode == ScreenCursorMode::kOff) {
    absl::StrAppend(&text, kCsi, "?25l");
    return;
  }
  AppendMove(picture.cursor_column, picture.cursor_row, text);

  // The cursor shapes, each blinking and then steady. The console has no
  // inverse cursor, so it is a block.
  int shape = 1;
  if (picture.cursor_style == ScreenCursorStyle::kUnderline) {
    shape = 3;
  } else if (picture.cursor_style == ScreenCursorStyle::kLeftEdge) {
    shape = 5;
  }
  if (picture.cursor_mode == ScreenCursorMode::kOn) {
    ++shape;
  }
  absl::StrAppend(&text, kCsi, shape, " q", kCsi, "?25h");
}

}  // namespace

//==============================================================================
// Console text
//==============================================================================

std::string DrawConsoleText(const ScreenPicture& picture,
                            const ScreenPicture* last) {
  const bool draw_all = last == nullptr || last->columns != picture.columns ||
                        last->rows != picture.rows;

  // The cursor is hidden while the rows are drawn, so it doesn't flicker
  // across them, and then put where it belongs.
  std::string text;
  if (draw_all) {
    absl::StrAppend(&text, kCsi, "?25l", kCsi, "2J");
  }
  for (int row = 0; row < picture.rows; ++row) {
    const auto first = picture.cells.begin() + row * picture.columns;
    const auto end = first + picture.columns;
    if (!draw_all &&
        std::equal(first, end, last->cells.begin() + row * picture.columns)) {
      continue;
    }
    if (text.empty()) {
      absl::StrAppend(&text, kCsi, "?25l");
    }

    // The console's style is the default between rows, and after the text.
    AppendMove(0, row, text);
    uint16_t style = 0;
    for (auto cell = first; cell != end; ++cell) {
      const uint16_t attributes = GetShownAttributes(*cell);
      if (attributes != style) {
        AppendStyle(attributes, text);
        style = attributes;
      }
      gb::AppendUtf8(&text, GetCharacterCodePoint(*cell & 0xFF));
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

std::string DrawConsoleLines(absl::Span<const std::string> lines) {
  return absl::StrCat(kCsi, "?25l", kCsi, "2J", kCsi, "H",
                      absl::StrJoin(lines, "\r\n"));
}

}  // namespace oz3
