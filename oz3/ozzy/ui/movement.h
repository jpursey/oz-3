// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_UI_MOVEMENT_H_
#define OZ3_OZZY_UI_MOVEMENT_H_

#include <cstdint>

namespace oz3 {

// A movement a view's keys ask for, which the view decides the meaning of: a
// row scrolled, a selection moved, or a cursor moved.
enum class Movement {
  kNone,
  kLineUp,
  kLineDown,
  kPageUp,
  kPageDown,
  kStart,
  kEnd,
};

// Returns the movement of the typed key `key` (see keyboard.h): Up, Down,
// PageUp, PageDown, Home, and End, with no modifiers. Any other key, a
// modified one included, is kNone.
Movement GetMovement(uint16_t key);

// Returns `position` moved by `movement` a line or `page` lines at a time, or
// to the start or end, within 0 to `last`.
int ApplyMovement(int position, Movement movement, int page, int last);

// Returns the top line of `rows` rows (at least 1) that keeps `selected` in
// view: `top` if it does, or else the selected line at the top or bottom,
// whichever is nearer. With `count` lines, no rows are left empty below the
// last line while lines above it are hidden.
int KeepInView(int top, int selected, int rows, int count);

}  // namespace oz3

#endif  // OZ3_OZZY_UI_MOVEMENT_H_
