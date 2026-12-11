// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/ui/movement.h"

#include <algorithm>
#include <cstdint>

#include "oz3/devices/keyboard/keyboard.h"

namespace oz3 {

Movement GetMovement(uint16_t key) {
  switch (key) {
    case kKeyUp:
      return Movement::kLineUp;
    case kKeyDown:
      return Movement::kLineDown;
    case kKeyPageUp:
      return Movement::kPageUp;
    case kKeyPageDown:
      return Movement::kPageDown;
    case kKeyHome:
      return Movement::kStart;
    case kKeyEnd:
      return Movement::kEnd;
    default:
      return Movement::kNone;
  }
}

int ApplyMovement(int position, Movement movement, int page, int last) {
  switch (movement) {
    case Movement::kNone:
      break;
    case Movement::kLineUp:
      --position;
      break;
    case Movement::kLineDown:
      ++position;
      break;
    case Movement::kPageUp:
      position -= page;
      break;
    case Movement::kPageDown:
      position += page;
      break;
    case Movement::kStart:
      position = 0;
      break;
    case Movement::kEnd:
      position = last;
      break;
  }
  return std::clamp(position, 0, std::max(last, 0));
}

int KeepInView(int top, int selected, int rows, int count) {
  rows = std::max(rows, 1);
  if (selected < top) {
    top = selected;
  } else if (selected >= top + rows) {
    top = selected - rows + 1;
  }
  return std::clamp(top, 0, std::max(count - rows, 0));
}

}  // namespace oz3
