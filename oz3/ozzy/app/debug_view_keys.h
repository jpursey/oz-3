// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_DEBUG_VIEW_KEYS_H_
#define OZ3_OZZY_APP_DEBUG_VIEW_KEYS_H_

#include <cstdint>

namespace oz3 {

// Returns whether the typed key event `key` (see keyboard.h) is the letter L,
// which hides and shows a debugger view's labels, in either case (as Caps Lock
// types it), with no modifier, Shift included.
inline bool IsLabelsKey(uint16_t key) { return key == 'L' || key == 'l'; }

}  // namespace oz3

#endif  // OZ3_OZZY_APP_DEBUG_VIEW_KEYS_H_
