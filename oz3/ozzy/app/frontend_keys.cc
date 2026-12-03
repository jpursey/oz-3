// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/frontend_keys.h"

#include <cstdint>

#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/ui/keys.h"

namespace oz3 {

bool IsQuitKey(uint16_t key) {
  return (key & ~kKeyShift) == (CtrlKey('Q') | kKeyAlt);
}

bool IsPanelKey(uint16_t key) {
  return (key & ~kKeyShift) == (CtrlKey('P') | kKeyAlt);
}

}  // namespace oz3
