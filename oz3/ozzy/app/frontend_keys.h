// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_FRONTEND_KEYS_H_
#define OZ3_OZZY_APP_FRONTEND_KEYS_H_

#include <cstdint>
#include <vector>

#include "oz3/ozzy/ui/keys.h"

namespace oz3 {

// The keys a frontend took since they were last taken, each oldest first.
struct FrontendKeys {
  std::vector<uint16_t> typed;     // Typed key events (see keyboard.h).
  std::vector<KeyChange> changes;  // Keys pressed and released.
};

// Returns whether the typed key event `key` (see keyboard.h) is the one that
// quits an app: Ctrl+Alt+Q, with or without Shift. AltGr is Ctrl+Alt, so where
// AltGr with Q types a character (such as @), a frontend gives that character
// instead.
bool IsQuitKey(uint16_t key);

// Returns whether the typed key event `key` (see keyboard.h) is the one that
// opens and closes an app's panel: Ctrl+Alt+P, with or without Shift. AltGr is
// Ctrl+Alt, so where AltGr with P types a character, a frontend gives that
// character instead.
bool IsPanelKey(uint16_t key);

}  // namespace oz3

#endif  // OZ3_OZZY_APP_FRONTEND_KEYS_H_
