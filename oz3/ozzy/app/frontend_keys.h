// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_FRONTEND_KEYS_H_
#define OZ3_OZZY_APP_FRONTEND_KEYS_H_

#include <cstdint>
#include <string>
#include <vector>

#include "oz3/devices/keyboard/keyboard.h"

namespace oz3 {

// A key pressed or released, by its key code (see keyboard.h).
struct KeyChange {
  bool operator==(const KeyChange&) const = default;

  int key = 0;
  bool held = false;
};

// The keys a frontend took since they were last taken, each oldest first.
struct FrontendKeys {
  std::vector<uint16_t> typed;     // Typed key events (see keyboard.h).
  std::vector<KeyChange> changes;  // Keys pressed and released.
};

// Returns the typed key event of Ctrl with `letter` (A to Z), which is the
// letter's control code with Ctrl held (see keyboard.h).
constexpr uint16_t CtrlKey(char letter) {
  return static_cast<uint16_t>((letter - 'A' + 1) | kKeyCtrl);
}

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

// Returns the name of the typed key event `key` (see keyboard.h), as help
// names it: its modifiers, then its key, such as "Ctrl+L", "Shift+F6", or
// "PageUp". Ctrl with A to Z is named as the letter (Ctrl+H, not
// Ctrl+Backspace), but for Tab and Enter (Ctrl+Tab, not Ctrl+I), a printable
// character as itself, and a key with no name as its code in hex ("01h").
std::string GetKeyName(uint16_t key);

}  // namespace oz3

#endif  // OZ3_OZZY_APP_FRONTEND_KEYS_H_
