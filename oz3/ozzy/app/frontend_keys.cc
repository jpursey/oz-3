// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/frontend_keys.h"

#include <string_view>

#include "absl/strings/str_cat.h"
#include "absl/strings/str_format.h"
#include "oz3/devices/keyboard/keyboard.h"

namespace oz3 {

namespace {

struct KeyName {
  uint16_t key;
  std::string_view name;
};

constexpr KeyName kKeyNames[] = {
    {kKeyBackspace, "Backspace"},
    {kKeyTab, "Tab"},
    {kKeyEnter, "Enter"},
    {kKeyEscape, "Escape"},
    {' ', "Space"},
    {kKeyDelete, "Delete"},
    {kKeyUp, "Up"},
    {kKeyDown, "Down"},
    {kKeyLeft, "Left"},
    {kKeyRight, "Right"},
    {kKeyHome, "Home"},
    {kKeyEnd, "End"},
    {kKeyPageUp, "PageUp"},
    {kKeyPageDown, "PageDown"},
    {kKeyInsert, "Insert"},
};

}  // namespace

bool IsQuitKey(uint16_t key) {
  return (key & ~kKeyShift) == (CtrlKey('Q') | kKeyAlt);
}

bool IsPanelKey(uint16_t key) {
  return (key & ~kKeyShift) == (CtrlKey('P') | kKeyAlt);
}

std::string GetKeyName(uint16_t key) {
  std::string name;
  if ((key & kKeyCtrl) != 0) {
    name = "Ctrl+";
  }
  if ((key & kKeyAlt) != 0) {
    absl::StrAppend(&name, "Alt+");
  }
  if ((key & kKeyShift) != 0) {
    absl::StrAppend(&name, "Shift+");
  }
  const int code = key & 0xFF;

  // Ctrl with A to Z is the control codes, which include Backspace, so Ctrl
  // with it is named as the letter. Tab and Enter keep their names, as Ctrl
  // with them is more likely what was pressed than Ctrl with I or M.
  if ((key & kKeyCtrl) != 0 && code >= 1 && code <= 'Z' - 'A' + 1 &&
      code != kKeyTab && code != kKeyEnter) {
    name.push_back(static_cast<char>('A' + code - 1));
    return name;
  }
  if (code >= kKeyF1 && code <= kKeyF12) {
    absl::StrAppend(&name, "F", code - kKeyF1 + 1);
    return name;
  }
  for (const KeyName& key_name : kKeyNames) {
    if (key_name.key == code) {
      absl::StrAppend(&name, key_name.name);
      return name;
    }
  }
  if (code > ' ' && code < kKeyDelete) {
    name.push_back(static_cast<char>(code));
    return name;
  }
  absl::StrAppend(&name, absl::StrFormat("%02Xh", code));
  return name;
}

}  // namespace oz3
