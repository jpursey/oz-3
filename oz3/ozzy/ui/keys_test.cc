// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/ui/keys.h"

#include "gtest/gtest.h"
#include "oz3/devices/keyboard/keyboard.h"

namespace oz3 {
namespace {

TEST(KeysTest, KeyNames) {
  EXPECT_EQ(GetKeyName('a'), "a");
  EXPECT_EQ(GetKeyName('?'), "?");
  EXPECT_EQ(GetKeyName(' '), "Space");
  EXPECT_EQ(GetKeyName(kKeyBackspace), "Backspace");
  EXPECT_EQ(GetKeyName(kKeyEscape), "Escape");
  EXPECT_EQ(GetKeyName(kKeyDelete), "Delete");
  EXPECT_EQ(GetKeyName(kKeyPageDown), "PageDown");
  EXPECT_EQ(GetKeyName(kKeyF1), "F1");
  EXPECT_EQ(GetKeyName(kKeyF12), "F12");
  EXPECT_EQ(GetKeyName(0x01), "01h");
  EXPECT_EQ(GetKeyName(0x9F), "9Fh");
}

TEST(KeysTest, KeyNamesWithModifiers) {
  EXPECT_EQ(GetKeyName(0x0C | kKeyCtrl), "Ctrl+L");
  EXPECT_EQ(GetKeyName(kKeyBackspace | kKeyCtrl), "Ctrl+H");
  EXPECT_EQ(GetKeyName(kKeyTab | kKeyCtrl), "Ctrl+Tab");
  EXPECT_EQ(GetKeyName(kKeyEnter | kKeyCtrl), "Ctrl+Enter");
  EXPECT_EQ(GetKeyName(0x11 | kKeyCtrl | kKeyAlt), "Ctrl+Alt+Q");
  EXPECT_EQ(GetKeyName(kKeyF6 | kKeyShift), "Shift+F6");
  EXPECT_EQ(GetKeyName(kKeyPageUp | kKeyAlt), "Alt+PageUp");
  EXPECT_EQ(GetKeyName('q' | kKeyCtrl | kKeyAlt | kKeyShift),
            "Ctrl+Alt+Shift+q");
}

TEST(KeysTest, CtrlKey) {
  EXPECT_EQ(CtrlKey('A'), 0x01 | kKeyCtrl);
  EXPECT_EQ(CtrlKey('P'), 0x10 | kKeyCtrl);
  EXPECT_EQ(CtrlKey('Z'), 0x1A | kKeyCtrl);
}

}  // namespace
}  // namespace oz3
