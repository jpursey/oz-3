// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/frontend_keys.h"

#include "gtest/gtest.h"
#include "oz3/devices/keyboard/keyboard.h"

namespace oz3 {
namespace {

TEST(FrontendKeysTest, KeyNames) {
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

TEST(FrontendKeysTest, KeyNamesWithModifiers) {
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

TEST(FrontendKeysTest, QuitKey) {
  EXPECT_TRUE(IsQuitKey(CtrlKey('Q') | kKeyAlt));
  EXPECT_TRUE(IsQuitKey(CtrlKey('Q') | kKeyAlt | kKeyShift));
  EXPECT_FALSE(IsQuitKey(CtrlKey('Q')));
  EXPECT_FALSE(IsQuitKey(0x11 | kKeyAlt));
  EXPECT_FALSE(IsQuitKey('q' | kKeyCtrl | kKeyAlt));
  EXPECT_FALSE(IsQuitKey(CtrlKey('P') | kKeyAlt));
}

TEST(FrontendKeysTest, PanelKey) {
  EXPECT_EQ(CtrlKey('P'), 0x10 | kKeyCtrl);
  EXPECT_TRUE(IsPanelKey(CtrlKey('P') | kKeyAlt));
  EXPECT_TRUE(IsPanelKey(CtrlKey('P') | kKeyAlt | kKeyShift));
  EXPECT_FALSE(IsPanelKey(CtrlKey('P')));
  EXPECT_FALSE(IsPanelKey(0x10 | kKeyAlt));
  EXPECT_FALSE(IsPanelKey('p' | kKeyCtrl | kKeyAlt));
  EXPECT_FALSE(IsPanelKey(CtrlKey('Q') | kKeyAlt));
}

}  // namespace
}  // namespace oz3
