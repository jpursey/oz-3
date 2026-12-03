// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/frontend_keys.h"

#include "gtest/gtest.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/ui/keys.h"

namespace oz3 {
namespace {

TEST(FrontendKeysTest, QuitKey) {
  EXPECT_TRUE(IsQuitKey(CtrlKey('Q') | kKeyAlt));
  EXPECT_TRUE(IsQuitKey(CtrlKey('Q') | kKeyAlt | kKeyShift));
  EXPECT_FALSE(IsQuitKey(CtrlKey('Q')));
  EXPECT_FALSE(IsQuitKey(0x11 | kKeyAlt));
  EXPECT_FALSE(IsQuitKey('q' | kKeyCtrl | kKeyAlt));
  EXPECT_FALSE(IsQuitKey(CtrlKey('P') | kKeyAlt));
}

TEST(FrontendKeysTest, PanelKey) {
  EXPECT_TRUE(IsPanelKey(CtrlKey('P') | kKeyAlt));
  EXPECT_TRUE(IsPanelKey(CtrlKey('P') | kKeyAlt | kKeyShift));
  EXPECT_FALSE(IsPanelKey(CtrlKey('P')));
  EXPECT_FALSE(IsPanelKey(0x10 | kKeyAlt));
  EXPECT_FALSE(IsPanelKey('p' | kKeyCtrl | kKeyAlt));
  EXPECT_FALSE(IsPanelKey(CtrlKey('Q') | kKeyAlt));
}

}  // namespace
}  // namespace oz3
