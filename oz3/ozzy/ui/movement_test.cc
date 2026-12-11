// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/ui/movement.h"

#include "gtest/gtest.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/ui/keys.h"

namespace oz3 {
namespace {

TEST(MovementTest, GetMovement) {
  EXPECT_EQ(GetMovement(kKeyUp), Movement::kLineUp);
  EXPECT_EQ(GetMovement(kKeyDown), Movement::kLineDown);
  EXPECT_EQ(GetMovement(kKeyPageUp), Movement::kPageUp);
  EXPECT_EQ(GetMovement(kKeyPageDown), Movement::kPageDown);
  EXPECT_EQ(GetMovement(kKeyHome), Movement::kStart);
  EXPECT_EQ(GetMovement(kKeyEnd), Movement::kEnd);
}

TEST(MovementTest, GetMovementOfOtherKeys) {
  EXPECT_EQ(GetMovement(kKeyLeft), Movement::kNone);
  EXPECT_EQ(GetMovement(kKeyRight), Movement::kNone);
  EXPECT_EQ(GetMovement(kKeyEnter), Movement::kNone);
  EXPECT_EQ(GetMovement('a'), Movement::kNone);
  EXPECT_EQ(GetMovement(CtrlKey('H')), Movement::kNone);
}

TEST(MovementTest, GetMovementOfModifiedKeys) {
  EXPECT_EQ(GetMovement(kKeyUp | kKeyShift), Movement::kNone);
  EXPECT_EQ(GetMovement(kKeyDown | kKeyCtrl), Movement::kNone);
  EXPECT_EQ(GetMovement(kKeyPageUp | kKeyAlt), Movement::kNone);
  EXPECT_EQ(GetMovement(kKeyHome | kKeyCtrl), Movement::kNone);
  EXPECT_EQ(GetMovement(kKeyEnd | kKeyCtrl | kKeyAlt), Movement::kNone);
}

TEST(MovementTest, ApplyMovement) {
  EXPECT_EQ(ApplyMovement(5, Movement::kNone, 3, 10), 5);
  EXPECT_EQ(ApplyMovement(5, Movement::kLineUp, 3, 10), 4);
  EXPECT_EQ(ApplyMovement(5, Movement::kLineDown, 3, 10), 6);
  EXPECT_EQ(ApplyMovement(5, Movement::kPageUp, 3, 10), 2);
  EXPECT_EQ(ApplyMovement(5, Movement::kPageDown, 3, 10), 8);
  EXPECT_EQ(ApplyMovement(5, Movement::kStart, 3, 10), 0);
  EXPECT_EQ(ApplyMovement(5, Movement::kEnd, 3, 10), 10);
}

TEST(MovementTest, ApplyMovementStaysWithinPositions) {
  EXPECT_EQ(ApplyMovement(0, Movement::kLineUp, 3, 10), 0);
  EXPECT_EQ(ApplyMovement(10, Movement::kLineDown, 3, 10), 10);
  EXPECT_EQ(ApplyMovement(1, Movement::kPageUp, 3, 10), 0);
  EXPECT_EQ(ApplyMovement(9, Movement::kPageDown, 3, 10), 10);
}

TEST(MovementTest, ApplyMovementFromOutsidePositions) {
  // A position past the last, as after the positions shrink, moves from where
  // it is, and ends within them.
  EXPECT_EQ(ApplyMovement(14, Movement::kLineUp, 3, 10), 10);
  EXPECT_EQ(ApplyMovement(14, Movement::kPageUp, 3, 10), 10);
  EXPECT_EQ(ApplyMovement(14, Movement::kPageUp, 6, 10), 8);
  EXPECT_EQ(ApplyMovement(-4, Movement::kLineDown, 3, 10), 0);
}

TEST(MovementTest, ApplyMovementWithNoPositionsAfterTheFirst) {
  EXPECT_EQ(ApplyMovement(0, Movement::kLineDown, 3, 0), 0);
  EXPECT_EQ(ApplyMovement(0, Movement::kEnd, 3, 0), 0);
  EXPECT_EQ(ApplyMovement(0, Movement::kEnd, 3, -1), 0);
}

TEST(MovementTest, KeepInViewKeepsTopWhileSelectedIsInView) {
  EXPECT_EQ(KeepInView(4, 4, 5, 20), 4);
  EXPECT_EQ(KeepInView(4, 8, 5, 20), 4);
}

TEST(MovementTest, KeepInViewMovesTopToSelected) {
  EXPECT_EQ(KeepInView(4, 3, 5, 20), 3);
  EXPECT_EQ(KeepInView(4, 0, 5, 20), 0);
  EXPECT_EQ(KeepInView(4, 9, 5, 20), 5);
  EXPECT_EQ(KeepInView(4, 19, 5, 20), 15);
}

TEST(MovementTest, KeepInViewLeavesNoRowsEmptyBelowTheLastLine) {
  EXPECT_EQ(KeepInView(18, 19, 5, 20), 15);
  EXPECT_EQ(KeepInView(2, 2, 5, 4), 0);
  EXPECT_EQ(KeepInView(0, 0, 5, 0), 0);
}

TEST(MovementTest, KeepInViewWithNoRows) {
  EXPECT_EQ(KeepInView(4, 9, 0, 20), 9);
  EXPECT_EQ(KeepInView(4, 9, -3, 20), 9);
}

}  // namespace
}  // namespace oz3
