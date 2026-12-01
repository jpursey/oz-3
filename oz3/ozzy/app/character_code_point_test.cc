// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/character_code_point.h"

#include <cstdint>
#include <set>

#include "gtest/gtest.h"

namespace oz3 {
namespace {

// Returns the code point of `character`, as an int to compare with hex.
int GetCodePoint(int character) {
  return static_cast<int>(
      GetCharacterCodePoint(static_cast<uint8_t>(character)));
}

//==============================================================================
// GetCharacterCodePoint
//==============================================================================

TEST(CharacterCodePointTest, EveryCharacterIsOnePrintableCharacter) {
  for (int character = 0; character < 256; ++character) {
    SCOPED_TRACE(character);
    const int code_point = GetCodePoint(character);
    EXPECT_GE(code_point, 0x20);
    EXPECT_NE(code_point, 0x7F);
    EXPECT_FALSE(code_point >= 0x80 && code_point < 0xA0) << "A C1 control";
  }
}

TEST(CharacterCodePointTest, AsciiIsItself) {
  for (int character = 0x20; character < 0x7F; ++character) {
    EXPECT_EQ(GetCharacterCodePoint(static_cast<uint8_t>(character)),
              static_cast<char32_t>(character));
  }
}

TEST(CharacterCodePointTest, Graphics) {
  EXPECT_EQ(GetCodePoint(0x00), 0x25AF);
  EXPECT_EQ(GetCodePoint(0x01), 0x258C);
  EXPECT_EQ(GetCodePoint(0x0C), 0x254B);
  EXPECT_EQ(GetCodePoint(0x13), 0x00BC);
  EXPECT_EQ(GetCodePoint(0x16), 0x2588);
  EXPECT_EQ(GetCodePoint(0x1D), 0x00BD);
  EXPECT_EQ(GetCodePoint(0x1F), 0x251B);
  EXPECT_EQ(GetCodePoint(0x7F), 0x2592);
}

TEST(CharacterCodePointTest, Sextants) {
  // The blank, the halves, and the full sextant are other characters, and
  // Unicode's sextants are the rest, in order.
  EXPECT_EQ(GetCodePoint(0x80), 0x0020);
  EXPECT_EQ(GetCodePoint(0x81), 0x1FB00);
  EXPECT_EQ(GetCodePoint(0x94), 0x1FB13);
  EXPECT_EQ(GetCodePoint(0x95), 0x258C);
  EXPECT_EQ(GetCodePoint(0x96), 0x1FB14);
  EXPECT_EQ(GetCodePoint(0xA9), 0x1FB27);
  EXPECT_EQ(GetCodePoint(0xAA), 0x2590);
  EXPECT_EQ(GetCodePoint(0xAB), 0x1FB28);
  EXPECT_EQ(GetCodePoint(0xBE), 0x1FB3B);
  EXPECT_EQ(GetCodePoint(0xBF), 0x2588);

  // Each sextant is its own character.
  std::set<int> sextants;
  for (int character = 0x80; character <= 0xBF; ++character) {
    sextants.insert(GetCodePoint(character));
  }
  EXPECT_EQ(sextants.size(), 64);
}

TEST(CharacterCodePointTest, Symbols) {
  EXPECT_EQ(GetCodePoint(0xC0), 0x2500);
  EXPECT_EQ(GetCodePoint(0xCA), 0x253C);
  EXPECT_EQ(GetCodePoint(0xCB), 0x2550);
  EXPECT_EQ(GetCodePoint(0xD5), 0x256C);
  EXPECT_EQ(GetCodePoint(0xD6), 0x2574);
  EXPECT_EQ(GetCodePoint(0xDA), 0x256D);
  EXPECT_EQ(GetCodePoint(0xDE), 0x2591);
  EXPECT_EQ(GetCodePoint(0xE1), 0x2580);
  EXPECT_EQ(GetCodePoint(0xE3), 0x2571);
  EXPECT_EQ(GetCodePoint(0xE6), 0x25E2);
  EXPECT_EQ(GetCodePoint(0xEA), 0x2190);
  EXPECT_EQ(GetCodePoint(0xEE), 0x2660);
  EXPECT_EQ(GetCodePoint(0xF2), 0x2022);
  EXPECT_EQ(GetCodePoint(0xFC), 0x00A3);
  EXPECT_EQ(GetCodePoint(0xFF), 0x2195);
}

}  // namespace
}  // namespace oz3
