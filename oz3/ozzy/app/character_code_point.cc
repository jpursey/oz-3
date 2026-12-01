// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/character_code_point.h"

#include <cstdint>

namespace oz3 {

namespace {

// The code points of 00h to 1Fh, the block and line graphics: blocks and
// quadrants, triangles, heavy lines, a dot, and 13h and 1Dh a quarter and a
// half.
constexpr char32_t kGraphicsCodePoints[32] = {
    0x25AF, 0x258C, 0x259E, 0x259F, 0x2590, 0x259C, 0x2596, 0x2597,
    0x25E3, 0x250F, 0x25E2, 0x2503, 0x254B, 0x25CF, 0x259A, 0x2533,
    0x2513, 0x259B, 0x2598, 0x00BC, 0x259D, 0x25E5, 0x2588, 0x2580,
    0x2584, 0x25E4, 0x2599, 0x2501, 0x2517, 0x00BD, 0x253B, 0x251B,
};

// The code point of 7Fh, the hatch: a medium shade.
constexpr char32_t kHatchCodePoint = 0x2592;

// The code points of C0h to FFh, the lines, shapes, and symbols, in the order
// GetDefaultScreenCharacters lists them.
constexpr char32_t kSymbolCodePoints[64] = {
    0x2500, 0x2502, 0x250C, 0x2510, 0x2514, 0x2518, 0x251C, 0x2524,
    0x252C, 0x2534, 0x253C, 0x2550, 0x2551, 0x2554, 0x2557, 0x255A,
    0x255D, 0x2560, 0x2563, 0x2566, 0x2569, 0x256C, 0x2574, 0x2575,
    0x2576, 0x2577, 0x256D, 0x256E, 0x256F, 0x2570, 0x2591, 0x2592,
    0x2593, 0x2580, 0x2584, 0x2571, 0x2572, 0x2573, 0x25E2, 0x25E3,
    0x25E4, 0x25E5, 0x2190, 0x2191, 0x2192, 0x2193, 0x2660, 0x2665,
    0x2666, 0x2663, 0x2022, 0x25CF, 0x25CB, 0x25A0, 0x25A1, 0x2713,
    0x00D7, 0x00F7, 0x00B1, 0x00B0, 0x00A3, 0x266A, 0x263A, 0x2195,
};

// Returns the code point of the sextant with `sixths` lit, 80h to BFh being
// 80h plus bit 0 for the top left sixth, bit 1 the top right, and so on.
// Unicode's sextants are in the order of their sixths, but leave out the four
// that other characters already are: blank, the left and right halves, and
// full.
char32_t GetSextantCodePoint(int sixths) {
  constexpr int kLeftHalf = 0b010101;
  constexpr int kRightHalf = 0b101010;
  constexpr int kFull = 0b111111;
  switch (sixths) {
    case 0:
      return U' ';
    case kLeftHalf:
      return 0x258C;
    case kRightHalf:
      return 0x2590;
    case kFull:
      return 0x2588;
  }
  int index = sixths - 1;
  if (sixths > kLeftHalf) {
    --index;
  }
  if (sixths > kRightHalf) {
    --index;
  }
  return 0x1FB00 + index;
}

}  // namespace

char32_t GetCharacterCodePoint(uint8_t character) {
  if (character < 0x20) {
    return kGraphicsCodePoints[character];
  }
  if (character < 0x7F) {
    return static_cast<char32_t>(character);
  }
  if (character == 0x7F) {
    return kHatchCodePoint;
  }
  if (character < 0xC0) {
    return GetSextantCodePoint(character - 0x80);
  }
  return kSymbolCodePoints[character - 0xC0];
}

}  // namespace oz3
