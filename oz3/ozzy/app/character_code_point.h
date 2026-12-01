// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_CHARACTER_CODE_POINT_H_
#define OZ3_OZZY_APP_CHARACTER_CODE_POINT_H_

#include <cstdint>

namespace oz3 {

// Returns the Unicode code point closest to the built-in character set's glyph
// for `character` (see GetDefaultScreenCharacters). Every character has one,
// which is printable, never a control character.
char32_t GetCharacterCodePoint(uint8_t character);

}  // namespace oz3

#endif  // OZ3_OZZY_APP_CHARACTER_CODE_POINT_H_
