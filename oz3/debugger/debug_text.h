// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_DEBUGGER_DEBUG_TEXT_H_
#define OZ3_DEBUGGER_DEBUG_TEXT_H_

#include <string>
#include <string_view>

#include "absl/status/statusor.h"
#include "oz3/debugger/debug_location.h"
#include "oz3/debugger/debugger.h"

namespace oz3 {

//==============================================================================
// Debugger text
//
// The debugger's values as text, and text back to values, for any host's
// commands and views to share.
//
// A location is written as one of:
// - An absolute address, "<bank>:<address>", in hexadecimal ("0:1200").
// - A relative location, ["<module>"] "[" <place> "]", where the module's name
//   is a string ("OZOS.SYS"), which has no escapes, and may be left out for
//   every module. The place is one of:
//   - A source line, "<file>":<line>, the line in decimal (["loader.oza":42]).
//   - A label, <label> or <label>+<offset>, the offset in hexadecimal
//     ([MAIN@LOOP+2]).
//   - An offset in a segment, <segment>:<offset>, the segment's index in
//     decimal and the offset in hexadecimal ("OZOS.SYS"[0:1A0]).
// Hexadecimal numbers are written in any case, with no prefix or suffix.
//==============================================================================

// Returns the location `text` writes, or an error saying why it doesn't write
// one.
absl::StatusOr<DebugLocation> ParseLocation(std::string_view text);

// Returns `location` as text, which ParseLocation reads back, unless its module
// or file names a '"', which a string can't hold.
std::string FormatLocation(const DebugLocation& location);

// Returns `address` as a location relative to the module `debugger` has there,
// with the nearest label at or before it if the module's map has one
// ("OZOS.SYS"[MAIN@LOOP+2]), or as its segment and offset if not
// ("OZOS.SYS"[0:1A0]). An address in no module, or in one whose name holds a
// '"', is written as an absolute address ("0:1200").
std::string FormatAddress(const Debugger& debugger, DebugAddress address);

}  // namespace oz3

#endif  // OZ3_DEBUGGER_DEBUG_TEXT_H_
