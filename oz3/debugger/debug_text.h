// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_DEBUGGER_DEBUG_TEXT_H_
#define OZ3_DEBUGGER_DEBUG_TEXT_H_

#include <cstdint>
#include <optional>
#include <string>
#include <string_view>

#include "absl/status/statusor.h"
#include "oz3/core/cpu_core.h"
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
// - An absolute address, <bank>:<address>, in hexadecimal (0:1200).
// - A relative location, ["<module>"] "[" <place> "]", where the module's name
//   is a string ("OZOS.SYS"), and may be left out for every module. The place
//   is one of:
//   - A source line, "<file>":<line>, the line in decimal (["loader.oza":42]).
//   - A label, <label> or <label>+<offset>, the offset in hexadecimal
//     ([MAIN@LOOP+2]).
//   - An offset in a segment, <segment>:<offset>, the segment's index in
//     decimal and the offset in hexadecimal ("OZOS.SYS"[0:1A0]).
// A string (a module's name or a file) writes a '"' as "", as program source
// does. Hexadecimal numbers are written in any case, with no prefix or suffix.
//==============================================================================

// Returns the location `text` writes, or an error saying why it doesn't write
// one.
absl::StatusOr<DebugLocation> ParseLocation(std::string_view text);

// Returns `location` as text, which ParseLocation reads back if its module's
// name and file are printable ASCII (20h to 7Eh), and the text is a line the
// lexer can hold (under 4 Ki characters).
std::string FormatLocation(const DebugLocation& location);

// Returns `address` as a location relative to the module `debugger` has there:
// the nearest label at or before it if the module's map has one
// ("OZOS.SYS"[MAIN@LOOP+2]), or its segment and offset if not
// ("OZOS.SYS"[0:1A0]). An address in no module, or in one whose name isn't
// printable ASCII, so that its location couldn't be read back, is the address
// itself (0:1200).
DebugLocation GetRelativeLocation(const Debugger& debugger,
                                  DebugAddress address);

// Returns `address` as text, as GetRelativeLocation gives it.
std::string FormatAddress(const Debugger& debugger, DebugAddress address);

// Returns `address` for the user: as FormatAddress writes it, then the
// absolute address if that differs ("\"OZOS.SYS\"[MAIN+2] (2:1012)"), and the
// source line that wrote it, if its module's map says (", main.oza:12").
std::string DescribeAddress(const Debugger& debugger, DebugAddress address);

// Returns a module's name as a location writes it: in double quotes, with ""
// for a '"' ("\"OZOS.SYS\"").
std::string FormatModuleName(std::string_view name);

// Returns `cores`, a bit for each core index, for the user: "all cores",
// "core 2", "cores 0, 2", or "no cores".
std::string DescribeCores(uint8_t cores);

// Returns `segment`, whose size must be at least 1, as a module's segments
// are, for the user, as the words it covers ("2:1000-101F").
std::string DescribeSegment(const DebugSegment& segment);

// Returns `breakpoint` for the user: its id, where it was set, its cores if it
// was given them, and whether it is set, pending, or disabled
// ("3: [\"main.oza\":12], core 1, set at 2:1012").
std::string DescribeBreakpoint(const DebugBreakpoint& breakpoint);

// Returns why each core in `stops` stopped ("core 0 at breakpoint 2, core 2
// stepped, core 3 at a break"), or empty if there are none.
std::string FormatStops(const DebugStops& stops);

// Returns where `core` of the processor `debugger` is attached to is, while
// the processor is stopped: at an address while it is before an instruction
// ("at \"OZOS.SYS\"[MAIN+2] (2:1012), main.oza:12", the address as in its
// module if it is in one, and the source line that wrote it if its module's
// map says), partway through the instruction at an address, idle, waiting,
// starting an interrupt, or returning from one.
std::string FormatCoreState(const Debugger& debugger, const CpuCore& core);

// Returns whether `core`, of a stopped processor, is between instructions,
// with its registers as no instruction has them partway: before an
// instruction, idle, or waiting, as FormatCoreState says. It isn't partway
// through an instruction, starting an interrupt, or returning from one.
bool IsBetweenInstructions(const CpuCore& core);

// Returns where 16-bit register `reg` of `core` points, in the memory bank its
// MB register gives the bank the register is associated with (see Registers in
// the manual's specification): `BD` plus R0 to R3 in its DATA bank, `BE` plus
// R4 and R5 in its EXTRA bank, `BS` plus R6, R7, SP, and FP in its STACK bank,
// and `BC` plus IP in its CODE bank, each wrapping in the bank. A base register
// (BC, BS, BD, or BE) points to itself, the start of its bank's memory. Returns
// nullopt for MB, which points nowhere, and for anything that isn't a 16-bit
// register. `core` should be between instructions (see IsBetweenInstructions),
// or its registers are partway through a change.
std::optional<DebugAddress> GetRegisterAddress(const CpuCore& core, int reg);

}  // namespace oz3

#endif  // OZ3_DEBUGGER_DEBUG_TEXT_H_
