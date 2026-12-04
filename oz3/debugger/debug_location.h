// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_DEBUGGER_DEBUG_LOCATION_H_
#define OZ3_DEBUGGER_DEBUG_LOCATION_H_

#include <cstdint>
#include <optional>
#include <string>

namespace oz3 {

// A physical address: a memory bank's index, and an address in it.
struct DebugAddress {
  int bank = 0;
  uint16_t address = 0;

  auto operator<=>(const DebugAddress&) const = default;
};

// A place in memory, as a debugger's user names one: an absolute address, or a
// place relative to a module, given by its name or in every module.
//
// A relative location is one of:
// - kLine: a line of a source file, matched against the end of each of a
//   module's source file paths, and resolved to the first line at or after it
//   that wrote words.
// - kLabel: a label, and an offset from it.
// - kSegment: an offset in one of a module's segments.
//
// Only the fields of its kind are used. A location is resolved against the
// modules a debugger has (see Debugger::Resolve), and written as text with
// FormatLocation (see debug_text.h).
struct DebugLocation {
  enum class Kind {
    kAddress,
    kLine,
    kLabel,
    kSegment,
  };

  Kind kind = Kind::kAddress;

  // For kAddress, the address.
  DebugAddress address;

  // For a relative location, the name of its module, matched in any case, or
  // none for every module.
  std::optional<std::string> module;

  // For kLine, the end of the file's path ("loader.oza" or "os/loader.oza"),
  // matched in any case and only at a folder's boundary, and the line, numbered
  // from 1, as editors number them.
  std::string file;
  int line = 1;

  // For kLabel, the label's name, matched in any case.
  std::string label;

  // For kSegment, the segment's index in its module.
  int segment = 0;

  // For kLabel and kSegment, an offset in words from the label or the start of
  // the segment.
  int offset = 0;

  bool operator==(const DebugLocation&) const = default;
};

}  // namespace oz3

#endif  // OZ3_DEBUGGER_DEBUG_LOCATION_H_
