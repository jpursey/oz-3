// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_DEBUGGER_DEBUG_LOCATION_H_
#define OZ3_DEBUGGER_DEBUG_LOCATION_H_

#include <cstdint>
#include <optional>
#include <string>
#include <variant>

namespace oz3 {

// A physical address: a memory bank's index, and an address in it. As a
// location, it is an absolute one.
struct DebugAddress {
  int bank = 0;
  uint16_t address = 0;

  auto operator<=>(const DebugAddress&) const = default;
};

// A line of a source file, resolved to the first line at or after it that
// wrote words.
struct DebugLine {
  std::optional<std::string> module;

  // The end of the file's path ("loader.oza" or "os/loader.oza"), matched in
  // any case and only at a folder's boundary.
  std::string file;

  // Numbered from 1, as editors number lines.
  int line = 1;

  bool operator==(const DebugLine&) const = default;
};

// A label, matched in any case, and an offset in words from it.
struct DebugLabel {
  std::optional<std::string> module;
  std::string label;
  int offset = 0;

  bool operator==(const DebugLabel&) const = default;
};

// An offset in words in one of a module's segments, by its index.
struct DebugSegmentOffset {
  std::optional<std::string> module;
  int segment = 0;
  int offset = 0;

  bool operator==(const DebugSegmentOffset&) const = default;
};

// A place in memory, as a debugger's user names one: an absolute address, or a
// place relative to a module (a line, a label, or a segment offset). Each
// relative location names its module, matched in any case, or none for every
// module. A location is resolved against the modules a debugger has (see
// Debugger::Resolve), and written as text with FormatLocation (see
// debug_text.h).
using DebugLocation =
    std::variant<DebugAddress, DebugLine, DebugLabel, DebugSegmentOffset>;

}  // namespace oz3

#endif  // OZ3_DEBUGGER_DEBUG_LOCATION_H_
