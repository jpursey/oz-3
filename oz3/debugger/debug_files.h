// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_DEBUGGER_DEBUG_FILES_H_
#define OZ3_DEBUGGER_DEBUG_FILES_H_

#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

#include "absl/container/flat_hash_map.h"
#include "absl/status/statusor.h"
#include "absl/types/span.h"
#include "gb/file/file_system.h"
#include "oz3/program/program_map.h"

namespace oz3 {

//==============================================================================
// Debugger files
//
// Finding a module's map and source files on the host, for a host that wants
// to. The debugger itself never looks for files: the host gives each module its
// map.
//==============================================================================

// Returns the map of the module named `module_name`, from the first of `places`
// that has one: a map file whose name is the module's with the extension
// ".oz3m" ("ozos.oz3m" for "OZOS.SYS"), or a folder holding one, matched in any
// case. A folder's subfolders aren't searched.
//
// Returns a NotFound error if none of them has a map file of that name, or the
// error reading the first that does, if it doesn't read.
absl::StatusOr<ProgramMap> FindMap(gb::FileSystem& file_system,
                                   absl::Span<const std::string> places,
                                   std::string_view module_name);

// The lines of source files that maps name, each read once, when first asked
// for.
//
// A map holds each source file's path as the assembler found it: the main
// file's as given to it, absolute or relative to where it ran, and each
// included file's joined to the folder of the file that includes it. So a file
// is read at its path first, which reads while the host runs where the
// assembler did, and otherwise is looked for in the folders the host gives: at
// its relative path in each, then by its name in each. The host can also add
// the text of a file it holds itself, such as source built into it, which is
// never read.
class SourceFiles final {
 public:
  // Reads files in `file_system`, which must outlive this. A file that doesn't
  // read at its path is looked for in `folders`, in order: first at its path in
  // each, if the path is relative, then by its name, in any case, in each. A
  // relative folder is from the current folder, and an empty one is the
  // current folder. With a null `file_system`, only added files have lines.
  SourceFiles(gb::FileSystem* file_system, std::vector<std::string> folders);

  SourceFiles(const SourceFiles&) = delete;
  SourceFiles& operator=(const SourceFiles&) = delete;
  ~SourceFiles() = default;

  // Adds `text` as the source file maps name `path`, split into lines as a
  // file that is read is. GetLines returns them for `path`, ahead of any file
  // of that path, and they are kept through ForgetFiles. Adding a path again
  // replaces its lines, and invalidates any span GetLines returned for it.
  void AddFile(std::string_view path, std::string_view text);

  // Returns the lines of the source file a map names as `path`, without their
  // line breaks, or no lines if it can't be read. The first call for a path
  // that wasn't added reads it, and later calls return what it read, until
  // ForgetFiles. The lines are valid until then.
  absl::Span<const std::string> GetLines(std::string_view path);

  // Forgets every file that was read, so each is read again when next asked
  // for, and every span GetLines returned for one is invalid. A host calls this
  // when any file may have changed, as when it powers on.
  void ForgetFiles();

  // Forgets each file that was read whose name, in any case, is that of a file
  // `map` names, as ForgetFiles does, keeping the others. It goes by name, as
  // other maps may name the same file by other paths. A host calls this when
  // it gives a module a new map, as a rebuild may have changed its files.
  void ForgetFiles(const ProgramMap& map);

  // Returns a stamp that changes whenever a span GetLines returned may be
  // invalid: a file is added, or files that were read are forgotten.
  int64_t GetStamp() const { return stamp_; }

 private:
  // Returns the lines of the file a map names as `path`, wherever it is found,
  // or no lines if it isn't.
  std::vector<std::string> FindLines(std::string_view path);

  // Reads the lines of the file at `path`, or returns nullopt if it doesn't
  // read.
  std::optional<std::vector<std::string>> ReadLines(std::string_view path);

  gb::FileSystem* const file_system_;
  const std::vector<std::string> folders_;

  // The lines of each file added, and of each other file asked for, by its path
  // in the map, with no lines for one that couldn't be read. A rehash moves
  // each vector, which keeps its lines where they are, so GetLines' spans stay
  // valid.
  absl::flat_hash_map<std::string, std::vector<std::string>> added_files_;
  absl::flat_hash_map<std::string, std::vector<std::string>> files_;
  int64_t stamp_ = 0;
};

}  // namespace oz3

#endif  // OZ3_DEBUGGER_DEBUG_FILES_H_
