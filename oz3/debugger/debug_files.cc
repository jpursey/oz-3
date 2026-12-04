// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/debugger/debug_files.h"

#include <optional>
#include <utility>

#include "absl/status/status.h"
#include "absl/strings/match.h"
#include "absl/strings/str_cat.h"
#include "absl/strings/str_split.h"
#include "absl/strings/strip.h"
#include "gb/file/path.h"
#include "oz3/program/program_map_file.h"

namespace oz3 {

namespace {

// Returns the path of the file named `name`, in any case, in `place`: the file
// at `place` itself, or one in the folder at `place`. Returns nullopt if there
// is none.
std::optional<std::string> FindFile(gb::FileSystem& file_system,
                                    std::string_view place,
                                    std::string_view name) {
  const std::string path = gb::NormalizePath(place);
  switch (file_system.GetPathInfo(path).type) {
    case gb::PathType::kFile:
      if (absl::EqualsIgnoreCase(gb::RemoveFolder(path), name)) {
        return path;
      }
      break;
    case gb::PathType::kFolder:
      for (std::string& file : file_system.ListFiles(path)) {
        if (absl::EqualsIgnoreCase(gb::RemoveFolder(file), name)) {
          return std::move(file);
        }
      }
      break;
    default:
      break;
  }
  return std::nullopt;
}

}  // namespace

//==============================================================================
// FindMap
//==============================================================================

absl::StatusOr<ProgramMap> FindMap(gb::FileSystem& file_system,
                                   absl::Span<const std::string> places,
                                   std::string_view module_name) {
  const std::string map_name =
      absl::StrCat(gb::RemoveExtension(module_name), ".oz3m");
  for (const std::string& place : places) {
    if (std::optional<std::string> path =
            FindFile(file_system, place, map_name);
        path.has_value()) {
      return ReadProgramMapFile(file_system, *path);
    }
  }
  return absl::NotFoundError(
      absl::StrCat("No map ", map_name, " for ", module_name, " was found"));
}

//==============================================================================
// SourceFiles
//==============================================================================

SourceFiles::SourceFiles(gb::FileSystem* file_system,
                         std::vector<std::string> folders)
    : file_system_(file_system), folders_(std::move(folders)) {}

const std::vector<std::string>* SourceFiles::GetLines(std::string_view path) {
  auto it = files_.find(path);
  if (it == files_.end()) {
    std::unique_ptr<std::vector<std::string>> lines = ReadLines(path);
    const std::string normalized = gb::NormalizePath(path);
    const std::string name = gb::RemoveFolder(normalized);
    for (int i = 0; lines == nullptr && i < static_cast<int>(folders_.size());
         ++i) {
      if (std::optional<std::string> found =
              FindFile(*file_system_, folders_[i], name);
          found.has_value()) {
        lines = ReadLines(*found);
      }
    }
    it = files_.emplace(path, std::move(lines)).first;
  }
  return it->second.get();
}

void SourceFiles::ForgetFiles(const ProgramMap& map) {
  for (const std::string& path : map.GetFiles()) {
    files_.erase(path);
  }
}

std::unique_ptr<std::vector<std::string>> SourceFiles::ReadLines(
    std::string_view path) {
  std::string text;
  if (!file_system_->ReadFile(path, &text)) {
    return nullptr;
  }
  auto lines = std::make_unique<std::vector<std::string>>();
  if (text.empty()) {
    return lines;
  }

  // A final line break ends the last line, rather than starting another.
  std::string_view content = text;
  absl::ConsumeSuffix(&content, "\n");
  for (std::string_view line : absl::StrSplit(content, '\n')) {
    absl::ConsumeSuffix(&line, "\r");
    lines->emplace_back(line);
  }
  return lines;
}

}  // namespace oz3
