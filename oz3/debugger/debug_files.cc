// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/debugger/debug_files.h"

#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/algorithm/container.h"
#include "absl/container/flat_hash_map.h"
#include "absl/status/status.h"
#include "absl/strings/match.h"
#include "absl/strings/str_cat.h"
#include "absl/types/span.h"
#include "gb/file/file.h"
#include "gb/file/path.h"
#include "oz3/program/program_map.h"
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

// Returns the name of the file at `path`, as a map names it.
std::string GetFileName(std::string_view path) {
  return std::string(gb::RemoveFolder(gb::NormalizePath(path)));
}

// Returns whether the file at `path` has one of `names`, in any case.
bool HasName(absl::Span<const std::string> names, std::string_view path) {
  const std::string name = GetFileName(path);
  return absl::c_any_of(names, [&name](const std::string& other) {
    return absl::EqualsIgnoreCase(other, name);
  });
}

// Returns `paths`, each normalized.
std::vector<std::string> NormalizePaths(std::vector<std::string> paths) {
  for (std::string& path : paths) {
    path = gb::NormalizePath(path);
  }
  return paths;
}

// Returns the lines of source text `text`, as the map numbers them.
std::vector<std::string> SplitLines(std::string_view text) {
  const std::vector<std::string_view> lines = SplitSourceLines(text);
  return std::vector<std::string>(lines.begin(), lines.end());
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
    : file_system_(file_system), folders_(NormalizePaths(std::move(folders))) {}

void SourceFiles::AddFile(std::string_view path, std::string_view text) {
  added_files_[path] = SplitLines(text);
  ++stamp_;
}

absl::Span<const std::string> SourceFiles::GetLines(std::string_view path) {
  if (auto added = added_files_.find(path); added != added_files_.end()) {
    return added->second;
  }
  if (file_system_ == nullptr) {
    return {};
  }
  auto it = files_.find(path);
  if (it == files_.end()) {
    it = files_.try_emplace(path, FindLines(path)).first;
  }
  return it->second;
}

void SourceFiles::ForgetFiles() {
  if (!files_.empty()) {
    files_.clear();
    ++stamp_;
  }
}

void SourceFiles::ForgetFiles(const ProgramMap& map) {
  const absl::Span<const std::string> paths = map.GetFiles();
  std::vector<std::string> names;
  names.reserve(paths.size());
  for (const std::string& path : paths) {
    names.emplace_back(GetFileName(path));
  }
  if (absl::erase_if(files_, [&names](const auto& file) {
        return HasName(names, file.first);
      }) > 0) {
    ++stamp_;
  }
}

std::vector<std::string> SourceFiles::FindLines(std::string_view path) {
  if (std::optional<std::vector<std::string>> lines = ReadLines(path);
      lines.has_value()) {
    return *std::move(lines);
  }
  const std::string normalized = gb::NormalizePath(path);
  if (!gb::IsPathAbsolute(normalized)) {
    for (const std::string& folder : folders_) {
      if (std::optional<std::vector<std::string>> lines =
              ReadLines(gb::JoinPath(folder, normalized));
          lines.has_value()) {
        return *std::move(lines);
      }
    }
  }
  const std::string name = gb::RemoveFolder(normalized);
  for (const std::string& folder : folders_) {
    std::optional<std::string> found = FindFile(*file_system_, folder, name);
    if (!found.has_value()) {
      continue;
    }
    if (std::optional<std::vector<std::string>> lines = ReadLines(*found);
        lines.has_value()) {
      return *std::move(lines);
    }
  }
  return {};
}

std::optional<std::vector<std::string>> SourceFiles::ReadLines(
    std::string_view path) {
  std::unique_ptr<gb::File> file =
      file_system_->OpenFile(path, gb::kReadFileFlags);
  if (file == nullptr) {
    return std::nullopt;
  }
  const std::string text = file->ReadRemainingString();
  if (!file->IsValid()) {
    return std::nullopt;
  }
  return SplitLines(text);
}

}  // namespace oz3
