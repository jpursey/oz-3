// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/program/program_map.h"

#include <algorithm>
#include <compare>
#include <iterator>
#include <string>
#include <string_view>
#include <tuple>
#include <utility>
#include <vector>

#include "absl/algorithm/container.h"
#include "absl/container/flat_hash_set.h"
#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "absl/strings/str_cat.h"
#include "absl/types/span.h"
#include "oz3/core/core_types.h"

namespace oz3 {

namespace {

// A segment and an offset in it, which statements and labels are sorted by.
struct SegmentOffset {
  int segment = 0;
  int offset = 0;

  auto operator<=>(const SegmentOffset&) const = default;
};

// Each error names what is wrong by its `kind` and `id` ("Statement 2", or
// "Label START"), which are only formatted for an error.

// Returns an error if `location` isn't in one of `file_count` files.
absl::Status ValidateLocation(const ProgramMap::Location& location,
                              int file_count, std::string_view kind,
                              const absl::AlphaNum& id) {
  if (location.file < 0 || location.file >= file_count) {
    return absl::InvalidArgumentError(
        absl::StrCat(kind, " ", id, " is in file ", location.file,
                     ", but the map has ", file_count));
  }
  if (location.line < 0) {
    return absl::InvalidArgumentError(
        absl::StrCat(kind, " ", id, " is on line ", location.line));
  }
  return absl::OkStatus();
}

// Returns an error if `segment` isn't one of `segment_count`.
absl::Status ValidateSegment(int segment, int segment_count,
                             std::string_view kind, const absl::AlphaNum& id) {
  if (segment < 0 || segment >= segment_count) {
    return absl::InvalidArgumentError(
        absl::StrCat(kind, " ", id, " is in segment ", segment,
                     ", but the map has ", segment_count));
  }
  return absl::OkStatus();
}

absl::Status ValidateSegmentNames(const std::vector<std::string>& segments) {
  absl::flat_hash_set<std::string_view> names;
  for (int i = 0; i < static_cast<int>(segments.size()); ++i) {
    const std::string& name = segments[i];
    if (name.empty() && segments.size() != 1) {
      return absl::InvalidArgumentError(absl::StrCat(
          "Segment ", i, " has no name, but it isn't the only segment"));
    }
    if (!names.insert(name).second) {
      return absl::InvalidArgumentError(
          absl::StrCat("Segment ", i, " is named ", name,
                       ", which another segment is already named"));
    }
  }
  return absl::OkStatus();
}

absl::Status ValidateStatement(const ProgramMap::Statement& statement,
                               int index, int file_count, int segment_count) {
  if (absl::Status status =
          ValidateSegment(statement.segment, segment_count, "Statement", index);
      !status.ok()) {
    return status;
  }
  if (statement.size < 1) {
    return absl::InvalidArgumentError(
        absl::StrCat("Statement ", index, " has ", statement.size,
                     " words, but it must have at least 1"));
  }
  // The size is at least 1, so this can't overflow, as adding it could.
  if (statement.offset < 0 ||
      statement.offset > kMemoryBankMaxSize - statement.size) {
    return absl::InvalidArgumentError(absl::StrCat(
        "Statement ", index, " has ", statement.size, " words at offset ",
        statement.offset, ", which isn't in a segment of ", kMemoryBankMaxSize,
        " words"));
  }
  return ValidateLocation(statement.location, file_count, "Statement", index);
}

absl::Status ValidateLabel(const ProgramMap::Label& label, int file_count,
                           int segment_count) {
  if (absl::Status status =
          ValidateSegment(label.segment, segment_count, "Label", label.name);
      !status.ok()) {
    return status;
  }
  if (label.offset < 0 || label.offset > kMemoryBankMaxSize) {
    return absl::InvalidArgumentError(absl::StrCat(
        "Label ", label.name, " is at offset ", label.offset,
        ", which isn't in a segment of ", kMemoryBankMaxSize, " words"));
  }
  return ValidateLocation(label.location, file_count, "Label", label.name);
}

// Returns an error if `name` is empty, or already in `names`, and adds it to
// `names` otherwise. `what` is "Label" or "Constant", and `index` is its
// index in the labels or constants.
absl::Status AddName(std::string_view name, std::string_view what, int index,
                     absl::flat_hash_set<std::string_view>& names) {
  if (name.empty()) {
    return absl::InvalidArgumentError(
        absl::StrCat(what, " ", index, " has no name"));
  }
  if (!names.insert(name).second) {
    return absl::InvalidArgumentError(absl::StrCat(
        what, " ", name, " has the name of another label or constant"));
  }
  return absl::OkStatus();
}

SegmentOffset GetSegmentOffset(const ProgramMap::Statement& statement) {
  return {statement.segment, statement.offset};
}

SegmentOffset GetSegmentOffset(const ProgramMap::Label& label) {
  return {label.segment, label.offset};
}

// Orders labels and a segment and offset by segment and offset, to search the
// labels for the offset.
struct LabelOffsetLess {
  bool operator()(const ProgramMap::Label& label,
                  const SegmentOffset& key) const {
    return GetSegmentOffset(label) < key;
  }
  bool operator()(const SegmentOffset& key,
                  const ProgramMap::Label& label) const {
    return key < GetSegmentOffset(label);
  }
};

}  // namespace

bool ProgramMap::CanContinue(const Statement& before,
                             const Statement& statement) {
  return before.segment == statement.segment &&
         before.offset + before.size == statement.offset &&
         before.location == statement.location;
}

absl::StatusOr<ProgramMap> ProgramMap::Create(std::vector<std::string> files,
                                              std::vector<std::string> segments,
                                              std::vector<Statement> statements,
                                              std::vector<Label> labels,
                                              std::vector<Constant> constants) {
  const int file_count = static_cast<int>(files.size());
  const int segment_count = static_cast<int>(segments.size());
  if (absl::Status status = ValidateSegmentNames(segments); !status.ok()) {
    return status;
  }
  for (int i = 0; i < static_cast<int>(statements.size()); ++i) {
    if (absl::Status status =
            ValidateStatement(statements[i], i, file_count, segment_count);
        !status.ok()) {
      return status;
    }
  }
  absl::flat_hash_set<std::string_view> names;
  names.reserve(labels.size() + constants.size());
  for (int i = 0; i < static_cast<int>(labels.size()); ++i) {
    const Label& label = labels[i];
    if (absl::Status status = AddName(label.name, "Label", i, names);
        !status.ok()) {
      return status;
    }
    if (absl::Status status = ValidateLabel(label, file_count, segment_count);
        !status.ok()) {
      return status;
    }
  }
  for (int i = 0; i < static_cast<int>(constants.size()); ++i) {
    const Constant& constant = constants[i];
    if (absl::Status status = AddName(constant.name, "Constant", i, names);
        !status.ok()) {
      return status;
    }
    if (absl::Status status = ValidateLocation(constant.location, file_count,
                                               "Constant", constant.name);
        !status.ok()) {
      return status;
    }
  }

  // Statements can only be validated as not overlapping, or continuing the
  // one before them, once they are in order.
  absl::c_sort(statements, [](const Statement& a, const Statement& b) {
    return GetSegmentOffset(a) < GetSegmentOffset(b);
  });
  for (int i = 0; i < static_cast<int>(statements.size()); ++i) {
    const Statement* before = i > 0 ? &statements[i - 1] : nullptr;
    const Statement& statement = statements[i];
    if (before != nullptr && before->segment == statement.segment &&
        before->offset + before->size > statement.offset) {
      return absl::InvalidArgumentError(absl::StrCat(
          "The statements at offsets ", before->offset, " and ",
          statement.offset, " in segment ", statement.segment, " overlap"));
    }
    if (statement.continues &&
        (before == nullptr || !CanContinue(*before, statement))) {
      return absl::InvalidArgumentError(absl::StrCat(
          "The statement at offset ", statement.offset, " in segment ",
          statement.segment,
          " continues no statement right before it at its location"));
    }
  }
  absl::c_sort(labels, [](const Label& a, const Label& b) {
    return std::tie(a.segment, a.offset, a.name) <
           std::tie(b.segment, b.offset, b.name);
  });
  absl::c_sort(constants, [](const Constant& a, const Constant& b) {
    return a.name < b.name;
  });

  ProgramMap map;
  map.files_ = std::move(files);
  map.segments_ = std::move(segments);
  map.statements_ = std::move(statements);
  map.labels_ = std::move(labels);
  map.constants_ = std::move(constants);
  return map;
}

std::string_view ProgramMap::GetFile(int file) const {
  if (file < 0 || file >= static_cast<int>(files_.size())) {
    return {};
  }
  return files_[file];
}

const ProgramMap::Statement* ProgramMap::FindStatement(int segment,
                                                       int offset) const {
  // The statement that starts last at or before the offset is the only one
  // that can hold it, as statements don't overlap.
  auto it = absl::c_upper_bound(
      statements_, SegmentOffset{segment, offset},
      [](const SegmentOffset& key, const Statement& statement) {
        return key < GetSegmentOffset(statement);
      });
  if (it == statements_.begin()) {
    return nullptr;
  }
  --it;
  if (it->segment != segment || offset >= it->offset + it->size) {
    return nullptr;
  }
  return &*it;
}

const ProgramMap::Label* ProgramMap::FindLabel(int segment, int offset) const {
  // The last label at or before the offset is at the nearest offset, but it is
  // the last there by name, so this then finds the first there.
  auto it =
      absl::c_upper_bound(labels_, SegmentOffset{segment, offset},
                          [](const SegmentOffset& key, const Label& label) {
                            return key < GetSegmentOffset(label);
                          });
  if (it == labels_.begin()) {
    return nullptr;
  }
  const SegmentOffset nearest = GetSegmentOffset(*std::prev(it));
  if (nearest.segment != segment) {
    return nullptr;
  }
  it = std::lower_bound(labels_.begin(), it, nearest,
                        [](const Label& label, const SegmentOffset& key) {
                          return GetSegmentOffset(label) < key;
                        });
  return &*it;
}

absl::Span<const ProgramMap::Label> ProgramMap::FindLabels(int segment,
                                                           int offset) const {
  const auto [begin, end] = absl::c_equal_range(
      labels_, SegmentOffset{segment, offset}, LabelOffsetLess());
  return absl::MakeConstSpan(labels_).subspan(begin - labels_.begin(),
                                              end - begin);
}

//==============================================================================
// SplitSourceLines
//==============================================================================

std::vector<std::string_view> SplitSourceLines(std::string_view text) {
  // Lines are split as gb::Lexer splits them, which numbers the map's lines.
  std::vector<std::string_view> lines;
  while (!text.empty()) {
    const std::string_view::size_type end = text.find_first_of("\r\n");
    if (end == std::string_view::npos) {
      lines.push_back(text);
      break;
    }
    lines.push_back(text.substr(0, end));
    std::string_view::size_type next = end + 1;
    if (text[end] == '\r' && next < text.size() && text[next] == '\n') {
      ++next;
    }
    text.remove_prefix(next);
  }
  return lines;
}

}  // namespace oz3
