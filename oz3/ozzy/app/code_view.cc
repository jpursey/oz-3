// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/code_view.h"

#include <algorithm>
#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/strings/str_cat.h"
#include "absl/strings/str_format.h"
#include "absl/strings/str_split.h"
#include "gb/base/unicode.h"
#include "gb/file/path.h"
#include "oz3/core/cpu_core.h"
#include "oz3/debugger/debug_text.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/program/program_map.h"

namespace oz3 {

namespace {

// What the view says with nothing to show.
constexpr std::string_view kNothingText = "The Ozzy isn't stopped.";

// The cells of an address, and the space after it.
constexpr int kAddressCells = 5;

// Source lines' tabs stop every this many cells, and the spaces of a whole
// tab.
constexpr int kTabCells = 4;
constexpr std::string_view kTabSpaces = "    ";

// Returns `line` with each tab as the spaces to the next tab stop.
std::string ExpandTabs(std::string_view line) {
  std::string text;
  int cells = 0;
  bool first = true;
  for (const std::string_view part : absl::StrSplit(line, '\t')) {
    if (!first) {
      const int spaces = kTabCells - cells % kTabCells;
      absl::StrAppend(&text, kTabSpaces.substr(0, spaces));
      cells += spaces;
    }
    first = false;
    absl::StrAppend(&text, part);
    cells += GetTextCellCount(part);
  }
  return text;
}

// Returns the first of `code` where a statement starts, or null if there is
// none.
const DebugCode* FindStart(absl::Span<const DebugCode> code) {
  for (const DebugCode& words : code) {
    if (words.starts) {
      return &words;
    }
  }
  return nullptr;
}

}  // namespace

CodeView::CodeView(const DebugTarget* target, const Debugger* debugger,
                   SourceFiles* source_files)
    : View("code"),
      target_(target),
      debugger_(debugger),
      source_files_(source_files) {}

//------------------------------------------------------------------------------
// Showing code
//------------------------------------------------------------------------------

void CodeView::ShowNextInstruction() {
  next_ = ReadNextAddress();
  if (next_.has_value()) {
    ShowAddress(*next_);
  }
}

std::optional<DebugAddress> CodeView::ReadNextAddress() const {
  if (target_->GetState() != DebugTarget::State::kStopped) {
    return std::nullopt;
  }
  const CpuCore* const core =
      target_->GetProcessor()->GetCore(target_->GetCore());
  return DebugAddress{.bank = core->GetInstructionBank(),
                      .address = core->GetInstructionAddress()};
}

void CodeView::ShowAddress(DebugAddress address) {
  const std::optional<SourceLine> line = FindSourceLine(address);
  if (line.has_value() && ShowFile(line->module, line->file, line->line)) {
    return;
  }
  content_ = Content::kNoSource;
  ClearSource();
  selected_address_ = address;
  Changed();
}

bool CodeView::ShowFile(int module, int file, int line) {
  if (source_files_ == nullptr) {
    return false;
  }
  const DebugModule* const debug_module = debugger_->GetModule(module);
  if (debug_module == nullptr || debug_module->map == nullptr) {
    return false;
  }
  const std::string_view path = debug_module->map->GetFile(file);
  if (path.empty()) {
    return false;
  }
  const absl::Span<const std::string> lines = source_files_->GetLines(path);
  if (lines.empty()) {
    return false;
  }
  if (content_ != Content::kSource || module_ != module || file_ != file ||
      map_ != debug_module->map) {
    content_ = Content::kSource;
    module_ = module;
    module_name_ = debug_module->name;
    map_ = debug_module->map;
    file_ = file;
    line_code_stamp_ = -1;
  }
  ReadLineCode();
  selected_line_ = std::clamp(line, 0, static_cast<int>(lines.size()) - 1);
  Changed();
  return true;
}

void CodeView::ShowNothing() {
  if (content_ == Content::kNothing) {
    return;
  }
  content_ = Content::kNothing;
  selected_address_ = {};
  selected_line_ = 0;
  ClearSource();
  Changed();
}

void CodeView::ClearSource() {
  module_ = -1;
  module_name_.clear();
  map_ = nullptr;
  file_ = -1;
  line_code_.clear();
  line_code_stamp_ = -1;
}

void CodeView::ReadLineCode() {
  // The modules may have changed since Update last read them, so the stamp is
  // the debugger's, not the one Update keeps.
  const int64_t stamp = debugger_->GetModulesStamp();
  if (stamp == line_code_stamp_) {
    return;
  }
  line_code_stamp_ = stamp;
  line_code_ = debugger_->GetLineRanges(module_, file_);
}

void CodeView::ShowSourceGone() {
  if (target_->GetState() == DebugTarget::State::kStopped) {
    ShowNextInstruction();
  } else {
    ShowNothing();
  }
}

std::optional<CodeView::SourceLine> CodeView::FindSourceLine(
    DebugAddress address) const {
  const std::optional<DebugAddressInfo> info = debugger_->FindAddress(address);
  if (!info.has_value() || info->statement == nullptr) {
    return std::nullopt;
  }
  return SourceLine{.module = info->module,
                    .file = info->statement->location.file,
                    .line = info->statement->location.line};
}

absl::Span<const std::string> CodeView::GetLines() const {
  if (content_ != Content::kSource) {
    return {};
  }
  return source_files_->GetLines(map_->GetFile(file_));
}

absl::Span<const DebugCode> CodeView::GetLineCode(int line) const {
  if (line < 0 || line >= static_cast<int>(line_code_.size())) {
    return {};
  }
  return line_code_[line];
}

//------------------------------------------------------------------------------
// Reading
//------------------------------------------------------------------------------

void CodeView::Update() {
  // Nothing of an Ozzy that is gone is kept, not even source, as the Ozzy a
  // restart powers on may not load it again.
  if (target_->GetState() == DebugTarget::State::kOff) {
    ShowNothing();
  }
  const std::optional<DebugAddress> next = ReadNextAddress();
  if (next != next_) {
    next_ = next;
    Changed();
  }

  // The rest is read again only once the debugger or the source files say it
  // changed, so a frame in which nothing did costs a few compares.
  if (const int64_t stamp = debugger_->GetModulesStamp();
      stamp != modules_stamp_) {
    modules_stamp_ = stamp;
    ReadModules();
  }
  if (source_files_ != nullptr) {
    if (const int64_t stamp = source_files_->GetStamp();
        stamp != files_stamp_) {
      files_stamp_ = stamp;
      ReadLines();
    }
  }
  if (const int64_t stamp = debugger_->GetBreakpointsStamp();
      stamp != breakpoints_stamp_) {
    breakpoints_stamp_ = stamp;
    ReadBreakpoints();
  }
}

void CodeView::ReadModules() {
  // A module added, removed, or given a map may change what the view shows.
  Changed();

  // Code with no source may have it now.
  if (content_ == Content::kNoSource) {
    ShowAddress(selected_address_);
    return;
  }
  if (content_ != Content::kSource) {
    return;
  }
  const DebugModule* const module = debugger_->GetModule(module_);
  if (module == nullptr || module->map != map_ || GetLines().empty()) {
    ShowSourceGone();
    return;
  }
  module_name_ = module->name;
  ReadLineCode();
}

void CodeView::ReadLines() {
  // Code with no source may have it now that a file was added or read again.
  if (content_ == Content::kNoSource) {
    ShowAddress(selected_address_);
    return;
  }
  if (content_ != Content::kSource) {
    return;
  }
  const absl::Span<const std::string> lines = GetLines();
  if (lines.empty()) {
    ShowSourceGone();
    return;
  }

  // The file may have changed, whether or not its lines did in number.
  selected_line_ =
      std::clamp(selected_line_, 0, static_cast<int>(lines.size()) - 1);
  Changed();
}

void CodeView::ReadBreakpoints() {
  std::vector<BreakpointMark> breakpoints;
  for (const DebugBreakpoint& breakpoint : debugger_->GetBreakpoints()) {
    for (const DebugAddress address : breakpoint.addresses) {
      breakpoints.push_back(
          {.address = address, .enabled = breakpoint.enabled});
    }
  }
  if (breakpoints != breakpoints_) {
    breakpoints_ = std::move(breakpoints);
    Changed();
  }
}

TextSize CodeView::GetPreferredTextSize(TextSize max) const {
  return {.columns = std::min(max.columns, kPreferredColumns),
          .rows = max.rows};
}

//------------------------------------------------------------------------------
// Scrolling
//------------------------------------------------------------------------------

int CodeView::GetTopLine(int rows) const {
  const int count = static_cast<int>(GetLines().size());
  return std::clamp(selected_line_ - rows / 3, 0, std::max(count - rows, 0));
}

//------------------------------------------------------------------------------
// Text
//------------------------------------------------------------------------------

std::string CodeView::GetMarks(absl::Span<const DebugCode> code) const {
  bool next = false;
  std::optional<bool> enabled;
  for (const DebugCode& words : code) {
    if (next_.has_value() && words.Contains(*next_)) {
      next = true;
    }
    for (const BreakpointMark& breakpoint : breakpoints_) {
      if (words.Contains(breakpoint.address)) {
        enabled = enabled.value_or(false) || breakpoint.enabled;
      }
    }
  }
  char32_t breakpoint_mark = U' ';
  if (enabled.has_value() && *enabled) {
    breakpoint_mark = kBreakpointMark;
  } else if (enabled.has_value()) {
    breakpoint_mark = kDisabledMark;
  }
  const char32_t next_mark = next ? kNextMark : U' ';
  std::string marks;
  gb::AppendUtf8(&marks, breakpoint_mark);
  gb::AppendUtf8(&marks, next_mark);
  marks.push_back(' ');
  return marks;
}

std::string CodeView::GetTitle() const {
  return absl::StrCat(FormatModuleName(module_name_), " ",
                      gb::RemoveFolder(map_->GetFile(file_)));
}

void CodeView::LayOutText(TextContent& content) const {
  if (content.size.rows <= 0) {
    return;
  }
  switch (content_) {
    case Content::kNothing:
      WriteText(content, {}, kNothingText);
      SetTextAttributes(content, 0, kTextFaint);
      return;
    case Content::kNoSource:
      WriteText(
          content, {},
          absl::StrCat("No source at ",
                       DescribeAddress(*debugger_, selected_address_), "."));
      return;
    case Content::kSource:
      WriteText(content, {}, GetTitle());
      LayOutSource(content);
      return;
  }
}

void CodeView::LayOutSource(TextContent& content) const {
  const absl::Span<const std::string> lines = GetLines();
  const int rows = content.size.rows - 1;
  const int top = GetTopLine(rows);
  const int count = std::min(rows, static_cast<int>(lines.size()) - top);
  for (int row = 0; row < count; ++row) {
    const int line = top + row;
    const absl::Span<const DebugCode> code = GetLineCode(line);
    std::string text = GetMarks(code);
    if (const DebugCode* const starts = FindStart(code); starts != nullptr) {
      absl::StrAppendFormat(&text, "%04X ", starts->address.address);
    } else {
      text.append(kAddressCells, ' ');
    }
    absl::StrAppend(&text, ExpandTabs(lines[line]));
    uint8_t attributes = 0;
    if (code.empty()) {
      attributes |= kTextFaint;
    }
    if (line == selected_line_) {
      attributes |= kTextInverse;
    }
    WriteText(content, {.row = row + 1}, text);
    SetTextAttributes(content, row + 1, attributes);
  }
}

}  // namespace oz3
