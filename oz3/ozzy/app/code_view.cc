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

// The rows of lines the view reads disassembly for before it is first laid
// out.
constexpr int kDefaultRows = 24;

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

// Returns the instruction of `instructions` that holds the word at `address`,
// or null if none does.
const DebugInstruction* FindInstruction(
    absl::Span<const DebugInstruction> instructions, DebugAddress address) {
  for (const DebugInstruction& instruction : instructions) {
    const int offset =
        static_cast<uint16_t>(address.address - instruction.address.address);
    if (instruction.address.bank == address.bank && offset < instruction.size) {
      return &instruction;
    }
  }
  return nullptr;
}

// Returns the address `offset` words into `segment`.
DebugAddress GetSegmentAddress(const DebugSegment& segment, int offset) {
  return {.bank = segment.bank,
          .address = static_cast<uint16_t>(segment.address + offset)};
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
  // Memory is read again at each stop.
  next_ = ReadNextAddress();
  read_.reset();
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
  if (ShowDisassembly(address)) {
    return;
  }
  content_ = Content::kNoSource;
  ClearSource();
  ClearDisassembly();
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
      map_ != debug_module->map || line_code_.size() != lines.size()) {
    content_ = Content::kSource;
    ClearDisassembly();
    module_ = module;
    module_name_ = debug_module->name;
    map_ = debug_module->map;
    file_ = file;
    ReadLineCode(*debug_module);
  }
  selected_line_ = std::clamp(line, 0, static_cast<int>(lines.size()) - 1);
  Changed();
  return true;
}

bool CodeView::ShowDisassembly(DebugAddress address) {
  if (target_->GetState() != DebugTarget::State::kStopped || address.bank < 0 ||
      address.bank >= kMaxMemoryBanks) {
    return false;
  }

  // Memory already read is kept, as ReadDisassembly reads it again only when
  // it needs to.
  if (content_ != Content::kDisassembly) {
    content_ = Content::kDisassembly;
    ClearSource();
    ClearDisassembly();
  }
  if (address != selected_address_) {
    selected_address_ = address;
    Changed();
  }
  ReadDisassembly();
  return true;
}

void CodeView::ShowNothing() {
  if (content_ == Content::kNothing) {
    return;
  }
  content_ = Content::kNothing;
  selected_address_ = {};
  selected_line_ = 0;
  top_address_ = {};
  ClearSource();
  ClearDisassembly();
  Changed();
}

void CodeView::ClearDisassembly() {
  instructions_.clear();
  labels_.clear();
  disassembly_module_.clear();
  read_.reset();
  faint_ = false;
}

void CodeView::ClearSource() {
  module_ = -1;
  module_name_.clear();
  map_ = nullptr;
  file_ = -1;
  line_code_.clear();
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

void CodeView::ReadLineCode(const DebugModule& module) {
  line_code_.clear();
  line_code_.resize(GetLines().size());
  for (const ProgramMap::Statement& statement : map_->GetStatements()) {
    const int line = statement.location.line;
    if (statement.location.file != file_ || line < 0 ||
        line >= static_cast<int>(line_code_.size()) || statement.segment < 0 ||
        statement.segment >= static_cast<int>(module.segments.size())) {
      continue;
    }
    const DebugAddress address =
        GetSegmentAddress(module.segments[statement.segment], statement.offset);
    const int end = address.address + statement.size;
    line_code_[line].push_back({.bank = address.bank,
                                .begin = address.address,
                                .end = std::min(end, 0x10000),
                                .starts = !statement.continues});

    // Words past the end of the bank wrap to its start.
    if (end > 0x10000) {
      line_code_[line].push_back(
          {.bank = address.bank, .begin = 0, .end = end - 0x10000});
    }
  }
  selected_line_ =
      std::clamp(selected_line_, 0, static_cast<int>(line_code_.size()) - 1);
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
    // Another next instruction is another stop, so memory is read again.
    next_ = next;
    read_.reset();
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

  // Disassembly compares what it last read for with the stop, the selection,
  // and the size, and reads memory only when one differs.
  ReadDisassembly();
}

void CodeView::ReadModules() {
  // A module added, removed, or given a map may change what the view shows.
  Changed();

  // Code with no source may have it now. Disassembly is kept otherwise, with
  // the labels of the modules there now.
  if (content_ == Content::kDisassembly) {
    const std::optional<SourceLine> line = FindSourceLine(selected_address_);
    if (!line.has_value() || !ShowFile(line->module, line->file, line->line)) {
      ReadLabels();
    }
    return;
  }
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
  ReadLineCode(*module);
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
  const DebugModule* const module = debugger_->GetModule(module_);
  if (module != nullptr && lines.size() != line_code_.size()) {
    ReadLineCode(*module);
  }
  Changed();
}

void CodeView::ReadDisassembly() {
  if (content_ != Content::kDisassembly) {
    return;
  }

  // Disassembly is read only at a stop, so it is shown only once the Ozzy has
  // stopped, and kept, faint, while it runs on.
  const bool faint = target_->GetState() != DebugTarget::State::kStopped;
  if (faint != faint_) {
    faint_ = faint;
    Changed();
  }
  if (faint) {
    // Memory may change before the next stop, so it is read again then.
    read_.reset();
    return;
  }

  // Memory doesn't change while stopped, so it is read again only for
  // another selection, size, or core.
  const DisassemblyRead read = {.selected = selected_address_,
                                .rows = GetShownRows(),
                                .core = target_->GetCore()};
  if (read_ == read) {
    return;
  }
  read_ = read;
  std::vector<DebugInstruction> instructions = ReadInstructions(read.rows);

  // A word partway through an instruction selects the instruction.
  if (const DebugInstruction* const selected =
          FindInstruction(instructions, selected_address_);
      selected != nullptr) {
    selected_address_ = selected->address;
    read_->selected = selected_address_;
  }
  if (instructions != instructions_) {
    instructions_ = std::move(instructions);
  }

  // The labels and the title's module are held, so a layout only writes them.
  ReadLabels();
}

std::vector<DebugInstruction> CodeView::ReadInstructions(int rows) {
  const Debugger* const debugger = target_->GetDebugger();
  const int core = target_->GetCore();

  // Where the selected address is known to start an instruction (the next
  // one, or a statement's), decoding must reach that start, as data before
  // it, or a word partway through an instruction, can decode as others that
  // pass over it. Otherwise it is a word of whichever instruction holds it.
  const std::optional<DebugAddressInfo> info =
      debugger_->FindAddress(selected_address_);
  const bool starts = (next_.has_value() && *next_ == selected_address_) ||
                      (info.has_value() && info->statement != nullptr &&
                       info->statement->offset == info->offset);

  // The top is kept while decoding from it reaches the selected instruction,
  // and otherwise steps back from it, a third of the rows at most, and less
  // where decoding from there doesn't.
  std::vector<DebugInstruction> instructions =
      debugger->Disassemble(core, top_address_, rows);
  if (Reaches(instructions, starts)) {
    return instructions;
  }
  for (int steps = rows / 3; steps >= 0; --steps) {
    DebugAddress top = selected_address_;
    for (int step = 0; step < steps; ++step) {
      top = GetPreviousAddress(top);
    }
    instructions = debugger->Disassemble(core, top, rows);
    if (Reaches(instructions, starts)) {
      top_address_ = top;
      return instructions;
    }
  }
  top_address_ = selected_address_;
  return debugger->Disassemble(core, top_address_, rows);
}

bool CodeView::Reaches(absl::Span<const DebugInstruction> instructions,
                       bool starts) const {
  const DebugInstruction* const found =
      FindInstruction(instructions, selected_address_);
  if (found == nullptr) {
    return false;
  }
  return !starts || found->address == selected_address_;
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

int CodeView::GetShownRows() const {
  const int rows = GetLaidOutSize().rows - 1;
  if (rows <= 0) {
    return kDefaultRows;
  }
  return rows;
}

int CodeView::GetTopLine(int rows) const {
  const int count = static_cast<int>(GetLines().size());
  return std::clamp(selected_line_ - rows / 3, 0, std::max(count - rows, 0));
}

DebugAddress CodeView::GetPreviousAddress(DebugAddress address) const {
  const DebugAddress before = {
      .bank = address.bank,
      .address = static_cast<uint16_t>(address.address - 1)};
  const std::optional<DebugAddressInfo> info = debugger_->FindAddress(before);
  if (!info.has_value() || info->statement == nullptr) {
    return before;
  }
  return GetSegmentAddress(
      debugger_->GetModule(info->module)->segments[info->segment],
      info->statement->offset);
}

//------------------------------------------------------------------------------
// Text
//------------------------------------------------------------------------------

std::string CodeView::GetMarks(absl::Span<const LineCode> code) const {
  bool next = false;
  std::optional<bool> enabled;
  for (const LineCode& words : code) {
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
  if (content_ == Content::kSource) {
    return absl::StrCat(FormatModuleName(module_name_), " ",
                        gb::RemoveFolder(map_->GetFile(file_)));
  }
  if (disassembly_module_.empty()) {
    return "Disassembly";
  }
  return absl::StrCat(FormatModuleName(disassembly_module_), " disassembly");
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
    case Content::kDisassembly:
      WriteText(content, {}, GetTitle());
      LayOutDisassembly(content);
      return;
  }
}

void CodeView::LayOutSource(TextContent& content) const {
  const absl::Span<const std::string> lines = GetLines();
  const int rows = content.size.rows - 1;
  const int top = GetTopLine(rows);
  const int count = std::min(
      rows, static_cast<int>(std::min(lines.size(), line_code_.size())) - top);
  for (int row = 0; row < count; ++row) {
    const int line = top + row;
    const std::vector<LineCode>& code = line_code_[line];
    std::string text = GetMarks(code);
    const auto starts = std::find_if(
        code.begin(), code.end(), [](const LineCode& c) { return c.starts; });
    if (starts != code.end()) {
      absl::StrAppendFormat(&text, "%04X ", starts->begin);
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

void CodeView::ReadLabels() {
  labels_.clear();
  labels_.reserve(instructions_.size());
  for (const DebugInstruction& instruction : instructions_) {
    std::string& label = labels_.emplace_back();
    const std::optional<DebugAddressInfo> info =
        debugger_->FindAddress(instruction.address);
    if (info.has_value() && info->label != nullptr &&
        info->label->offset == info->offset) {
      label = absl::StrCat(info->label->name, ":");
    }
  }
  const std::optional<DebugAddressInfo> info =
      debugger_->FindAddress(selected_address_);
  disassembly_module_.clear();
  if (info.has_value()) {
    disassembly_module_ = debugger_->GetModule(info->module)->name;
  }
  Changed();
}

void CodeView::LayOutDisassembly(TextContent& content) const {
  // The instructions were read for the size last laid out, so at another size
  // they start where the selected one is in view.
  const int rows = content.size.rows - 1;
  const auto selected =
      std::find_if(instructions_.begin(), instructions_.end(),
                   [this](const DebugInstruction& instruction) {
                     return instruction.address == selected_address_;
                   });
  const int index = static_cast<int>(selected - instructions_.begin());
  int first = 0;
  if (selected != instructions_.end() && index >= rows) {
    first = index - rows / 3;
  }
  const absl::Span<const DebugInstruction> instructions =
      absl::MakeConstSpan(instructions_).subspan(first);

  // While the Ozzy runs, the rows last read are faint, title too.
  const uint8_t base = faint_ ? kTextFaint : 0;
  SetTextAttributes(content, 0, base);
  const int count = std::min(rows, static_cast<int>(instructions.size()));

  // Labels are written in a column as wide as the widest shown.
  const absl::Span<const std::string> labels =
      absl::MakeConstSpan(labels_).subspan(first);
  int label_cells = 0;
  for (int row = 0; row < count; ++row) {
    if (!labels[row].empty()) {
      label_cells = std::max(label_cells, GetTextCellCount(labels[row]) + 1);
    }
  }

  for (int row = 0; row < count; ++row) {
    const DebugInstruction& instruction = instructions[row];
    const int begin = instruction.address.address;
    const int end = begin + instruction.size;
    std::vector<LineCode> code = {{.bank = instruction.address.bank,
                                   .begin = begin,
                                   .end = std::min(end, 0x10000),
                                   .starts = true}};
    if (end > 0x10000) {
      code.push_back(
          {.bank = instruction.address.bank, .begin = 0, .end = end - 0x10000});
    }
    std::string text = GetMarks(code);
    absl::StrAppendFormat(&text, "%04X %s", instruction.address.address,
                          labels[row]);
    text.append(label_cells - GetTextCellCount(labels[row]), ' ');
    absl::StrAppend(&text, instruction.text);
    WriteText(content, {.row = row + 1}, text);
    uint8_t attributes = base;
    if (instruction.address == selected_address_) {
      attributes |= kTextInverse;
    }
    SetTextAttributes(content, row + 1, attributes);
  }
}

}  // namespace oz3
