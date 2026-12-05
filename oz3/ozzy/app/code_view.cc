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

#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "absl/strings/str_cat.h"
#include "absl/strings/str_format.h"
#include "gb/file/path.h"
#include "oz3/core/cpu_core.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/app/registers_view.h"
#include "oz3/program/program_map.h"

namespace oz3 {

namespace {

// The marks, each a cell, in UTF-8 bytes, so they don't depend on how a
// compiler reads the source or encodes its strings: an arrow (U+2192), a
// filled circle (U+25CF), and an empty circle (U+25CB).
constexpr std::string_view kNextMark = "\xE2\x86\x92";
constexpr std::string_view kBreakpointMark = "\xE2\x97\x8F";
constexpr std::string_view kDisabledMark = "\xE2\x97\x8B";

// The cells of an address, and the space after it.
constexpr int kAddressCells = 5;

// Source lines' tabs stop every this many cells.
constexpr int kTabCells = 8;

// Returns `line` with each tab as the spaces to the next tab stop.
std::string ExpandTabs(std::string_view line) {
  std::string text;
  int cells = 0;
  for (const char c : line) {
    if (c == '\t') {
      const int spaces = kTabCells - cells % kTabCells;
      text.append(spaces, ' ');
      cells += spaces;
      continue;
    }
    text.push_back(c);

    // A UTF-8 continuation byte is part of the cell before it.
    if ((c & 0xC0) != 0x80) {
      ++cells;
    }
  }
  return text;
}

// Returns the end of the path of `map`'s file `file` that names it and no
// other of its files (see SourcePathEndsWith): its name, with as many of its
// folders as that takes.
std::string GetFileName(const ProgramMap& map, int file) {
  const absl::Span<const std::string> paths = map.GetFiles();
  const std::string_view path = paths[file];
  std::string_view name = gb::RemoveFolder(path);
  while (name.size() < path.size()) {
    bool unique = true;
    for (int other = 0; other < static_cast<int>(paths.size()); ++other) {
      if (other != file && SourcePathEndsWith(paths[other], name)) {
        unique = false;
        break;
      }
    }
    if (unique) {
      break;
    }

    // The name and the folder before it, from the separator before that.
    const std::string_view before =
        path.substr(0, path.size() - name.size() - 1);
    const size_t separator = before.find_last_of("/:");
    if (separator == std::string_view::npos) {
      name = path;
    } else {
      name = path.substr(separator + 1);
    }
  }
  return std::string(name);
}

// Returns the address `offset` words into `segment`.
DebugAddress GetSegmentAddress(const DebugSegment& segment, int offset) {
  return {.bank = segment.bank,
          .address = static_cast<uint16_t>(segment.address + offset)};
}

}  // namespace

CodeView::CodeView() : View("code") {}

//------------------------------------------------------------------------------
// Showing code
//------------------------------------------------------------------------------

void CodeView::Show(const Debugger* debugger, const Processor* processor,
                    SourceFiles* source_files, int core) {
  debugger_ = debugger;
  processor_ = processor;
  source_files_ = source_files;
  core_ = core;
  core_address_ = GetCoreAddress(*processor->GetCore(core));
  breakpoints_.clear();
  modules_.clear();
  ShowAddress(core_address_);
  Update();
}

void CodeView::Clear() {
  debugger_ = nullptr;
  processor_ = nullptr;
  source_files_ = nullptr;
  breakpoints_.clear();
  ShowDisassembly({});
}

void CodeView::ShowAddress(DebugAddress address) {
  if (processor_ == nullptr) {
    return;
  }
  const std::optional<SourceLine> line = FindSourceLine(address);
  if (!line.has_value() || !ShowFile(line->module, line->file, line->line)) {
    ShowDisassembly(address);
  }
}

bool CodeView::ShowFile(int module, int file, int line) {
  if (processor_ == nullptr || source_files_ == nullptr) {
    return false;
  }
  const DebugModule* const debug_module = debugger_->GetModule(module);
  if (debug_module == nullptr || debug_module->map == nullptr || file < 0 ||
      file >= static_cast<int>(debug_module->map->GetFiles().size())) {
    return false;
  }
  const absl::Span<const std::string> lines =
      source_files_->GetLines(debug_module->map->GetFiles()[file]);
  if (lines.empty()) {
    return false;
  }
  if (module_ != module || file_ != file || map_ != debug_module->map) {
    file_ = file;
    module_ = module;
    module_name_ = debug_module->name;
    map_ = debug_module->map;
    ReadLineCode(*debug_module);
  }
  selected_line_ = std::clamp(line, 0, static_cast<int>(lines.size()) - 1);
  Changed();
  return true;
}

void CodeView::ShowDisassembly(DebugAddress address) {
  file_ = -1;
  module_ = -1;
  module_name_.clear();
  map_ = nullptr;
  line_code_.clear();
  selected_address_ = address;
  Changed();
}

absl::StatusOr<DebugLocation> CodeView::GetSelectedLocation() const {
  if (processor_ == nullptr) {
    return absl::FailedPreconditionError(
        "The code view has no selected line outside break mode.");
  }
  DebugLocation location;
  DebugAddress address;
  if (file_ >= 0) {
    const std::optional<DebugAddress> line_address = FindLineAddress();
    if (!line_address.has_value()) {
      return absl::FailedPreconditionError(
          "There is no code at or after the code view's selected line.");
    }
    address = *line_address;
    location = DebugLine{.module = module_name_,
                         .file = GetFileName(*map_, file_),
                         .line = selected_line_ + 1};
  } else {
    address = selected_address_;
    const std::optional<DebugAddressInfo> info =
        debugger_->FindAddress(address);
    if (!info.has_value() || info->label == nullptr) {
      return address;
    }
    location = DebugLabel{.module = debugger_->GetModule(info->module)->name,
                          .label = info->label->name,
                          .offset = info->offset - info->label->offset};
  }

  // A location that is in other places too (a module loaded more than once,
  // or a file included more than once) is written as the address.
  const absl::StatusOr<std::vector<DebugAddress>> addresses =
      debugger_->Resolve(location);
  if (!addresses.ok() || addresses->size() != 1 ||
      addresses->front() != address) {
    return address;
  }
  return location;
}

std::optional<DebugAddress> CodeView::FindLineAddress() const {
  const int count = static_cast<int>(line_code_.size());
  for (int line = selected_line_; line < count; ++line) {
    for (const LineCode& code : line_code_[line]) {
      if (code.starts) {
        return DebugAddress{.bank = code.bank,
                            .address = static_cast<uint16_t>(code.begin)};
      }
    }
  }
  return std::nullopt;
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

void CodeView::ReadLineCode(const DebugModule& module) {
  line_code_.clear();
  line_code_.resize(GetLines().size());
  for (const ProgramMap::Statement& statement : map_->GetStatements()) {
    const int line = statement.location.line;
    if (statement.location.file != file_ ||
        line >= static_cast<int>(line_code_.size())) {
      continue;
    }
    const DebugAddress address =
        GetSegmentAddress(module.segments[statement.segment], statement.offset);
    line_code_[line].push_back({.bank = address.bank,
                                .begin = address.address,
                                .end = address.address + statement.size,
                                .starts = !statement.continues});
  }
}

absl::Span<const std::string> CodeView::GetLines() const {
  if (file_ < 0) {
    return {};
  }
  return source_files_->GetLines(map_->GetFiles()[file_]);
}

//------------------------------------------------------------------------------
// View
//------------------------------------------------------------------------------

void CodeView::Update() {
  if (processor_ == nullptr) {
    return;
  }

  // A command may have changed the modules or their maps, which reads the
  // source files again, as the host forgets them then.
  std::vector<ModuleMap> modules;
  for (const int id : debugger_->GetModuleIds()) {
    modules.push_back({.id = id, .map = debugger_->GetModule(id)->map});
  }
  if (modules != modules_) {
    modules_ = std::move(modules);
    Changed();
    if (file_ >= 0) {
      const DebugModule* const module = debugger_->GetModule(module_);
      if (module != nullptr && module->map == map_ && !GetLines().empty()) {
        ReadLineCode(*module);
        selected_line_ = std::clamp(selected_line_, 0,
                                    static_cast<int>(line_code_.size()) - 1);
      } else {
        ShowAddress(core_address_);
      }
    }
  }

  // The file may no longer read, once the host forgets it.
  if (file_ >= 0 && GetLines().empty()) {
    ShowAddress(core_address_);
  }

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

bool CodeView::TakesKeys() const { return processor_ != nullptr; }

bool CodeView::HandleKey(uint16_t key) {
  if (processor_ == nullptr) {
    return false;
  }

  // Keys act on the code as it is now, which a command may have changed since
  // the last Update.
  Update();

  // Keys move through the code as it was last laid out, which is what was
  // shown, below its title.
  const int rows = std::max(GetLaidOutSize().rows - 1, 1);
  const int page = std::max(rows - 1, 1);
  int lines = 0;
  int scroll = 0;
  switch (key) {
    case kKeyUp:
      lines = -1;
      break;
    case kKeyDown:
      lines = 1;
      break;
    case kKeyPageUp:
      lines = -page;
      scroll = -page;
      break;
    case kKeyPageDown:
      lines = page;
      scroll = page;
      break;
    case kKeyHome:
      ShowAddress(core_address_);
      return true;
    case kKeyHome | kKeyCtrl:
      GoToEnd(/*end=*/false);
      return true;
    case kKeyEnd | kKeyCtrl:
      GoToEnd(/*end=*/true);
      return true;
    case kKeyLeft | kKeyCtrl:
      GoToFile(/*next=*/false);
      return true;
    case kKeyRight | kKeyCtrl:
      GoToFile(/*next=*/true);
      return true;
    case kKeyTab:
      SwitchMode();
      return true;
    default:
      return false;
  }
  if (file_ >= 0) {
    MoveSource(lines, scroll, rows);
  } else {
    MoveDisassembly(lines, scroll, rows);
  }
  return true;
}

TextSize CodeView::GetPreferredTextSize(TextSize max) const {
  return {.columns = std::min(max.columns, kPreferredColumns),
          .rows = max.rows};
}

//------------------------------------------------------------------------------
// Moving
//------------------------------------------------------------------------------

void CodeView::MoveSource(int lines, int scroll, int rows) {
  const int count = static_cast<int>(GetLines().size());
  const int top = GetTopLine(rows);
  selected_line_ = std::clamp(selected_line_ + lines, 0, count - 1);
  top_line_ = std::clamp(top + scroll, 0, std::max(count - rows, 0));
  if (selected_line_ < top_line_) {
    top_line_ = selected_line_;
  } else if (selected_line_ >= top_line_ + rows) {
    top_line_ = selected_line_ - rows + 1;
  }
  Changed();
}

void CodeView::MoveDisassembly(int lines, int scroll, int rows) {
  const DebugAddress top = StepAddress(GetTopAddress(rows), scroll);
  selected_address_ = StepAddress(selected_address_, lines);

  // The selected instruction is kept in view, at the top if it moved above
  // it, or at the bottom if below.
  if (IsSelectedShown(top, rows)) {
    top_address_ = top;
  } else if (lines > 0) {
    top_address_ = StepAddress(selected_address_, -(rows - 1));
  } else {
    top_address_ = selected_address_;
  }
  Changed();
}

void CodeView::GoToEnd(bool end) {
  if (file_ >= 0) {
    const int count = static_cast<int>(GetLines().size());
    selected_line_ = end ? count - 1 : 0;
    Changed();
    return;
  }
  const std::optional<DebugAddressInfo> info =
      debugger_->FindAddress(selected_address_);
  if (!info.has_value()) {
    const uint16_t address = end ? 0xFFFF : 0;
    ShowDisassembly({.bank = selected_address_.bank, .address = address});
    return;
  }
  const DebugSegment& segment =
      debugger_->GetModule(info->module)->segments[info->segment];
  if (end) {
    ShowDisassembly(
        GetPreviousAddress(GetSegmentAddress(segment, segment.size)));
  } else {
    ShowDisassembly(GetSegmentAddress(segment, 0));
  }
}

void CodeView::GoToFile(bool next) {
  int module = module_;
  int file = file_;
  std::shared_ptr<const ProgramMap> map = map_;
  if (file < 0) {
    const std::optional<SourceLine> line = FindSourceLine(selected_address_);
    if (!line.has_value()) {
      return;
    }
    module = line->module;
    file = line->file;
    map = debugger_->GetModule(module)->map;
  }
  const int count = static_cast<int>(map->GetFiles().size());
  const int step = next ? 1 : -1;
  for (file += step; file >= 0 && file < count; file += step) {
    if (ShowFile(module, file, 0)) {
      return;
    }
  }
}

void CodeView::SwitchMode() {
  if (file_ < 0) {
    ShowAddress(selected_address_);
    return;
  }

  // A line that wrote nothing switches at the next line that did.
  if (const std::optional<DebugAddress> address = FindLineAddress();
      address.has_value()) {
    ShowDisassembly(*address);
  }
}

int CodeView::GetTopLine(int rows) const {
  if (selected_line_ >= top_line_ && selected_line_ < top_line_ + rows) {
    return top_line_;
  }
  const int count = static_cast<int>(GetLines().size());
  return std::clamp(selected_line_ - rows / 3, 0, std::max(count - rows, 0));
}

DebugAddress CodeView::GetTopAddress(int rows) const {
  if (IsSelectedShown(top_address_, rows)) {
    return top_address_;
  }
  return StepAddress(selected_address_, -(rows / 3));
}

bool CodeView::IsSelectedShown(DebugAddress top, int rows) const {
  return IsSelectedIn(debugger_->Disassemble(core_, top, rows));
}

bool CodeView::IsSelectedIn(
    absl::Span<const DebugInstruction> instructions) const {
  for (const DebugInstruction& instruction : instructions) {
    if (instruction.address == selected_address_) {
      return true;
    }
  }
  return false;
}

DebugAddress CodeView::StepAddress(DebugAddress address, int count) const {
  for (; count < 0; ++count) {
    address = GetPreviousAddress(address);
  }
  for (; count > 0; --count) {
    address = GetNextAddress(address);
  }
  return address;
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

DebugAddress CodeView::GetNextAddress(DebugAddress address) const {
  const DebugInstruction instruction =
      debugger_->Disassemble(core_, address, 1).front();
  return {.bank = address.bank,
          .address = static_cast<uint16_t>(address.address + instruction.size)};
}

//------------------------------------------------------------------------------
// Text
//------------------------------------------------------------------------------

std::string CodeView::GetMarks(absl::Span<const LineCode> code) const {
  bool next = false;
  std::optional<bool> enabled;
  for (const LineCode& words : code) {
    const auto contains = [&words](DebugAddress address) {
      return address.bank == words.bank && address.address >= words.begin &&
             address.address < words.end;
    };
    next = next || contains(core_address_);
    for (const BreakpointMark& breakpoint : breakpoints_) {
      if (contains(breakpoint.address)) {
        enabled = enabled.value_or(false) || breakpoint.enabled;
      }
    }
  }
  std::string marks;
  if (!enabled.has_value()) {
    marks = " ";
  } else if (*enabled) {
    marks = kBreakpointMark;
  } else {
    marks = kDisabledMark;
  }
  absl::StrAppend(&marks, next ? kNextMark : " ", " ");
  return marks;
}

std::string CodeView::GetTitle() const {
  if (file_ >= 0) {
    return absl::StrCat("\"", module_name_, "\" ",
                        gb::RemoveFolder(map_->GetFiles()[file_]));
  }
  const std::optional<DebugAddressInfo> info =
      debugger_->FindAddress(selected_address_);
  if (!info.has_value()) {
    return "Disassembly";
  }
  return absl::StrCat("\"", debugger_->GetModule(info->module)->name,
                      "\" disassembly");
}

void CodeView::LayOutText(TextContent& content) const {
  if (processor_ == nullptr || content.size.rows <= 0) {
    return;
  }
  WriteText(content, {}, GetTitle());
  if (file_ >= 0) {
    LayOutSource(content);
  } else {
    LayOutDisassembly(content);
  }
}

void CodeView::LayOutSource(TextContent& content) const {
  const absl::Span<const std::string> lines = GetLines();
  const int rows = content.size.rows - 1;
  const int top = GetTopLine(rows);
  const int count = std::min(rows, static_cast<int>(lines.size()) - top);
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
    uint8_t attributes = code.empty() ? kTextFaint : 0;
    if (line == selected_line_) {
      attributes |= kTextInverse;
    }
    WriteText(content, {.row = row + 1}, text);
    SetTextAttributes(content, row + 1, attributes);
  }
}

void CodeView::LayOutDisassembly(TextContent& content) const {
  const int rows = content.size.rows - 1;
  std::vector<DebugInstruction> instructions =
      debugger_->Disassemble(core_, top_address_, rows);
  if (!IsSelectedIn(instructions)) {
    instructions = debugger_->Disassemble(core_, GetTopAddress(rows), rows);
  }

  // Labels are written in a column as wide as the widest shown.
  std::vector<std::string> labels;
  int label_cells = 0;
  for (const DebugInstruction& instruction : instructions) {
    std::string& label = labels.emplace_back();
    const std::optional<DebugAddressInfo> info =
        debugger_->FindAddress(instruction.address);
    if (info.has_value() && info->label != nullptr &&
        info->label->offset == info->offset) {
      label = absl::StrCat(info->label->name, ":");
      label_cells = std::max(label_cells, GetTextCellCount(label) + 1);
    }
  }

  for (int row = 0; row < static_cast<int>(instructions.size()); ++row) {
    const DebugInstruction& instruction = instructions[row];
    const LineCode code = {
        .bank = instruction.address.bank,
        .begin = instruction.address.address,
        .end = instruction.address.address + instruction.size,
        .starts = true};
    std::string text = GetMarks(absl::MakeConstSpan(&code, 1));
    absl::StrAppendFormat(&text, "%04X %-*s%s", instruction.address.address,
                          label_cells, labels[row], instruction.text);
    WriteText(content, {.row = row + 1}, text);
    if (instruction.address == selected_address_) {
      SetTextAttributes(content, row + 1, kTextInverse);
    }
  }
}

}  // namespace oz3
