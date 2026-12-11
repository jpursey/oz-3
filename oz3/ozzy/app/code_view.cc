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
#include <variant>
#include <vector>

#include "absl/strings/str_cat.h"
#include "absl/strings/str_format.h"
#include "gb/base/unicode.h"
#include "gb/file/path.h"
#include "oz3/core/cpu_core.h"
#include "oz3/debugger/debug_text.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/app/debug_view_keys.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/program/program_map.h"

namespace oz3 {

namespace {

// The cells of a line's marks, and the space after them (see GetMarks).
constexpr int kMarksCells = 3;

// The cells of an address, and the space after it.
constexpr int kAddressCells = 5;

// Source lines' tabs stop every this many cells.
constexpr int kTabCells = 4;

// The rows of lines the view reads disassembly for before it is first laid
// out.
constexpr int kDefaultRows = 24;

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

// Returns whether `size` words from `start`, which may wrap at the end of its
// bank, as an instruction's do, hold the word at `address`.
bool Holds(DebugAddress start, int size, DebugAddress address) {
  return start.bank == address.bank &&
         static_cast<uint16_t>(address.address - start.address) < size;
}

// Returns the instruction of `instructions` that holds the word at `address`,
// or null if none does.
const DebugInstruction* FindInstruction(
    absl::Span<const DebugInstruction> instructions, DebugAddress address) {
  for (const DebugInstruction& instruction : instructions) {
    if (Holds(instruction.address, instruction.size, address)) {
      return &instruction;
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
  if (ShowSourceAt(address) || ShowDisassembly(address, /*chosen=*/false)) {
    return;
  }
  SetContent(Content::kNoSource);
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
    SetContent(Content::kSource);
    top_line_ = 0;
    module_ = module;
    module_name_ = debug_module->name;
    map_ = debug_module->map;
    file_ = file;
    line_code_stamp_ = -1;
  } else {
    // The top shown is kept while the line is in view.
    top_line_ = GetTopLine(GetShownRows());
  }
  ReadLineCode();
  selected_line_ = std::clamp(line, 0, static_cast<int>(lines.size()) - 1);
  Changed();
  return true;
}

bool CodeView::ShowDisassembly(DebugAddress address, bool chosen) {
  if (target_->GetState() != DebugTarget::State::kStopped || address.bank < 0 ||
      address.bank >= kMaxMemoryBanks) {
    return false;
  }

  // Memory already read is kept, as ReadDisassembly reads it again only when
  // it needs to.
  SetContent(Content::kDisassembly);
  chosen_ = chosen;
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
  SetContent(Content::kNothing);
  selected_address_ = {};
  selected_line_ = 0;
  top_address_ = {};
  top_line_ = 0;
  Changed();
}

void CodeView::SetContent(Content content) {
  if (content == content_) {
    return;
  }
  content_ = content;
  module_ = -1;
  module_name_.clear();
  map_ = nullptr;
  file_ = -1;
  line_code_ = {};
  line_code_stamp_ = -1;
  instructions_.clear();
  label_lines_.clear();
  label_starts_.clear();
  disassembly_module_.clear();
  read_.reset();
  faint_ = false;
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

absl::StatusOr<DebugLocation> CodeView::GetSelectedLocation() const {
  if (content_ == Content::kNothing) {
    return absl::FailedPreconditionError("The code view shows no code.");
  }
  if (content_ == Content::kNoSource) {
    return selected_address_;
  }
  if (content_ == Content::kDisassembly) {
    const DebugLocation location =
        GetRelativeLocation(*debugger_, selected_address_);
    if (std::holds_alternative<DebugAddress>(location) ||
        ResolvesTo(location, selected_address_)) {
      return location;
    }
    return selected_address_;
  }
  const std::optional<DebugAddress> address = FindLineAddress();
  if (!address.has_value()) {
    return absl::FailedPreconditionError(
        "There is no code at or after the code view's selected line.");
  }

  // The file is named by its name, or by its whole path where another file of
  // the module has that name.
  const std::string_view path = map_->GetFile(file_);
  const DebugLine by_name = {.module = module_name_,
                             .file = std::string(gb::RemoveFolder(path)),
                             .line = selected_line_ + 1};
  if (ResolvesTo(by_name, *address)) {
    return by_name;
  }
  const DebugLine by_path = {.module = module_name_,
                             .file = std::string(path),
                             .line = selected_line_ + 1};
  if (ResolvesTo(by_path, *address)) {
    return by_path;
  }
  return *address;
}

std::optional<int> CodeView::GetSelectedModule() const {
  switch (content_) {
    case Content::kNothing:
      return std::nullopt;
    case Content::kSource:
      // The module may be gone, until Update reads the modules.
      if (debugger_->GetModule(module_) == nullptr) {
        return std::nullopt;
      }
      return module_;
    case Content::kNoSource:
    case Content::kDisassembly:
      break;
  }
  const std::optional<DebugAddressInfo> info =
      debugger_->FindAddress(selected_address_);
  if (!info.has_value()) {
    return std::nullopt;
  }
  return info->module;
}

bool CodeView::ResolvesTo(const DebugLocation& location,
                          DebugAddress address) const {
  const absl::StatusOr<std::vector<DebugAddress>> addresses =
      debugger_->Resolve(location);
  return addresses.ok() && addresses->size() == 1 &&
         addresses->front() == address;
}

bool CodeView::ShowSourceAt(DebugAddress address) {
  const std::optional<SourceLine> line = FindSourceLine(address);
  return line.has_value() && ShowFile(line->module, line->file, line->line);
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

  // Disassembly shown as the code had no source shows source if it has some
  // now. Disassembly chosen with Tab is kept, as is any other, with the labels
  // of the modules there now.
  if (content_ == Content::kDisassembly) {
    if (!chosen_ && ShowSourceAt(selected_address_)) {
      return;
    }
    ReadLabelsAgain();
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
  ReadLineCode();
}

void CodeView::ReadLines() {
  // Code with no source may have it now that a file was added or read again,
  // but disassembly chosen with Tab is kept.
  if (content_ == Content::kDisassembly) {
    if (!chosen_) {
      ShowSourceAt(selected_address_);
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

  // Memory doesn't change while stopped, so it is read again only for another
  // selection, top, size, or core.
  const DisassemblyRead read = {.selected = selected_address_,
                                .top = top_address_,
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
  read_->top = top_address_;
  instructions_ = std::move(instructions);

  // The labels and the title's module are held, so a layout only writes them.
  ReadLabels();
}

void CodeView::ReadLabelsAgain() {
  // At a stop, the instructions are read again too, as how many fit changes
  // with the label lines.
  read_.reset();
  ReadDisassembly();
  if (faint_) {
    ReadLabels();
  }
}

std::vector<DebugInstruction> CodeView::ReadInstructions(int rows) {
  // The top is kept while decoding from it reaches the selected instruction
  // within the rows, label lines included, and otherwise steps back from it,
  // a third of the rows of lines above the selected one's labels at most, and
  // less where decoding from there doesn't, which is found from the
  // instructions' sizes alone, so only the rows shown are disassembled. The
  // steps back are found once, and tried from the farthest.
  const bool starts = SelectedStarts();
  if (!Reaches(top_address_, rows, starts)) {
    // Each step back takes at least a line, so the steps are at most a third
    // of the rows.
    std::vector<DebugAddress> tops;
    tops.reserve(rows / 3 + 1);
    tops.push_back(selected_address_);
    int above = 0;
    while (true) {
      const DebugAddress top = GetPreviousAddress(tops.back());
      above += CountLabelLines(top) + 1;
      if (above > rows / 3) {
        break;
      }
      tops.push_back(top);
    }
    top_address_ = selected_address_;
    for (int step = static_cast<int>(tops.size()) - 1; step > 0; --step) {
      if (Reaches(tops[step], rows, starts)) {
        top_address_ = tops[step];
        break;
      }
    }
  }
  return target_->GetDebugger()->Disassemble(target_->GetCore(), top_address_,
                                             rows);
}

int CodeView::CountLabelLines(DebugAddress address) const {
  if (!show_labels_) {
    return 0;
  }
  return static_cast<int>(debugger_->FindLabels(address).size());
}

bool CodeView::SelectedStarts() const {
  return (next_.has_value() && *next_ == selected_address_) ||
         debugger_->FindStatementStart(selected_address_) == selected_address_;
}

bool CodeView::Reaches(DebugAddress top, int rows, bool starts) const {
  if (top.bank != selected_address_.bank) {
    return false;
  }
  const Debugger* const debugger = target_->GetDebugger();
  const int core = target_->GetCore();

  // Each instruction takes a row, and each of its labels another, except that
  // the selected one at the top fits whatever its labels, as the layout cuts
  // those that don't.
  int row = 0;
  while (row < rows) {
    const DebugAddress next = debugger->StepInstructions(core, top, 1);
    const int lines = CountLabelLines(top) + 1;
    if (Holds(top, static_cast<uint16_t>(next.address - top.address),
              selected_address_)) {
      return (!starts || top == selected_address_) &&
             (row == 0 || row + lines <= rows);
    }
    row += lines;
    top = next;
  }
  return false;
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

bool CodeView::HandleKey(uint16_t key) {
  // Keys act on the code as it is now, which a command may have changed since
  // the last Update.
  Update();
  if (content_ == Content::kNothing) {
    return false;
  }

  // L changes only what disassembly draws, so it works while the Ozzy runs.
  if (content_ == Content::kDisassembly && IsLabelsKey(key)) {
    show_labels_ = !show_labels_;
    ReadLabelsAgain();
    return true;
  }

  switch (key) {
    case kKeyHome | kKeyCtrl:
    case kKeyEnd | kKeyCtrl:
      if (!ReadyToMove()) {
        return false;
      }
      GoToEnd(/*end=*/key == (kKeyEnd | kKeyCtrl));
      return true;
    case kKeyLeft | kKeyCtrl:
      return GoToFile(/*next=*/false);
    case kKeyRight | kKeyCtrl:
      return GoToFile(/*next=*/true);
    case kKeyTab:
      return SwitchMode();
    default:
      return HandleMovement(GetMovement(key));
  }
}

bool CodeView::HandleMovement(Movement movement) {
  // Movements move through the code as it was last laid out, below its title.
  const int rows = GetShownRows();
  const int page = std::max(GetPageLines(rows) - 1, 1);
  int lines = 0;
  int scroll = 0;
  switch (movement) {
    case Movement::kLineUp:
      lines = -1;
      break;
    case Movement::kLineDown:
      lines = 1;
      break;
    case Movement::kPageUp:
      lines = -page;
      scroll = -page;
      break;
    case Movement::kPageDown:
      lines = page;
      scroll = page;
      break;
    case Movement::kStart:
      if (target_->GetState() != DebugTarget::State::kStopped) {
        return false;
      }
      ShowNextInstruction();
      return true;
    case Movement::kNone:
    case Movement::kEnd:
      return false;
  }
  if (!ReadyToMove()) {
    return false;
  }
  if (content_ == Content::kSource) {
    MoveSource(lines, scroll, rows);
  } else {
    MoveDisassembly(lines, scroll, rows);
  }
  return true;
}

//------------------------------------------------------------------------------
// Moving
//------------------------------------------------------------------------------

bool CodeView::ReadyToMove() {
  // Code with no source is shown as disassembly at a stop, to move through.
  if (content_ == Content::kNoSource) {
    ShowDisassembly(selected_address_, /*chosen=*/false);
  }

  // Source moves whether or not the Ozzy is stopped, and disassembly only at a
  // stop.
  return content_ == Content::kSource ||
         (content_ == Content::kDisassembly &&
          target_->GetState() == DebugTarget::State::kStopped);
}

void CodeView::MoveSource(int lines, int scroll, int rows) {
  const int count = static_cast<int>(GetLines().size());
  const int top = GetTopLine(rows);
  selected_line_ = std::clamp(selected_line_ + lines, 0, count - 1);
  top_line_ = KeepInView(top + scroll, selected_line_, rows, count);
  Changed();
}

void CodeView::MoveDisassembly(int lines, int scroll, int rows) {
  DebugAddress top = StepAddress(top_address_, scroll);
  selected_address_ = StepAddress(selected_address_, lines);

  // The selected instruction is kept in view, at the top if it moved above it,
  // or at the bottom if below, the top moving on from where it was, an
  // instruction at a time past the rows its label lines take, so it stays
  // where instructions start. It is kept as reading keeps it, so the read finds
  // it already in place.
  const bool starts = SelectedStarts();
  if (!Reaches(top, rows, starts)) {
    if (lines > 0) {
      top = StepAddress(top, lines - scroll);
      for (int step = 0; step < rows && !Reaches(top, rows, starts); ++step) {
        top = StepAddress(top, 1);
      }
    } else {
      top = selected_address_;
    }
  }
  top_address_ = top;
  ReadDisassembly();
}

void CodeView::GoToEnd(bool end) {
  if (content_ == Content::kSource) {
    const int last = static_cast<int>(GetLines().size()) - 1;
    selected_line_ = end ? last : 0;
    Changed();
    return;
  }

  // Disassembly moves on as it was shown, chosen with Tab or not.
  const std::optional<DebugAddressInfo> info =
      debugger_->FindAddress(selected_address_);
  if (!info.has_value()) {
    const uint16_t address = end ? 0xFFFF : 0;
    ShowDisassembly({.bank = selected_address_.bank, .address = address},
                    chosen_);
    return;
  }
  const DebugSegment& segment =
      debugger_->GetModule(info->module)->segments[info->segment];
  if (end) {
    ShowDisassembly(GetPreviousAddress({.bank = segment.bank,
                                        .address = static_cast<uint16_t>(
                                            segment.address + segment.size)}),
                    chosen_);
  } else {
    ShowDisassembly({.bank = segment.bank, .address = segment.address},
                    chosen_);
  }
}

bool CodeView::GoToFile(bool next) {
  int module = module_;
  int file = file_;
  if (content_ != Content::kSource) {
    const std::optional<SourceLine> line = FindSourceLine(selected_address_);
    if (!line.has_value()) {
      return false;
    }
    module = line->module;
    file = line->file;
  }
  const int count =
      static_cast<int>(debugger_->GetModule(module)->map->GetFiles().size());
  const int step = next ? 1 : -1;
  for (file += step; file >= 0 && file < count; file += step) {
    if (ShowFile(module, file, 0)) {
      return true;
    }
  }
  return false;
}

bool CodeView::SwitchMode() {
  // Code with no source is disassembled as it would be to move through it, so
  // it still shows source once it has some.
  if (content_ == Content::kNoSource) {
    return ShowDisassembly(selected_address_, /*chosen=*/false);
  }
  if (content_ == Content::kDisassembly) {
    return ShowSourceAt(selected_address_);
  }

  // A line that wrote nothing switches at the next line that did.
  const std::optional<DebugAddress> address = FindLineAddress();
  return address.has_value() && ShowDisassembly(*address, /*chosen=*/true);
}

std::optional<DebugAddress> CodeView::FindLineAddress() const {
  const int count = line_code_.GetLineCount();
  for (int line = selected_line_; line < count; ++line) {
    for (const DebugCode& code : line_code_.GetLine(line)) {
      if (code.starts) {
        return code.address;
      }
    }
  }
  return std::nullopt;
}

DebugAddress CodeView::StepAddress(DebugAddress address, int count) const {
  for (; count < 0; ++count) {
    address = GetPreviousAddress(address);
  }
  return target_->GetDebugger()->StepInstructions(target_->GetCore(), address,
                                                  count);
}

//------------------------------------------------------------------------------
// Scrolling
//------------------------------------------------------------------------------

int CodeView::GetPageLines(int rows) const {
  if (content_ != Content::kDisassembly) {
    return rows;
  }

  // In disassembly, a line is an instruction, and label lines take rows too.
  const int count = static_cast<int>(instructions_.size());
  int shown = 0;
  int row = 0;
  while (shown < count) {
    row += GetLabelCount(shown) + 1;
    if (row > rows) {
      break;
    }
    ++shown;
  }
  return shown;
}

int CodeView::GetShownRows() const {
  const int rows = GetLaidOutSize().rows - 1;
  if (rows <= 0) {
    return kDefaultRows;
  }
  return rows;
}

int CodeView::GetTopLine(int rows) const {
  const int count = static_cast<int>(GetLines().size());
  if (selected_line_ >= top_line_ && selected_line_ < top_line_ + rows) {
    return std::min(top_line_, std::max(count - rows, 0));
  }
  return std::clamp(selected_line_ - rows / 3, 0, std::max(count - rows, 0));
}

DebugAddress CodeView::GetPreviousAddress(DebugAddress address) const {
  const DebugAddress before = {
      .bank = address.bank,
      .address = static_cast<uint16_t>(address.address - 1)};
  return debugger_->FindStatementStart(before).value_or(before);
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
      WriteText(content, {}, DebugTarget::kNotStoppedText);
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
  const int count = std::min(rows, static_cast<int>(lines.size()) - top);
  for (int row = 0; row < count; ++row) {
    const int line = top + row;
    const absl::Span<const DebugCode> code = line_code_.GetLine(line);
    std::string text = GetMarks(code);
    if (const DebugCode* const starts = FindStart(code); starts != nullptr) {
      absl::StrAppendFormat(&text, "%04X ", starts->address.address);
    } else {
      text.append(kAddressCells, ' ');
    }
    absl::StrAppend(&text, ExpandTabs(lines[line], kTabCells));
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
  // Every label at an instruction is a line, so the labels are found and
  // counted first, and each vector is sized once. Hidden, none are read.
  label_lines_.clear();
  label_starts_.clear();
  if (show_labels_) {
    const int count = static_cast<int>(instructions_.size());
    std::vector<absl::Span<const ProgramMap::Label>> labels(count);
    label_starts_.resize(count + 1);
    int lines = 0;
    for (int i = 0; i < count; ++i) {
      labels[i] = debugger_->FindLabels(instructions_[i].address);
      label_starts_[i] = lines;
      lines += static_cast<int>(labels[i].size());
    }
    label_starts_[count] = lines;
    label_lines_.reserve(lines);
    for (const absl::Span<const ProgramMap::Label> at : labels) {
      for (const ProgramMap::Label& label : at) {
        label_lines_.push_back(absl::StrCat(label.name, ":"));
      }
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

int CodeView::GetLabelCount(int instruction) const {
  if (label_starts_.empty()) {
    return 0;
  }
  return label_starts_[instruction + 1] - label_starts_[instruction];
}

CodeView::DisassemblyTop CodeView::FindTop(int above, int rows) const {
  const DebugInstruction* const selected =
      FindInstruction(instructions_, selected_address_);
  if (selected == nullptr) {
    return {};
  }

  // The selected instruction's line, and as many of its labels as fit.
  DisassemblyTop top = {.instruction =
                            static_cast<int>(selected - instructions_.data())};
  const int label_count = GetLabelCount(top.instruction);
  int taken = std::min(label_count + 1, rows);
  top.label = label_count + 1 - taken;

  // Then the lines before them, an instruction's line and then its labels.
  const int limit = std::min(taken + above, rows);
  while (taken < limit && top.instruction > 0) {
    --top.instruction;
    const int count = GetLabelCount(top.instruction);
    const int labels = std::min(count, limit - taken - 1);
    top.label = count - labels;
    taken += labels + 1;
  }
  return top;
}

void CodeView::LayOutDisassembly(TextContent& content) const {
  // The instructions were read for the size last laid out, so at another size,
  // or with the labels shown since while the Ozzy runs, the selected one may
  // not be in view from the first, and is shown a third of the way down.
  const int rows = content.size.rows - 1;
  DisassemblyTop top = FindTop(rows, rows);
  if (top.instruction != 0) {
    top = FindTop(rows / 3, rows);
  }

  // While the Ozzy runs, the rows last read are faint, title too.
  const uint8_t base = faint_ ? kTextFaint : 0;
  SetTextAttributes(content, 0, base);
  const int count = static_cast<int>(instructions_.size());
  int row = 1;
  for (int i = top.instruction; i < count && row <= rows; ++i) {
    // Each label is a faint line of its own above the instruction, in the
    // address's column, those of the top one from the first that fits.
    const int label_count = GetLabelCount(i);
    int label = i == top.instruction ? top.label : 0;
    for (; label < label_count && row <= rows; ++label, ++row) {
      WriteText(content, {.column = kMarksCells, .row = row},
                label_lines_[label_starts_[i] + label]);
      SetTextAttributes(content, row, kTextFaint);
    }
    if (row > rows) {
      break;
    }
    const DebugInstruction& instruction = instructions_[i];

    // An instruction that passes the end of its bank wraps to its start.
    const int bank_words = kMemoryBankMaxSize - instruction.address.address;
    const DebugCode code[] = {
        {.address = instruction.address,
         .size = std::min(instruction.size, bank_words)},
        {.address = {instruction.address.bank, 0},
         .size = std::max(instruction.size - bank_words, 0)},
    };
    std::string text = GetMarks(code);
    absl::StrAppendFormat(&text, "%04X %s", instruction.address.address,
                          instruction.text);
    WriteText(content, {.row = row}, text);
    uint8_t attributes = base;
    if (instruction.address == selected_address_) {
      attributes |= kTextInverse;
    }
    SetTextAttributes(content, row, attributes);
    ++row;
  }
}

}  // namespace oz3
