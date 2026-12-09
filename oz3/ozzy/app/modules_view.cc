// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/modules_view.h"

#include <algorithm>
#include <cstdint>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/strings/str_cat.h"
#include "absl/types/span.h"
#include "gb/base/unicode.h"
#include "gb/file/path.h"
#include "oz3/devices/keyboard/keyboard.h"

namespace oz3 {

namespace {

// The cells a file is indented by, under its module.
constexpr std::string_view kFileIndent = "    ";

// Returns the source files of `module`'s map, or none if it has no map.
absl::Span<const std::string> GetFiles(const DebugModule& module) {
  if (module.map == nullptr) {
    return {};
  }
  return module.map->GetFiles();
}

}  // namespace

ModulesView::ModulesView(const DebugTarget* target, const Debugger* debugger,
                         SourceFiles* source_files, ShowFileCallback show_file,
                         ShowAddressCallback show_address)
    : View("modules"),
      target_(target),
      debugger_(debugger),
      source_files_(source_files),
      show_file_(std::move(show_file)),
      show_address_(std::move(show_address)) {}

//------------------------------------------------------------------------------
// View
//------------------------------------------------------------------------------

void ModulesView::Update() {
  const bool off = target_->GetState() == DebugTarget::State::kOff;
  const int64_t modules_stamp = debugger_->GetModulesStamp();
  if (off != off_ || modules_stamp != modules_stamp_) {
    off_ = off;
    modules_stamp_ = modules_stamp;
    ReadLines();
  }

  // Which files read is asked only as the lines are laid out, so a change of
  // the source files only lays them out again.
  int64_t files_stamp = -1;
  if (source_files_ != nullptr) {
    files_stamp = source_files_->GetStamp();
  }
  if (files_stamp != files_stamp_) {
    files_stamp_ = files_stamp;
    Changed();
  }
}

void ModulesView::ReadLines() {
  // Off, the debugger may still hold the old Ozzy's modules, as a restart sets
  // the target off before the host powers the Ozzy off.
  std::vector<int> ids;
  if (!off_) {
    ids = debugger_->GetModuleIds();
  }
  std::vector<Line> lines;
  for (const int id : ids) {
    const DebugModule* const module = debugger_->GetModule(id);
    const bool open = !closed_.contains(module->name);
    const absl::Span<const std::string> files = GetFiles(*module);
    std::string text;
    if (files.empty()) {
      text = " ";
    } else {
      const char32_t mark = open ? kOpenMark : kClosedMark;
      gb::AppendUtf8(&text, mark);
    }
    absl::StrAppend(&text, " ", module->name, " ", id);
    lines.push_back({.module = id, .text = std::move(text)});
    if (!open) {
      continue;
    }
    for (int file = 0; file < static_cast<int>(files.size()); ++file) {
      lines.push_back(
          {.module = id,
           .file = file,
           .text = absl::StrCat(kFileIndent, gb::RemoveFolder(files[file]))});
    }
  }

  // The selection stays on its module and file, or else its module, which is
  // above its files, or else the same line.
  const int count = static_cast<int>(lines.size());
  int selected = std::min(selected_line_, count - 1);
  if (!lines_.empty()) {
    const Line& old = lines_[selected_line_];
    for (int line = 0; line < count; ++line) {
      if (lines[line].module != old.module) {
        continue;
      }
      if (lines[line].file == old.file && lines[line].text == old.text) {
        selected = line;
        break;
      }
      if (lines[line].file < 0) {
        selected = line;
      }
    }
  }
  lines_ = std::move(lines);
  selected_line_ = std::max(selected, 0);
  top_line_ = GetTopLine(std::max(GetLaidOutSize().rows, 1));
  Changed();
}

bool ModulesView::IsFaint(const Line& line) const {
  if (line.file < 0) {
    return false;
  }
  // The lines may be of modules since removed or replaced, until the next
  // Update.
  const DebugModule* const module = debugger_->GetModule(line.module);
  if (source_files_ == nullptr || module == nullptr || module->map == nullptr) {
    return true;
  }
  const std::string_view path = module->map->GetFile(line.file);
  return path.empty() || source_files_->GetLines(path).empty();
}

bool ModulesView::TakesKeys() const { return true; }

bool ModulesView::HandleKey(uint16_t key) {
  // Keys act on the modules as they are now, which a command may have changed
  // since the last Update.
  Update();
  if (lines_.empty()) {
    return false;
  }
  switch (key) {
    case kKeyUp:
      Select(selected_line_ - 1);
      return true;
    case kKeyDown:
      Select(selected_line_ + 1);
      return true;
    case kKeyRight:
      SetOpen(true);
      return true;
    case kKeyLeft:
      SetOpen(false);
      return true;
    case kKeyEnter:
      ShowSelected();
      return true;
    default:
      return false;
  }
}

TextSize ModulesView::GetPreferredTextSize(TextSize max) const {
  return {.columns = std::min(max.columns, kPreferredColumns),
          .rows = max.rows};
}

//------------------------------------------------------------------------------
// Keys
//------------------------------------------------------------------------------

void ModulesView::Select(int line) {
  line = std::clamp(line, 0, static_cast<int>(lines_.size()) - 1);
  if (line == selected_line_) {
    return;
  }
  selected_line_ = line;
  top_line_ = GetTopLine(std::max(GetLaidOutSize().rows, 1));
  Changed();
}

void ModulesView::SetOpen(bool open) {
  // Left on a file selects its module, above it, leaving it open.
  int line = selected_line_;
  if (lines_[line].file >= 0) {
    if (open) {
      return;
    }
    while (lines_[line].file >= 0) {
      --line;
    }
    Select(line);
    return;
  }

  // A module without files neither opens nor closes.
  const DebugModule* const module = debugger_->GetModule(lines_[line].module);
  if (GetFiles(*module).empty()) {
    return;
  }

  // Modules are kept closed by name, so one loaded again keeps how it was.
  if (open) {
    closed_.erase(module->name);
  } else {
    closed_.insert(module->name);
  }
  ReadLines();
}

void ModulesView::ShowSelected() {
  const Line& line = lines_[selected_line_];
  if (line.file >= 0) {
    if (!IsFaint(line)) {
      show_file_(line.module, line.file);
    }
    return;
  }

  // A module's start is its first segment's first word.
  const DebugSegment& segment =
      debugger_->GetModule(line.module)->segments.front();
  show_address_({.bank = segment.bank, .address = segment.address});
}

//------------------------------------------------------------------------------
// Text
//------------------------------------------------------------------------------

int ModulesView::GetTopLine(int rows) const {
  int top = top_line_;
  if (selected_line_ < top) {
    top = selected_line_;
  } else if (selected_line_ >= top + rows) {
    top = selected_line_ - rows + 1;
  }

  // No rows are left empty below the last line while lines above are hidden.
  const int count = static_cast<int>(lines_.size());
  return std::clamp(top, 0, std::max(count - rows, 0));
}

void ModulesView::LayOutText(TextContent& content) const {
  if (lines_.empty()) {
    WriteText(content, {}, kNoModulesText);
    return;
  }
  const int rows = content.size.rows;
  const int top = GetTopLine(rows);
  const int count = std::min(rows, static_cast<int>(lines_.size()) - top);
  for (int row = 0; row < count; ++row) {
    const Line& line = lines_[top + row];
    WriteText(content, {.row = row}, line.text);
    uint8_t attributes = IsFaint(line) ? kTextFaint : 0;
    if (top + row == selected_line_) {
      attributes |= kTextInverse;
    }
    SetTextAttributes(content, row, attributes);
  }
}

}  // namespace oz3
