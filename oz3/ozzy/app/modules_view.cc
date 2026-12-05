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
#include "gb/file/path.h"
#include "oz3/devices/keyboard/keyboard.h"

namespace oz3 {

namespace {

// The marks of a module that is open, and one that is closed, each a cell, in
// UTF-8 bytes, so they don't depend on how a compiler reads the source or
// encodes its strings: a small triangle pointing down (U+25BE), and one
// pointing right (U+25B8).
constexpr std::string_view kOpenMark = "\xE2\x96\xBE";
constexpr std::string_view kClosedMark = "\xE2\x96\xB8";

// The cells a file is indented by, under its module.
constexpr std::string_view kFileIndent = "    ";

}  // namespace

ModulesView::ModulesView(CodeView* code_view,
                         absl::AnyInvocable<void()> code_shown)
    : View("modules"),
      code_view_(code_view),
      code_shown_(std::move(code_shown)) {}

void ModulesView::Show(const Debugger* debugger, SourceFiles* source_files) {
  debugger_ = debugger;
  source_files_ = source_files;
  Changed();
  Update();
}

void ModulesView::Clear() {
  debugger_ = nullptr;
  source_files_ = nullptr;
  Changed();
}

//------------------------------------------------------------------------------
// View
//------------------------------------------------------------------------------

void ModulesView::Update() {
  if (debugger_ == nullptr) {
    return;
  }
  std::vector<Line> lines;
  for (const int id : debugger_->GetModuleIds()) {
    const DebugModule* const module = debugger_->GetModule(id);
    const bool open = !closed_.contains(module->name);
    absl::Span<const std::string> files;
    if (module->map != nullptr) {
      files = module->map->GetFiles();
    }
    std::string_view mark = " ";
    if (!files.empty()) {
      mark = open ? kOpenMark : kClosedMark;
    }
    lines.push_back(
        {.module = id, .text = absl::StrCat(mark, " ", module->name, " ", id)});
    if (!open) {
      continue;
    }
    for (int file = 0; file < static_cast<int>(files.size()); ++file) {
      const bool reads = source_files_ != nullptr &&
                         !source_files_->GetLines(files[file]).empty();
      lines.push_back(
          {.module = id,
           .file = file,
           .text = absl::StrCat(kFileIndent, gb::RemoveFolder(files[file])),
           .faint = !reads});
    }
  }
  if (lines == lines_) {
    return;
  }

  // The selection stays on its module and file, or else its module, which is
  // above its files, or else the same line.
  const int count = static_cast<int>(lines.size());
  int selected = std::min(selected_line_, count - 1);
  if (selected_line_ < static_cast<int>(lines_.size())) {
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
  Changed();
}

bool ModulesView::TakesKeys() const { return debugger_ != nullptr; }

bool ModulesView::HandleKey(uint16_t key) {
  if (debugger_ == nullptr) {
    return false;
  }

  // Keys act on the modules as they are now, which a command may have changed
  // since the last Update.
  Update();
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
  if (lines_.empty()) {
    return;
  }
  selected_line_ = std::clamp(line, 0, static_cast<int>(lines_.size()) - 1);
  top_line_ = GetTopLine(std::max(GetLaidOutSize().rows, 1));
  Changed();
}

void ModulesView::SetOpen(bool open) {
  if (lines_.empty()) {
    return;
  }
  // Left on a file selects its module, above it, leaving it open.
  int line = selected_line_;
  if (lines_[line].file >= 0) {
    if (!open) {
      while (lines_[line].file >= 0) {
        --line;
      }
      Select(line);
    }
    return;
  }
  // A module without files neither opens nor closes.
  const DebugModule* const module = debugger_->GetModule(lines_[line].module);
  if (module->map == nullptr || module->map->GetFiles().empty()) {
    return;
  }
  const std::string& name = module->name;
  if (open) {
    closed_.erase(name);
  } else {
    closed_.insert(name);
  }
  Update();
}

void ModulesView::ShowSelected() {
  if (lines_.empty()) {
    return;
  }
  const Line& line = lines_[selected_line_];
  if (line.file >= 0) {
    if (!code_view_->ShowFile(line.module, line.file, 0)) {
      return;
    }
  } else {
    const DebugSegment& segment =
        debugger_->GetModule(line.module)->segments.front();
    code_view_->ShowAddress({.bank = segment.bank, .address = segment.address});
  }
  code_shown_();
}

//------------------------------------------------------------------------------
// Text
//------------------------------------------------------------------------------

int ModulesView::GetTopLine(int rows) const {
  if (selected_line_ < top_line_) {
    return selected_line_;
  }
  if (selected_line_ >= top_line_ + rows) {
    return selected_line_ - rows + 1;
  }
  return top_line_;
}

void ModulesView::LayOutText(TextContent& content) const {
  if (debugger_ == nullptr) {
    return;
  }
  const int rows = content.size.rows;
  const int top = GetTopLine(rows);
  const int count = std::min(rows, static_cast<int>(lines_.size()) - top);
  for (int row = 0; row < count; ++row) {
    const Line& line = lines_[top + row];
    WriteText(content, {.row = row}, line.text);
    uint8_t attributes = line.faint ? kTextFaint : 0;
    if (top + row == selected_line_) {
      attributes |= kTextInverse;
    }
    SetTextAttributes(content, row, attributes);
  }
}

}  // namespace oz3
