// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/registers_view.h"

#include <algorithm>
#include <cstdint>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/strings/str_cat.h"
#include "absl/strings/str_format.h"
#include "oz3/core/cpu_core.h"
#include "oz3/core/processor.h"
#include "oz3/debugger/debug_text.h"
#include "oz3/debugger/debugger.h"

namespace oz3 {

namespace {

// The status flags as the view writes them, in order, each its letter while
// set.
struct Flag {
  uint16_t mask;
  char letter;
};
constexpr Flag kFlags[] = {
    {CpuCore::Z, 'Z'}, {CpuCore::S, 'S'}, {CpuCore::C, 'C'}, {CpuCore::O, 'O'},
    {CpuCore::I, 'I'}, {CpuCore::W, 'W'}, {CpuCore::N, 'N'},
};

// The registers the view writes, two to a line.
constexpr int kRegisterPairs[][2] = {
    {CpuCore::R0, CpuCore::R1}, {CpuCore::R2, CpuCore::R3},
    {CpuCore::R4, CpuCore::R5}, {CpuCore::R6, CpuCore::R7},
    {CpuCore::IP, CpuCore::SP}, {CpuCore::FP, CpuCore::MB},
    {CpuCore::BC, CpuCore::BS}, {CpuCore::BD, CpuCore::BE},
};

// Returns the flags of `st` as the view writes them.
std::string FormatFlags(uint16_t st) {
  std::string text;
  for (const Flag& flag : kFlags) {
    const char letter = (st & flag.mask) != 0 ? flag.letter : '-';
    text.push_back(letter);
  }
  return text;
}

}  // namespace

RegistersView::RegistersView(const DebugTarget* target)
    : View("registers"),
      target_(target),
      lines_({std::string(DebugTarget::kNoneText)}) {}

void RegistersView::Update() {
  switch (target_->GetMode()) {
    case DebugTarget::Mode::kNone:
      SetFaint(false);
      SetLines({std::string(DebugTarget::kNoneText)});
      return;
    case DebugTarget::Mode::kLive:
      SetFaint(false);
      SetLines(ReadLines());
      return;
    case DebugTarget::Mode::kFrozen:
      SetFaint(true);
      return;
  }
}

std::vector<std::string> RegistersView::ReadLines() const {
  const Processor& processor = *target_->GetProcessor();
  const Debugger& debugger = *target_->GetDebugger();
  const int current = target_->GetCore();
  const CpuCore& core = *processor.GetCore(current);
  std::vector<std::string> lines = {
      absl::StrCat("Core ", current, ": ", FormatCoreState(debugger, core))};
  CpuCore::Registers r;
  core.GetRegisters(r);
  for (const auto& [left, right] : kRegisterPairs) {
    lines.push_back(absl::StrFormat("%s %04X  %s %04X",
                                    CpuCore::GetWordRegName(left), r[left],
                                    CpuCore::GetWordRegName(right), r[right]));
  }
  lines.push_back(absl::StrFormat("ST %04X  %s", r[CpuCore::ST],
                                  FormatFlags(r[CpuCore::ST])));
  const CpuCore::Banks banks = CpuCore::Banks::FromWord(r[CpuCore::MB]);
  lines.push_back(absl::StrFormat("Banks C%X S%X D%X E%X", banks.code,
                                  banks.stack, banks.data, banks.extra));
  for (int other = 0; other < processor.GetNumCores(); ++other) {
    if (other != current) {
      lines.push_back(
          absl::StrCat("Core ", other, ": ",
                       FormatCoreState(debugger, *processor.GetCore(other))));
    }
  }
  return lines;
}

void RegistersView::SetFaint(bool faint) {
  if (faint_ != faint) {
    faint_ = faint;
    Changed();
  }
}

void RegistersView::SetLines(std::vector<std::string> lines) {
  if (lines != lines_) {
    lines_ = std::move(lines);
    Changed();
  }
}

TextSize RegistersView::GetPreferredTextSize(TextSize max) const {
  int columns = 0;
  for (const std::string& line : lines_) {
    columns = std::max(columns, GetTextCellCount(line));
  }
  return {.columns = std::min(max.columns, columns),
          .rows = std::min(max.rows, static_cast<int>(lines_.size()))};
}

void RegistersView::LayOutText(TextContent& content) const {
  const int count =
      std::min(content.size.rows, static_cast<int>(lines_.size()));
  for (int row = 0; row < count; ++row) {
    WriteText(content, {.row = row}, lines_[row]);
  }
  if (faint_) {
    for (int row = 0; row < content.size.rows; ++row) {
      SetTextAttributes(content, row, kTextFaint);
    }
  }
}

}  // namespace oz3
