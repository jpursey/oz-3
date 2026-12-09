// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/registers_view.h"

#include <algorithm>
#include <cstdint>
#include <iterator>
#include <string>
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

// The registers the view writes, in order, two or four to a row.
constexpr int kRegisters[] = {
    CpuCore::R0, CpuCore::R1, CpuCore::R2, CpuCore::R3,
    CpuCore::R4, CpuCore::R5, CpuCore::R6, CpuCore::R7,
    CpuCore::IP, CpuCore::SP, CpuCore::FP, CpuCore::MB,
    CpuCore::BC, CpuCore::BS, CpuCore::BD, CpuCore::BE,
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

// Returns how many lines the view writes, with the registers four to a row if
// `wide`: where the core is, the registers' rows, ST and the flags, and the
// banks.
int GetLineCount(bool wide) {
  const int per_row = wide ? 4 : 2;
  return 1 + static_cast<int>(std::ssize(kRegisters)) / per_row + 2;
}

}  // namespace

RegistersView::RegistersView(const DebugTarget* target)
    : View("registers"), target_(target) {}

void RegistersView::Update() {
  switch (target_->GetState()) {
    case DebugTarget::State::kOff:
      Show({.core = target_->GetCore(), .where = "off"});
      return;
    case DebugTarget::State::kRunning:
      if (!shown_.read) {
        Show({.core = target_->GetCore(), .where = "running"});
      } else if (!shown_.faint) {
        shown_.faint = true;
        Changed();
      }
      return;
    case DebugTarget::State::kStopped:
      Show(ReadStop());
      return;
  }
}

RegistersView::Shown RegistersView::ReadStop() const {
  const Processor* const processor = target_->GetProcessor();
  const Debugger* const debugger = target_->GetDebugger();
  const int index = target_->GetCore();
  const CpuCore* const core = processor->GetCore(index);
  Shown shown = {.core = index,
                 .where = FormatCoreState(*debugger, *core),
                 .read = true,
                 .faint = false};

  // A core that isn't between instructions has no values to show, as its
  // registers are partway through a change.
  if (IsBetweenInstructions(*core)) {
    core->GetRegisters(shown.registers.emplace());
  }
  return shown;
}

std::vector<std::string> RegistersView::GetLines(bool wide) const {
  std::vector<std::string> lines = {
      absl::StrCat("Core ", shown_.core, ": ", shown_.where)};
  const int per_row = wide ? 4 : 2;
  for (int first = 0; first < std::ssize(kRegisters); first += per_row) {
    std::string row;
    for (int index = first; index < first + per_row; ++index) {
      const int reg = kRegisters[index];
      if (index != first) {
        absl::StrAppend(&row, "  ");
      }
      absl::StrAppend(&row, CpuCore::GetWordRegName(reg), " ");
      if (shown_.registers.has_value()) {
        absl::StrAppendFormat(&row, "%04X", (*shown_.registers)[reg]);
      } else {
        absl::StrAppend(&row, "????");
      }
    }
    lines.push_back(std::move(row));
  }
  if (!shown_.registers.has_value()) {
    lines.push_back("ST ????  ???????");
    lines.push_back("MB C:? S:? D:? E:?");
    return lines;
  }
  const uint16_t st = (*shown_.registers)[CpuCore::ST];
  lines.push_back(absl::StrFormat("ST %04X  %s", st, FormatFlags(st)));
  const CpuCore::Banks banks =
      CpuCore::Banks::FromWord((*shown_.registers)[CpuCore::MB]);
  lines.push_back(absl::StrFormat("MB C:%X S:%X D:%X E:%X", banks.code,
                                  banks.stack, banks.data, banks.extra));
  return lines;
}

void RegistersView::Show(Shown shown) {
  if (shown != shown_) {
    shown_ = std::move(shown);
    Changed();
  }
}

TextSize RegistersView::GetPreferredTextSize(TextSize max) const {
  return {
      .columns = std::min(max.columns, kPreferredColumns),
      .rows = std::min(max.rows, GetLineCount(max.columns >= kWideColumns))};
}

void RegistersView::LayOutText(TextContent& content) const {
  const std::vector<std::string> lines =
      GetLines(content.size.columns >= kWideColumns);
  const int count = std::min(content.size.rows, static_cast<int>(lines.size()));
  for (int row = 0; row < count; ++row) {
    WriteText(content, {.row = row}, lines[row]);
  }
  if (shown_.faint) {
    for (int row = 0; row < content.size.rows; ++row) {
      SetTextAttributes(content, row, kTextFaint);
    }
  }
}

}  // namespace oz3
