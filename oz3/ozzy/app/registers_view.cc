// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/registers_view.h"

#include <algorithm>
#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/strings/str_cat.h"
#include "absl/strings/str_format.h"
#include "gb/file/path.h"
#include "oz3/debugger/debug_location.h"
#include "oz3/debugger/debug_text.h"
#include "oz3/program/program_map.h"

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

// Returns `address` for the user: where it is in its module, if it is in one,
// and the address ("\"OZOS.SYS\"[MAIN+2] (2:1012)"), and the source line that
// wrote it, if its module's map says (", main.oza:12").
std::string DescribeAddress(const Debugger& debugger, DebugAddress address) {
  std::string text = FormatAddress(debugger, address);
  const std::string absolute = FormatLocation(address);
  if (text != absolute) {
    absl::StrAppend(&text, " (", absolute, ")");
  }
  const std::optional<DebugAddressInfo> info = debugger.FindAddress(address);
  if (!info.has_value() || info->statement == nullptr) {
    return text;
  }
  const ProgramMap* const map = debugger.GetModule(info->module)->map.get();
  const ProgramMap::Location& location = info->statement->location;
  absl::StrAppend(&text, ", ", gb::RemoveFolder(map->GetFiles()[location.file]),
                  ":", location.line + 1);
  return text;
}

// Returns the flags of `st` as the view writes them.
std::string FormatFlags(uint16_t st) {
  std::string text;
  for (const Flag& flag : kFlags) {
    text.push_back((st & flag.mask) != 0 ? flag.letter : '-');
  }
  return text;
}

}  // namespace

std::string DescribeCore(const Debugger& debugger, const CpuCore& core) {
  switch (core.GetState()) {
    case CpuCore::State::kIdle:
      return "idle";
    case CpuCore::State::kWaiting:
      return "waiting";
    case CpuCore::State::kHandleInterrupt:
    case CpuCore::State::kPushInterruptState:
    case CpuCore::State::kStartInterrupt:
      return "starting an interrupt";
    case CpuCore::State::kReturnFromInterrupt:
      return "returning from an interrupt";
    case CpuCore::State::kRunInstruction:
      return absl::StrCat(
          "partway through the instruction at ",
          DescribeAddress(debugger, {.bank = core.GetInstructionBank(),
                                     .address = core.GetInstructionAddress()}));
    case CpuCore::State::kStartInstruction:
      // A pending interrupt is handled before the next instruction.
      if (core.IsInterruptPending()) {
        return "starting an interrupt";
      }
      break;
    case CpuCore::State::kPendingTrap:
    case CpuCore::State::kTrap:
    case CpuCore::State::kFetchInstruction:
      break;
  }
  CpuCore::Registers registers;
  core.GetRegisters(registers);
  const DebugAddress address = {
      .bank = CpuCore::Banks::FromWord(registers[CpuCore::MB]).code,
      .address = static_cast<uint16_t>(registers[CpuCore::BC] +
                                       registers[CpuCore::IP])};
  return absl::StrCat("at ", DescribeAddress(debugger, address));
}

RegistersView::RegistersView() : View("registers") {}

void RegistersView::Show(const Debugger* debugger, const Processor* processor,
                         int core) {
  debugger_ = debugger;
  processor_ = processor;
  core_ = core;
  Update();
}

void RegistersView::SetCore(int core) {
  core_ = core;
  Update();
}

void RegistersView::Clear() {
  debugger_ = nullptr;
  processor_ = nullptr;
  Update();
}

void RegistersView::Update() {
  std::vector<std::string> lines;
  if (processor_ != nullptr) {
    const CpuCore& core = *processor_->GetCore(core_);
    lines.push_back(
        absl::StrCat("Core ", core_, ": ", DescribeCore(*debugger_, core)));
    CpuCore::Registers r;
    core.GetRegisters(r);
    for (const auto& [left, right] : kRegisterPairs) {
      lines.push_back(
          absl::StrFormat("%s %04X  %s %04X", CpuCore::GetWordRegName(left),
                          r[left], CpuCore::GetWordRegName(right), r[right]));
    }
    lines.push_back(absl::StrFormat("ST %04X  %s", r[CpuCore::ST],
                                    FormatFlags(r[CpuCore::ST])));
    const CpuCore::Banks banks = CpuCore::Banks::FromWord(r[CpuCore::MB]);
    lines.push_back(absl::StrFormat("Banks C%X S%X D%X E%X", banks.code,
                                    banks.stack, banks.data, banks.extra));
    for (int other = 0; other < processor_->GetNumCores(); ++other) {
      if (other != core_) {
        lines.push_back(absl::StrCat(
            "Core ", other, ": ",
            DescribeCore(*debugger_, *processor_->GetCore(other))));
      }
    }
  }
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
}

}  // namespace oz3
