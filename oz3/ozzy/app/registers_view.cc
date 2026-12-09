// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/registers_view.h"

#include <algorithm>
#include <cstdint>
#include <iterator>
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
#include "oz3/devices/keyboard/keyboard.h"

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
// `wide`: where the core is, the registers' rows, ST and its flags, and MB as
// banks.
int GetLineCount(bool wide) {
  const int per_row = wide ? 4 : 2;
  return 1 + static_cast<int>(std::ssize(kRegisters)) / per_row + 2;
}

// Returns the most lines a view of `lines` lines can be scrolled down in
// `rows` rows.
int GetMaxScroll(int lines, int rows) {
  if (rows <= 0) {
    return 0;
  }
  return std::max(lines - rows, 0);
}

}  // namespace

RegistersView::RegistersView(const DebugTarget* target)
    : View("registers"), target_(target) {}

void RegistersView::Update() {
  FollowCurrentCore();
  switch (target_->GetState()) {
    case DebugTarget::State::kOff:
      // The next Ozzy is shown from the view's first line.
      SetScroll(0);
      ShowUnread("off");
      return;
    case DebugTarget::State::kRunning:
      if (!shown_.read) {
        ShowUnread("running");
      } else if (!shown_.faint) {
        shown_.faint = true;
        Changed();
      }
      return;
    case DebugTarget::State::kStopped:
      ShowStop();
      return;
  }
}

void RegistersView::ShowUnread(std::string_view where) {
  if (!shown_.read && shown_.core == core_ && shown_.where == where) {
    return;
  }
  Show({.core = core_, .where = std::string(where)});
}

void RegistersView::ShowStop() {
  // The core's state changes only between stops, and where it is also as the
  // modules change.
  const int stop_count = target_->GetStopCount();
  const int64_t modules_stamp = target_->GetDebugger()->GetModulesStamp();
  if (shown_.read && shown_.core == core_ && stop_count == read_stop_count_ &&
      modules_stamp == read_modules_stamp_) {
    return;
  }
  read_stop_count_ = stop_count;
  read_modules_stamp_ = modules_stamp;
  Show(ReadStop());
}

void RegistersView::FollowCurrentCore() {
  // A stop on the core that was already current leaves the view on its own
  // core, and `core N` moves it to core N even if that was already current.
  const int moves = target_->GetCoreMoves();
  if (moves != followed_moves_) {
    core_ = target_->GetCore();
    followed_moves_ = moves;
  }
}

bool RegistersView::TakesKeys() const { return true; }

bool RegistersView::HandleKey(uint16_t key) {
  // A core the current core moved to since the view's last Update is the one
  // the keys start from. Only a stop has cores to show, checked now, as a stop
  // may have ended since the view's last Update.
  FollowCurrentCore();
  const bool stopped = target_->GetState() == DebugTarget::State::kStopped;

  // Keys scroll by the lines as they were last laid out, from where they were
  // shown, which the layout kept within them.
  const TextSize size = GetLaidOutSize();
  const int max_scroll =
      GetMaxScroll(GetLineCount(size.columns >= kWideColumns), size.rows);
  const int page = std::max(size.rows - 1, 1);
  int scroll = std::min(scroll_, max_scroll);
  switch (key) {
    case kKeyLeft:
      if (!stopped) {
        return false;
      }
      core_ = std::max(core_ - 1, 0);
      break;
    case kKeyRight:
      if (!stopped) {
        return false;
      }
      core_ = std::min(core_ + 1, target_->GetProcessor()->GetNumCores() - 1);
      break;
    case kKeyUp:
      --scroll;
      break;
    case kKeyDown:
      ++scroll;
      break;
    case kKeyPageUp:
      scroll -= page;
      break;
    case kKeyPageDown:
      scroll += page;
      break;
    case kKeyHome:
      scroll = 0;
      break;
    case kKeyEnd:
      scroll = max_scroll;
      break;
    default:
      return false;
  }
  SetScroll(std::clamp(scroll, 0, max_scroll));
  if (stopped) {
    ShowStop();
  }
  return true;
}

RegistersView::Shown RegistersView::ReadStop() const {
  const Processor* const processor = target_->GetProcessor();
  const Debugger* const debugger = target_->GetDebugger();
  const CpuCore* const core = processor->GetCore(core_);
  Shown shown = {.core = core_,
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

void RegistersView::SetScroll(int scroll) {
  if (scroll != scroll_) {
    scroll_ = scroll;
    Changed();
  }
}

TextSize RegistersView::GetPreferredTextSize(TextSize max) const {
  const std::vector<std::string> lines = GetLines(max.columns >= kWideColumns);
  int columns = 0;
  for (const std::string& line : lines) {
    columns = std::max(columns, GetTextCellCount(line));
  }
  return {.columns = std::min(max.columns, columns),
          .rows = std::min(max.rows, static_cast<int>(lines.size()))};
}

void RegistersView::LayOutText(TextContent& content) const {
  const std::vector<std::string> lines =
      GetLines(content.size.columns >= kWideColumns);
  const int line_count = static_cast<int>(lines.size());
  const int first =
      std::min(scroll_, GetMaxScroll(line_count, content.size.rows));
  const int count = std::min(content.size.rows, line_count - first);
  for (int row = 0; row < count; ++row) {
    WriteText(content, {.row = row}, lines[first + row]);
  }
  if (shown_.faint) {
    for (int row = 0; row < content.size.rows; ++row) {
      SetTextAttributes(content, row, kTextFaint);
    }
  }
}

}  // namespace oz3
