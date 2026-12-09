// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/memory_view.h"

#include <algorithm>
#include <array>
#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/log/check.h"
#include "absl/strings/str_cat.h"
#include "absl/strings/str_format.h"
#include "absl/types/span.h"
#include "oz3/core/core_types.h"
#include "oz3/core/memory_bank.h"
#include "oz3/debugger/debug_text.h"
#include "oz3/debugger/debugger.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/program/program_map.h"

namespace oz3 {

namespace {

// The columns of a row: its address and a space, then the words, each 4 digits
// after a space, or after a ">" where it has a label, then two spaces, and the
// words' characters, 2 each.
constexpr int kAddressColumns = 6;
constexpr int kWordColumns = 5;
constexpr int kWordsColumn = kAddressColumns + 2;
constexpr int kCharactersColumn =
    kWordsColumn + MemoryView::kRowWords * kWordColumns - 1 + 2;
constexpr int kRowColumns = kCharactersColumn + MemoryView::kRowWords * 2;

// Returns the column of the ">" before the word `word` of a row, where it has a
// label.
constexpr int GetMarkColumn(int word) {
  return kWordsColumn - 1 + word * kWordColumns;
}

// Returns the column of the word `word`'s first character in a row, which its
// labels' lines mark with a "*".
constexpr int GetCharacterColumn(int word) {
  return kCharactersColumn + word * 2;
}

// Appends `text`, which is ASCII, to `line`, a cell each character, with
// `attributes` on each.
void AppendText(std::vector<TextCell>& line, std::string_view text,
                uint8_t attributes = 0) {
  for (const char ch : text) {
    line.push_back(
        {.code_point = static_cast<char32_t>(ch), .attributes = attributes});
  }
}

// Appends `byte` to `line` as a character: itself if it is printable ASCII,
// or else a faint ".".
void AppendByte(std::vector<TextCell>& line, uint8_t byte) {
  if (byte >= 0x20 && byte <= 0x7E) {
    line.push_back({.code_point = static_cast<char32_t>(byte)});
  } else {
    line.push_back({.code_point = U'.', .attributes = kTextFaint});
  }
}

// The rows the view reads at a stop before it was ever laid out, so it has the
// stop's lines to keep as the Ozzy runs on, if it isn't drawn until then.
constexpr int kUnlaidRows = 16;

// Returns the line the view shows with nothing read at a stop.
std::vector<TextCell> MakeNotStoppedLine() {
  std::vector<TextCell> line;
  AppendText(line, "The Ozzy isn't stopped.");
  return line;
}

}  // namespace

MemoryView::MemoryView(const DebugTarget* target)
    : View("memory"),
      target_(target),
      lines_({.lines = {MakeNotStoppedLine()}}) {}

void MemoryView::MoveTo(DebugAddress address) {
  CHECK(address.bank >= 0 && address.bank < kMaxMemoryBanks)
      << "Bank " << address.bank << " isn't a memory bank's index";
  home_ = address;
  SetAddress(address);
}

void MemoryView::SetAddress(DebugAddress address) {
  if (address != address_) {
    address_ = address;
    Changed();
  }
}

void MemoryView::Update() {
  // The view is faint whenever the Ozzy isn't stopped.
  const DebugTarget::State last = std::exchange(state_, target_->GetState());
  if (state_ != last) {
    Changed();
  }
  switch (state_) {
    case DebugTarget::State::kOff:
      // A new Ozzy is shown from where the view starts.
      if (last != DebugTarget::State::kOff) {
        SetLines({.lines = {MakeNotStoppedLine()}});
        home_ = {};
        SetAddress({});
      }
      return;
    case DebugTarget::State::kRunning:
      // What was read at the last stop stays, if there was one.
      return;
    case DebugTarget::State::kStopped: {
      int rows = GetLaidOutSize().rows;
      if (rows == 0) {
        rows = kUnlaidRows;
      }
      SetLines(ReadLines(rows));
      return;
    }
  }
}

void MemoryView::SetLines(Lines lines) {
  if (lines != lines_) {
    lines_ = std::move(lines);
    Changed();
  }
}

bool MemoryView::TakesKeys() const {
  return target_->GetState() == DebugTarget::State::kStopped;
}

bool MemoryView::HandleKey(uint16_t key) {
  if (!TakesKeys()) {
    return false;
  }

  // Keys scroll by the rows as they were last laid out, which is what was
  // shown.
  const int page = std::max(lines_.rows, 1) * kRowWords;
  DebugAddress address = address_;
  switch (key) {
    case kKeyUp:
      address.address -= kRowWords;
      break;
    case kKeyDown:
      address.address += kRowWords;
      break;
    case kKeyPageUp:
      address.address -= page;
      break;
    case kKeyPageDown:
      address.address += page;
      break;
    case kKeyUp | kKeyCtrl:
      address.address -= kMemoryBankPageSize;
      break;
    case kKeyDown | kKeyCtrl:
      address.address += kMemoryBankPageSize;
      break;
    case kKeyLeft | kKeyCtrl:
      address.bank = std::max(address.bank - 1, 0);
      break;
    case kKeyRight | kKeyCtrl:
      address.bank = std::min(address.bank + 1, kMaxMemoryBanks - 1);
      break;
    case kKeyHome:
      address = home_;
      break;
    default:
      return false;
  }
  SetAddress(address);
  return true;
}

TextSize MemoryView::GetPreferredTextSize(TextSize max) const {
  return {.columns = std::min(max.columns, kRowColumns),
          .rows = std::min(std::max(max.rows / 3, 3), max.rows)};
}

void MemoryView::LayOutText(TextContent& content) const {
  // Update reads a stop at the size the view was last laid out, so it is read
  // here only at a new size, and only while the view shows a stop the target
  // still has, as the stop may have ended since the view's last Update.
  if (state_ == DebugTarget::State::kStopped &&
      target_->GetState() == DebugTarget::State::kStopped &&
      static_cast<int>(lines_.lines.size()) != content.size.rows) {
    lines_ = ReadLines(content.size.rows);
  }
  const int count =
      std::min(content.size.rows, static_cast<int>(lines_.lines.size()));
  for (int row = 0; row < count; ++row) {
    const Line& line = lines_.lines[row];
    const int columns =
        std::min(content.size.columns, static_cast<int>(line.size()));
    std::copy_n(line.begin(), columns,
                content.cells.begin() + row * content.size.columns);
  }
  if (state_ != DebugTarget::State::kStopped) {
    for (int row = 0; row < content.size.rows; ++row) {
      SetTextAttributes(content, row, kTextFaint);
    }
  }
}

int MemoryView::AppendLabels(DebugAddress address, int word,
                             std::vector<Line>& lines) const {
  // A label at a segment's end, past its last word, is at no word, so it gets
  // no line.
  const Debugger* const debugger = target_->GetDebugger();
  const std::optional<DebugAddressInfo> info = debugger->FindAddress(address);
  if (!info.has_value() || info->label == nullptr ||
      info->label->offset != info->offset) {
    return 0;
  }

  // The info's label is the first by name at its offset, and the map's labels
  // are in order, so the others at the word follow it. Each line has a "*"
  // over the word's characters, unless the label reaches it.
  const absl::Span<const ProgramMap::Label> labels =
      debugger->GetModule(info->module)->map->GetLabels();
  const int mark_column = GetCharacterColumn(word);
  int count = 0;
  for (const ProgramMap::Label* label = info->label;
       label != labels.data() + labels.size() &&
       label->segment == info->segment && label->offset == info->offset;
       ++label) {
    Line& line = lines.emplace_back();
    AppendText(line,
               absl::StrCat(FormatLocation(address), "  ", label->name, ":"),
               kTextFaint);
    if (static_cast<int>(line.size()) < mark_column) {
      line.resize(mark_column, {.attributes = kTextFaint});
      AppendText(line, "*", kTextFaint);
    }
    ++count;
  }
  return count;
}

MemoryView::Lines MemoryView::ReadLines(int count) const {
  CHECK(target_->GetState() == DebugTarget::State::kStopped);
  Lines lines;
  const MemoryBank* const bank =
      target_->GetProcessor()->GetMemory(address_.bank);
  DebugAddress row_address = address_;
  while (static_cast<int>(lines.lines.size()) < count) {
    // The labels of the row's words, each a line above it.
    std::array<bool, kRowWords> labeled = {};
    for (int word = 0; word < kRowWords; ++word) {
      labeled[word] =
          AppendLabels(
              {.bank = row_address.bank,
               .address = static_cast<uint16_t>(row_address.address + word)},
              word, lines.lines) > 0;
    }
    if (static_cast<int>(lines.lines.size()) >= count) {
      lines.lines.resize(count);
      break;
    }

    // The row: its address, its words, each with a ">" before it if it has a
    // label, and their characters.
    Line& line = lines.lines.emplace_back();
    AppendText(line, absl::StrCat(FormatLocation(row_address), " "));
    Line characters;
    for (int word = 0; word < kRowWords; ++word) {
      DCHECK_EQ(static_cast<int>(line.size()), GetMarkColumn(word));
      const std::string_view mark = labeled[word] ? ">" : " ";
      AppendText(line, mark);
      // The bank's own word, without a lock, as the processor is stopped. A
      // page a device maps shows the word under the map, not what a program
      // reads there.
      const absl::Span<const uint16_t> mem =
          bank->GetMem(static_cast<uint16_t>(row_address.address + word), 1);
      if (mem.empty()) {
        AppendText(line, "----");
        AppendText(characters, "  ");
        continue;
      }
      AppendText(line, absl::StrFormat("%04X", mem[0]));
      AppendByte(characters, static_cast<uint8_t>(mem[0] & 0xFF));
      AppendByte(characters, static_cast<uint8_t>(mem[0] >> 8));
    }
    AppendText(line, "  ");
    DCHECK_EQ(static_cast<int>(line.size()), kCharactersColumn);
    line.insert(line.end(), characters.begin(), characters.end());
    ++lines.rows;
    row_address.address += kRowWords;
  }
  return lines;
}

}  // namespace oz3
