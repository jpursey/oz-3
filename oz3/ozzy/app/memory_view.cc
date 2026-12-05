// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/memory_view.h"

#include <algorithm>
#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/strings/str_format.h"
#include "absl/types/span.h"
#include "oz3/core/core_types.h"
#include "oz3/core/memory_bank.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/program/program_map.h"

namespace oz3 {

namespace {

// The columns of a row: its address, the words, and their characters.
constexpr int kRowColumns =
    6 + 2 + MemoryView::kRowWords * 5 - 1 + 2 + MemoryView::kRowWords * 2;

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

// Returns the labels of `map` at `offset` in `segment`, by name.
absl::Span<const ProgramMap::Label> FindLabelsAt(const ProgramMap& map,
                                                 int segment, int offset) {
  const absl::Span<const ProgramMap::Label> labels = map.GetLabels();
  const auto found =
      std::ranges::equal_range(labels, std::pair(segment, offset), {},
                               [](const ProgramMap::Label& label) {
                                 return std::pair(label.segment, label.offset);
                               });
  return labels.subspan(found.begin() - labels.begin(), found.size());
}

}  // namespace

MemoryView::MemoryView() : View("memory") {}

void MemoryView::Show(const Debugger* debugger, const Processor* processor) {
  debugger_ = debugger;
  processor_ = processor;
  Changed();
}

void MemoryView::Clear() {
  debugger_ = nullptr;
  processor_ = nullptr;
  Changed();
}

void MemoryView::MoveTo(DebugAddress address) {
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
  int rows = 0;
  if (GetLines(GetLaidOutSize().rows, &rows) != laid_out_lines_) {
    Changed();
  }
}

bool MemoryView::TakesKeys() const { return true; }

bool MemoryView::HandleKey(uint16_t key) {
  // Keys scroll by the rows as they were last laid out, which is what was
  // shown.
  const int page = std::max(laid_out_rows_, 1) * kRowWords;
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
  laid_out_lines_ = GetLines(content.size.rows, &laid_out_rows_);
  for (int row = 0; row < static_cast<int>(laid_out_lines_.size()); ++row) {
    const Line& line = laid_out_lines_[row];
    const int count =
        std::min(content.size.columns, static_cast<int>(line.size()));
    std::copy_n(line.begin(), count,
                content.cells.begin() + row * content.size.columns);
  }
}

std::vector<MemoryView::Line> MemoryView::GetLines(int count, int* rows) const {
  std::vector<Line> lines;
  *rows = 0;
  if (processor_ == nullptr) {
    return lines;
  }
  const MemoryBank* const bank = processor_->GetMemory(address_.bank);
  uint16_t row_address = address_.address;
  while (static_cast<int>(lines.size()) < count) {
    // The labels of the row's words, each a line above it.
    for (int word = 0; word < kRowWords; ++word) {
      const DebugAddress address = {
          .bank = address_.bank,
          .address = static_cast<uint16_t>(row_address + word)};
      const std::optional<DebugAddressInfo> info =
          debugger_->FindAddress(address);
      if (!info.has_value()) {
        continue;
      }
      const ProgramMap* const map =
          debugger_->GetModule(info->module)->map.get();
      if (map == nullptr) {
        continue;
      }
      for (const ProgramMap::Label& label :
           FindLabelsAt(*map, info->segment, info->offset)) {
        Line& line = lines.emplace_back();
        AppendText(line,
                   absl::StrFormat("%X:%04X  %s:", address.bank,
                                   address.address, label.name),
                   kTextFaint);
      }
    }
    if (static_cast<int>(lines.size()) >= count) {
      lines.resize(count);
      break;
    }

    // The row: its address, its words, and their characters.
    Line& line = lines.emplace_back();
    AppendText(line, absl::StrFormat("%X:%04X ", address_.bank, row_address));
    Line characters;
    for (int word = 0; word < kRowWords; ++word) {
      const absl::Span<const uint16_t> mem =
          bank->GetMem(static_cast<uint16_t>(row_address + word), 1);
      if (mem.empty()) {
        AppendText(line, " ----");
        AppendText(characters, "  ");
        continue;
      }
      AppendText(line, absl::StrFormat(" %04X", mem[0]));
      AppendByte(characters, static_cast<uint8_t>(mem[0] & 0xFF));
      AppendByte(characters, static_cast<uint8_t>(mem[0] >> 8));
    }
    AppendText(line, "  ");
    line.insert(line.end(), characters.begin(), characters.end());
    ++*rows;
    row_address += kRowWords;
  }
  return lines;
}

}  // namespace oz3
