// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/memory_view.h"

#include <algorithm>
#include <array>
#include <cstdint>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/log/check.h"
#include "absl/strings/str_cat.h"
#include "absl/strings/str_format.h"
#include "absl/types/span.h"
#include "oz3/core/core_types.h"
#include "oz3/core/cpu_core.h"
#include "oz3/core/memory_bank.h"
#include "oz3/debugger/debug_text.h"
#include "oz3/debugger/debugger.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/program/program_map.h"

namespace oz3 {

namespace {

// The columns of a row: its address, a space and its kind of memory's letter,
// then the words, each 4 digits after a space and the first after two, then two
// spaces, and the words' characters, 2 each.
constexpr int kAddressColumns = 6;
constexpr int kKindColumns = 2;
constexpr int kWordColumns = 5;
constexpr int kWordsColumn = kAddressColumns + kKindColumns + 2;
constexpr int kCharactersColumn =
    kWordsColumn + MemoryView::kRowWords * kWordColumns + 1;
constexpr int kRowColumns = kCharactersColumn + MemoryView::kRowWords * 2;

// Underlines `count` cells of `line` from `column`.
void UnderlineCells(std::vector<TextCell>& line, int column, int count) {
  for (int i = column; i < column + count; ++i) {
    line[i].attributes |= kTextUnderline;
  }
}

// Underlines the word `word` of `line`, a row: its digits and its characters.
void UnderlineWord(std::vector<TextCell>& line, int word) {
  UnderlineCells(line, kWordsColumn + word * kWordColumns, 4);
  UnderlineCells(line, kCharactersColumn + word * 2, 2);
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

// Appends `byte` to `line` as a character, with `attributes`: itself if it is
// printable ASCII, or else a faint ".".
void AppendByte(std::vector<TextCell>& line, uint8_t byte,
                uint8_t attributes = 0) {
  if (byte >= 0x20 && byte <= 0x7E) {
    line.push_back(
        {.code_point = static_cast<char32_t>(byte), .attributes = attributes});
  } else {
    line.push_back(
        {.code_point = U'.',
         .attributes = static_cast<uint8_t>(attributes | kTextFaint)});
  }
}

// Fills `words` from `bank` at `address`, as MemoryBank::Peek does, wrapping at
// the end of the bank, and `sources` with where each came from. `bank` is read
// without a lock, so its processor must be stopped.
void PeekWords(const MemoryBank* bank, uint16_t address,
               absl::Span<uint16_t> words, absl::Span<MemorySource> sources) {
  DCHECK_EQ(words.size(), sources.size());
  const int count = static_cast<int>(words.size());
  int word = 0;
  while (word < count) {
    // A call for each page the words are in.
    const uint16_t page_address = static_cast<uint16_t>(address + word);
    const int page_words = std::min(
        count - word, kMemoryBankPageSize - page_address % kMemoryBankPageSize);
    const MemorySource source =
        bank->Peek(page_address, words.subspan(word, page_words));
    std::fill_n(sources.begin() + word, page_words, source);
    word += page_words;
  }
}

// Returns the letter for the kind of memory of `bank`'s page at `address`, from
// the bank's page masks: M if a memory map can read or write it, W if a program
// can write its physical memory, R if it can only read it, or - if neither.
char GetPageKind(const MemoryBank* bank, uint16_t address) {
  const uint16_t page_bit =
      static_cast<uint16_t>(1 << (address / kMemoryBankPageSize));
  const MemoryPageMasks map_masks = bank->GetMapPageMasks();
  if (((map_masks.read_mask | map_masks.write_mask) & page_bit) != 0) {
    return 'M';
  }
  const MemoryPageMasks mem_masks = bank->GetMemPageMasks();
  if ((mem_masks.write_mask & page_bit) != 0) {
    return 'W';
  }
  if ((mem_masks.read_mask & page_bit) != 0) {
    return 'R';
  }
  return '-';
}

// The rows the view reads at a stop before it was ever laid out, so it has the
// stop's lines to keep as the Ozzy runs on, if it isn't drawn until then.
constexpr int kUnlaidRows = 16;

// Returns the line the view shows with nothing read at a stop.
std::vector<TextCell> MakeNotStoppedLine() {
  std::vector<TextCell> line;
  AppendText(line, DebugTarget::kNotStoppedText);
  return line;
}

// Returns the first memory page boundary after `address`, wrapping around the
// end of the bank.
uint16_t GetNextPageBoundary(uint16_t address) {
  return static_cast<uint16_t>((address / kMemoryBankPageSize + 1) *
                               kMemoryBankPageSize);
}

// Returns the last memory page boundary before `address`, wrapping around the
// start of the bank.
uint16_t GetPreviousPageBoundary(uint16_t address) {
  const uint16_t before = static_cast<uint16_t>(address - 1);
  return static_cast<uint16_t>(before / kMemoryBankPageSize *
                               kMemoryBankPageSize);
}

// Returns whether `key` is the letter L, which toggles the labels, in either
// case (as Caps Lock types it), with no modifier, Shift included.
bool IsLabelsKey(uint16_t key) { return key == 'L' || key == 'l'; }

// The keys that go to where the current core's registers point, each to a
// bank in its MB register.
enum class RegisterKey {
  kNone,
  kCode,   // C: the CODE bank, at BC.
  kData,   // D: the DATA bank, at BD.
  kExtra,  // E: the EXTRA bank, at BE.
  kStack,  // S: the STACK bank, at BS + SP.
  kFrame,  // F: the STACK bank, at BS + FP.
};

// Returns the register key `key` is, a letter in either case with no modifier,
// Shift included, as for IsLabelsKey, or kNone.
RegisterKey GetRegisterKey(uint16_t key) {
  switch (key) {
    case 'C':
    case 'c':
      return RegisterKey::kCode;
    case 'D':
    case 'd':
      return RegisterKey::kData;
    case 'E':
    case 'e':
      return RegisterKey::kExtra;
    case 'S':
    case 's':
      return RegisterKey::kStack;
    case 'F':
    case 'f':
      return RegisterKey::kFrame;
    default:
      return RegisterKey::kNone;
  }
}

// Returns where `key`, which isn't kNone, goes on `core`, which must be between
// instructions.
DebugAddress GetRegisterAddress(const CpuCore& core, RegisterKey key) {
  CpuCore::Registers registers;
  core.GetRegisters(registers);
  const CpuCore::Banks banks = CpuCore::Banks::FromWord(registers[CpuCore::MB]);
  switch (key) {
    case RegisterKey::kCode:
      return {.bank = banks.code, .address = registers[CpuCore::BC]};
    case RegisterKey::kData:
      return {.bank = banks.data, .address = registers[CpuCore::BD]};
    case RegisterKey::kExtra:
      return {.bank = banks.extra, .address = registers[CpuCore::BE]};
    case RegisterKey::kStack:
    case RegisterKey::kFrame: {
      const int pointer =
          key == RegisterKey::kStack ? CpuCore::SP : CpuCore::FP;
      return {.bank = banks.stack,
              .address = static_cast<uint16_t>(registers[CpuCore::BS] +
                                               registers[pointer])};
    }
    case RegisterKey::kNone:
      // HandleKey never asks where kNone goes.
      break;
  }
  return {};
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
      int rows = kUnlaidRows;
      if (laid_out_) {
        rows = GetLaidOutSize().rows;
      }

      // Memory changes only between stops, and the labels also as the modules
      // change.
      const int stop_count = target_->GetStopCount();
      const int64_t modules_stamp = target_->GetDebugger()->GetModulesStamp();
      if (stop_count == read_stop_count_ &&
          modules_stamp == read_modules_stamp_ && address_ == read_address_ &&
          show_labels_ == read_show_labels_ &&
          rows == static_cast<int>(lines_.lines.size())) {
        return;
      }
      read_stop_count_ = stop_count;
      read_modules_stamp_ = modules_stamp;
      read_address_ = address_;
      read_show_labels_ = show_labels_;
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

bool MemoryView::HandleKey(uint16_t key) {
  if (target_->GetState() != DebugTarget::State::kStopped) {
    return false;
  }
  if (IsLabelsKey(key)) {
    show_labels_ = !show_labels_;
    Changed();
    return true;
  }
  const RegisterKey register_key = GetRegisterKey(key);
  if (register_key != RegisterKey::kNone) {
    // A core that isn't between instructions has registers partway through a
    // change, so there is nowhere to go.
    const CpuCore* const core =
        target_->GetProcessor()->GetCore(target_->GetCore());
    if (IsBetweenInstructions(*core)) {
      SetAddress(GetRegisterAddress(*core, register_key));
    }
    return true;
  }

  DebugAddress address = address_;
  switch (key) {
    case kKeyUp | kKeyCtrl:
      address.address -= kMemoryBankPageSize;
      break;
    case kKeyDown | kKeyCtrl:
      address.address += kMemoryBankPageSize;
      break;
    case kKeyPageUp | kKeyCtrl:
      address.address = GetPreviousPageBoundary(address.address);
      break;
    case kKeyPageDown | kKeyCtrl:
      address.address = GetNextPageBoundary(address.address);
      break;
    case kKeyLeft | kKeyCtrl:
      address.bank = std::max(address.bank - 1, 0);
      break;
    case kKeyRight | kKeyCtrl:
      address.bank = std::min(address.bank + 1, kMaxMemoryBanks - 1);
      break;
    case kKeyLeft | kKeyShift:
      --address.address;
      break;
    case kKeyRight | kKeyShift:
      ++address.address;
      break;
    default:
      if (!MoveAddress(GetMovement(key), address)) {
        return false;
      }
      break;
  }
  SetAddress(address);
  return true;
}

bool MemoryView::MoveAddress(Movement movement, DebugAddress& address) const {
  // Movements scroll by the rows as they were last laid out, which is what was
  // shown, wrapping around the bank's end.
  const int page = std::max(lines_.rows, 1) * kRowWords;
  switch (movement) {
    case Movement::kLineUp:
      address.address -= kRowWords;
      return true;
    case Movement::kLineDown:
      address.address += kRowWords;
      return true;
    case Movement::kPageUp:
      address.address -= page;
      return true;
    case Movement::kPageDown:
      address.address += page;
      return true;
    case Movement::kStart:
      address = home_;
      return true;
    case Movement::kNone:
    case Movement::kEnd:
      return false;
  }
  return false;
}

TextSize MemoryView::GetPreferredTextSize(TextSize max) const {
  return {.columns = std::min(max.columns, kRowColumns),
          .rows = std::min(std::max(max.rows / 3, 3), max.rows)};
}

void MemoryView::LayOutText(TextContent& content) const {
  laid_out_ = true;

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
    // Faint, keeping the attributes the lines have, such as a labeled word's
    // underline.
    for (TextCell& cell : content.cells) {
      cell.attributes |= kTextFaint;
    }
  }
}

bool MemoryView::AppendLabels(DebugAddress address,
                              std::vector<Line>& lines) const {
  const absl::Span<const ProgramMap::Label> labels =
      target_->GetDebugger()->FindLabels(address);
  for (const ProgramMap::Label& label : labels) {
    // The label's name lines up with the rows' words.
    Line& line = lines.emplace_back();
    AppendText(line, FormatLocation(address), kTextFaint);
    line.resize(kWordsColumn, {.code_point = U' ', .attributes = kTextFaint});
    AppendText(line, absl::StrCat(label.name, ":"), kTextFaint);
  }
  return !labels.empty();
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
    if (show_labels_) {
      for (int word = 0; word < kRowWords; ++word) {
        labeled[word] = AppendLabels(
            {.bank = row_address.bank,
             .address = static_cast<uint16_t>(row_address.address + word)},
            lines.lines);
      }
      if (static_cast<int>(lines.lines.size()) >= count) {
        lines.lines.resize(count);
        break;
      }
    }

    // The row: its address, the kind of memory of its first word's page, its
    // words, and their characters, with each word that has a label underlined.
    Line& line = lines.lines.emplace_back();
    AppendText(line, absl::StrFormat("%s %c ", FormatLocation(row_address),
                                     GetPageKind(bank, row_address.address)));
    Line characters;

    // The words, without a lock, as the processor is stopped. A page a device
    // maps shows what the device has there, faint, as it isn't the bank's own
    // memory.
    std::array<uint16_t, kRowWords> words = {};
    std::array<MemorySource, kRowWords> sources = {};
    PeekWords(bank, row_address.address, absl::MakeSpan(words),
              absl::MakeSpan(sources));
    for (int word = 0; word < kRowWords; ++word) {
      if (sources[word] == MemorySource::kNone) {
        AppendText(line, " ----");
        AppendText(characters, "  ");
        continue;
      }
      const uint8_t attributes =
          sources[word] == MemorySource::kMap ? kTextFaint : 0;
      AppendText(line, " ");
      AppendText(line, absl::StrFormat("%04X", words[word]), attributes);
      AppendByte(characters, static_cast<uint8_t>(words[word] & 0xFF),
                 attributes);
      AppendByte(characters, static_cast<uint8_t>(words[word] >> 8),
                 attributes);
    }
    AppendText(line, "  ");
    DCHECK_EQ(static_cast<int>(line.size()), kCharactersColumn);
    line.insert(line.end(), characters.begin(), characters.end());
    for (int word = 0; word < kRowWords; ++word) {
      if (labeled[word]) {
        UnderlineWord(line, word);
      }
    }
    ++lines.rows;
    row_address.address += kRowWords;
  }
  return lines;
}

}  // namespace oz3
