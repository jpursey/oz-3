// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/devices/debug_port/debug_port.h"

#include <optional>
#include <string>
#include <utility>
#include <variant>

#include "absl/memory/memory.h"
#include "absl/strings/str_cat.h"
#include "absl/types/span.h"
#include "oz3/core/port.h"

namespace oz3 {

namespace {

// Where each field is in a record, by word.
constexpr int kKindWord = 0;
constexpr int kIdWord = 1;    // In a loaded or unloaded record.
constexpr int kCoreWord = 1;  // In a break record.
constexpr int kUnloadedRecordWords = 2;
constexpr int kBreakRecordWords = 2;
constexpr int kDriveWord = 2;
constexpr int kNameWord = 3;
constexpr int kNameWords = 8;
constexpr int kNameFieldWords = 6;  // The name, before the extension.
constexpr int kCoresWord = kNameWord + kNameWords;
constexpr int kSegmentCountWord = kCoresWord + 1;
constexpr int kSegmentsWord = kSegmentCountWord + 1;
constexpr int kSegmentWords = 3;  // Bank, address, and size.
constexpr int kMaxSegments = 256;
constexpr int kMaxRecordWords = kSegmentsWord + kMaxSegments * kSegmentWords;

// Port word 1 as a program writes it with a record's kind, to start the record.
// Word 1 is 0 for each word after the kind, as a word write leaves it as the
// debug port left it.
constexpr uint16_t kStartCommand = 1;

constexpr uint16_t kNoDrive = 0xFFFF;

// Returns the packed text in `words` (two characters a word, the first in the
// low byte, zero-padded), or nothing if a character isn't printable ASCII, or
// follows the padding.
std::optional<std::string> UnpackText(absl::Span<const uint16_t> words) {
  std::string text;
  text.reserve(words.size() * 2);
  bool padding = false;
  for (const uint16_t word : words) {
    for (const int ch : {word & 0xFF, word >> 8}) {
      if (ch == 0) {
        padding = true;
      } else if (padding || ch < 0x20 || ch > 0x7E) {
        return std::nullopt;
      } else {
        text.push_back(static_cast<char>(ch));
      }
    }
  }
  return text;
}

// Returns the name in the 8 words of `words`, packed as a disk's directory
// entry packs one, with a dot before the extension if it has one, or nothing
// if it is empty or not printable ASCII.
std::optional<std::string> UnpackName(absl::Span<const uint16_t> words) {
  std::optional<std::string> name =
      UnpackText(words.subspan(0, kNameFieldWords));
  if (!name.has_value() || name->empty()) {
    return std::nullopt;
  }
  const std::optional<std::string> extension =
      UnpackText(words.subspan(kNameFieldWords));
  if (!extension.has_value()) {
    return std::nullopt;
  }
  if (!extension->empty()) {
    absl::StrAppend(&*name, ".", *extension);
  }
  return name;
}

}  // namespace

//==============================================================================
// DebugPortFactory
//==============================================================================

DebugPortFactory::DebugPortFactory(std::string_view name,
                                   const DebugPortSettings& settings)
    : config_({.name = std::string(name), .ports = {settings.port}}) {}

std::unique_ptr<Device> DebugPortFactory::CreateDevice(
    gb::ValidatedContext& context) const {
  DebugPort::Contract contract(context);
  if (!contract.IsValid()) {
    return nullptr;
  }
  return absl::WrapUnique(new DebugPort(config_, std::move(contract)));
}

//==============================================================================
// DebugPort
//==============================================================================

DebugPort::DebugPort(DeviceConfig config, Contract contract)
    : Device(std::move(config)),
      context_(std::move(contract)),
      callback_(context_.GetPtr<DebugPortCallback>()) {
  words_.reserve(kMaxRecordWords);
}

void DebugPort::Execute() {
  if (port_lock_ == nullptr) {
    // The port wakes the debug port whenever it is used, so it locks the port
    // only once a write is there, or a start was read from it.
    const Port& port = GetPort(0);
    if (port.GetStatus() == 0 && port.GetValue(1) == 0) {
      Sleep();
      return;
    }
    port_lock_ = LockPort(0);
  }
  if (!port_lock_->IsLocked()) {
    Sleep();
    return;
  }
  Port& port = GetPort(0);
  PortWords words;
  if (words.Load(port, *port_lock_, Port::T | Port::S) == 0) {
    // A core read a start before the debug port took it, so the words after
    // it are ignored until the next start, as for a malformed one.
    if (port.GetValue(1) != 0) {
      PortWords().Store(port, *port_lock_, 0);
      words_.clear();
    }
  } else if (words.GetWord(1) == 0) {
    // A word of the record in progress, if there is one.
    if (!words_.empty()) {
      AppendWord(words.GetWord(0));
    }
  } else {
    // A start, which drops the record in progress, and starts the next if word
    // 1 is 1. Any other value is reserved, for other commands. Word 1 is
    // cleared, so it is 0 for the next word a program writes as a word.
    PortWords().Store(port, *port_lock_, 0);
    words_.clear();
    if (words.GetWord(1) == kStartCommand) {
      AppendWord(words.GetWord(0));
    }
  }
  port_lock_.reset();
  Sleep();
}

void DebugPort::AppendWord(uint16_t word) {
  words_.push_back(word);
  if (!RecordEnded()) {
    return;
  }
  if (std::optional<DebugPortRecord> record = MakeRecord()) {
    AddRecord(*record);
  }
  words_.clear();
}

bool DebugPort::RecordEnded() const {
  const int size = static_cast<int>(words_.size());
  switch (static_cast<DebugPortKind>(words_[kKindWord])) {
    case DebugPortKind::kUnloaded:
      return size == kUnloadedRecordWords;
    case DebugPortKind::kBreak:
      return size == kBreakRecordWords;
    case DebugPortKind::kLoaded:
      break;
    default:
      return true;
  }
  if (size <= kSegmentCountWord) {
    return false;
  }
  const int segment_count = words_[kSegmentCountWord];
  return segment_count == 0 || segment_count > kMaxSegments ||
         size == kSegmentsWord + segment_count * kSegmentWords;
}

std::optional<DebugPortRecord> DebugPort::MakeRecord() const {
  const absl::Span<const uint16_t> words = words_;
  switch (static_cast<DebugPortKind>(words[kKindWord])) {
    case DebugPortKind::kUnloaded:
      if (words[kIdWord] == 0) {
        return std::nullopt;
      }
      return DebugPortUnloaded{.id = words[kIdWord]};
    case DebugPortKind::kBreak:
      if (words[kCoreWord] >= kMaxCores) {
        return std::nullopt;
      }
      return DebugPortBreak{.core = words[kCoreWord]};
    case DebugPortKind::kLoaded:
      break;
    default:
      return std::nullopt;
  }

  // A loaded record whose segment count is out of range ended early.
  const int segment_count = words[kSegmentCountWord];
  if (segment_count == 0 || segment_count > kMaxSegments) {
    return std::nullopt;
  }
  std::optional<std::string> name =
      UnpackName(words.subspan(kNameWord, kNameWords));
  const uint16_t cores = words[kCoresWord];
  if (words[kIdWord] == 0 || !name.has_value() || cores == 0 ||
      cores > kAllCores) {
    return std::nullopt;
  }
  const uint16_t drive = words[kDriveWord];
  DebugPortModule module = {
      .id = words[kIdWord],
      .drive = drive == kNoDrive ? -1 : drive,
      .name = *std::move(name),
      .cores = static_cast<uint8_t>(cores),
  };
  module.segments.reserve(segment_count);
  for (int i = 0; i < segment_count; ++i) {
    const absl::Span<const uint16_t> segment =
        words.subspan(kSegmentsWord + i * kSegmentWords, kSegmentWords);
    const int size = segment[2] == 0 ? kMemoryBankMaxSize : segment[2];
    if (segment[0] >= kMaxMemoryBanks ||
        segment[1] + size > kMemoryBankMaxSize) {
      return std::nullopt;
    }
    module.segments.push_back(
        {.bank = segment[0], .address = segment[1], .size = size});
  }
  return module;
}

void DebugPort::AddRecord(const DebugPortRecord& record) {
  const DebugPortModule* const module = std::get_if<DebugPortModule>(&record);
  const DebugPortUnloaded* const unloaded =
      std::get_if<DebugPortUnloaded>(&record);
  if (module != nullptr) {
    modules_[module->id] = *module;
  } else if (unloaded != nullptr) {
    modules_.erase(unloaded->id);
  }
  if (callback_ != nullptr) {
    (*callback_)(record);
  }
}

}  // namespace oz3
