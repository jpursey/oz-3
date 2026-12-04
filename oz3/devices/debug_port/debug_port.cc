// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/devices/debug_port/debug_port.h"

#include <optional>
#include <string>
#include <utility>

#include "absl/memory/memory.h"
#include "absl/strings/str_cat.h"
#include "absl/types/span.h"
#include "oz3/core/port.h"

namespace oz3 {

namespace {

// Where each field is in a record, by word: the kind, and for an unloaded or
// break record, its id or core.
constexpr int kKindWord = 0;
constexpr int kValueWord = 1;

// Where each field is in a loaded record, by word.
constexpr int kIdWord = 1;
constexpr int kDriveWord = 2;
constexpr int kNameWord = 3;
constexpr int kNameWords = 8;
constexpr int kNameFieldWords = 6;  // The name, before the extension.
constexpr int kCoresWord = kNameWord + kNameWords;
constexpr int kSegmentCountWord = kCoresWord + 1;
constexpr int kSegmentsWord = kSegmentCountWord + 1;
constexpr int kSegmentWords = 3;  // Bank, address, and size.
constexpr int kMaxSegments = 256;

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

// Returns the segment in the 3 words of `words`.
DebugPortSegment MakeSegment(absl::Span<const uint16_t> words) {
  return {.bank = words[0],
          .address = words[1],
          .size = words[2] == 0 ? kMemoryBankMaxSize : words[2]};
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
      callback_(context_.GetPtr<DebugPortCallback>()) {}

void DebugPort::Execute() {
  // The port wakes the debug port whenever it is used, so it locks the port
  // only once a dword is there.
  if (port_lock_ == nullptr && GetPort(0).GetStatus() == 0) {
    Sleep();
    return;
  }
  if (port_lock_ == nullptr) {
    port_lock_ = LockPort(0);
  }
  if (!port_lock_->IsLocked()) {
    AdvanceCycles(1);
    return;
  }
  PortWords words;
  const bool written =
      words.Load(GetPort(0), *port_lock_, Port::T | Port::S) != 0;
  port_lock_.reset();

  // Each record starts at a dword, so one that ends at a dword's low word
  // takes the high word with it.
  if (written && !TakeWord(words.GetWord(0))) {
    TakeWord(words.GetWord(1));
  }
  Sleep();
}

bool DebugPort::TakeWord(uint16_t word) {
  words_.push_back(word);
  if (!CheckWord()) {
    return false;
  }
  if (in_range_) {
    Take(MakeRecord());
  }
  words_.clear();
  in_range_ = true;
  return true;
}

bool DebugPort::CheckWord() {
  const int last = static_cast<int>(words_.size()) - 1;
  const uint16_t word = words_[last];
  switch (static_cast<DebugPortKind>(words_[kKindWord])) {
    case DebugPortKind::kUnloaded:
      if (last < kValueWord) {
        return false;
      }
      in_range_ = word != 0;
      return true;
    case DebugPortKind::kBreak:
      if (last < kValueWord) {
        return false;
      }
      in_range_ = word < kMaxCores;
      return true;
    case DebugPortKind::kLoaded:
      break;
    default:
      in_range_ = false;
      return true;
  }

  // A loaded record's fields are each checked as their last word comes.
  if (last == kIdWord) {
    in_range_ = in_range_ && word != 0;
  } else if (last == kNameWord + kNameWords - 1) {
    in_range_ = in_range_ && UnpackName(absl::MakeConstSpan(words_).subspan(
                                            kNameWord, kNameWords))
                                 .has_value();
  } else if (last == kCoresWord) {
    in_range_ = in_range_ && word != 0 && word <= kAllCores;
  } else if (last == kSegmentCountWord) {
    if (word == 0 || word > kMaxSegments) {
      in_range_ = false;
      return true;
    }
  } else if (last >= kSegmentsWord &&
             (last - kSegmentsWord) % kSegmentWords == kSegmentWords - 1) {
    const DebugPortSegment segment = MakeSegment(
        absl::MakeConstSpan(words_).subspan(last - kSegmentWords + 1));
    in_range_ = in_range_ && segment.bank < kMaxMemoryBanks &&
                segment.address + segment.size <= kMemoryBankMaxSize;
    return (last - kSegmentsWord + 1) / kSegmentWords ==
           words_[kSegmentCountWord];
  }
  return false;
}

DebugPortRecord DebugPort::MakeRecord() const {
  const absl::Span<const uint16_t> words = words_;
  switch (static_cast<DebugPortKind>(words[kKindWord])) {
    case DebugPortKind::kUnloaded:
      return DebugPortUnloaded{.id = words[kValueWord]};
    case DebugPortKind::kBreak:
      return DebugPortBreak{.core = words[kValueWord]};
    case DebugPortKind::kLoaded:
      break;
  }
  const uint16_t drive = words[kDriveWord];
  DebugPortModule module = {
      .id = words[kIdWord],
      .drive = drive == kNoDrive ? -1 : drive,
      .name = UnpackName(words.subspan(kNameWord, kNameWords)).value_or(""),
      .cores = static_cast<uint8_t>(words[kCoresWord]),
  };
  const int segment_count = words[kSegmentCountWord];
  module.segments.reserve(segment_count);
  for (int i = 0; i < segment_count; ++i) {
    module.segments.push_back(
        MakeSegment(words.subspan(kSegmentsWord + i * kSegmentWords)));
  }
  return module;
}

void DebugPort::Take(const DebugPortRecord& record) {
  if (const auto* module = std::get_if<DebugPortModule>(&record)) {
    modules_[module->id] = *module;
  } else if (const auto* unloaded = std::get_if<DebugPortUnloaded>(&record)) {
    modules_.erase(unloaded->id);
  }
  if (callback_ != nullptr) {
    (*callback_)(record);
  }
}

}  // namespace oz3
