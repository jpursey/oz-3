// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/devices/debug_port/debug_port.h"

#include <array>
#include <optional>
#include <string>
#include <utility>

#include "absl/memory/memory.h"
#include "absl/strings/str_cat.h"
#include "absl/types/span.h"
#include "oz3/core/core_types.h"
#include "oz3/core/port.h"

namespace oz3 {

namespace {

// The words of a loaded record after its kind: the id, the drive, the name,
// the cores, and the segment count.
constexpr int kModuleHeaderWords = 12;
constexpr int kNameWords = 8;
constexpr int kNameFieldWords = 6;  // The name, before the extension.
constexpr int kSegmentWords = 3;    // Bank, address, and size.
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

// Reads a loaded record's words after its kind, from `bank`'s current
// address, which `lock` holds, adding the cycles it takes to `cycles`. Returns
// the module, or nothing if a field is out of range.
std::optional<DebugPortRecord> ReadModule(MemoryBank* bank, const Lock& lock,
                                          Cycles& cycles) {
  std::array<uint16_t, kModuleHeaderWords> header;
  cycles += bank->ReadWords(lock, absl::MakeSpan(header));
  const uint16_t id = header[0];
  const uint16_t drive = header[1];
  const absl::Span<const uint16_t> name_words =
      absl::MakeConstSpan(header).subspan(2, kNameWords);
  const uint16_t cores = header[2 + kNameWords];
  const int segment_count = header[3 + kNameWords];
  std::optional<std::string> name = UnpackName(name_words);
  if (id == 0 || !name.has_value() || cores > kAllCores || segment_count == 0 ||
      segment_count > kMaxSegments) {
    return std::nullopt;
  }

  DebugPortModule module = {
      .id = id,
      .drive = drive == kNoDrive ? -1 : drive,
      .name = *std::move(name),
      .cores = static_cast<uint8_t>(cores),
  };
  module.segments.reserve(segment_count);
  bool valid = true;
  for (int i = 0; i < segment_count; ++i) {
    std::array<uint16_t, kSegmentWords> segment;
    cycles += bank->ReadWords(lock, absl::MakeSpan(segment));
    const int size = segment[2] == 0 ? kMemoryBankMaxSize : segment[2];
    valid = valid && segment[0] < kMaxMemoryBanks &&
            segment[1] + size <= kMemoryBankMaxSize;
    module.segments.push_back(
        {.bank = segment[0], .address = segment[1], .size = size});
  }
  if (!valid) {
    return std::nullopt;
  }
  return module;
}

// Reads the record at `address` in `bank`, which `lock` holds, adding the
// cycles it takes to `cycles`. Returns the record, or nothing if it is not
// valid.
std::optional<DebugPortRecord> ReadRecordAt(MemoryBank* bank, const Lock& lock,
                                            uint16_t address, Cycles& cycles) {
  cycles += bank->SetAddress(lock, address);
  uint16_t kind = 0;
  cycles += bank->LoadWord(lock, kind);
  switch (static_cast<DebugPortKind>(kind)) {
    case DebugPortKind::kLoaded:
      return ReadModule(bank, lock, cycles);
    case DebugPortKind::kUnloaded: {
      uint16_t id = 0;
      cycles += bank->LoadWord(lock, id);
      if (id == 0) {
        return std::nullopt;
      }
      return DebugPortUnloaded{.id = id};
    }
    case DebugPortKind::kBreak: {
      uint16_t core = 0;
      cycles += bank->LoadWord(lock, core);
      if (core >= kMaxCores) {
        return std::nullopt;
      }
      return DebugPortBreak{.core = core};
    }
  }
  return std::nullopt;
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
  switch (state_) {
    case State::kIdle:
      TakeAddress();
      return;
    case State::kReading:
      ReadRecord();
      return;
    case State::kDone:
      FinishRecord();
      return;
  }
}

bool DebugPort::LockPortOrWait() {
  if (port_lock_ == nullptr) {
    port_lock_ = LockPort(0);
  }
  if (!port_lock_->IsLocked()) {
    AdvanceCycles(1);
    return false;
  }
  return true;
}

void DebugPort::ClearStatus() {
  PortWords().Load(GetPort(0), *port_lock_, Port::S);
  port_lock_.reset();
  state_ = State::kIdle;
  Sleep();
}

void DebugPort::TakeAddress() {
  // The port wakes the debug port whenever it is used, so it locks the port
  // only once a record's address is there.
  if (port_lock_ == nullptr && GetPort(0).GetStatus() == 0) {
    Sleep();
    return;
  }
  if (!LockPortOrWait()) {
    return;
  }

  // The status stays set until the record is read, so a program knows when it
  // may change it.
  PortWords words;
  if (words.Load(GetPort(0), *port_lock_, Port::T) == 0) {
    port_lock_.reset();
    Sleep();
    return;
  }
  const int bank = words.GetWord(1);
  if (bank >= kMaxMemoryBanks) {
    ClearStatus();
    return;
  }
  port_lock_.reset();
  bank_ = GetMemory(bank);
  address_ = words.GetWord(0);
  bank_lock_ = bank_->RequestLock();
  state_ = State::kReading;
  ReadRecord();
}

void DebugPort::ReadRecord() {
  if (!bank_lock_->IsLocked()) {
    AdvanceCycles(1);
    return;
  }

  // The bank stays locked until the cycles of the read have passed, when
  // FinishRecord releases it.
  Cycles cycles = 0;
  record_ = ReadRecordAt(bank_, *bank_lock_, address_, cycles);
  state_ = State::kDone;
  AdvanceCycles(cycles);
}

void DebugPort::FinishRecord() {
  bank_lock_.reset();
  bank_ = nullptr;
  if (!LockPortOrWait()) {
    return;
  }
  ClearStatus();
  if (record_.has_value()) {
    Take(*record_);
    record_.reset();
  }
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
