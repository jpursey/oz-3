// Copyright (c) 2024 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_CORE_MEMORY_BANK_H_
#define OZ3_CORE_MEMORY_BANK_H_

#include <algorithm>
#include <array>
#include <cstring>
#include <memory>
#include <vector>

#include "absl/log/check.h"
#include "absl/log/log.h"
#include "absl/types/span.h"
#include "oz3/core/component.h"
#include "oz3/core/core_types.h"
#include "oz3/core/memory_bank_config.h"
#include "oz3/core/memory_map.h"

namespace oz3 {

//==============================================================================
// MemoryMapPages
//==============================================================================

// Defines a memory map over a range of pages within a memory bank.
struct MemoryMapPages {
  // The memory map, which owns the pages.
  MemoryMap* map = nullptr;

  // The pages the map is over.
  MemoryPageRange pages;

  // The map's own read/write permissions, with bit 0 for its first page.
  MemoryPageMasks masks;
};

//==============================================================================
// MemorySource
//==============================================================================

// Where words peeked at in a memory bank came from (see MemoryBank::Peek).
enum class MemorySource {
  // Nothing: the page has no memory, or its map has nothing to show.
  kNone,

  // The bank's physical memory.
  kPhysical,

  // The memory map that owns the page.
  kMap,
};

//==============================================================================
// MemoryBank
//==============================================================================

// This class represents a single bank of memory for the OZ3 Processor.
//
// MemoryBanks are 16-bit addressable and are accessible from any OZ3 CpuCore,
// Coprocessor, or Device. Each memory bank is divided into 16 pages of 4096
// 16-bit words of storage. Each page has separate read/write permissions, and
// may be backed by physical memory or a memory map (typical use is for a
// Coprocessor or Device).
class MemoryBank final : public Component {
 public:
  //----------------------------------------------------------------------------
  // Construction / Destruction
  //----------------------------------------------------------------------------

  // Constructs a memory bank with the specified options, and the memory maps
  // over its pages.
  //
  // Each map must be over a non-empty range of valid pages that doesn't
  // overlap another map's, and must not be in another memory bank. A map owns
  // its pages, hiding any physical memory on them: a mapped page the map can't
  // read reads as 0, and writes to one it can't write are ignored. A map's
  // masks are clamped to its pages, and it is given addresses from 0 at its
  // first page. Each map must outlive the MemoryBank.
  explicit MemoryBank(const MemoryBankConfig& config = {},
                      absl::Span<const MemoryMapPages> maps = {});

  // MemoryBank is neither copyable nor movable, as its memory maps point to
  // it.
  MemoryBank(const MemoryBank&) = delete;
  MemoryBank& operator=(const MemoryBank&) = delete;
  ~MemoryBank();

  //----------------------------------------------------------------------------
  // Lock-required Operations
  //----------------------------------------------------------------------------

  // The current address on the address bus for the MemoryBank. All regular
  // reads and writes through a MemoryLock update based on this address.
  uint16_t GetAddress(const Lock& lock) const;

  // Sets a new read/write address for the MemoryBank. This takes
  // kMemoryBankSetAddressCycles to execute.
  Cycles SetAddress(const Lock& lock, uint16_t address);

  // Reads/Writes the specified buffer of words from/to the memory bank starting
  // at current address. This will automatically "wrap" at the end of address
  // space back to address zero. The address is automatically incremented (with
  // wrapping) by `size`. This takes `size * kMemoryBankAccessWordCycles
  // virtual cycles to execute.
  Cycles ReadWords(const Lock& lock, absl::Span<uint16_t> data);
  Cycles WriteWords(const Lock& lock, absl::Span<const uint16_t> data);

  // Returns the word at the current address and increments the address. This
  // takes kMemoryBankAccessWordCycles to execute.
  Cycles LoadWord(const Lock& lock, uint16_t& value);

  // Writes the word to the current address and increments the address. This
  // takes kMemoryBankAccessWordCycles to execute.
  Cycles StoreWord(const Lock& lock, uint16_t value);

  // Decrements address and writes the word at the new address. This takes
  // kMemoryBankAccessWordCycles to execute.
  Cycles PushWord(const Lock& lock, uint16_t value);

  //----------------------------------------------------------------------------
  // Operations
  //----------------------------------------------------------------------------

  // Returns the start of the memory bank in 16-bit words.
  int GetMemoryStart() const { return mem_range_.start; }

  // Returns the size of the memory bank in 16-bit words.
  int GetMemorySize() const { return mem_range_.count; }

  // Returns the page masks for the physical memory that reads and writes reach.
  //
  // Mapped pages are left out, as they belong wholly to their memory map.
  // However, GetMem() can be used to access the physical memory ignoring any
  // memory map.
  MemoryPageMasks GetMemPageMasks() const { return mem_masks_; }

  // Returns the page masks for mapped memory, with a bit for each page of the
  // bank that a memory map can read or write.
  MemoryPageMasks GetMapPageMasks() const { return map_masks_; }

  // Returns direct access to the physical memory of the MemoryBank.
  //
  // Unlike ReadWords/WriteWords, this does not wrap around at max memory.
  // However, it also consumes no cycles and does not affect the address bus.
  //
  // If the entire range does not exist for the specified range, this will
  // return no data.
  absl::Span<uint16_t> GetMem(int address, int size);
  absl::Span<const uint16_t> GetMem(int address, int size) const;

  // Fills `data` with the words from `address`, which must all be in one page,
  // from the memory map that owns the page, or else from physical memory, and
  // returns where they came from. If that is MemorySource::kNone, `data` is
  // unchanged.
  //
  // Like GetMem, this ignores the page masks, consumes no cycles, and does not
  // affect the address bus. It also takes no lock, so it may only be called
  // while the processor is stopped between calls to Processor::Execute.
  MemorySource Peek(int address, absl::Span<uint16_t> data) const;

 private:
  //----------------------------------------------------------------------------
  // Implementation
  //----------------------------------------------------------------------------

  // Address range for the memory bank.
  struct MemoryRange {
    MemoryRange() = default;
    MemoryRange(const MemoryPageRange& range)
        : start(range.start_page * kMemoryBankPageSize),
          count(range.page_count * kMemoryBankPageSize) {}
    int start = 0;
    int count = 0;
  };

  // The memory map that owns a page, and the address of the map's first page.
  struct PageMap {
    MemoryMap* map = nullptr;
    int start = 0;
  };

  // Reads/write `size` bytes from current address, wrapping around address
  // space as needed.
  void ReadWrap(uint16_t* data, int size);
  void WriteWrap(const uint16_t* data, int size);

  // Read/write `size` bytes at the specified address. `address + size` cannot
  // exceed the end of address space.
  void Read(int address, uint16_t* data, int size);
  void Write(int address, const uint16_t* data, int size);

  // Read/write a single word at current address.
  uint16_t ReadWord();
  void WriteWord(uint16_t value);

  // Configuration set at initialization. The physical memory masks leave out
  // mapped pages, so a page is in at most one of each pair of masks.
  const MemoryRange mem_range_;
  MemoryPageMasks mem_masks_;
  MemoryPageMasks map_masks_ = {0, 0};

  // Physical memory backing the memory bank.
  std::vector<uint16_t> mem_;

  // Value of address bus for the MemoryBank.
  uint16_t address_ = 0;

  // The memory map that owns each page, if any. This is last, so it doesn't
  // separate the fields every read and write uses.
  std::array<PageMap, kMemoryBankPageCount> page_maps_;
};

//==============================================================================
// MemoryBank inlines
//==============================================================================

inline uint16_t MemoryBank::GetAddress(const Lock& lock) const {
  DCHECK(lock.IsLocked(*this));
  return address_;
}

inline Cycles MemoryBank::SetAddress(const Lock& lock, uint16_t address) {
  DCHECK(lock.IsLocked(*this));
  address_ = address;
  return kMemoryBankSetAddressCycles;
}

inline Cycles MemoryBank::LoadWord(const Lock& lock, uint16_t& value) {
  DCHECK(lock.IsLocked(*this));
  value = ReadWord();
  address_ += 1;
  return kMemoryBankAccessWordCycles;
}

inline Cycles MemoryBank::StoreWord(const Lock& lock, uint16_t value) {
  DCHECK(lock.IsLocked(*this));
  WriteWord(value);
  address_ += 1;
  return kMemoryBankAccessWordCycles;
}

inline Cycles MemoryBank::PushWord(const Lock& lock, uint16_t value) {
  DCHECK(lock.IsLocked(*this));
  address_ -= 1;
  WriteWord(value);
  return kMemoryBankAccessWordCycles;
}

inline Cycles MemoryBank::ReadWords(const Lock& lock,
                                    absl::Span<uint16_t> data) {
  DCHECK(lock.IsLocked(*this));
  DCHECK(data.size() <= kMemoryBankMaxSize);
  const int size = static_cast<int>(data.size());
  ReadWrap(data.data(), size);
  address_ += size;
  return size * kMemoryBankAccessWordCycles;
}

inline Cycles MemoryBank::WriteWords(const Lock& lock,
                                     absl::Span<const uint16_t> data) {
  DCHECK(lock.IsLocked(*this));
  DCHECK(data.size() <= kMemoryBankMaxSize);
  const int size = static_cast<int>(data.size());
  WriteWrap(data.data(), size);
  address_ += size;
  return size * kMemoryBankAccessWordCycles;
}

}  // namespace oz3

#endif  // OZ3_CORE_MEMORY_BANK_H_
