// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_DEVICES_DEBUG_PORT_DEBUG_PORT_H_
#define OZ3_DEVICES_DEBUG_PORT_DEBUG_PORT_H_

#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <variant>
#include <vector>

#include "absl/container/flat_hash_map.h"
#include "absl/functional/any_invocable.h"
#include "gb/base/validated_context.h"
#include "oz3/core/core_types.h"
#include "oz3/core/device.h"
#include "oz3/core/device_config.h"
#include "oz3/core/device_factory.h"
#include "oz3/core/lockable.h"

namespace oz3 {

//==============================================================================
// DebugPortRecord
//==============================================================================

// What a program writes to the debug port: the kind of record, in its first
// word.
enum class DebugPortKind : uint16_t {
  kLoaded = 1,    // A module loaded (DebugPortModule).
  kUnloaded = 2,  // A module unloaded (DebugPortUnloaded).
  kBreak = 3,     // A break (DebugPortBreak).
};

// Where one of a module's segments is in memory.
struct DebugPortSegment {
  bool operator==(const DebugPortSegment&) const = default;

  int bank = 0;     // The memory bank, from 0 to kMaxMemoryBanks - 1.
  int address = 0;  // The address of its first word in the bank.
  int size = 0;     // Its size in words, from 1 to 65536.
};

// A module loaded: code a program put in memory, and tells the host of.
struct DebugPortModule {
  bool operator==(const DebugPortModule&) const = default;

  int id = 0;  // From 1 to FFFFh, as the program picks.

  // The drive the module was loaded from, or -1 for none.
  int drive = -1;

  // The module's name, shaped as a file name, with a dot before its extension
  // if it has one ("OZOS.SYS"), of any printable ASCII.
  std::string name;

  // The cores the module may run on, with bit n for core n. There is at least
  // one.
  uint8_t cores = kAllCores;

  // Where each of its segments is, in the order the record gives them. There
  // is at least one.
  std::vector<DebugPortSegment> segments;
};

// A module unloaded, by its id.
struct DebugPortUnloaded {
  bool operator==(const DebugPortUnloaded&) const = default;

  int id = 0;  // From 1 to FFFFh.
};

// A program's request that the host stop a core at its next instruction.
struct DebugPortBreak {
  bool operator==(const DebugPortBreak&) const = default;

  int core = 0;  // From 0 to kMaxCores - 1.
};

// A record: a module loaded, a module unloaded, or a break.
using DebugPortRecord =
    std::variant<DebugPortModule, DebugPortUnloaded, DebugPortBreak>;

// Called with each record the debug port adds, once it has updated its
// modules (see DebugPort::GetModules), from inside Processor::Execute, so it
// must not destroy the Processor or call into it to run it.
using DebugPortCallback = absl::AnyInvocable<void(const DebugPortRecord&)>;

//==============================================================================
// DebugPortSettings
//==============================================================================

// Everything a host sets about a debug port but its name: its wiring.
struct DebugPortSettings {
  bool operator==(const DebugPortSettings&) const = default;

  // The processor port the debug port is on.
  int port = 0;
};

//==============================================================================
// DebugPortFactory
//==============================================================================

// A debug port on one port, which a Processor creates a DebugPort from.
class DebugPortFactory final : public DeviceFactory {
 public:
  //----------------------------------------------------------------------------
  // Construction / Destruction
  //----------------------------------------------------------------------------

  // Creates a factory for a debug port named `name`.
  DebugPortFactory(std::string_view name, const DebugPortSettings& settings);

  ~DebugPortFactory() override = default;

  //----------------------------------------------------------------------------
  // DeviceFactory implementation
  //----------------------------------------------------------------------------

  const DeviceConfig& GetConfig() const override { return config_; }
  std::unique_ptr<Device> CreateDevice(
      gb::ValidatedContext& context) const override;

 private:
  const DeviceConfig config_;
};

//==============================================================================
// DebugPort
//==============================================================================

// A debug port lets a program tell the host about the code it puts in memory,
// and ask it to stop a core, by writing records to its port.
//
// A program starts a record by writing its kind as a dword, the kind in port
// word 0 and the value 1 in word 1 (OUTS.ID of 0001xxxxh), and writes the rest
// a word at a time, with OUTR.IW, OUTS.IW, or OUT.IW. The cycle after each
// write, the debug port takes it and clears the status, and after a start, it
// clears the port's words, so word 1 is 0 for each word after the kind. It
// knows a record's length from its kind, and for a loaded record from its
// segment count. As it takes a record's last word, it adds the record: it
// updates its modules and passes the record to the host's callback, if the
// processor's context has one (see kConstraintDebugPortCallback), so once the
// status is clear, the host has the record.
//
// A start drops any record in progress, so a program that loses its place in a
// record starts over with its next. A write with any other value in word 1 is
// a malformed start: it drops the record in progress and starts none. A word
// with no record in progress is ignored.
//
// A record with a field out of range, or of a reserved kind, is ignored, as are
// the words after it until the next start. A core that reads the port loses
// the write there, and if it was a start, the words after it are ignored too.
class DebugPort final : public Device {
 public:
  //----------------------------------------------------------------------------
  // Contract
  //----------------------------------------------------------------------------

  // The host's callback for records, which a processor with a debug port may
  // have in its context. As the callback is move-only, the host sets it with
  // gb::Context::SetNew or SetOwned.
  static GB_CONTEXT_CONSTRAINT(kConstraintDebugPortCallback, kInOptional,
                               DebugPortCallback);

  // What the debug port takes from the processor's context: the callback.
  using Contract = gb::ContextContract<kConstraintDebugPortCallback>;

  //----------------------------------------------------------------------------
  // Construction / Destruction
  //----------------------------------------------------------------------------

  ~DebugPort() override = default;

  //----------------------------------------------------------------------------
  // Accessors
  //----------------------------------------------------------------------------

  // Returns the modules loaded and not since unloaded, by id. A module loaded
  // again with the same id replaces the one before.
  const absl::flat_hash_map<int, DebugPortModule>& GetModules() const {
    return modules_;
  }

 protected:
  //----------------------------------------------------------------------------
  // ExecutionComponent implementation
  //----------------------------------------------------------------------------

  void Execute() override;

 private:
  //----------------------------------------------------------------------------
  // Implementation
  //----------------------------------------------------------------------------

  // The factory constructs the debug port with its validated context.
  friend class DebugPortFactory;

  DebugPort(DeviceConfig config, Contract contract);

  // Appends `word` to the record so far, and adds the record if it has ended
  // and is in range.
  void AppendWord(uint16_t word);

  // Returns whether the record in words_ has ended: it is whole, or its length
  // can't be known.
  bool RecordEnded() const;

  // Returns the record in words_, which has ended, or nothing if a field is
  // out of range.
  std::optional<DebugPortRecord> MakeRecord() const;

  // Updates the modules with `record`, and passes it to the callback.
  void AddRecord(const DebugPortRecord& record);

  gb::ValidatedContext context_;
  DebugPortCallback* const callback_;  // In context_, or null.
  std::unique_ptr<Lock> port_lock_;    // The port's lock, while requested.
  std::vector<uint16_t> words_;        // The record so far.
  absl::flat_hash_map<int, DebugPortModule> modules_;
};

}  // namespace oz3

#endif  // OZ3_DEVICES_DEBUG_PORT_DEBUG_PORT_H_
