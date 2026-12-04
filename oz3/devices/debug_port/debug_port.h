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

#include "absl/container/btree_map.h"
#include "absl/functional/any_invocable.h"
#include "gb/base/validated_context.h"
#include "oz3/core/device.h"
#include "oz3/core/device_config.h"
#include "oz3/core/device_factory.h"
#include "oz3/core/lockable.h"
#include "oz3/core/memory_bank.h"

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

  // The drive the module was loaded from, from 0 to 3, or -1 for none.
  int drive = -1;

  // The module's name, shaped as a file name, with a dot before its extension
  // if it has one ("OZOS.SYS"), of any printable ASCII.
  std::string name;

  // The cores the module runs on, with bit n for core n, or 0 if the program
  // doesn't say.
  uint8_t cores = 0;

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

// Called with each record the debug port reads, once it has updated its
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
// A program writes a record's address to the port as a dword, with its bank in
// the high word, together with OUTS, which sets the status. The cycle after,
// the debug port takes the address, and reads the record from memory through
// the bank's lock: a cycle to set the address, and a cycle for each word. Once
// it has read it, it updates its modules, passes the record to the host's
// callback, if the processor's context has one (see
// kConstraintDebugPortCallback), and clears the port's status. A program waits
// for the status to clear (with TSTP) before it changes the record, or runs
// the code it tells of.
//
// A record of a kind the debug port doesn't know, or with a field out of
// range, or in a bank the processor can't have, is ignored, and the status is
// cleared all the same.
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
  const absl::btree_map<int, DebugPortModule>& GetModules() const {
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

  // What the debug port is doing.
  enum class State {
    kIdle,     // Waiting for a record's address on the port.
    kReading,  // Waiting for the record's bank, to read it.
    kDone,     // Waiting for the record's read to end, to clear the status.
  };

  DebugPort(DeviceConfig config, Contract contract);

  // Takes the record's address from the port, if a program wrote one, and
  // requests the lock of its bank.
  void TakeAddress();

  // Reads the record from memory, once the bank is locked.
  void ReadRecord();

  // Clears the port's status, and passes on the record, if it was valid.
  void FinishRecord();

  // Reads the record at the memory bank's current address, which `lock` holds,
  // adding the cycles it takes to `cycles`. Returns the record, or nothing if
  // it is not valid.
  std::optional<DebugPortRecord> ReadRecordWords(MemoryBank* bank,
                                                 const Lock& lock,
                                                 Cycles& cycles);
  std::optional<DebugPortRecord> ReadModule(MemoryBank* bank, const Lock& lock,
                                            Cycles& cycles);

  // Updates the modules with `record`, and passes it to the callback.
  void Take(const DebugPortRecord& record);

  gb::ValidatedContext context_;
  DebugPortCallback* const callback_;  // In context_, or null.
  State state_ = State::kIdle;
  std::unique_ptr<Lock> port_lock_;  // The port's lock, while requested.
  MemoryBank* bank_ = nullptr;       // The record's bank, while reading it.
  uint16_t address_ = 0;             // The record's address in bank_.
  std::unique_ptr<Lock> bank_lock_;  // bank_'s lock, while requested.
  std::optional<DebugPortRecord> record_;  // The record read, if valid.
  absl::btree_map<int, DebugPortModule> modules_;
};

}  // namespace oz3

#endif  // OZ3_DEVICES_DEBUG_PORT_DEBUG_PORT_H_
