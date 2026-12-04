// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_DEBUGGER_DEBUGGER_H_
#define OZ3_DEBUGGER_DEBUGGER_H_

#include <array>
#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

#include "absl/container/btree_map.h"
#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "absl/types/span.h"
#include "oz3/core/core_types.h"
#include "oz3/core/processor.h"
#include "oz3/core/trap_handler.h"
#include "oz3/debugger/debug_location.h"
#include "oz3/program/program.h"
#include "oz3/program/program_loader.h"
#include "oz3/program/program_map.h"
#include "oz3/syntax/instruction_set_syntax.h"

namespace oz3 {

//==============================================================================
// Debugger types
//==============================================================================

// Where one of a module's segments is in memory.
struct DebugSegment {
  int bank = 0;
  uint16_t address = 0;
  int size = 0;  // In words, from 1 to 64 Kiw.

  bool operator==(const DebugSegment&) const = default;
};

// A module: a program in memory, as a host adds it to a debugger.
struct DebugModule {
  // The module's name, which relative locations name it by. It may hold any
  // characters, though a location can name it only if it is printable ASCII.
  std::string name;

  // The cores it runs on, a bit for each core index.
  uint8_t cores = kAllCores;

  // Its segments, in the program's order, which is its map's, if it has one.
  std::vector<DebugSegment> segments;

  // The program's map, or null without one.
  std::shared_ptr<const ProgramMap> map;
};

// What an address in memory is, in terms of the module that holds it.
struct DebugAddressInfo {
  int module = 0;   // The module's id.
  int segment = 0;  // The segment's index, in the module and its map.
  int offset = 0;   // In words, from the start of the segment.

  // The statement that wrote the word, partway through it or not
  // (ProgramMap::FindStatement), or null if no statement did or the module has
  // no map.
  const ProgramMap::Statement* statement = nullptr;

  // The label in the segment nearest at or before the word
  // (ProgramMap::FindLabel), or null if there is none or the module has no map.
  const ProgramMap::Label* label = nullptr;
};

// The syntax of the instruction set of the cores in `cores`, for disassembly.
struct DebugSyntax {
  uint8_t cores = kAllCores;
  const InstructionSetSyntax* syntax = nullptr;
};

// An instruction, disassembled.
struct DebugInstruction {
  DebugAddress address;

  // Its size in words, so the next instruction is this many words on.
  int size = 1;

  // The instruction as a program writes it ("ADD.W R3, R5"), or a word that is
  // no instruction as ".DW 0FFFFh".
  std::string text;

  bool operator==(const DebugInstruction&) const = default;
};

// Returns the module of a program that ProgramLoader loaded: `program`, as it
// was loaded to make `loaded`, with `map`, if it has one. Each segment is the
// size of the pages the program gives it. `loaded` must have a placement for
// each of the program's segments, as it does when it was loaded from it.
DebugModule MakeDebugModule(std::string_view name, const Program& program,
                            const ProgramLoader::LoadedProgram& loaded,
                            std::shared_ptr<const ProgramMap> map,
                            uint8_t cores = kAllCores);

//==============================================================================
// Debugger
//==============================================================================

// A debugger for the programs running on a processor.
//
// A debugger knows nothing of how code got into memory: the host tells it,
// adding a module for each program, with its map if it has one. Its locations
// are resolved through the modules, so whether a program was loaded by the host
// or by other code on the processor makes no difference to it.
//
// The host runs the processor as it always does, and the debugger only reads
// it. While the processor is stopped, it reads registers and memory without
// locks (CpuCore::GetRegisters and MemoryBank::GetMem), as a stopped core may
// hold a lock that nothing runs to release.
//
// Each function that takes a core index requires the debugger to be attached,
// and the index to be one of the processor's cores.
class Debugger final : public TrapHandler {
 public:
  Debugger();
  Debugger(const Debugger&) = delete;
  Debugger& operator=(const Debugger&) = delete;
  ~Debugger() override;

  //----------------------------------------------------------------------------
  // Attaching
  //----------------------------------------------------------------------------

  // Attaches the debugger to `processor`, as its trap handler.
  //
  // A debugger outlives the processors it debugs, and is attached to one at a
  // time. Attaching while attached, or to a processor that has a trap handler,
  // fails a CHECK. The processor's destructor detaches it, so either may be
  // destroyed first.
  //
  // `syntax` gives the instruction set syntax of the cores it names, for
  // disassembly, and each must outlive the attachment. Where several name a
  // core, the first does. Any other core's code is disassembled as words.
  void Attach(Processor* processor, absl::Span<const DebugSyntax> syntax);

  // Detaches the debugger, if it is attached, which removes every module.
  void Detach();

  // Returns whether the debugger is attached to a processor.
  bool IsAttached() const { return processor_ != nullptr; }

  //----------------------------------------------------------------------------
  // Modules
  //----------------------------------------------------------------------------

  // Adds a module with the id `id`. It replaces any module with the same id,
  // and removes any module that one of its segments overlaps, so a program
  // loaded where another was leaves no stale module behind.
  //
  // Returns an error, adding nothing, if the debugger isn't attached, or the
  // module isn't valid: it has no segments, a segment's bank isn't a memory
  // bank's index (every processor has kMaxMemoryBanks banks, and a bank without
  // memory is still one), its size is out of range, it passes the end of its
  // bank, or it overlaps another of the module's segments, or its map has a
  // different number of segments.
  absl::Status AddModule(int id, DebugModule module);

  // Removes the module with the id `id`, if there is one.
  void RemoveModule(int id);

  // Returns the module with the id `id`, or null if there is none. It is valid
  // until the module is replaced or removed.
  const DebugModule* GetModule(int id) const;

  // Returns the ids of the modules, in the memory order of their first
  // segments, by bank and then address.
  std::vector<int> GetModuleIds() const;

  //----------------------------------------------------------------------------
  // Locations
  //----------------------------------------------------------------------------

  // Returns what the word at `address` is, or nullopt if no module holds it.
  // The info's statement and label are valid until its module is replaced or
  // removed.
  std::optional<DebugAddressInfo> FindAddress(DebugAddress address) const;

  // Returns every address `location` is in the current modules, in memory
  // order: none, if it is in none of them.
  //
  // An absolute location is always its own address, and a relative one is in
  // every module whose name matches that has it (a label, a line that wrote
  // words, or a segment and offset), at each place it is: a line of a file
  // included more than once is in each place it was included. A line that
  // wrote several statements in a row (a macro's use, or a repeated block) is
  // at the first of them, and a line that wrote none is at the next line in
  // its file that did. A label or segment offset past the end of its segment is
  // in none.
  //
  // Returns an error if the location isn't valid: its bank isn't a memory
  // bank's index, or its line, segment, or offset is out of range.
  absl::StatusOr<std::vector<DebugAddress>> Resolve(
      const DebugLocation& location) const;

  //----------------------------------------------------------------------------
  // Disassembly
  //----------------------------------------------------------------------------

  // Disassembles `count` instructions from `address`, whose bank must be a
  // memory bank's index, as `core` would run them, with its instruction set
  // syntax. Each follows the one before it,
  // wrapping at the end of the bank. A word that is no instruction, or any
  // word of a core without a syntax, is one word on its own. Words outside a
  // bank's memory read as 0, as they do to a core.
  std::vector<DebugInstruction> Disassemble(int core, DebugAddress address,
                                            int count) const;

  //----------------------------------------------------------------------------
  // TrapHandler
  //----------------------------------------------------------------------------

  // Stops at every trap, as a processor with no handler does, as the debugger
  // sets no traps of its own yet.
  bool ShouldStop(int core, int bank, uint16_t address) override;

 protected:
  void OnProcessorDestroyed() override;

 private:
  // A segment of a module, in memory order.
  struct SegmentEntry {
    int bank = 0;
    int begin = 0;
    int end = 0;  // Exclusive, so up to 64 Ki.
    int module = 0;
    int segment = 0;
  };

  // Validates `module`, as AddModule describes.
  absl::Status ValidateModule(const DebugModule& module) const;

  // Forgets the processor, its syntax, and every module.
  void ForgetProcessor();

  // Rebuilds segments_ from modules_.
  void UpdateSegments();

  // Appends to `addresses` each place `location`, which is relative, is in
  // `module`.
  static void ResolveInModule(const DebugLocation& location,
                              const DebugModule& module,
                              std::vector<DebugAddress>& addresses);

  // Each appends to `addresses` each place a location of its kind is in
  // `module`, which is none for an absolute one.
  static void ResolveLocation(const DebugAddress& location,
                              const DebugModule& module,
                              std::vector<DebugAddress>& addresses);
  static void ResolveLocation(const DebugLine& location,
                              const DebugModule& module,
                              std::vector<DebugAddress>& addresses);
  static void ResolveLocation(const DebugLabel& location,
                              const DebugModule& module,
                              std::vector<DebugAddress>& addresses);
  static void ResolveLocation(const DebugSegmentOffset& location,
                              const DebugModule& module,
                              std::vector<DebugAddress>& addresses);

  // Appends to `addresses` the address `offset` words into `module`'s segment
  // `segment`, if the segment has it.
  static void AddSegmentAddress(const DebugModule& module, int segment,
                                int offset,
                                std::vector<DebugAddress>& addresses);

  // Returns the word at `address` in `bank`, or 0 outside its memory.
  uint16_t ReadWord(int bank, uint16_t address) const;

  Processor* processor_ = nullptr;
  std::array<const InstructionSetSyntax*, kMaxCores> syntax_ = {};

  absl::btree_map<int, DebugModule> modules_;
  std::vector<SegmentEntry> segments_;  // Sorted by bank, then begin.
};

}  // namespace oz3

#endif  // OZ3_DEBUGGER_DEBUGGER_H_
