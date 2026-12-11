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

#include "absl/container/flat_hash_map.h"
#include "absl/container/node_hash_map.h"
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

// Words that code fills: `size` words from `address`, within its bank, as a
// module's segments are. `starts` is set where a statement starts there, as one
// that continues the statement before it (ProgramMap::Statement::continues)
// doesn't.
struct DebugCode {
  DebugAddress address;
  int size = 0;
  bool starts = true;

  bool Contains(DebugAddress word) const {
    return word.bank == address.bank && word.address >= address.address &&
           word.address < address.address + size;
  }

  bool operator==(const DebugCode&) const = default;
};

// The code each line of a source file wrote (Debugger::GetLineRanges), indexed
// by line from 0. Default constructed, it has no lines.
class DebugFileCode {
 public:
  DebugFileCode() = default;

  // Returns the number of lines, up to the last that wrote code.
  int GetLineCount() const;

  // Returns the code line `line` wrote, in the map's order, or none for a line
  // out of range. The span is valid as long as this is.
  absl::Span<const DebugCode> GetLine(int line) const;

 private:
  friend class Debugger;

  // Every line's code, line by line, and each line's first index into it, with
  // one more for the end, or none with no lines.
  std::vector<DebugCode> code_;
  std::vector<int> line_starts_;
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

// A breakpoint, as Debugger::GetBreakpoints returns it.
struct DebugBreakpoint {
  // Its id, which Debugger::AddBreakpoint returned.
  int id = 0;

  // Where it was set, as it was written. It is resolved again whenever the
  // modules change, so a relative one follows its module.
  DebugLocation location;

  // The cores it stops, a bit for each core index, if it was given them.
  // Without, a relative one stops the cores of the module each address is in,
  // and an absolute one every core.
  std::optional<uint8_t> cores;

  // A disabled breakpoint stops nothing, but is kept and resolved.
  bool enabled = true;

  // Where it resolved in the current modules (see Debugger::Resolve), in memory
  // order. It is pending while this is empty.
  std::vector<DebugAddress> addresses;

  bool operator==(const DebugBreakpoint&) const = default;
};

// Why a core stopped the processor.
struct DebugStop {
  // A core with several reasons to stop gives the first of these.
  enum class Reason {
    kBreak,       // A break asked for it (Debugger::Break or BreakAll).
    kBreakpoint,  // It reached a breakpoint.
    kStep,        // A step on it finished.
  };

  int core = 0;
  Reason reason = Reason::kBreak;
  int breakpoint = 0;  // The breakpoint's id, for kBreakpoint.

  bool operator==(const DebugStop&) const = default;
};

// Each core that stopped the processor, in core order.
using DebugStops = std::vector<DebugStop>;

// Returns the module of a program that ProgramLoader loaded: `program`, as it
// was loaded to make `loaded`, with `map`, if it has one. Each segment is the
// size of the pages the program gives it. `loaded` must have a placement for
// each of the program's segments, as it does when it was loaded from it.
DebugModule MakeDebugModule(std::string_view name, const Program& program,
                            const ProgramLoader::LoadedProgram& loaded,
                            std::shared_ptr<const ProgramMap> map,
                            uint8_t cores = kAllCores);

// Returns whether `map` fits a module whose segments are `segments`, as a
// module's map must, or an error saying why not: it doesn't have a segment for
// each of them, or one of its statements passes the end of its segment.
absl::Status ValidateModuleMap(const ProgramMap& map,
                               absl::Span<const DebugSegment> segments);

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
// The host runs the processor as it always does. The debugger only reads it,
// and sets its cores' traps to stop it (see Breakpoints and Execution below).
// While the processor is stopped, it reads registers and memory without locks
// (CpuCore::GetRegisters and MemoryBank::GetMem), as a stopped core may hold a
// lock that nothing runs to release.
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

  // Returns a stamp that changes whenever a module is added, replaced, or
  // removed, detaching included, so a reader can tell when to read them again.
  int64_t GetModulesStamp() const { return modules_stamp_; }

  //----------------------------------------------------------------------------
  // Locations
  //----------------------------------------------------------------------------

  // Returns what the word at `address` is, or nullopt if no module holds it.
  // The info's statement and label are valid until its module is replaced or
  // removed.
  std::optional<DebugAddressInfo> FindAddress(DebugAddress address) const;

  // Returns the address of the statement that wrote the word at `address`,
  // partway through it or not, or nullopt if no statement did. It is that
  // statement's own address, even where it continues the one before it.
  std::optional<DebugAddress> FindStatementStart(DebugAddress address) const;

  // Returns the labels at the word at `address`, in their map's order (a label
  // before the local labels in its scope), or none if no module's map has one
  // there. The span is valid until its module is replaced or removed.
  absl::Span<const ProgramMap::Label> FindLabels(DebugAddress address) const;

  // Returns the code each line of source file `file` of module `module`'s map
  // wrote, up to the last line that wrote any. Returns no lines if there is no
  // such module, or its map has no such file.
  DebugFileCode GetLineRanges(int module, int file) const;

  // Returns every address `location` is in the current modules, in memory
  // order: none, if it is in none of them.
  //
  // An absolute location is always its own address, and a relative one is in
  // every module whose name matches that has it (a label, a line that wrote
  // words, or a segment and offset), at each place it is: a line of a file
  // included more than once is in each place it was included. A line that wrote
  // several statements in a row (a macro's use, or a repeated block) is at the
  // first of them, and a line that wrote none is at the next line in its file
  // that did. A label or segment offset past the end of its segment is in none.
  //
  // Returns an error if the location isn't valid: its bank isn't a memory
  // bank's index, its line or segment is out of range, or its offset isn't in
  // a bank's words.
  absl::StatusOr<std::vector<DebugAddress>> Resolve(
      const DebugLocation& location) const;

  //----------------------------------------------------------------------------
  // Breakpoints
  //----------------------------------------------------------------------------

  // Adds a breakpoint at `location`, and returns its id. Ids are never reused,
  // and are kept through detaching and attaching again, as the breakpoints
  // themselves are, whether or not the debugger is attached.
  //
  // A breakpoint is set at each address the location resolves to (see Resolve),
  // and is pending where it resolves to none, until a module that has it is
  // added. It stops each of its cores before it fetches the instruction at one
  // of its addresses: those in `cores`, if given, or else the cores of the
  // module each address is in for a relative location, and every core for an
  // absolute one.
  //
  // Returns an error, adding nothing, if the location isn't valid (see
  // Resolve), or `cores` names no core.
  absl::StatusOr<int> AddBreakpoint(DebugLocation location,
                                    std::optional<uint8_t> cores = {});

  // Removes the breakpoint with the id `id`. Returns false if there is none.
  bool RemoveBreakpoint(int id);

  // Enables or disables the breakpoint with the id `id`, which is enabled when
  // added. Returns false if there is none.
  bool EnableBreakpoint(int id, bool enabled);

  // Returns the breakpoints, sorted by id.
  std::vector<DebugBreakpoint> GetBreakpoints() const;

  // Returns the ids of the breakpoints that resolved to `address`, enabled or
  // not, sorted.
  std::vector<int> FindBreakpoints(DebugAddress address) const;

  // Returns a stamp that changes whenever a breakpoint is added, removed,
  // enabled, or disabled, or the addresses it resolves to change, so a reader
  // can tell when to read them again.
  int64_t GetBreakpointsStamp() const { return breakpoints_stamp_; }

  //----------------------------------------------------------------------------
  // Execution
  //----------------------------------------------------------------------------

  // Each of these arms a stop. The host runs the processor as it always does,
  // and Processor::Execute returns early when a core stops it, with why each
  // did in GetStops until the processor runs again. A stop ends every step and
  // break armed before it or in its cycle, leaving the breakpoints, so each is
  // armed again from the stop.
  //
  // A step arms a stop for one core, which may be anywhere: stopped, partway
  // through an instruction, idle, or waiting. The instruction it steps is the
  // one the core fetches next, which is the one it stopped before if it is
  // stopped.

  // Stops the processor before the next instruction any core fetches. It
  // requires the debugger to be attached.
  void BreakAll();

  // Stops `core` before its next instruction. This may be asked for at any
  // time, even within Processor::Execute (such as by a device), though one
  // asked for in the cycle a stop comes in is ended by that stop.
  void Break(int core);

  // Stops `core` before the instruction after the one it fetches next.
  void Step(int core);

  // Steps `core`, running through any call or interrupt: it stops before the
  // first instruction the core fetches after the next whose address follows
  // that instruction, or whose SP is at or above where it was (as SP wraps,
  // within 32 Kiw above it). So it stops at a jump's target, and after a return
  // in the caller, but runs a call or an interrupt handler through until it
  // returns. A recursive call that reaches the following address deeper in the
  // stack stops there too. Each instruction of a core without a syntax is taken
  // to be one word.
  void StepOver(int core);

  // Runs `core` until the function its next instruction is in returns: it stops
  // after the first instruction that leaves SP above where it was before the
  // next instruction (as SP wraps, within 32 Kiw above it), and IP equal to the
  // word just below SP, which the instruction popped. So it stops after a
  // return, however the function used its stack, and not after an FEND or POP,
  // unless the word one pops happens to equal the next IP.
  void StepOut(int core);

  // Clears GetStops, before the host runs on, which clears them anyway.
  void Continue();

  // Returns why each core stopped the processor in the last Execute, or none if
  // it didn't stop or has run again since.
  const DebugStops& GetStops() const { return stops_; }

  //----------------------------------------------------------------------------
  // Disassembly
  //----------------------------------------------------------------------------

  // Disassembles `count` instructions from `address`, whose bank must be a
  // memory bank's index, as `core` would run them, with its instruction set
  // syntax. Each follows the one before it, wrapping at the end of the bank. A
  // word that is no instruction, or any word of a core without a syntax, is one
  // word on its own. Words outside a bank's memory read as 0, as they do to a
  // core.
  std::vector<DebugInstruction> Disassemble(int core, DebugAddress address,
                                            int count) const;

  // Returns the address `count` instructions after `address`, as Disassemble
  // reads them, without their text: `address` itself for a count of 0 or less.
  DebugAddress StepInstructions(int core, DebugAddress address,
                                int count) const;

  //----------------------------------------------------------------------------
  // TrapHandler
  //----------------------------------------------------------------------------

  // Stops at a core's breakpoints, steps, and breaks.
  bool ShouldStop(int core, int bank, uint16_t address) override;

 protected:
  // Ends every step and break.
  void OnStopped(uint8_t cores) override;

  // Clears the stops.
  void OnResumed() override;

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

  // A breakpoint's address, for one core.
  struct CoreBreakpoint {
    DebugAddress address;
    int id = 0;
  };

  // A step in progress on a core.
  struct CoreStep {
    enum class Kind { kNone, kStep, kOver, kOut };
    Kind kind = Kind::kNone;

    // Whether the core has reached the instruction the step starts at, where it
    // recorded the rest.
    bool started = false;
    DebugAddress next;  // The address after the instruction, for kOver.
    uint16_t sp = 0;    // SP before the instruction.
  };

  // Validates `module`, as AddModule describes.
  absl::Status ValidateModule(const DebugModule& module) const;

  // Forgets the processor, its syntax, and every module.
  void ForgetProcessor();

  // Returns the segment that holds `address`, or null if none does.
  const SegmentEntry* FindSegment(DebugAddress address) const;

  // Validates that the debugger is attached, and `core` and `address`'s bank
  // are in range, for the queries of a core's code, or fails a CHECK.
  void ValidateCoreAddress(int core, DebugAddress address) const;

  // Rebuilds segments_ from modules_, after the modules changed.
  void UpdateSegments();

  // Returns the word at `address` in `bank`, or 0 outside its memory.
  uint16_t ReadWord(int bank, uint16_t address) const;

  // Resolves every breakpoint again, rebuilds core_breakpoints_, and updates
  // the cores' traps. A breakpoint whose addresses change, or `changed`, as
  // when one is added, removed, enabled, or disabled, changes the stamp.
  void UpdateBreakpoints(bool changed);

  // Sets the trap on each core that a breakpoint, step, or break can stop, and
  // clears it on the others.
  void UpdateTraps();

  // Arms a step of `kind` on `core`.
  void StartStep(int core, CoreStep::Kind kind);

  // Records where the step on `core` starts: the instruction at `address`,
  // which the core is about to fetch.
  void RecordStepStart(int core, DebugAddress address);

  // Returns why `core` stops before the instruction at `address`, without its
  // core, or nullopt if it runs on.
  std::optional<DebugStop> FindStop(int core, DebugAddress address);

  // Returns whether the step on `core` finishes before the instruction at
  // `address`.
  bool IsStepDone(int core, DebugAddress address);

  Processor* processor_ = nullptr;
  std::array<const InstructionSetSyntax*, kMaxCores> syntax_ = {};

  // By id. Nodes don't move as modules come and go, so GetModule's pointers
  // stay valid until their own module changes.
  absl::node_hash_map<int, DebugModule> modules_;
  std::vector<SegmentEntry> segments_;  // Sorted by bank, then begin.
  int64_t modules_stamp_ = 0;

  // By id. Kept through detaching and attaching again.
  absl::flat_hash_map<int, DebugBreakpoint> breakpoints_;
  int next_breakpoint_id_ = 1;
  int64_t breakpoints_stamp_ = 0;

  // Each core's enabled breakpoints, sorted by address, with the lowest id at
  // each address, which a trap searches.
  std::array<std::vector<CoreBreakpoint>, kMaxCores> core_breakpoints_;

  std::array<CoreStep, kMaxCores> steps_;
  uint8_t break_cores_ = 0;

  // Why each core stopped, from the cycle it stopped in until the processor
  // runs again.
  DebugStops stops_;
};

}  // namespace oz3

#endif  // OZ3_DEBUGGER_DEBUGGER_H_
