# Debugger

A debugger for OZ-3 programs: a library any host embeds, and the Ozzy's break
mode built on it, so the boot ROM, a disk's loader, the operating system, and
the programs it runs can be stepped through at the source level. It is wanted
before the *Ozzy OS*, to write it with.

The debugger stops the whole machine (all-stop): a breakpoint, a step, or a
break the host asks for stops every core and device at once, and nothing runs
until the host runs the processor again. A stop costs no cycles, so a program
runs the same, cycle for cycle, whether or not a debugger is attached and
however often it stops.

The library knows nothing of how code got into memory. It holds **modules**: a
name, where each of a program's segments is (a bank and an address), and the
program's map, if the host has one. Source lookup, labels, and breakpoints on
lines or labels all go through the modules, so code loaded by
`ProgramLoader`, by the host, or by OZ-3 code (the boot ROM loading the loader,
the loader loading the OS, the OS loading programs) is all the same to it. The
host adds and removes modules. The library never looks for a map: it is given
one, already read.

Code that loads other code in OZ-3 can tell the host what it loaded through a
new device, the **debug port**, which keeps a table of what it was told, and
tells the host. The device knows nothing of the debugger: the host ties the
two together. The debugger works without it, given modules by the host, and
the device works without a debugger, as it only records what it is told.

In the Ozzy, the boot ROM is a module from power on, the boot ROM tells the
debug port about the loader, and the default loader tells it about the OS. The
app finds each module's map beside its program on the disk (`OZOS.MAP` beside
`OZOS.SYS`), or the user gives one from the host. A stop puts the app in
**break mode**, with views of the code, the registers, and memory, and commands
in the panel to step, continue, and set breakpoints.

## Behavior

### Stops (core, manual)

A core **stops** the machine just before it fetches an instruction:
- at an address with a breakpoint (in the physical bank and address it
  fetches from, `BC + IP` in its `CODE` bank);
- before every instruction while its trap flag (`T`) is set, which is how a
  step is made;
- before any instruction, once the host has asked for a break.

The first instruction of an interrupt handler counts, so a step can stop in a
handler. An idle or waiting core fetches nothing, so it stops only once it runs
again.

`Processor::Execute(cycles)` finishes the cycle a stop came in and returns the
cycles it ran, which are fewer than asked for. Running it again carries on from
there, exactly as if it had never stopped. At a stop, the stopped core is about
to fetch its next instruction. The other cores may be partway through an
instruction, as cores run ahead of the processor's cycle count (see To
confirm), and the views say so.

The manual's `T` flag changes from "the core automatically halts after each
instruction" to "the core stops the processor before each instruction it
runs", with a short section in [Specifications](../manual/2-Specifications.md)
on what a stop is. A program can still read `T`, and still can't change it.

### The debug port (devices/debug_port, manual)

A device on one port, which a program writes records to, each telling it about
code in memory:

| Kind | Record                                                                                       |
| ---- | -------------------------------------------------------------------------------------------- |
| 1    | **Loaded:** a module id (1 to FFFFh), a drive (0 to 3, or FFFFh for none), a file name (8 words, packed as in a directory entry, or all 0 for none), a segment count `n` (1 to 256), and then `n` segments, each its bank, address, and size in words (0 for 64 Kiw) |
| 2    | **Unloaded:** a module id                                                                    |
| 3    | **Break:** nothing more                                                                      |

A program writes a dword to the port with `OUTS`: the record's address, and its
bank in the high word. The device reads the record from memory as any device
does (through the bank's lock, taking cycles), then clears the port's status. A
program waits for that before it changes the record or runs the code it
announced, so the host knows of the code before it runs. A record of a kind it
doesn't know, or that is out of range, is ignored.

The device keeps a table of the modules loaded and not yet unloaded, by id. A
loaded record for an id already in the table replaces its entry. It tells the
host of each record through a callback in the processor's context, as the
power control does, so a host can follow modules as they come and go, or read
the table once it attaches a debugger. A break asks the host to stop the
machine. With no debugger, the host ignores it.

A program picks its own ids. In the Ozzy, the boot ROM announces the loader as
module 1 and the default loader announces the OS as module 2, so the OS uses
ids from 3.

The device has its own page in the manual, `3.7-Debug-Port.md`.

### The Ozzy (ozzy/machine, manual)

- **Wiring.** Every Ozzy has a debug port, as it has a power control, on port
  5, with no interrupt or memory. It is device type 7 in the machine table,
  after the power control.
- **The boot ROM** announces the loader as module 1 before starting it: drive
  `A:` (0), no file name, and one segment, 224 words at 1000h of bank 0.
- **The default loader** announces the OS as module 2 before starting it: the
  boot drive, its file name (`OZOS.SYS`), and one segment, its contents and
  stack where it put them.
- **`Ozzy::Run`** returns early when the machine stops, dropping the time it
  didn't run, so the Ozzy doesn't run that time later to catch up.

### Debugging in the Ozzy app (ozzy/app, manual)

The debugger is always attached while the Ozzy is on, so there is nothing to
turn on.

**Modules.** At power on, the boot ROM is a module, with its map. For each
module the debug port announces:
- With a file name, the app reads its map from the same disk: the same name
  with the extension `MAP` (`OZOS.SYS` has `OZOS.MAP`, which
  `oz3dsk system.ozd put ozos.oz3map OZOS.MAP` copies there).
- With no file name, if the words at its address are the default loader's, the
  app gives it the default loader's map.
- Otherwise it is a module without a map: addresses in it show as its name and
  an offset, with no source.

The app adds each module from inside the debug port's callback, so breakpoints
in it are set before the code it announces runs.

**Locations**, in commands, are written as an address, `<bank>:<address>` in
hexadecimal (`0:1200`); a label, `<label>` or `<label>+<n>` (`MAIN@LOOP+2`),
in any module, or `<module>/<label>` where more than one has it; or a source
line, `"<file>":<line>`, matched against the end of each module's source file
paths (`"loader.oza":42`).

**Breakpoints** on a label or line that no module has yet are pending, and are
set when a module that has it is added. They are kept through restarts and
power cycles, so one set in the OS stops it on every boot.

**Break mode.** A stop opens the panel in break mode. The machine stays where it
stopped, and its view shows what it last drew. The status says why it stopped
(`Stopped: breakpoint 2, core 0`). Three views are added:
- **Code:** the current core's code around its `IP`, as source where its module
  has a map and the source file reads, and otherwise disassembled with the
  core's instruction set, with the next instruction and breakpoints marked.
- **Registers:** the current core's registers, flags, and state, and a line for
  each other core: its state, where it is, and whether it is partway through an
  instruction.
- **Memory:** words from a location, in hexadecimal, with labels where a
  module has one.

Continuing closes break mode, and the panel with it, if break mode opened it.

| Command                          | Hot key   | What                                                                             |
| -------------------------------- | --------- | -------------------------------------------------------------------------------- |
| `break`                          | Ctrl+Alt+B | Stops the machine before the next instruction any core runs                      |
| `continue`                       | F5        | Runs the machine from where it stopped                                           |
| `step`                           | F11       | Runs the current core's next instruction                                         |
| `over`                           | F10       | Steps over calls and interrupts (see below)                                      |
| `out`                            | Shift+F11 | Runs until the current function returns (see below)                              |
| `core <n>`                       |           | Makes core `n` the current core, which the views show and steps run              |
| `bp <location> [core <n>]`       |           | Sets a breakpoint, on every core or one                                          |
| `bpdel <n>` or `bpdel all`       |           | Clears a breakpoint, by its number, or all of them                               |
| `bps`                            |           | Lists the breakpoints, and whether each is set or pending                        |
| `mem <location>`                 |           | Shows memory from a location in the memory view                                 |
| `modules`                        |           | Lists the modules: their ids, names, segments, and maps                          |
| `module "<map>" <bank>:<address>...` |       | Gives a module a map from the host, or adds one, at the segments' addresses      |

The hot keys other than Ctrl+Alt+B work only in break mode. Ctrl+Alt+B works
whenever the Ozzy is on, as Ctrl+Alt+P does.

`over` and `out` don't know which instructions call or return, as instruction
sets differ, so they go by the stack:
- `over` stops at the first instruction the core fetches whose address is the
  one after the current instruction, or whose `SP` is at or above where it
  started. So a call and anything an interrupt runs are run through, and a jump
  stops at its target. A recursive call that reaches the same address deeper
  in the stack stops there too.
- `out` stops at the first instruction the core fetches with `SP` above where
  it started. That is just after the return when the function has nothing of
  its own on the stack, and later if it has.

## Design

### Names

- **Stop**: the machine stopping for the debugger. It is not `HALT`, which a
  core runs to go idle, nor a power off. **Break** is a stop the host or a
  program asks for, and **break mode** the app's state while stopped.
- **`InstructionObserver`** (core): what the processor asks before each fetch,
  if one is set. *FetchHook* says less about who it is for.
- **Module**: a program in memory, as debuggers name it. Not *image*, which is
  a disk image throughout the app, nor *program*, which is `Program` and
  `LoadedProgram`.
- **Debug port** (`DebugPort`, device type `"debug_port"`): the device. Its
  name says it is a port and what it is for. *Monitor* is a ROM monitor
  program, and *probe* is jargon.
- **`Debugger`**: the library's class. `ProgramLoader`'s comment calls its user
  `ProgramDebugger`, which doesn't exist, and changes.
- **Breakpoint**, **pending**, **location**, **step**, **over**, **out**, and
  **continue**, as debuggers name them.

### Stops (core)

```
// oz3/core/instruction_observer.h
class InstructionObserver {
 public:
  virtual ~InstructionObserver() = default;

  // Called before `core` fetches the instruction at `address` in physical
  // memory bank `bank`. Returns true to stop the processor.
  virtual bool ShouldStop(int core, int bank, uint16_t address) = 0;
};

class Processor {
  // Sets the observer the cores ask before each fetch, or none with null. There
  // is at most one, which must outlive its use here.
  void SetInstructionObserver(InstructionObserver* observer);

  // Runs at most `cycles` cycles, as now, and returns the cycles it ran: fewer
  // if a core stopped the processor, in which case the cycle the stop came in is
  // finished first.
  Cycles Execute(Cycles cycles);
};

class CpuCore {
  // Sets or clears the trap flag (T), which a program can read but not change.
  void SetTrap(const Lock& lock, bool trap);
};
```

- A core checks before each fetch: `T`, then the observer if there is one.
  Without either, it costs one branch on the observer pointer and one on `T`
  per instruction.
- The check is where it adds no cycle, and resuming fetches the instruction
  without asking again, so a stop is invisible to the program. Tests run the
  same program with and without stops, and compare every register, the cycle
  counts, and memory.
- Only the `Debugger` sets an observer, so there is only ever one. It sets it
  when constructed and clears it when destroyed (see Brittleness in Debugger).

### Segment placements (program)

`ProgramLoader::LoadedProgram` gains each segment's physical bank and start
address, in the program's segment order, so a host using `ProgramLoader` can
add it as a module. Nothing else changes.

### Debugger (debugger)

A new library, `debugger` (`oz3_debugger`), in tier 2: it uses `core`,
`program` (`ProgramMap` and `LoadedProgram`), and `syntax` (to disassemble).

```
struct ModuleSegment {
  int bank = 0;
  uint16_t address = 0;
  int size = 0;  // In words, up to 64 Kiw.
};

struct ModuleDef {
  std::string name;
  std::vector<ModuleSegment> segments;     // The map's segments, in order.
  std::shared_ptr<const ProgramMap> map;  // Null without a map.
};

// What a location in memory is, in terms of the modules.
struct AddressInfo {
  int module = 0;  // Id.
  int segment = 0;
  int offset = 0;
  const ProgramMap::Statement* statement = nullptr;
  const ProgramMap::Label* label = nullptr;  // Nearest at or before.
};

struct Location { ... };  // An address, a label (+ offset, optional module),
                          // or a source line.

struct Stop {
  enum class Reason { kBreakpoint, kStep, kBreak };
  Reason reason;
  int core = 0;
  int breakpoint = 0;  // For kBreakpoint.
};

class Debugger final : public InstructionObserver {
 public:
  // Attaches to `processor`, which must outlive this. `syntax` is the
  // instruction set syntax for each core, for disassembly, or null.
  Debugger(Processor* processor,
           std::vector<const InstructionSetSyntax*> syntax);
  ~Debugger() override;  // Detaches.

  // Modules. Adding a module with an id already used replaces it, and
  // removes any module whose segments it overlaps.
  absl::Status AddModule(int id, ModuleDef def);
  void RemoveModule(int id);
  std::optional<AddressInfo> FindAddress(int bank, uint16_t address) const;
  absl::StatusOr<std::vector<PhysicalAddress>> Resolve(const Location&) const;

  // Breakpoints, by number. One on a label or line no module has is pending.
  int AddBreakpoint(Location location, uint8_t cores = kAllCores);
  void RemoveBreakpoint(int number);
  std::vector<BreakpointInfo> GetBreakpoints() const;

  // Execution. These arm a stop, and the host runs the processor as it
  // always does; Execute returns early at the stop.
  void Break();            // Before the next instruction any core runs.
  void Step(int core);
  void StepOver(int core);
  void StepOut(int core);
  void Continue();         // Clears the stop, so the host runs on.
  const std::optional<Stop>& GetStop() const;

  // Disassembles `count` instructions from an address with a core's syntax.
  std::vector<std::string> Disassemble(int core, int bank, uint16_t address,
                                       int count) const;
};
```

- **The host runs the processor**, not the debugger. The debugger only says
  when to stop, through the observer and `T`, so it fits any host's loop (a
  game's, or the Ozzy's pacing) without taking it over.
- **Modules** are kept in memory order for lookup. The newest wins where
  segments overlap, and adding one drops any it overlaps, so a program loaded
  where another was doesn't leave a stale module behind.
- **Breakpoints** are kept as locations. Their addresses are recomputed when a
  module is added or removed, into a set of physical addresses by bank, which
  the observer checks.
- **Steps** set `T` on the core, and clear it at the stop. `over` and `out`
  keep `T` set and check the address and `SP` at each fetch, so they cost a
  check per instruction on that core until they stop.
- Reading registers and memory while stopped uses the processor's own
  accessors, through locks the stopped machine grants at once.
- A program `ProgramLoader` loaded is added with a helper that turns its
  `LoadedProgram` and map into a `ModuleDef`.

**Brittleness:** the debugger must not outlive its processor, as the observer
is a raw pointer, and only one may be attached. Both are `CHECK`ed in the
processor. Breakpoints belong to one debugger, so a host that keeps them
through power cycles (as the Ozzy does) re-adds them to each new one, from
`GetBreakpoints()`.

### The debug port (devices/debug_port)

A new device library, `devices/debug_port` (`oz3_devices_debug_port`), in tier
1, using `core`, as the other devices do. Its tests use `oz3_devices_testing`.

```
struct DebugPortModule {
  int id = 0;
  int drive = -1;
  std::string file_name;  // Unpacked, with its dot ("OZOS.SYS"), or empty.
  std::vector<DebugPortSegment> segments;  // Bank, address, size in words.
};

struct DebugPortRecord {
  enum class Kind { kLoaded, kUnloaded, kBreak };
  Kind kind;
  DebugPortModule module;  // For kLoaded; only its id for kUnloaded.
};

using DebugPortCallback = absl::AnyInvocable<void(const DebugPortRecord&)>;

class DebugPort final : public Device {
  // In the processor's context, as the power control's callback is.
  static GB_CONTEXT_CONSTRAINT(kConstraintDebugPortCallback, kInOptional,
                               DebugPortCallback);

  // The modules loaded and not unloaded, by id.
  const absl::btree_map<int, DebugPortModule>& GetModules() const;
};
```

- The callback is optional, so a host that doesn't debug needs nothing in its
  context. It is called from inside `Processor::Execute`, so it must not run or
  destroy the processor.
- It is a device of its own, not part of the debugger, so a host can use it
  without the debugger, and the debugger without it.

### The Ozzy (ozzy/machine)

- `Ozzy` creates a `DebugPort` on port 5, and its machine table entry.
- `Ozzy::Run` returns the cycles run when the processor stops early, and drops
  the time left over.
- `boot_rom.oza` and `loader.oza` write their records, each in a few words of
  their own memory, and wait for the port's status before starting the code.

### The app's debugger (ozzy/app)

- **`OzzyHost`** creates a `Debugger` with each Ozzy and destroys it with the
  Ozzy, before the processor. It keeps the breakpoints through power cycles,
  and puts the debug port's callback in its context (`kScoped`, as its power
  callback). In the callback, it turns a loaded record into a module, with its
  map from beside its file on the disk, read through the drive's disk while the
  Ozzy runs, or the default loader's, and an unloaded record into removing it.
  A break record calls `Debugger::Break()`. `RunResult` says whether the
  machine stopped.
- **Break mode** is a `gb::GameState` of `OzzyApp`, as the backlog item sketched:
  it adds and shows its views and registers its commands and hot keys from
  `OnEnter`, through `ViewRegistration` and `CommandRegistration`, and drops
  them at `OnExit`. While it is the state, the app doesn't run the Ozzy.
  `continue` and the steps arm the debugger and leave break mode, so the app runs
  the Ozzy until the next stop.
- **The views** (`CodeView`, `RegistersView`, and `MemoryView`) only read the
  debugger and the processor. Source files are read from the host's file system
  at the paths the map holds, once each, when first shown.
- `break`, `bp`, `bpdel`, `bps`, `modules`, and `module` are registered while
  the Ozzy is on; the others only in break mode.

### To confirm

- **CL1:** where in `CpuCore` the check goes so a stop adds no cycle, both
  before an ordinary fetch and before an interrupt handler's first (which goes
  from `kStartInterrupt` to `kFetchInstruction` without `StartInstruction`), and
  how resuming skips the check at the instruction it stopped before.
- **CL1:** what the other cores' registers show at a stop, as a core runs a
  whole instruction's microcode in one `Execute` and is ahead of the processor.
  Whether the views can say "partway through" from `CpuCore`'s state alone.
- **CL1:** whether `SetTrap` can take a lock on a stopped core at once, or a
  core that stopped while preventing its lock needs another way.
- **CL4:** which core a break reports, for a break the debug port asks for: the
  first core to reach a fetch, which may not be the core that wrote the record.
- **CL5:** how many cycles the device takes to read a record, and when it
  clears the status.
- **CL6:** that the default loader has room for its record and the code that
  writes it within its 224 words, and what changes in the boot ROM's and the
  loader's tests that count cycles.
- **CL7:** that a file can be read from a disk in a running drive, from the
  host, without disturbing the drive.
- **CL9:** whether the terminal's placements (`kMain`, `kAbove`, `kBelow`,
  `kFloating`) lay out three views beside the machine well enough, or
  `ozzy/term` needs a change too.

## CLs

CL1, CL2, and CL5 can start at once.

### CL1 [ ] core, manual: Stops

Depends on: nothing.

- `InstructionObserver`, `Processor::SetInstructionObserver`, `Execute`
  returning the cycles run, and `CpuCore::SetTrap`. The `T` flag stops the
  processor.
- `ProgramLoader`'s comment no longer names `ProgramDebugger`.
- Manual: the `T` flag, and stops, in Specifications.
- Unused, so no visible change but the `T` flag, which nothing sets yet.

**Verify**
- Standard checks (see CLAUDE.md).
- Unit tests: a stop before an ordinary instruction, an interrupt handler's
  first, and after a reset; `T` stopping before every instruction; resuming
  running cycle for cycle as a run with no stops (registers, memory, and each
  core's cycles compared, with several cores contending for a bank); an idle
  core never stopping; the cost with no observer and `T` clear.
- Performance: the processor benchmark, if there is one, or a long run of the
  default instruction set's tests, before and after, with no observer.

### CL2 [ ] program: Segment placements

Depends on: nothing.

- `LoadedProgram` gains each segment's bank and start address.

**Verify**
- Standard checks.
- Unit tests: placements for fixed and any-page segments, and several banks.

### CL3 [ ] debugger: Modules and addresses

Depends on: CL2.

- The new library: `Debugger`'s construction, modules (add, replace, overlap,
  remove), `FindAddress`, `Location` and `Resolve`, `Disassemble`, and the
  helper for `LoadedProgram`.
- CLAUDE.md: the library, its tier, and its dependencies.

**Verify**
- Standard checks.
- Unit tests: lookup with and without maps, overlapping modules, labels and
  lines resolved in several modules, ambiguous labels, disassembly with the
  default instruction set.

### CL4 [ ] debugger: Breakpoints and steps

Depends on: CL1, CL3.

- Breakpoints (set, pending, recomputed as modules change, per core), `Break`,
  `Step`, `StepOver`, `StepOut`, `Continue`, and `GetStop`.

**Verify**
- Standard checks.
- Unit tests, assembling small programs: a breakpoint by address, label, and
  line; a pending one set by a module added later; one on one core of two
  running the same code; stepping into an interrupt; `over` across a call, an
  interrupt, a jump, and a `PUSH`; `out` from a call; a break while every core
  waits; a run with breakpoints matching one without, cycle for cycle.

### CL5 [ ] devices/debug_port, manual: The debug port

Depends on: nothing.

- The device, its factory and settings, its records, its table, and its
  callback.
- Manual: `3.7-Debug-Port.md`, and the list in `3-Devices.md`.
- CLAUDE.md: the library, its tier, and its dependencies.

**Verify**
- Standard checks.
- Unit tests, with `DeviceProgramTest`: each kind of record, a record replaced,
  unloaded, and out of range, the status cleared once the record is read, the
  table, and no callback in the context.

### CL6 [ ] ozzy/machine, manual: The debug port in the Ozzy

Depends on: CL1, CL5.

- The Ozzy's debug port and its machine table entry, `Ozzy::Run` stopping
  early, and the boot ROM's and default loader's records.
- Manual: Ozzy Computer's wiring table, machine table, boot ROM, and default
  loader.

**Verify**
- Standard checks.
- Unit tests: the machine table; booting the default loader and an OS records
  modules 1 and 2 with their segments; `Run` stopping early and carrying on.

### CL7 [ ] ozzy/app: The app's debugger

Depends on: CL4, CL6.

- `OzzyHost`'s debugger, its modules from the debug port, maps from the disk
  and the default loader's, breakpoints kept through power cycles, and
  `RunResult`'s stop.
- CLAUDE.md: `ozzy/app`'s new dependencies.

**Verify**
- Standard checks.
- Unit tests: booting a disk with `OZOS.SYS` and `OZOS.MAP` gives the boot ROM,
  loader, and OS modules with maps; a breakpoint in the OS set before power on
  stops it, and again after a restart; a program without a map.

### CL8 [ ] ozzy/app, manual: Break mode and commands

Depends on: CL7.

- Break mode as a `GameState`, the commands and hot keys, and the status's
  stop. Without the views yet, a stop shows where it is in the log.
- Manual: a Debugging section in Ozzy Computer.

**Verify**
- Standard checks.
- Unit tests, with the fake frontend: each command and hot key, break mode
  entered and left, the panel opened and closed with it, keys not reaching the
  Ozzy while stopped.
- By hand: debugging the boot ROM and the default loader in `ozzyterm` (left
  for the user, and said so in the PR).

### CL9 [ ] ozzy/app, manual: The debugger's views

Depends on: CL8.

- `CodeView`, `RegistersView`, and `MemoryView`, shown in break mode.
- `ozzy/term`, if its placements need it (see To confirm).
- Manual: the views, in the Debugging section.

**Verify**
- Standard checks.
- Unit tests, with `view_testing.h`: each view's text at a stop, with source,
  without a map, with several cores, and with memory across a module's end.
- By hand: stepping through the boot ROM and the loader in `ozzyterm` (left for
  the user).
