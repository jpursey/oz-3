# Debugger

A debugger for OZ-3 programs: a library any host embeds, and the Ozzy's break
mode built on it, so the boot ROM, a disk's loader, the operating system, and
the programs it runs can be stepped through at the source level. Several of
them at once, too: the OS on one core and a program on another. It is wanted
before the *Ozzy OS*, to write it with.

The debugger stops the whole machine (all-stop): a breakpoint, a step, or a
break the host asks for stops every core and device at once, and nothing runs
until the host runs the processor again. A stop costs no cycles, so a program
runs the same, cycle for cycle, whether or not a debugger is attached and
however often it stops (unless it reads the trap flag, which is how the
debugger watches a core).

The library knows nothing of how code got into memory. It holds **modules**: a
name, where each of a program's segments is (a bank and an address), the cores
it is meant to run on, and the program's map, if the host has one. Source
lookup, labels, and breakpoints on lines or labels all go through the modules,
so code loaded by `ProgramLoader`, by the host, or by OZ-3 code (the boot ROM
loading the loader, the loader loading the OS, the OS loading programs) is all
the same to it. The host adds and removes modules, and gives each its map. The
library has functions to find a map and source files, which a host may use,
but never looks for one itself.

Code that loads other code in OZ-3 can tell the host what it loaded through a
new device, the **debug port**, which keeps a table of what it was told, and
tells the host. The device knows nothing of the debugger: the host ties the
two together. The debugger works without it, given modules by the host, and
the device works without a debugger, as it only records what it is told.

In the Ozzy, the boot ROM is a module from power on, the boot ROM tells the
debug port about the loader, and the default loader tells it about the OS. The
app finds each module's map beside its program on the disk (`OZOS.OZ3M` beside
`OZOS.SYS`), in folders the config names, or where the user says. A stop puts
the app in **break mode**, with views of the code, the registers, and memory,
and commands in the panel to step, continue, and set breakpoints.

Map and listing files on the host take the extensions `.oz3m` and `.oz3l`, in
place of `.oz3map` and `.oz3lst`, so a map keeps its name on a disk, whose
extensions are at most four characters.

## Behavior

### Stops (core, manual)

The core knows only its trap flag (`T`). A core with `T` set **traps** just
before it fetches each instruction: it asks the processor's **trap handler**,
if the host gave it one, whether to stop, and **stops** the machine if the
handler says so, or if there is no handler. The handler is told the core and
the physical bank and address it is about to fetch from (`BC + IP` in its
`CODE` bank).

Breakpoints, steps, and breaks are the debugger's alone. It sets `T` on each
core it needs to watch: one that a breakpoint applies to, one being stepped,
or every core for a break. Its handler decides, at each trap, whether this is
somewhere to stop, and lets the core run on if not. A core without `T` costs
nothing more than the test of the flag, so a breakpoint costs a call per
instruction only on the cores it applies to.

The first instruction of an interrupt handler counts, so a step can stop in a
handler. An idle or waiting core fetches nothing, so it traps only once it runs
again.

A program can read `T`, so it can see that its core is being watched, as the
specification already intends (the debugger sets `T` "to step through code and
handle breakpoints"). That is the one way a debugger is visible to a program:
one that doesn't read `T` runs the same with or without it.

`Processor::Execute(cycles)` finishes the cycle a stop came in and returns the
cycles it ran, which are fewer than asked for. Running it again carries on from
there, exactly as if it had never stopped. The only thing a stop adds is which
cores stopped in that cycle:
- A **stopped core** is at its fetch, where it trapped and stopped. Several
  may stop in the same cycle (a breakpoint on one and a step on another),
  though nothing makes that more or less likely than any two cores reaching a
  fetch at once.
- Every other core is wherever its state machine is, as at the end of any
  `Execute`: waiting, idle, or partway through an instruction. Each core runs
  as many cycles at a time as nothing else can see or change, so each may be
  at a different cycle of its own (see To confirm), and the views say where.

The manual's `T` flag changes from "the core automatically halts after each
instruction" to "the core traps before each instruction it runs: it stops
the processor, unless the host's trap handler lets it run on", with a short section in [Specifications](../manual/2-Specifications.md)
on what a stop is. A program can still read `T`, and still can't change it.

### Map and listing files (cli/asm, manual)

`oz3asm -m` writes the map as `<name>.oz3m`, and `-l` the listing as
`<name>.oz3l`. A map then fits a disk's name as it is, so
`oz3dsk system.ozd put ozos.oz3m` puts `OZOS.OZ3M` beside the OS, with no name
given. Nothing reads the old extensions.

### The debug port (devices/debug_port, manual)

A device on one port, which a program writes records to, each telling it about
code in memory:

| Kind | Record                                                                                       |
| ---- | -------------------------------------------------------------------------------------------- |
| 1    | **Loaded:** a module id (1 to FFFFh), a drive (0 to 3, or FFFFh for none), a name (8 words), the cores it runs on (bit `n` for core `n`, or 0 if it doesn't say), a segment count `n` (1 to 256), and then `n` segments, each its bank, address, and size in words (0 for 64 Kiw) |
| 2    | **Unloaded:** a module id                                                                    |
| 3    | **Break:** the core to stop (0 to 7)                                                         |

The name is shaped as a file name, packed as a directory entry packs one (a
name of up to 12 characters and an extension of up to 4), but may hold any
printable ASCII (20h to 7Eh), not only what a disk's names allow. So a program
loaded from a file is named by its file (`OZOS.SYS`), and code that isn't a
file can have a name no file has (`<LOADER>`).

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
the table once it attaches a debugger. A break asks the host to stop the core
it names, at its next instruction, which for the core that wrote it is soon
after the write. With no debugger, the host ignores it.

A program picks its own ids. In the Ozzy, the boot ROM announces the loader as
module 1 and the default loader announces the OS as module 2, so the OS uses
ids from 3.

The device has its own page in the manual, `3.7-Debug-Port.md`.

### The Ozzy (ozzy/machine, manual)

- **Wiring.** Every Ozzy has a debug port, as it has a power control, on port
  5, with no interrupt or memory. It is device type 7 in the machine table,
  after the power control.
- **The boot ROM** announces the loader as module 1 before starting it: named
  `<LOADER>`, from drive `A:` (0), on core 0, with one segment, 224 words at
  1000h of bank 0.
- **The default loader** announces the OS as module 2 before starting it: named
  by its file (`OZOS.SYS`), from the boot drive, on core 0, with one segment,
  its contents and stack where it put them.
- **`Ozzy::Run`** returns early when the machine stops, dropping the time it
  didn't run, so the Ozzy doesn't run that time later to catch up.
- **The config file** gains a `debug` map, with `maps`: a list of folders and
  map files to look in for modules' maps, with paths as an image's are.

```
debug: { maps: ["build", "tools/ozos.oz3m"] }
```

### Debugging in the Ozzy app (ozzy/app, manual)

The debugger is always attached while the Ozzy is on, so there is nothing to
turn on.

**Modules.** At power on, the boot ROM is a module, named `<BOOTROM>`, on core
0, with its map. Each module the debug port announces is added with its map,
the first found of:
1. The map the `module map` command gave for its name.
2. Beside it on its drive's disk: its name with the extension `OZ3M`.
3. In the config's `maps`: a map file of that name, or one in a folder, with
   the extension `.oz3m` (`ozos.oz3m` for `OZOS.SYS`), in any case.
4. For `<LOADER>`, the default loader's map, if the words at its address are
   the default loader's. A disk with its own loader needs a map from one of
   the above.

A module with no map shows its addresses as its name and an offset, with no
source. The app adds each module from inside the debug port's callback, so
breakpoints in it are set before the code it announces runs. Source files are
read at the paths their map holds, or, where one doesn't read, found by name
in the folders of the config's `maps`.

**Locations**, in commands, are absolute or relative to a module:
- **Absolute:** an address, `<bank>:<address>` in hexadecimal (`0:1200`).
- **Relative:** a label, `<label>` or `<label>+<n>` (`MAIN@LOOP+2`); an offset
  in a module's first segment, `<module>+<n>` (`OZOS.SYS+1A0`); or a source
  line, `"<file>":<line>`, matched against the end of each module's source file
  paths (`"loader.oza":42`). A label or line may name its module,
  `<module>/<label>`, where more than one module has it.

**Breakpoints** are kept as they were written, never as where they resolved
to. Each is resolved again, against the module's current map, whenever a
module of its name is added, replaced, or given a new map, so it follows a
program through being unloaded, reassembled, and loaded again, at any address
and with any id:
- A **label** follows the label, wherever the new build puts it.
- A **source line** follows the line: the first statement at or after it in
  that file. If the file has no statement there any more, the breakpoint is
  pending until a build that has one.
- An **offset in a module** stays at that offset, whatever is there now.
- An **absolute** one stays at its address.

One on a label, line, or module that isn't loaded is pending, and is set when
one that has it is added. `bp list` shows each as written, and where it
resolved, if it did. They are kept through restarts and power cycles, so one
set in the OS stops it on every boot. A relative breakpoint stops only the
cores its module runs on, an absolute one any core, and either can be given a
core of its own, or all.

**Break mode.** A stop opens the panel in break mode. The machine stays where it
stopped, and its view shows what it last drew. The status says why it stopped,
for each core that did (`Stopped: core 0 at breakpoint 2, core 2 stepped`), and
the first of them becomes the current core. Three views are added:
- **Code:** the current core's code around its `IP`, as source where its module
  has a map and the source file reads, and otherwise disassembled with the
  core's instruction set, with the next instruction and breakpoints marked.
- **Registers:** the current core's registers, flags, and state, and a line for
  each other core: its state, where it is, and whether it is partway through an
  instruction.
- **Memory:** words from a location, in hexadecimal, with labels where a
  module has one.

Continuing closes break mode, and the panel with it, if break mode opened it.

Commands that do several things for one part of the debugger are one command,
with the thing to do as its first argument (`bp set`, `bp list`), so the
debugger's commands stay grouped as more come.

| Command                                  | Hot key    | What                                                                       |
| ---------------------------------------- | ---------- | -------------------------------------------------------------------------- |
| `break`                                  | Ctrl+Alt+B | Stops the machine before the next instruction any core runs                |
| `continue`                               | F5         | Runs the machine from where it stopped                                     |
| `step`                                   | F11        | Runs the current core's next instruction                                   |
| `over`                                   | F10        | Steps over calls and interrupts (see below)                                |
| `out`                                    | Shift+F11  | Runs until the current function returns (see below)                        |
| `core <n>`                               |            | Makes core `n` the current core, which the views show and steps run        |
| `bp set <location> [core <n> \| all]`    |            | Sets a breakpoint, on its module's cores, one core, or all                 |
| `bp clear <n> \| all`                    |            | Clears a breakpoint, by its number, or all of them                         |
| `bp list`                                |            | Lists the breakpoints, and whether each is set or pending                  |
| `mem <location>`                         |            | Shows memory from a location in the memory view                           |
| `module list`                            |            | Lists the modules: their ids, names, cores, segments, and maps             |
| `module map <name> "<map>"`              |            | Gives the module of that name a map from the host, now and when it loads   |

The hot keys other than Ctrl+Alt+B work only in break mode. Ctrl+Alt+B works
whenever the Ozzy is on, as Ctrl+Alt+P does.

A stop ends every step in progress, so a breakpoint on core 0 that stops the
machine while core 2 is stepped over a call leaves core 2 where it got to, to
be stepped again.

`over` and `out` don't know which instructions call or return, as instruction
sets differ, so they go by what each instruction does to the stack:
- `over` stops at the first instruction the core fetches whose address is the
  one after the current instruction, or whose `SP` is at or above where it
  started. A call pushes its return address, so the code it calls, and anything
  an interrupt runs, is below where it started, and is run through until it
  returns. The `SP` test is what stops a jump at its target, and a return in
  its caller. A recursive call that reaches the same address deeper in the
  stack stops there too.
- `out` stops after the first instruction that returns past where it started:
  one that leaves `SP` above where it started, and `IP` equal to the word just
  below the new `SP`, which it popped. So `FEND`, which raises `SP` by popping
  `FP` rather than `IP`, doesn't stop it, and it stops in the caller after
  `RET`, `RET.A`, or `IRT`, however the function used its stack.

## Design

### Names

- **Stop**: the machine stopping for the debugger. It is not `HALT`, which a
  core runs to go idle, nor a power off. **Break** is a stop the host or a
  program asks for, and **break mode** the app's state while stopped.
- **Trap** and **`TrapHandler`** (core): what a core with `T` does before each
  fetch, and what it asks, after the flag they belong to. Not *interrupt*,
  which a trap isn't, nor *break*, which is the debugger's.
- **Module**: a program in memory, as debuggers name it. Not *image*, which is
  a disk image throughout the app, nor *program*, which is `Program` and
  `LoadedProgram`.
- **Debug port** (`DebugPort`, device type `"debug_port"`): the device. Its
  name says it is a port and what it is for. *Monitor* is a ROM monitor
  program, and *probe* is jargon.
- **`Debugger`**: the library's class. `ProgramLoader`'s comment calls its user
  `ProgramDebugger`, which doesn't exist, and changes.
- **Absolute** and **relative** locations, and **breakpoint**, **pending**,
  **step**, **over**, **out**, and **continue**, as debuggers name them.
- **`.oz3m`** and **`.oz3l`**: the map and listing extensions.

### Stops (core)

```
// oz3/core/trap_handler.h
class TrapHandler {
 public:
  virtual ~TrapHandler() = default;

  // Called when `core`, whose T flag is set, traps before it fetches the
  // instruction at `address` in physical memory bank `bank`. Returns true to
  // stop the processor there, or false to let the core run on.
  virtual bool ShouldStop(int core, int bank, uint16_t address) = 0;
};

class Processor {
  // Sets the handler cores with T ask at each trap, or none with null, in which
  // case a trap always stops. There is at most one, which must outlive its use
  // here.
  void SetTrapHandler(TrapHandler* handler);

  // Runs at most `cycles` cycles, as now, and returns the cycles it ran: fewer
  // if a core stopped the processor, in which case the cycle the stop came in is
  // finished first.
  Cycles Execute(Cycles cycles);

  // Returns the cores that stopped the last Execute, a bit for each, or 0 if
  // it ran every cycle it was given.
  uint8_t GetStoppedCores() const;
};

class CpuCore {
  // Sets or clears the trap flag (T), which a program can read but not change.
  void SetTrap(const Lock& lock, bool trap);
};
```

- A core tests `T` before each fetch, and nothing else. With `T` set, it calls
  the handler, a virtual call per instruction on that core, or stops if there
  is none. The core has no notion of a breakpoint.
- The check is where it adds no cycle, and resuming fetches the instruction
  without asking again, so a stop is invisible to the program. Tests run the
  same program with and without stops, and compare every register, the cycle
  counts, and memory.
- Every core runs through the cycle a stop comes in, so each that stops in it
  is recorded, whatever its index.
- Only the `Debugger` sets a handler, so there is only ever one. It sets it
  when constructed and clears it when destroyed (see Brittleness in Debugger).

### Segment placements (program)

`ProgramLoader::LoadedProgram` gains each segment's physical bank and start
address, in the program's segment order, so a host using `ProgramLoader` can
add it as a module. Nothing else changes.

### Map and listing extensions (cli/asm)

`oz3asm` writes `.oz3m` and `.oz3l`. The manual's Program Source and README
pages, `program_map_file.h`'s comment, and the design docs that name the old
extensions change with it.

### Debugger (debugger)

A new library, `debugger` (`oz3_debugger`), in tier 2: it uses `core`,
`program` (`ProgramMap` and `LoadedProgram`), and `syntax` (to disassemble).

The library has two parts, kept apart:
- **Actions:** `Debugger`'s functions, which take and return structured values
  (a `Location`, a breakpoint's number, a `Stop`) and have no syntax. A host
  can drive them from anything: commands, menus, or a test.
- **Text:** functions any host's commands and views can share, which turn
  values to text and back: `ParseLocation` and `FormatLocation` (in the
  syntax above), `FormatAddress` (`OZOS.SYS/MAIN@LOOP+2`, or `0:1234` outside
  every module), and `FormatStop`. Commands themselves, with their names,
  grammar, help, and hot keys, are the host's: in the Ozzy, `ozzy/app`'s.

```
struct ModuleSegment {
  int bank = 0;
  uint16_t address = 0;
  int size = 0;  // In words, up to 64 Kiw.
};

struct ModuleDef {
  std::string name;
  uint8_t cores = kAllCores;               // The cores it runs on.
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

// An absolute address, or a location relative to a module (by name, or any
// module): a label and offset, an offset in its first segment, or a source
// line.
struct Location { ... };

struct CoreStop {
  enum class Reason { kBreakpoint, kStep, kBreak };
  int core = 0;
  Reason reason;
  int breakpoint = 0;  // For kBreakpoint.
};

struct Stop {
  std::vector<CoreStop> cores;  // Each core that stopped, by index.
};

class Debugger final : public TrapHandler {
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

  // Breakpoints, by number. One on a location no module has is pending.
  // Without `cores`, a relative one stops its module's cores, and an absolute
  // one every core.
  int AddBreakpoint(Location location, std::optional<uint8_t> cores = {});
  void RemoveBreakpoint(int number);
  std::vector<BreakpointInfo> GetBreakpoints() const;

  // Execution. These arm a stop, and the host runs the processor as it
  // always does; Execute returns early at the stop.
  void Break();            // Before the next instruction any core runs.
  void Break(int core);    // Before `core`'s next instruction.
  void Step(int core);
  void StepOver(int core);
  void StepOut(int core);
  void Continue();         // Clears the stop, so the host runs on.
  const std::optional<Stop>& GetStop() const;

  // Disassembles `count` instructions from an address with a core's syntax.
  std::vector<std::string> Disassemble(int core, int bank, uint16_t address,
                                       int count) const;
};

// Finding a module's files, for a host that wants to.
absl::StatusOr<ProgramMap> FindMap(gb::FileSystem& file_system,
                                   absl::Span<const std::string> places,
                                   std::string_view module_name);
class SourceFiles { ... };  // Reads and keeps a map's source files, at their
                            // paths or found by name in folders.
```

- **The host runs the processor**, not the debugger. The debugger only says
  when to stop, through `T` and its trap handler, so it fits any host's loop (a
  game's, or the Ozzy's pacing) without taking it over.
- **Modules** are kept in memory order for lookup. The newest wins where
  segments overlap, and adding one drops any it overlaps, so a program loaded
  where another was doesn't leave a stale module behind.
- **Breakpoints** are kept as the `Location` they were set with, never as an
  offset in a segment. A relative one matches modules by name, so it follows a
  module reloaded with a new id or at a new address.
- **What the handler checks** is only absolute: whenever a breakpoint or a
  module changes, every breakpoint is resolved again into physical addresses,
  collapsed into a table for each core of the banks and addresses it stops at
  (a bit for each word of a bank, 8 KiB, made only for banks the core has a
  breakpoint in). So a trap costs one lookup, however the breakpoints were
  written. The debugger keeps `T` set on each core whose table isn't empty,
  and clears it on the others, so only the cores that can stop are asked.
- **Stops** are gathered through the cycle: the handler records why each core
  it stops stopped, and the processor's stopped cores say which did. A stop
  ends every step and break, and leaves `T` only on cores with breakpoints.
- **Steps** set `T` on the core until the stop. `over` and `out` let the core
  run on at each trap until they reach where they stop, so they cost a call
  per instruction on that core. `out` keeps the core's `SP` and `IP` at each
  fetch, to tell at the next whether the instruction between returned.
- **Breaks** from the debug port name a core, so `Break(core)` stops that
  core's next instruction, as a step does.
- Reading registers and memory while stopped uses the processor's own
  accessors, through locks the stopped machine grants at once.
- A program `ProgramLoader` loaded is added with a function that turns its
  `LoadedProgram` and map into a `ModuleDef`.
- **`FindMap`** looks in each place in order: a map file whose name is the
  module's with the extension `.oz3m`, or a folder holding one, in any case.
  **`SourceFiles`** reads each source file once, when first asked for its
  lines, and again once a module is given a new map, as a rebuild may have
  changed it. Neither is used by `Debugger` itself.

**Brittleness:** the debugger must not outlive its processor, as the handler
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
  std::string name;  // Unpacked, with its dot ("OZOS.SYS"), if it has an
                     // extension.
  uint8_t cores = 0;  // 0 if it doesn't say.
  std::vector<DebugPortSegment> segments;  // Bank, address, size in words.
};

struct DebugPortRecord {
  enum class Kind { kLoaded, kUnloaded, kBreak };
  Kind kind;
  DebugPortModule module;  // For kLoaded; only its id for kUnloaded.
  int core = 0;            // For kBreak.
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
- `OzzySettings` reads the config's `debug` map, and keeps its `maps` as paths,
  resolved as an image's are. The machine doesn't use them.

### The app's debugger (ozzy/app)

- **`OzzyHost`** creates a `Debugger` with each Ozzy and destroys it with the
  Ozzy, before the processor. It keeps the breakpoints, and the maps
  `module map` gave, through power cycles, and puts the debug port's callback
  in its context (`kScoped`, as its power callback). In the callback, it turns
  a loaded record into a module, finding its map as above (reading the disk
  through the drive's disk while the Ozzy runs, and the config's `maps` with
  `FindMap`), and an unloaded record into removing it. A break record calls
  `Debugger::Break(core)`. `RunResult` says whether the machine stopped.
- **Break mode** is a `gb::GameState` of `OzzyApp`: it adds and shows its views
  and registers its commands and hot keys from `OnEnter`, through
  `ViewRegistration` and `CommandRegistration`, and drops them at `OnExit`.
  While it is the state, the app doesn't run the Ozzy. `continue` and the steps
  arm the debugger and leave break mode, so the app runs the Ozzy until the next
  stop.
- **Commands** turn their arguments into the debugger's actions, with the
  library's text functions for locations and what they print. A command with
  sub-commands (`bp`, `module`) is one registered command, whose grammar is a
  group of alternatives, each starting with its sub-command's name, so the
  `CommandRegistry` needs no change for them. Its usage and help list each
  sub-command.
- **The registry's lexer** gains the symbols a location uses (`@`, `#`, `+`,
  `/`, and the rest of the usual punctuation), where it has only `:` now. A
  symbol used where a command doesn't expect it is then a parse error rather
  than a lexer error, which says as much. Identifiers are still read in lower
  case, so labels and module names are matched in any case.
- **The views** (`CodeView`, `RegistersView`, and `MemoryView`) only read the
  debugger and the processor, and source lines through `SourceFiles`.
- `break`, `bp`, `module`, and `mem` are registered while the Ozzy is on; the
  others only in break mode.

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
- **CL4:** what paths a map holds for its source files (as given to the
  assembler, or resolved), and so where `SourceFiles` looks first.
- **CL5:** that `out`'s test (`SP` above where it started, and `IP` the word
  just popped) holds for the default instruction set's `RET`, `RET.A`, `RETC`,
  and `IRT`, and isn't met by `FEND`, `POP`, or `MVQ` to `SP`.
- **CL6:** how many cycles the device takes to read a record, and when it
  clears the status.
- **CL7:** that the default loader has room for its record and the code that
  writes it within its 224 words, and what changes in the boot ROM's and the
  loader's tests that count cycles.
- **CL8:** that a file can be read from a disk in a running drive, from the
  host, without disturbing the drive.
- **CL10:** whether the terminal's placements (`kMain`, `kAbove`, `kBelow`,
  `kFloating`) lay out three views beside the machine well enough, or
  `ozzy/term` needs a change too.

## CLs

CL1, CL2, CL3, and CL6 can start at once.

### CL1 [ ] core, manual: Stops

Depends on: nothing.

- `TrapHandler`, `Processor::SetTrapHandler`, `Execute` returning the cycles
  run, `GetStoppedCores`, and `CpuCore::SetTrap`. A core with `T` traps before
  each instruction, and stops the processor unless the handler lets it run
  on.
- `ProgramLoader`'s comment no longer names `ProgramDebugger`.
- Manual: the `T` flag, and stops, in Specifications.
- Unused, so no visible change but the `T` flag, which nothing sets yet.

**Verify**
- Standard checks (see CLAUDE.md).
- Unit tests: a trap before an ordinary instruction, an interrupt handler's
  first, and after a reset; `T` stopping before every instruction without a
  handler; a handler stopping at one address and letting the core run on at
  the others, cycle for cycle as a run without `T`; two cores
  stopping in the same cycle, and the stopped cores reported; resuming running
  cycle for cycle as a run with no stops (registers, memory, and each core's
  cycles compared, with several cores contending for a bank); an idle core
  never stopping.
- Performance: a long run of the default instruction set's tests, before and
  after, with no core's `T` set.

### CL2 [ ] program: Segment placements

Depends on: nothing.

- `LoadedProgram` gains each segment's bank and start address.

**Verify**
- Standard checks.
- Unit tests: placements for fixed and any-page segments, and several banks.

### CL3 [ ] cli/asm, manual: Map and listing extensions

Depends on: nothing.

- `oz3asm` writes `.oz3m` and `.oz3l`, and the manual, docs, and comments that
  name the old extensions change.

**Verify**
- Standard checks.
- Unit tests: `oz3asm`'s tests with the new extensions.

### CL4 [ ] debugger: Modules, locations, and files

Depends on: CL2.

- The new library: `Debugger`'s construction, modules (add, replace, overlap,
  remove), `FindAddress`, `Location`, `Resolve`, the text functions,
  `Disassemble`, the function for a `LoadedProgram`, `FindMap`, and
  `SourceFiles`.
- CLAUDE.md: the library, its tier, and its dependencies.

**Verify**
- Standard checks.
- Unit tests: lookup with and without maps, overlapping modules, absolute and
  relative locations resolved in several modules, ambiguous labels, locations
  parsed and formatted, disassembly with the default instruction set, and
  maps and sources found in a memory file system by file and by folder.

### CL5 [ ] debugger: Breakpoints and steps

Depends on: CL1, CL4.

- Breakpoints (set, pending, recomputed as modules change, on a module's cores
  or given ones), `Break`, `Step`, `StepOver`, `StepOut`, `Continue`, and
  `GetStop`.

**Verify**
- Standard checks.
- Unit tests, assembling small programs: a breakpoint by address, label,
  offset, and line; a pending one set by a module added later; a relative one
  following its module reloaded elsewhere; label and line breakpoints
  following a module reassembled with code added before them, and a line left
  with no statement going pending; one stopping only its module's
  cores, of two running the same code; two cores stopping at once; stepping
  into an interrupt; `over` across a call, an interrupt, a jump, a `RET`, and a
  `PUSH`; `out` from a call with and without `FBGN` and `FEND`, and from one
  that returns with `RET.A`; a step ended by another core's breakpoint; a break
  for one core while every core waits; a run with breakpoints matching one
  without, cycle for cycle.

### CL6 [ ] devices/debug_port, manual: The debug port

Depends on: nothing.

- The device, its factory and settings, its records, its table, and its
  callback.
- Manual: `3.7-Debug-Port.md`, and the list in `3-Devices.md`.
- CLAUDE.md: the library, its tier, and its dependencies.

**Verify**
- Standard checks.
- Unit tests, with `DeviceProgramTest`: each kind of record, a name with
  characters a disk doesn't allow, a record replaced, unloaded, and out of
  range, the status cleared once the record is read, the table, and no
  callback in the context.

### CL7 [ ] ozzy/machine, manual: The debug port in the Ozzy

Depends on: CL1, CL6.

- The Ozzy's debug port and its machine table entry, `Ozzy::Run` stopping
  early, the boot ROM's and default loader's records, and the config's `debug`
  map.
- Manual: Ozzy Computer's config file, wiring table, machine table, boot ROM,
  and default loader.

**Verify**
- Standard checks.
- Unit tests: the machine table; the `debug` map read, with its errors;
  booting the default loader and an OS records modules 1 and 2 with their
  names, cores, and segments; `Run` stopping early and carrying on.

### CL8 [ ] ozzy/app: The app's debugger

Depends on: CL5, CL7.

- `OzzyHost`'s debugger, its modules from the debug port with their maps,
  breakpoints and `module map`'s maps kept through power cycles, and
  `RunResult`'s stop.
- CLAUDE.md: `ozzy/app`'s new dependencies.

**Verify**
- Standard checks.
- Unit tests: booting a disk with `OZOS.SYS` and `OZOS.OZ3M` gives the boot
  ROM, loader, and OS modules with maps; a map found in the config's `maps`
  instead; a disk with its own loader, which gets no map; a breakpoint in the
  OS set before power on stops it, and again after a restart; a program
  without a map.

### CL9 [ ] ozzy/app, manual: Break mode and commands

Depends on: CL8.

- Break mode as a `GameState`, the commands and hot keys, and the status's
  stop. Without the views yet, a stop shows where it is in the log.
- The `CommandRegistry`'s lexer gains the symbols locations use.
- Manual: a Debugging section in Ozzy Computer.

**Verify**
- Standard checks.
- Unit tests, with the fake frontend: each command, sub-command, and hot key,
  break mode entered and left, the panel opened and closed with it, keys not
  reaching the Ozzy while stopped.
- By hand: debugging the boot ROM and the default loader in `ozzyterm` (left
  for the user, and said so in the PR).

### CL10 [ ] ozzy/app, manual: The debugger's views

Depends on: CL9.

- `CodeView`, `RegistersView`, and `MemoryView`, shown in break mode.
- `ozzy/term`, if its placements need it (see To confirm).
- Manual: the views, in the Debugging section.

**Verify**
- Standard checks.
- Unit tests, with `view_testing.h`: each view's text at a stop, with source,
  without a map, with several cores, and with memory across a module's end.
- By hand: stepping through the boot ROM and the loader in `ozzyterm` (left for
  the user).
