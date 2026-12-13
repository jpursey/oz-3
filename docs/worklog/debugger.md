# Debugger

A debugger for OZ-3 programs: a library any host embeds, and the Ozzy's break
mode built on it, so the boot ROM, a disk's loader, the operating system, and
the programs it runs can be stepped through at the source level. Several of
them at once, too: the OS on one core and a program on another. It was wanted
before the *Ozzy OS*, to write it with.

The debugger stops the whole machine (all-stop): a breakpoint, a step, or a
break the host or a program asks for stops every core and device at once, and
nothing runs until the host runs the processor again. A stop costs no cycles,
so a program runs the same, cycle for cycle, whether or not a debugger is
attached and however often it stops, and can't tell that it is being debugged.

The library knows nothing of how code got into memory. It holds **modules**: a
name, where each of a program's segments is (a bank and an address), the cores
it is meant to run on, and the program's map, if the host has one. Source
lookup, labels, and breakpoints on lines or labels all go through the modules,
so code loaded by `ProgramLoader`, by the host, or by OZ-3 code (the boot ROM
loading the loader, the loader loading the OS, the OS loading programs) is all
the same to it. The host adds and removes modules, and gives each its map. The
library has functions to find a map and source files, which a host may use,
but never looks for one itself.

Code that loads other code in OZ-3 tells the host what it loaded through a
device, the **debug port**, which keeps a table of what it was told, and tells
the host. A program can ask it to stop a core, too. The device knows nothing
of the debugger: the host ties the two together. The debugger works without
it, given modules by the host, and the device works without a debugger, as it
only records what it is told.

In the Ozzy, the boot ROM is a module from power on, the boot ROM tells the
debug port about the loader, and the default loader tells it about the OS. The
app gives each module the map the user named for it, or the one beside its
program on the disk (`OZOS.OZ3M` beside `OZOS.SYS`), or one in the places the
config names, and holds the boot ROM's and the default loader's maps and
source itself. A stop puts the app in **break mode**, with commands in the
panel to step, continue, and set breakpoints, and the **debugger**, a group of
views of the modules, the code, the registers, and memory. The panel lays its
views out in areas around the machine, as an editor does, with tabs and
splits, to make room for them.

Map and listing files on the host take the extensions `.oz3m` and `.oz3l`, in
place of `.oz3map` and `.oz3lst`, so a map keeps its name on a disk, whose
extensions are at most four characters.

The manual is the specification of what all of this does (see Behavior). This
summary covers how it is built, and the decisions behind it. It was built in
38 CLs, and some twenty follow-ups as it was tried out (jpursey/oz-3 #124 to
#192).

## Behavior

The manual's pages say what each part does:
- **Stops:** [Specifications](../manual/2-Specifications.md#stops).
- **Map and listing files:**
  [Program Source](../manual/2.5-Program-Source.md#oz3asm).
- **The debug port:** [Debug Port](../manual/3.7-Debug-Port.md): its records,
  how a program writes one, and when the host has it.
- **The Ozzy:** [Ozzy Computer](../manual/4-Ozzy-Computer.md): the config's
  [`debug` maps](../manual/4-Ozzy-Computer.md#debug), and
  [the modules](../manual/4-Ozzy-Computer.md#the-debug-ports-modules) the boot
  ROM and the default loader announce.
- **The panel:** [The panel](../manual/4-Ozzy-Computer.md#the-panel): its
  areas, tabs, and frames, each view's keys, the order of F6, where each key
  goes, and the commands `view`, `focus`, `area`, and `layout`.
- **Debugging:** [Debugging](../manual/4-Ozzy-Computer.md#debugging): break
  mode, the debugger and each of its views with their keys, the current core,
  the commands (`break`, `continue`, `step`, `over`, `out`, `core`, `debug`,
  `bp`, `module`, `mem`, and `code`), how a location is written, and how a
  breakpoint follows its module.

In short, for a reader of the code:
- **Always on.** `ozzyterm` debugs the Ozzy whenever it is on. Ctrl+Alt+B, a
  breakpoint, or a program's break record stops it, which opens the panel and
  the debugger, and shows the code view where the current core stopped.
  `continue` (F5), `step` (Ctrl+F11), `over` (F10), and `out` (Shift+F11) run
  it on, and exist only while it is stopped.
- **Breakpoints** are kept as they were written (`"OZOS.SYS"[MAIN@LOOP+2]`,
  `["loader.oza":42]`, or `0:1200`), and found again whenever a module loads
  or gets a map, so they follow a program that is rebuilt and loaded
  elsewhere, and last through restarts and power cycles.
- **The views** each have a key that focuses them and one that shows or hides
  them (Ctrl and Ctrl+Alt with U, D, R, and E, and with L for the log). The
  registers and memory views keep what they showed at the last stop, faint,
  while the Ozzy runs, and the Ozzy's own view shows its screen as it is at
  each stop, so a step shows what it wrote.

## Design

### Names

- **Stop**: the machine stopping for the debugger. It is not `HALT`, which a
  core runs to go idle, nor a power off. **Break** is a stop the host or a
  program asks for, and **break mode** the app's state while stopped.
- **Trap** and **`TrapHandler`** (core): what a core whose trap is set does
  before each fetch, and what it asks. Not *interrupt*, which a trap isn't,
  nor *break*, which is the debugger's.
- **Module**: a program in memory, as debuggers name it. Not *image*, which is
  a disk image throughout the app, nor *program*, which is `Program` and
  `LoadedProgram`.
- **The `Debug` prefix** on the debugger library's types (`DebugModule`,
  `DebugLocation`, `DebugAddressInfo`, ...): *module*, *location*, and
  *address* alone are too general, and `ProgramMap` already has a `Location`.
- **Area** (`ViewArea`): a part of the panel's layout: the **header**,
  **footer**, **main**, **left**, **right**, and **bottom**, with **tabs**
  and **splits**, as editors name them.
- **The debugger**, in the app, is the group of views `debug` opens
  (`DebuggerViews`). **`DebugTarget`** is what they show: the Ozzy as off,
  running, or stopped, and the **current core**, which the steps run.

### Stops (core)

- **`TrapHandler`** (`trap_handler.h`) is what a host gives a processor
  (`Processor::SetTrapHandler`, one at most) to decide stops: `ShouldStop` for
  each core that traps, with the physical bank and address it is about to
  fetch from, then `OnStopped` as `Execute` returns from a stop, with the
  cores that stopped, and `OnResumed` when the next `Execute` runs on. With no
  handler, every trap stops.
- **`Processor::SetTrap`** sets or clears the trap on any cores, with no lock,
  at any time, as `RaiseInterrupt` raises an interrupt. A core keeps the value
  it was given and reads it only as it starts an instruction, so the debugger
  can set it on many cores at once, and a running instruction never sees it
  change. A core stopped before an instruction takes a new value at the next
  one, which is what a step needs.
- **The core's state machine holds the trap.** A core whose trap is set goes
  to `kPendingTrap` rather than fetching, and once it holds its `CODE` lock,
  to `kTrap`, which ends its step without a cycle. The core has no notion of a
  breakpoint, and never calls the processor.
- **The processor decides.** It asks the handler of each core that ends its
  step in `kTrap` (a virtual call per instruction on that core), and either
  ends the trap and steps the core again in the same cycle, or records the
  stop. Every core runs through the cycle a stop comes in, so each that stops
  in it is recorded (`GetStoppedCores`). The next `Execute` ends each stopped
  core's trap, and the core fetches the instruction it stopped before without
  asking again.
- **A stop costs no cycles**, which is what makes it invisible: the check is
  where it adds none. Tests run the same program with and without stops, and
  compare every register, the cycle counts, and memory.
- **Reading a stopped machine takes no locks**, as a stopped core holds its
  `CODE` bank's lock, and any core partway through an instruction may hold
  others, with nothing running to release them. Registers are
  `CpuCore::GetRegisters`, where a core is `GetInstructionBank` and
  `GetInstructionAddress`, and a bank's own words `MemoryBank::GetMem`.
  **`MemoryBank::Peek`** reads words within a page from the memory map that
  owns it, or else from the bank's own memory, and says which
  (`MemorySource`). A map shows its words through `MemoryMap::Peek`, which has
  no effect on its device, and shows nothing by default, as a map's `Read` is
  called under the bank's lock and may have effects.

### Programs and their maps (program, asm, cli/asm)

- **Segment placements.** `ProgramLoader::LoadedProgram` has each segment's
  physical bank and start address (`SegmentPlacement`), in the program's
  segment order, so a host using `ProgramLoader` can add what it loaded as a
  module (`MakeDebugModule`).
- **`ProgramMap`** gained what the debugger asks of it: `FindLabels`, every
  label at a word; `GetFile`, a source file's path with no range check for
  the caller; and `Statement::continues`, which marks a statement that
  continues the one before it, as the statements a macro's use writes do, so
  a line that writes several in a row is one place, and a file included twice
  in a row is still two.
- **Built-in source.** `AssembleProgram` takes the name of its text's file,
  which its errors and its map give. The Ozzy assembles its boot ROM as
  `<boot_rom.oza>` and its default loader as `<loader.oza>`, names no file on
  the host has (see The Ozzy).
- **`oz3asm`** writes `.oz3m` and `.oz3l`.

### Debugger (debugger)

A library in tier 2: it uses `core`, `program` (`ProgramMap` and
`LoadedProgram`), and `syntax` (to disassemble). It has two parts, kept apart:
- **Actions:** `Debugger`'s functions (`debugger.h`), which take and return
  structured values (a `DebugLocation`, a breakpoint's id, `DebugStops`) and
  have no syntax. A host can drive them from anything: commands, menus, or a
  test.
- **Text** (`debug_text.h`): functions any host's commands and views share,
  which turn values to text and back: `ParseLocation` and `FormatLocation`,
  `FormatAddress` (an address as relative as it can be written:
  `"OZOS.SYS"[MAIN@LOOP+2]`, or `0:1234` outside every module),
  `DescribeAddress`, `DescribeBreakpoint`, `FormatStops`, and
  `FormatCoreState` (where a stopped processor's core is). Commands
  themselves, with their names, grammar, help, and hot keys, are the host's.

What a later reader needs to know of `Debugger`:
- **The host runs the processor**, not the debugger. The debugger only says
  when to stop, through the cores' traps and as the processor's trap handler,
  so it fits any host's loop (a game's, or the Ozzy's pacing) without taking
  it over. `BreakAll`, `Break`, `Step`, `StepOver`, and `StepOut` each arm a
  stop, `Processor::Execute` returns early at it, and `GetStops` says why each
  core stopped (`DebugStop`) until the processor runs again.
- **The debugger outlives its processors.** A host keeps one, and attaches it
  to each processor it makes (`Attach`, with each core's instruction set
  syntax as a `DebugSyntax`), so breakpoints and their ids carry over with
  nothing to copy. Modules don't, as they describe one processor's memory.
- **Modules** (`AddModule`, `RemoveModule`) are kept by id, with their
  segments in memory order for lookup. Adding one replaces a module with its
  id, and removes any it overlaps, so a program loaded where another was
  leaves no stale module behind. A host validates that a map fits a module's
  segments with `ValidateModuleMap`.
- **`Resolve` can find several addresses**, as one location can be in several
  places: a label or source line given without its module, in each module
  that has it; one module name loaded more than once; and a line of a file
  included more than once. A line that wrote nothing is at the next line in
  its file that did. A breakpoint is set at each address, and a command that
  needs one address fails if there are several.
- **Breakpoints** are kept as the `DebugLocation` they were set with, never as
  an offset in a segment. A relative one matches modules by name, in any case,
  so it follows a module loaded again with a new id or at a new address.
  Whenever a breakpoint or a module changes, every breakpoint is resolved
  again into physical addresses, and each core gets a list of the addresses it
  stops at, sorted, which a trap searches. The debugger keeps the trap set
  only on cores that a breakpoint, a step, or a break can stop, so only those
  are asked.
- **Steps** keep the trap set on their core until the stop. `over` and `out`
  don't know which instructions call or return, as instruction sets differ,
  so they go by what each instruction does to `SP` and `IP` (see the manual),
  at a call per instruction on that core. A stop ends every step and break
  armed before it, leaving the breakpoints.
- **Change stamps.** `GetModulesStamp` and `GetBreakpointsStamp` change
  whenever the modules, or the breakpoints and where they resolve, change, and
  not on a call that changes nothing, so a reader knows when to read them
  again without copying and comparing them. They are two, as a breakpoint
  change needs only a view's marks read again, not its modules and source.
- **For a view of code:** `FindAddress`, `FindStatementStart`, `FindLabels`,
  `GetLineRanges` (the code each line of a source file wrote), `Disassemble`,
  and `StepInstructions` (the address a number of instructions on, without
  their text).
- **Files** (`debug_files.h`) are for a host that wants them, and `Debugger`
  uses neither. `FindMap` looks in each place in order: a map file whose name
  is the module's with the extension `.oz3m`, or a folder holding one, in any
  case. `SourceFiles` reads each source file once, when first asked for its
  lines: at the path its map gives, and otherwise in the folders it was given,
  at the file's relative path under each, then by its name in each. It holds
  the text the host adds itself (`AddFile`), forgets what it read when the
  host says files may have changed (`ForgetFiles`), and has a stamp of its
  own.

**Brittleness:** while attached, the processor holds the debugger as its trap
handler, a raw pointer, and the debugger holds the processor. Neither order of
destruction leaves either dangling: the debugger's destructor detaches it, and
the processor's tells it to (`OnProcessorDestroyed`). A processor has one
handler and a debugger one processor, both `CHECK`ed. What remains for the
host is that the syntax it attaches with outlives the attachment, and that the
pointers `GetModule`, `FindAddress`, and `FindLabels` return are used only
until their module changes, which the modules stamp tells a reader.

### The debug port (devices/debug_port)

A device library in tier 1, using `core`, as the other devices do.

- **Records stream through the port**, as every device's arguments do, rather
  than the device reading them from memory: a device works through its ports,
  interrupts, and memory maps. Every field is a whole number of words, so a
  program can send a record from memory or from registers. The device keeps
  the record so far, knows where it ends from its kind and segment count, and
  validates its fields once its last word comes. A record with a field out of
  range is ignored.
- **The host has a record before the program can run what it announces.** The
  device takes each word the cycle after it is written, and as it takes the
  last, it updates its table (`GetModules`) and calls the host's callback,
  before it clears the port's status. That timing is part of its
  specification, so a program that is the port's only writer may write a
  record without waiting for each word.
- **The callback** (`DebugPortCallback`, given a `DebugPortRecord`) is
  optional in the processor's context, as the power control's is, so a host
  that doesn't debug needs nothing there. It is called from inside
  `Processor::Execute`, so it must not run or destroy the processor.
- **It is a device of its own, not part of the debugger**, and knows nothing
  of it. A host can use it without the debugger, and the debugger without it.

### The Ozzy (ozzy/machine)

- Every `Ozzy` has a `DebugPort` on port 5 (`kOzzyDebugPort`), with its
  machine table entry, which a config can't leave out (`Ozzy::GetDebugPort`).
- `Ozzy::Run` returns the cycles run when the processor stops early, and drops
  the time left over.
- **`boot_rom.oza`** starts its record of the loader with `OUTS.ID`, writes
  the rest with `OUTR.IW`, and waits with `TSTP` for the last word to be taken
  before it starts the loader. **`loader.oza`**, which has no room for that in
  its boot area, writes its record of the OS with `OUT` and `OUTR` without
  waiting for each word, which the debug port's timing allows.
- **`boot_rom.h`** gives each one's built-in source and the file its map
  names for it (`kBootRomFile` and `GetBootRomSource`, `kDefaultLoaderFile`
  and `GetDefaultLoaderSource`), and `GetDefaultSyntax`, the syntax every
  core's code is disassembled with.
- `OzzySettings` reads the config's `debug` map (`OzzyDebugSettings`), and
  keeps its `maps` as paths, resolved as an image's are. The machine doesn't
  use them.

### The panel's layout (ozzy/ui, ozzy/term)

The view framework of [panel.md](panel.md) placed views above, below, or over
the main view. The debugger's views needed more room, so the set lays views
out in areas, and a frontend draws them.

- **`ViewArea`** is the header, the footer, the main view, the left, right,
  and bottom around it, and floating. A **`ViewPlacement`** is a view's area,
  its tab (in the left, right, and bottom only), its order in the tab, and a
  title, which a frontend shows above a view stacked below another.
- **Placement is the set's**, given at `ViewSet::Add`, not the view's, so an
  app can place a view again (`SetPlacement`). A view still says what size it
  prefers (`GetPreferredTextSize`), and the layout gives each of the left,
  right, and bottom what its views want up to a quarter of the console, and
  more only from room the main view doesn't want. So the machine view asks for
  its screen's size, and the code view for all it is offered.
- **What is drawn.** A view is drawn while it is shown and enabled, its area
  is shown (`SetAreaShown`), and its tab is its area's selected tab, with the
  tool views shown, as before. `SetEnabled` is for a group that comes and goes
  as one, as the debugger does: a disabled view isn't drawn and takes no
  focus, whatever `SetShown` last set, so opening and closing the group
  changes no view's own shown state, area, tab, or focus. `Reveal` shows a
  view with its area and selects its tab, and `TryEnable` runs the enabler a
  view was added with, which is how focusing a debugger view opens the
  debugger. The areas' shown state, the bottom's layout (`ViewBottomLayout`),
  and each area's selected tab are the set's, and change its stamp.
- **A view that has keys always takes them.** A view in the left, right, or
  bottom may always have focus, and is given keys while it has it, whatever it
  does with them. Before, a view that said it took no keys was passed over, so
  an area whose views took none could never be reached. `View::TakesKeys` is
  asked only of views elsewhere, such as the main view, and a view whose keys
  have nothing to act on returns false from `HandleKey`.
- **`FocusNext`** (F6) visits every view that would be drawn if its tab were
  selected, in one fixed order, whichever tabs are selected: the areas in the
  order their first views were added, then each area's tabs, then each tab's
  views. Moving to a view in another tab selects it.
- **View keys.** `ViewKeys` is a key that focuses a view and one that shows or
  hides it, which the set only holds (`FindByFocusKey`, `FindByShowKey`) for
  whatever runs its keys, which is the app's `Panel`.
- **`movement.h`** shares what the views' movement keys have in common
  without sharing what a key means: `GetMovement` turns Up, Down, PageUp,
  PageDown, Home, and End, unmodified, into a `Movement`, `ApplyMovement`
  moves a position within its range, and `KeepInView` keeps a selected line in
  the rows shown. Each view still decides what a movement moves, and checks
  its own modified keys first.
- **In the terminal,** `LayOutConsole` takes the `ViewSet` and returns a
  `ConsoleLayout`: each view's place, and each area's frame (`ConsoleFrame`)
  with its tabs and the lines between its views (`ConsoleSplit`, with a
  title). `ComposeConsoleText` draws the frames, the lines they share and
  where they meet, the tabs' names in the top lines, and a box of double lines
  around the view that has focus. Borders are the layout's: a view keeps a
  `ViewBorder` only while it floats. The layout runs only when the set's stamp
  or the console's size changes.

### Commands and keys (ozzy/ui, ozzy/term)

- **`CommandHotKey`** is a key, the arguments it runs its command with, as
  typed after its name, and `always`. So one command has several keys (`area`
  has one for each area, and `bp` has F9 for `toggle` and Ctrl+F9 for
  `switch`).
- **`CommandArgs`** is what a handler gets: the parsed arguments, by name.
  Sub-commands (`bp set`, `module map`) are one registered command whose
  grammar is a group of alternatives, each starting with its sub-command's
  name, so the registry has no notion of them.
- **The lexer** reads all the usual punctuation as symbols, as a location uses
  it (`[`, `]`, `@`, `+`, and `:`), so a symbol a command doesn't take is a
  parse error. A command that takes a location takes it as text (the grammar's
  `Text` rule, a run of tokens with nothing between them), which
  `ParseLocation` reads, so the debugger's syntax is in one place.
- **A command exists while it applies:** its owner holds its registration
  only then, so `help` lists what can be run now, and one typed where it isn't
  there is unknown.
- **The terminal's keys** (`terminal_keys.h`, and the consoles) give the
  function keys and arrows with their modifiers. In the Windows console,
  AltGr with a letter that types a character outside ASCII gives no key,
  rather than Ctrl+Alt with the letter, so it never runs a view's key.

### The app's structure (ozzy/app)

`OzzyApp` was one class holding everything, whose only state was whether the
host was on. Break mode made states that differ in what a frame does, which
commands there are, and where keys go, so the app became these parts, each in
its own files with its own tests:

- **`Panel`** is the host's controls, as [panel.md](panel.md) describes them,
  and knows nothing of the Ozzy or of the app's states. It owns the `ViewSet`,
  the `CommandRegistry`, and its own views, is given the main view, takes each
  frame's keys, and registers `view`, `focus`, `area`, `layout`, `help`, and
  `quit`. Whatever else adds a view, registers a command, or writes to the log
  gets the `ViewSet`, the `CommandRegistry`, or the `LogView` from it.
- **Its hot keys** are its commands', F6 and Shift+F6, and its views' keys. A
  hot key is the panel's while it is open, or while the main view takes no
  keys, as while the Ozzy is off or stopped. While the Ozzy has the keys, only
  one marked `always` is, which `break`'s is, and the presses of a frame that
  ran a hot key are dropped, so a program never sees the key. So the panel
  knows of its main view, and not of break mode.
- **`DiskCommands`** registers `insert`, `eject`, and `drives`, on the
  `OzzyHost` and the `CommandRegistry` alone, as they apply in every state.
- **The states** are `gb::GameState`s in a `gb::GameStateMachine`, whose
  context holds what they share, each under its own type
  (`app_state_context.h`). Each state's contract names only what it uses, and
  no state knows of `OzzyApp`.
  - **`OffState`:** the Ozzy is off. It opens the panel as it enters, and
    registers `on`.
  - **`OnState`:** the Ozzy is on. Entering it powers the host on, and exiting
    it powers it off, so everything that exists only while the Ozzy is on is
    paired here: the machine view's Ozzy, and the commands `off`, `restart`,
    `break`, and the `DebugCommands`. A restart stays in the state
    (`OnState::Restart`), as a state that left and entered it again would run
    a second Ozzy in the frame.
  - **`RunState`**, its child: each update runs the host for the frame's
    time. A program's shutdown changes to `OffState`, its restart restarts
    `OnState`, and a stop changes to `BreakState`.
  - **`BreakState`**, its child: break mode (see The app's debugger).
- **`OzzyApp`**, the `gb::Game`, is left with the command line and the config
  file, building the parts above and the frontend, and the frame: it gives the
  frontend's keys to the panel, updates the state machine, writes the status,
  and shows the views.

What follows from it:
- **Nothing asks which state is active.** A state changes what is registered
  and what a frame does, as it enters and exits, and a command's handler asks
  the state machine for a change, which it makes in the same frame's update.
- **The status** is the host's line, which the app writes, with a part the
  active state sets (`OzzyStatusPart`): the speed while it runs, and the stop
  while it is stopped.
- **The panel is the user's.** Powering on, restarting, continuing, and
  stepping leave the panel, its views, and the log as they are. Only a stop,
  a program's shutdown, and a power on that fails open the panel, and nothing
  closes it but the user.

### The app's debugger (ozzy/app)

- **`OzzyHost`** keeps one `Debugger` for its life, and attaches it to each
  Ozzy as it powers on, with the default syntax for every core, and the boot
  ROM's module (`kBootRomModuleName`, id 0, which no record uses). It puts the
  debug port's callback in its context (`kScoped`, as its power callback is),
  and in it adds each module a record announces, removes one unloaded, and
  calls `Debugger::Break` for a break. So a module is in the debugger before
  the code it announces runs. A record the host drops, a break for a core the
  Ozzy doesn't have or a module the debugger rejects, gets a line in the app's
  log, returned in `RunResult::log_lines`: the first 10 after each power on,
  then one line saying no more are logged. `RunResult::stopped` says whether a
  run stopped.
- **A module's map** is the first of these that fits it: the map `module map`
  gave for its name (`SetModuleMap`, kept through power cycles); on the disk
  it was loaded from, its name with the extension `OZ3M`, read from the disk's
  image as the drive last wrote it, opened again beside the drive's, so the
  drive is undisturbed; in the config's `debug` maps (`FindMap`); and for
  `<LOADER>`, the default loader's own, if its words in memory are the default
  loader's.
- **Source** is the host's `SourceFiles`, in the context's file system, with
  the folders of the config's `debug` maps as its folders, and the boot ROM's
  and the default loader's source added. It forgets what it read at each
  power on, and a module's files when the module gets a new map, as a rebuild
  may have changed them.
- **`DebugTarget`** (`debug_target.h`) is what the views show: the Ozzy as
  off, running, or stopped, and the current core. It holds the debugger and
  the processor only while stopped, so no view reads a processor that isn't.
  `OzzyApp` owns it, `DebuggerViews` alone changes it, and views only read
  it, the machine view included. It counts each stop (`GetStopCount`) and each
  time the current core is chosen (`GetCoreSelectCount`), for views to read.
- **`DebuggerViews`** owns the four views and the debugger's open or closed
  state, closed at first, and registers `debug` for its life. It adds the
  views to the set for the app's life, each shown, with its keys, disabled
  until the debugger opens. It is told of the Ozzy's power and stops in four
  calls: `SetRunning` (from `OnState`, at power on), `Show` (from
  `BreakState`, as it enters, which opens the debugger and shows the code view
  at the current core's next instruction), `EndStop` (as `BreakState` exits),
  and `SetOff` (from `OnState`, at power off, which also updates the views, so
  none keeps the old Ozzy's stop when a restart powers on before the set next
  updates them). The commands reach the views through it (`ShowMemory`,
  `ShowCode`, `SetCore`, and `GetSelectedCode`).
- **Break mode** is `BreakState`. As it enters, it writes where each core
  that stopped is to the log, pauses the machine view (`SetPaused`, which
  releases its keys), shows the stop (`DebuggerViews::Show`), and registers
  `continue`, `step`, `over`, `out`, and `core` with their hot keys. Those
  that run the Ozzy arm the debugger and change to `RunState`, which runs
  until the next stop. As it exits, it drops them.
- **The only showing and focus the app does by itself is the code view at a
  stop.** `Panel::OpenForStop` opens the panel if it is closed and gives the
  code view focus where the Ozzy had the keys (the panel was closed, or the
  main view had focus), and leaves focus anywhere else. Running on asks the
  panel to give the main view focus once it takes keys
  (`FocusMainViewOnceItTakesKeys`), which the panel settles as it takes the
  next frame's keys: if the Ozzy ran on, it gets focus, and if the step
  stopped again at once, focus stays. Power changes move no focus.
- **`DebugCommands`** registers `bp`, `module`, `mem`, and `code`, which
  `OnState` keeps while the Ozzy is on, as they need no stop (`mem` says when
  it does). They turn their arguments into the debugger's actions with the
  library's text functions. `bp toggle` and `bp switch` act at one address, or
  without a location, at the code view's selected line
  (`CodeView::GetSelectedLocation`, as relative as the view can write it).
  `mem` also reads a label alone, as the views write it, takes a location
  that names no module in the code view's module
  (`CodeView::GetSelectedModule`) where it is there, and asks which place to
  show of one still in several, with `Panel::Choose`, keeping the
  `ChoiceHandle` so the choice ends with the commands. A 16-bit register is
  where it points on the current core (`DebuggerViews::GetRegisterAddress`),
  from the library's `GetRegisterAddress`, which the memory view's register
  keys use too. A register is read before a label, as the assembler reserves
  registers, so no label is named as one.
- **The machine view** takes its screen's picture at each stop
  (`Screen::TakePicture`, which reads the screen's page with no lock and
  changes nothing a program sees), when the target's stop count moves.

### The debugger's views (ozzy/app)

Each is a `View` that reads its `DebugTarget` at `Update`, and keeps what it
shows of an earlier stop itself.

- **No work in a frame where nothing changed.** A view reads what it watches
  only when a count or stamp moved: the target's stop count and current core,
  the debugger's modules and breakpoints stamps, the source files' stamp, and
  its own address, selection, or rows. So a frame at rest costs each view a
  few comparisons. The status line is the same: the app builds it only when
  the host's count of power and disk changes (`GetPowerAndDiskChangeCount`) or
  the status part's own moved.
- **`ModulesView`** lists the debugger's modules, in memory order, each with
  the source files of its map while it is open, whether or not the Ozzy is
  stopped. It keeps its selection on the same module and file as modules come
  and go, and which modules are closed by name. Enter asks for a file or a
  module's start to be shown, through callbacks `DebuggerViews` gives it.
- **`CodeView`** is given the host's debugger and `SourceFiles` as well as
  the target, as source needs no stop: only its disassembly and the next
  instruction read the target's processor. It shows a file's lines with the
  code each wrote (`GetLineRanges`), or disassembly read a page at a time from
  a statement's start (`FindStatementStart`, `StepInstructions`), so the
  instructions line up however the words before them read. Disassembly the
  user chose with Tab stays as modules and maps change; disassembly shown for
  want of source gives way to source once there is some. Each label at an
  instruction is a line of its own, never selected, which L hides
  (`IsLabelsKey`, in `debug_view_keys.h`, which the memory view shares).
- **`RegistersView`** shows a core's registers at a stop, where a core between
  instructions has its values (`IsBetweenInstructions`), and `????` for one
  that is partway through an instruction. It shows the current core unless
  Ctrl+Left or Ctrl+Right moved it, and goes back to the current core
  whenever one is chosen (the target's core select count). It prefers a fixed
  width (`kPreferredColumns`), not its widest line, so the panel doesn't move
  from stop to stop.
- **`MemoryView`** reads memory without effect through `MemoryBank::Peek`, a
  call for each page a row's words are in, so a page a device maps shows the
  device's words, faint, and reading it changes nothing the Ozzy sees. Each
  row has the kind of its first word's page (`R`, `W`, `M`, or `-`), from the
  bank's page masks. It keeps the address of its first row and where `mem`
  last put it, which Home goes back to, and its keys do nothing unless the
  Ozzy is stopped.

**Brittleness:**
- The debugger's views hold pointers the target gives them only while it is
  stopped, and `BreakState` and `OnState` end the stop before the processor
  runs or is destroyed (`EndStop`, `SetOff`). A state that ran the Ozzy
  without ending the stop would leave the views reading a running processor.
  `OnState` powers off through one function, which sets the target off first.
- A view that reads on a stamp must have every input it shows in what it
  compares, or it shows stale lines.
- `MemoryBank::Peek` and `Screen::TakePicture` take no lock, so they are only
  for a stopped processor, between calls to `Execute`. The views reach the
  processor only through the target, which has one only then.

## Building blocks

What later work can build on:
- **Stops** (in `core`): a trap on any core, and a `TrapHandler`, for anything
  that stops the machine at an instruction with no cost in cycles, and
  `MemoryBank::Peek`, for showing memory, a device's included, without effect.
- **`Debugger`** (in `debugger`), for any host: a game with a processor in it
  embeds it with its own loop, modules, and commands, with the text functions
  (`debug_text.h`), and `FindMap` and `SourceFiles` if it wants them.
- **`DebugPort`**, for any machine whose programs load code, with or without
  a debugger. Its records leave kinds for more.
- **Areas, tabs, titles, enabled groups, and view keys** in `ViewSet`, for any
  group of views an app adds, and **`movement.h`**, for any view that scrolls
  or has a selection.
- **Hot keys with arguments**, `always` keys, and `CommandArgs`, in the
  `CommandRegistry`.
- **The app's states** and `app_state_context.h`: a new mode of the app is a
  state with its own commands, and what it shares is a constraint.
- **`DebugTarget`** and **`DebuggerViews`**, for a new debugger view: it is
  given the target, reads it at `Update`, and is added to the group.
- **Test support:** `debugger_testing.h` (`DebuggerTestBase`),
  `debug_view_testing.h` (`DebugViewTest`), `app_state_testing.h`
  (`AppStateTest`), `FakeMemoryMap` in `core`, and `GetLoaderModule` in
  `ozzy_testing.h`.

## Testing

Each library is tested on the real parts below it, with fakes for what is
above it (`FakeView`, the fake frontend and console, and `FakeMemoryMap`), and
no mocks:
- **core:** `cpu_core_test.cc` and `processor_test.cc` cover traps, the
  handler's calls, and several cores stopping in a cycle, and that a program
  run with stops ends as one run without. `memory_bank_test.cc` covers `Peek`.
- **debugger:** `debugger_test.cc` (modules, locations, breakpoints, the
  stamps, and disassembly) and `debugger_stop_test.cc` (breakpoints, breaks,
  and each step) run programs assembled for the default instruction set, on
  `DebuggerTestBase`'s processor of two banks and two cores.
  `debug_text_test.cc` and `debug_files_test.cc` cover the text and the files,
  in a memory file system.
- **devices/debug_port:** `debug_port_test.cc`, on `DeviceProgramTest`, as
  every device's is: programs written in assembly send the records.
- **ozzy/machine:** the boot ROM's and the default loader's tests boot an
  Ozzy from a test disk, and check the records the debug port was given
  (`ozzy_testing.h`).
- **ozzy/ui:** `view_set_test.cc` (areas, tabs, enabled views, view keys, the
  focus rule, and `FocusNext`'s order), `movement_test.cc`, and
  `command_registry_test.cc`.
- **ozzy/app:** each view has its own test on `DebugViewTest`, which makes an
  Ozzy with a debugger attached, loads assembled programs as modules, and sets
  the target stopped, running, or off around the view. Each state is tested on
  a state machine whose context the test fills (`AppStateTest`), and `Panel`
  alone. `ozzy_host_debugger_test.cc` covers the host's modules, maps, and
  breaks, `debug_commands_test.cc` and `debugger_views_test.cc` the commands
  and the group, and `ozzy_app_test.cc` drives the whole app through typed
  keys from the fake frontend.
- **ozzy/term:** `console_layout_test.cc` and `console_text_test.cc` cover
  the areas, both layouts, tabs, titles, shared lines, and the focus frame.
- **By hand,** in `ozzyterm`: what only a console shows, and each change the
  follow-ups made, tried on a booted system disk.
