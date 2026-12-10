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
however often it stops, and can't tell that it is being debugged.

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
the app in **break mode**, with views of the modules, the code, the
registers, and memory, and commands in the panel to step, continue, and set
breakpoints. The panel lays its views out in areas around the machine, as an
editor does, with tabs and splits, to make room for them.

Map and listing files on the host take the extensions `.oz3m` and `.oz3l`, in
place of `.oz3map` and `.oz3lst`, so a map keeps its name on a disk, whose
extensions are at most four characters.

## Behavior

### Stops (core, manual)

The core knows only its **trap**, which the host sets, and which isn't a flag
in `ST`. A core whose trap is set **traps** just before it fetches each
instruction: it asks the processor's **trap handler**,
if the host gave it one, whether to stop, and **stops** the machine if the
handler says so, or if there is no handler. The handler is told the core and
the physical bank and address it is about to fetch from (`BC + IP` in its
`CODE` bank).

Breakpoints, steps, and breaks are the debugger's alone. It sets the trap on
each core it needs to watch: one that a breakpoint applies to, one being
stepped, or every core for a break. Its handler decides, at each trap, whether
this is somewhere to stop, and lets the core run on if not. A core without a
trap costs nothing more than the test of it, so a breakpoint costs a call per
instruction only on the cores it applies to.

The first instruction of an interrupt handler counts, so a step can stop in a
handler. An idle or waiting core fetches nothing, so it traps only once it runs
again.

A program can't see a trap, so a debugger is invisible to it. (The plan first
kept the trap as `ST`'s `T` flag, which a program could read; no instruction
read it, so CL1 removed the flag, and bit 8 of `ST` is reserved.)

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

The manual's `T` flag, which said "the core automatically halts after each
instruction", is removed, and a short section in
[Specifications](../manual/2-Specifications.md) says what a trap and a stop
are.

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
| 1    | **Loaded:** a module id (1 to FFFFh), a drive (FFFFh for none), a name (8 words), the cores it may run on (bit `n` for core `n`, at least one, FFh for any), a segment count `n` (1 to 256), and then `n` segments, each its bank, address, and size in words (0 for 64 Kiw), within its bank |
| 2    | **Unloaded:** a module id                                                                    |
| 3    | **Break:** the core to stop (0 to 7)                                                         |

The name is shaped as a file name, packed as a directory entry packs one (a
name of up to 12 characters and an extension of up to 4), but may hold any
printable ASCII (20h to 7Eh), not only what a disk's names allow. So a program
loaded from a file is named by its file (`OZOS.SYS`), and code that isn't a
file can have a name no file has (`<LOADER>`).

A program starts a record by writing its kind as a dword with the value 1 in
port word 1 (`OUTS.ID`), then writes the rest a word at a time, every field a
whole number of words: with `OUTR.IW` from where it laid the record out, or
`OUTS.IW` field by field from registers. The device takes each write the cycle
after it is written, and clears the port's status. It knows a record's length
from its kind, and for a loaded record from its segment count, and adds the
record as it takes the last word, before clearing the status. So a program waits
with `TSTP` for the last word to be taken before it runs the code it announced,
and the host knows of the code before it runs. The device clears the port's
words after a start, so each word write comes with word 1 as 0. A start drops
any record in progress, so a program that loses its place simply starts its next
record; any other nonzero word 1 drops it and starts none. A record with a field
out of range, or of a reserved kind, is ignored, as are the words after it until
the next start.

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

### The panel's layout (ozzy/ui, ozzy/app, ozzy/term)

The panel's views tile only above and below the machine now, which leaves no
room for the debugger's views beside it. They are laid out in areas instead, as
an editor's are (VS Code's side bars and panel):
- **Header** and **footer:** rows across the whole console, at its top and
  bottom, their views stacked: the status in the header (and a menu bar,
  later), and the prompt in the footer.
- **Main:** the machine, in the space the others leave.
- **Left**, **right**, and **bottom:** areas around the main view. The bottom
  is either **full**, across the whole width below the left, main, and right
  (layout 1), or **between**, below the main view only, so the left and right
  run from the header to the footer (layout 2).
- **Tabs and splits:** an area holds tabs, each a group of views. The
  selected tab's views split the area along its length: stacked in the left
  and right, and side by side in the bottom.
- **Borders** are the layout's, not each view's: the main, left, right, and
  bottom areas are always framed, with a line between the views of a split, and
  areas side by side share the line between them. The header and footer never
  have one. The tabs' names are written in the area's top line, the selected
  one inverse, so a tab costs no row, and an area of one tab shows its name as
  a title. The area with focus has its frame in double lines. Only floating
  views still choose their own border (the error's).
- **Focus within a view** is the view's to show: the prompt shows a cursor, as
  now, and a view with a selected line (the modules and code views, and a
  view of the breakpoints later) shows it inverse.
- **Floating:** over the rest, centered, as the error is now.

```
 Layout 1 (full)                      Layout 2 (between)
  header                               header
 ┌ left ─┬─────────────────┬ right ┐  ┌ left ─┬─────────────────┬ right ┐
 │ left 1│                 │right 1│  │ left 1│                 │right 1│
 │ ...   │      main       │ ...   │  │ ...   │      main       │ ...   │
 ├───────┤                 ├───────┤  │       ├ tab 1 ─ tab 2 ──┤       │
 │ left N│                 │right N│  ├───────┤ bot 1  │ bot 2  ├───────┤
 ├ tab 1 ─ tab 2 ──────────┴───────┤  │ left N│        │        │right N│
 │ bot 1   │ ...   │ bottom N      │  │       │        │        │       │
 └─────────────────────────────────┘  └───────┴────────┴────────┴───────┘
  footer                               footer
```

- **Showing:** the panel key shows and hides everything but the main view, as
  it shows the panel now: closed, the machine has the whole console (full
  screen), unframed, as now, and open, it has the header, the footer, and the
  areas. While open, each of the left, right, and bottom is hidden or shown on
  its own, with `area` or Ctrl+Alt+Left, Ctrl+Alt+Right, and Ctrl+Alt+Down, and
  stays as it was set while the panel is closed and opened. Ctrl+Alt+Up
  switches the bottom's layout. While the panel is closed, those keys go to the
  machine. An area with no views to draw isn't drawn, and neither is a tab
  whose views are all hidden.
- **Views:** the app decides which area, tab, and place each view has; there
  is no way to move one. `view <name>` hides or shows a view, wherever it is,
  and stays as it was set. It takes over from the `status` and `log`
  commands, which become `view status` and `view log`.
- **Tabs:** Ctrl+Page Up and Ctrl+Page Down select the previous and next tab of
  the area that has focus. F6 moves focus through the drawn views: every view
  of the left, right, and bottom, whatever it does with keys, so their tabs
  can always be selected, and the others while they take keys.
- **Sizes:** an area wants the size its selected tab's views prefer: the left
  and right the widest view's width, and the bottom the tallest view's
  height. Each shown area first gets what it wants, up to a quarter of the
  console's width (left and right) or height (bottom). Whatever is left past
  the main view's preferred size then goes to the areas that want more, the
  right before the left, so the right reaches its full width before the left
  is wider than a quarter. So the areas never squeeze the main view below its
  preferred size to grow past a quarter, and when the main view doesn't fit
  anyway, each area keeps its quarter, and the machine view says it doesn't
  fit. In a split, each view gets its preferred size, and those that prefer
  all they can get share the rest. There is no resizing by hand yet (*Area
  sizes* in the backlog).
- `layout full | between` picks the bottom's layout, which the app may also
  place its views by.
- Outside the debugger, the header holds the status, the footer the prompt,
  and the bottom the log; the left and right are empty.

### Debugging in the Ozzy app (ozzy/app, manual)

The debugger is always attached while the Ozzy is on, so there is nothing to
turn on.

**Modules.** At power on, the boot ROM is a module, named `<BOOTROM>`, on core
0, with its map, which is always its own: `module map` for its name is an
error. Each module the debug port announces is added with its map, the first
found of:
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
read at the paths their map holds, or, where one doesn't read, found in the
folders of the config's `maps`: a relative path under each folder, then by
name in each. The boot ROM's and the default loader's source is built into
the Ozzy, so their own maps name it `<boot_rom.oza>` and `<loader.oza>`, which
no file on the host is named, and the app shows it with no file to read.

**Locations**, in commands, are absolute or relative to a module. A relative
one is always in brackets, after its module's name if it gives one, so it can
never be read as an address, and a label can't be read as a module's name:
- **Absolute:** an address, `<bank>:<address>` in hexadecimal (`0:1200`).
- **Relative:** `["<module>"] "[" <place> "]"`, where the module's name is a
  string, as a file's is, since a name can hold any printable character
  (`"<LOADER>"`), and is matched in any case. The place is one of:
  - a source line, `"<file>":<line>`, the line in decimal, matched against the
    end of each module's source file paths (`["loader.oza":42]`);
  - a label, `<label>` or `<label>+<n>`, the offset in hexadecimal
    (`[MAIN@LOOP+2]`);
  - an offset in a segment, `<segment>:<offset>`, the segment's index from 0
    in decimal and the offset in hexadecimal (`"OZOS.SYS"[0:1A0]`). A file is
    a string and a segment a number, so it is never read as a line.

  Without a module, a place is in every module that has it
  (`[MAIN@LOOP]`); with one, only in that module
  (`"OZOS.SYS"[MAIN@LOOP+2]`). In a module's name or a file, `""` is a `"`,
  as in program source, so any name can be written.

**Breakpoints** are kept as they were written, never as where they resolved
to. Each is resolved again, against the module's current map, whenever a
module of its name is added, replaced, or given a new map, so it follows a
program through being unloaded, reassembled, and loaded again, at any address
and with any id:
- A **label** follows the label, wherever the new build puts it.
- A **source line** follows the line: the first statement at or after it in
  that file. If the file has no statement there any more, the breakpoint is
  pending until a build that has one.
- An **offset in a segment** stays at that offset, whatever is there now.
- An **absolute** one stays at its address.

One on a label, line, or module that isn't loaded is pending, and is set when
one that has it is added. `bp list` shows each as written, and where it
resolved, if it did. They are kept through restarts and power cycles, so one
set in the OS stops it on every boot. A relative breakpoint stops only the
cores its module runs on, an absolute one any core, and either can be given a
core of its own, or all.

**Break mode.** A stop opens the panel in break mode. The panel's views are
all still there: the status, the log, the prompt, where commands are typed,
and the error, which reports a command that fails. The machine stays where it
stopped, and its view shows what it last drew. The status says why it stopped,
for each core that did (`Stopped: core 0 at breakpoint 2, core 2 stepped`), and
the first of them becomes the current core.

**The debugger** is a group of four views, in the panel's areas (see The
panel's layout above), which is open or closed, apart from break mode. `debug`
opens and closes it, and a stop opens it if it is closed. It starts closed,
and once open, it stays open through `continue`, steps, runs, restarts, and
power changes, until `debug` closes it, so its views don't come and go as the
Ozzy stops and runs. Within it, each view is shown or hidden as `view` last
set it, all shown at first, and opening or closing it changes no view's own
shown state, no area, no tab, and no focus. Its views:
- **Left:** the modules, to find code by.
- **Right:** a `Debug` tab of the code, above the registers.
- **Bottom:** the memory, in a `Memory` tab of its own beside the log's, in
  both layouts, as the bottom is short in the full layout and narrow in the
  between layout.

```
 Layout 1 (full)
 Stopped: core 0 at breakpoint 2
 ┌ Modules ─────────┬───────────────────────────────┬ Debug ────────────────┐
 │▾ <BOOTROM> 0     │ machine                       │→ 0042 LOOP: LD R0, .. │
 │▾ OZOS.SYS 2      │                               │  0043       ADD R0,.. │
 │    kernel.oza    │                               │● 0044       JP NZ, .. │
 │    memory.oza    │                               ├───────────────────────┤
 │                  │                               │R0 0000  R1 1200  ...  │
 ├─ Log ─ Memory ───┴───────────────────────────────┴───────────────────────┤
 │0:1200  0048 0065 006C 006C 006F 0000 0000 0000  H.e.l.l.o.......         │
 └──────────────────────────────────────────────────────────────────────────┘
 > _

 Layout 2 (between)
 Stopped: core 0 at breakpoint 2
 ┌ Modules ─────────┬───────────────────────────────┬ Debug ────────────────┐
 │▾ <BOOTROM> 0     │ machine                       │→ 0042 LOOP: LD R0, .. │
 │▾ OZOS.SYS 2      │                               │  0043       ADD R0,.. │
 │    kernel.oza    │                               │● 0044       JP NZ, .. │
 │    memory.oza    ├─ Log ─ Memory ────────────────┼───────────────────────┤
 │                  │0:1200  0048 0065 006C 006C 006│R0 0000  R1 1200  ...  │
 └──────────────────┴───────────────────────────────┴───────────────────────┘
 > _
```

In both, the selected tab's name (`Memory`) is inverse, and the area with
focus, the right at a stop, has its frame in double lines, which the sketch
leaves out.

- **Modules** (left): each module, in memory order, with its name and id, and
  under it, the source files its map names, in the map's order; a module
  without a map has none. It works whether the Ozzy is stopped or runs, to
  find code by. It takes focus: Up and Down move a selected line,
  shown inverse, Right and Left open and close a module, and Enter shows the
  selected file in the code view, or a module's start, its first segment's
  first word.
- **Code** (right, above the registers): the current core's code, a line each,
  with a column of marks: `→` at the next instruction, and `●` at a
  breakpoint, or `○` at one that is disabled. Where the module has a map and
  its source file reads, the lines are the source file's, those that wrote
  nothing faint, and each line that wrote code starting with its address;
  otherwise they are its disassembly with the core's instruction set, an
  instruction a line, with its address and any label. Its first line names the
  module and the file. It takes focus: Up and Down move a selected line, shown
  inverse, Page Up and Page Down scroll, Ctrl+Home and Ctrl+End go to the
  file's start and end, and Home goes back to the next instruction, where it
  opens at each stop. Ctrl+Left and Ctrl+Right go to the module's previous and
  next source file, in the map's order, and Tab between the source and the
  disassembly at the selected line. `code <location>` shows any location, in
  any module's files (`code ["kernel.oza":1]`, `code
  "OZOS.SYS"["kernel.oza":120]`, or `code [MAIN@LOOP]`), as the modules view
  does a file. Disassembly scrolls back by the map's statements, or a word at
  a time outside them. It works while the Ozzy runs too, to browse files and
  set breakpoints, with no next instruction marked, and `code` works whenever
  the Ozzy is on.
- **Registers** (right, below the code): the current core's state,
  registers, flags, and banks, the registers four to a row where the view is
  wide enough and otherwise two, with `????` for each value of a core that
  isn't between instructions (partway through one, starting an interrupt, or
  returning from one). It takes focus, as every view of the right does.
- The registers and memory views are live only at a stop. While the Ozzy runs,
  each keeps what it showed at the last stop, drawn faint, and its keys do
  nothing, so the layout doesn't jump and the last values stay readable.
  Before the first stop, and once a restart or power off ends the Ozzy, the
  registers show `????` for every value, faint, saying the core is `running`
  or `off`, and the memory view says so in one line (`The Ozzy isn't
  stopped.`), faint, and starts again from 0:0000 for the next Ozzy.
- **Memory** (bottom): 8 words a row, each row its address, the words in
  hexadecimal, and the words' bytes as characters, low byte first, as packed
  strings are, with a faint `.` for a byte that isn't printable ASCII. So a
  string of a character a word reads `H.e.l.l.o.`, and a packed one `Hello.`.
  A label in a module's map gets a faint line of its own, above the row it is
  in, and its word is underlined, both its digits and its characters.
  `mem <location>` moves it to a location, and selects its tab. It takes
  focus: Up and Down scroll a row, Page Up and Page Down a page of the view,
  Ctrl+Up and Ctrl+Down a memory page (1000h words), Ctrl+Left and Ctrl+Right
  go to the same address in the previous and next bank, and Home goes back to
  where `mem` last put it, all only at a stop: while the Ozzy runs, `mem` says
  it needs a stop. Editing memory in it comes later (*Changing state in the
  debugger* in the backlog).

A stop shows the code view at the stopped line and gives it focus: it is the
only view a stop shows or focuses, and a stop never shows or hides any other
view (the log included). F6 moves focus to the prompt and the other views, as
it does now. The hot keys work whatever has focus, and keys never reach the
machine while it is stopped. The left and right hold nothing but the
debugger's views, so they appear as it opens, unless `area` hid them.
Continuing and steps leave break mode, and leave the panel and the debugger
open: only the user closes either. A view of the breakpoints is in the
backlog (*Breakpoints view*), as another tab on the left.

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
| `bp clear <id> \| all`                   |            | Clears a breakpoint, by its id, or all of them                             |
| `bp toggle [<location>]`                 | F9         | Sets a breakpoint, or clears those there: at a location, or the code view's selected line |
| `bp enable <id> \| all`                  |            | Enables a breakpoint, or all of them                                       |
| `bp disable <id> \| all`                 |            | Disables a breakpoint, or all of them, keeping it to enable again          |
| `bp switch [<location>]`                 | Ctrl+F9    | Disables the breakpoints there, or enables them if all are disabled        |
| `bp list`                                |            | Lists the breakpoints, and whether each is set, pending, or disabled       |
| `code <location>`                        |            | Shows a location in the code view: a file, a line, a label, or an address  |
| `mem <location>`                         |            | Shows memory from a location in the memory view                           |
| `debug`                                  |            | Opens or closes the debugger                                               |
| `view <name>`                            |            | Hides or shows a view: `status`, `log`, `modules`, `code`, `registers`, or `memory` |
| `area left \| right \| bottom`           | Ctrl+Alt+Left, Right, Down | Hides or shows an area of the panel, in or out of break mode |
| `layout full \| between`                 | Ctrl+Alt+Up | Lays the bottom out across the whole width, or between the left and right (the key switches) |
| `module list`                            |            | Lists the modules: their ids, names, cores, segments, and maps             |
| `module map "<name>" "<map>"`            |            | Gives the module of that name a map from the host, now and when it loads   |

The hot keys other than Ctrl+Alt+B and the arrows' work only in break mode.
Ctrl+Alt+B works whenever the Ozzy is on, as Ctrl+Alt+P does. Ctrl+Alt with
an arrow works whenever the panel is open, in or out of break mode, but not
while the machine has the whole console, so a program still gets those keys
then. `view`, `area`, and `layout` are the panel's, not only the debugger's.
Where a desktop takes Ctrl+Alt with an arrow for itself (to switch
workspaces), the commands still work.

`bp toggle` clears every breakpoint that resolves to the location's address, or
sets one if none does. `bp switch` keeps them, but disables or enables them, so
a breakpoint set on cores of its own isn't lost. A disabled breakpoint stops
nothing, but is kept, resolved, and shown. A breakpoint set at the code view's
selected line is written as relative as the view can, with its module's name:
the source line where it shows source, the nearest label and an offset where
the module has a map, and the address otherwise.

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
- **Trap** and **`TrapHandler`** (core): what a core whose trap is set does
  before each fetch, and what it asks. Not *interrupt*,
  which a trap isn't, nor *break*, which is the debugger's.
- **Module**: a program in memory, as debuggers name it. Not *image*, which is
  a disk image throughout the app, nor *program*, which is `Program` and
  `LoadedProgram`.
- **The `Debug` prefix** on the debugger library's types (`DebugModule`,
  `DebugLocation`, `DebugAddressInfo`, ...): *module*, *location*, and
  *address* alone are too general, and `ProgramMap` already has a `Location`.
  `Debugger` itself is the exception.
- **Debug port** (`DebugPort`, device type `"debug_port"`): the device. Its
  name says it is a port and what it is for. *Monitor* is a ROM monitor
  program, and *probe* is jargon.
- **`Debugger`**: the library's class. `ProgramLoader`'s comment calls its user
  `ProgramDebugger`, which doesn't exist, and changes.
- **Absolute** and **relative** locations, and **breakpoint**, **pending**,
  **step**, **over**, **out**, and **continue**, as debuggers name them.
- **`.oz3m`** and **`.oz3l`**: the map and listing extensions.
- **Area** (`ViewArea`): a part of the panel's layout: the **header**,
  **footer**, **main**, **left**, **right**, and **bottom**, as editors name
  them. Not *region* or *pane*, which say less of where it is, nor *dock*,
  which is jargon. **Tab** and **split**, as editors name them. The bottom's
  layouts are **full** and **between**, for where it goes.
- **`Panel`**: the class takes the name the manual already gives the host's
  controls.
- **`OffState`**, **`OnState`**, **`RunState`**, and **`BreakState`**: the
  app's states, named for what is said of the Ozzy: it is off, on, running, or
  at a break. *Break mode* stays the user's name for `BreakState`. Not
  `StoppedState`, as a stop is the machine's and break mode the app's, nor
  `PowerOnState` and `RunningState`, which say no more for their length.
- **`DebuggerViews`**: the debugger's four views together, and where each
  goes.

### Stops (core)

```
// oz3/core/trap_handler.h
class TrapHandler {
 public:
  virtual ~TrapHandler() = default;

  // Called when `core` traps before it fetches the instruction at `address`
  // in physical memory bank `bank`. Returns true to stop the processor there,
  // or false to let the core run on. It may call SetTrap, but not Execute.
  virtual bool ShouldStop(int core, int bank, uint16_t address) = 0;

 protected:
  friend class Processor;

  // Called when the processor this is the handler of is destroyed, after
  // which it is never called again.
  virtual void OnProcessorDestroyed() {}

  // Called as Execute returns from a stop, after every core that trapped in its
  // cycle was asked, with the cores that stopped; and when the next Execute
  // resumes from it. Either may call SetTrap, but not Execute.
  virtual void OnStopped(uint8_t cores) {}
  virtual void OnResumed() {}
};

class Processor {
  // Sets the handler cores ask at each trap, or none with null, in which
  // case a trap always stops. A processor has at most one: setting one while
  // another is set fails a CHECK. The processor's destructor tells it.
  void SetTrapHandler(TrapHandler* handler);

  // Sets or clears the trap on the cores in `cores`, as RaiseInterrupt raises
  // an interrupt: with no lock, at any time. Each core takes it at the start
  // of its next instruction, so it never changes partway through one. A
  // program can't see it.
  void SetTrap(uint8_t cores, bool trap);

  // Runs at most `cycles` cycles, as now, and returns the cycles it ran: fewer
  // if a core stopped the processor, in which case the cycle the stop came in is
  // finished first.
  Cycles Execute(Cycles cycles);

  // Returns the cores that stopped the last Execute, a bit for each, or 0 if
  // it ran every cycle it was given.
  uint8_t GetStoppedCores() const;
};

class CpuCore {
  // As Processor::SetTrap, for this core.
  void SetTrap(bool trap);

  // Where a core's instruction is: the one it is partway through, or the one
  // it fetches next, as where a core in kTrap trapped.
  int GetInstructionBank() const;
  uint16_t GetInstructionAddress() const;
};
```

- **The core's state machine holds the trap** (`State::kTrap`). A core whose
  trap is set goes from `kStartInstruction` or `kStartInterrupt` to
  `kPendingTrap` rather than `kFetchInstruction`. Once it holds its `CODE`
  lock, it goes to `kTrap`, which ends its step without a cycle. The core has
  no notion of a breakpoint, and never calls the processor.
- **The processor decides.** A core that ends its step in `kTrap` has
  trapped. The processor asks the handler (a virtual call per instruction on
  that core), and either ends the trap and steps the core again in the same
  cycle, or records the stop. It tells the handler of the stop as `Execute`
  returns (`OnStopped`), once every core has run through the cycle. The next
  `Execute` ends each stopped core's trap and tells the handler (`OnResumed`),
  and the core's step is still due, so the first cycle runs it.
- **Setting a trap takes no lock.** The core keeps the value it was given, and
  reads it only as it starts an instruction, as it takes a raised interrupt
  between instructions. So the debugger can set it on many cores at once
  without tracking a lock for each, and a running instruction never sees it
  change. A core stopped before an instruction takes a new value at the next
  one, which is what a step needs.
- The check is where it adds no cycle, and resuming fetches the instruction
  without asking again, so a stop is invisible to the program. Tests run the
  same program with and without stops, and compare every register, the cycle
  counts, and memory.
- Every core runs through the cycle a stop comes in, so each that stops in it
  is recorded, whatever its index.
- Only the `Debugger` sets a handler, so there is only ever one. It sets it
  when attached and clears it when detached (see Brittleness in Debugger).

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
  (a `DebugLocation`, a breakpoint's id, `DebugStops`) and have no syntax. A
  host can drive them from anything: commands, menus, or a test.
- **Text:** functions any host's commands and views can share, which turn
  values to text and back: `ParseLocation` and `FormatLocation` (in the
  syntax above), `FormatAddress` (`"OZOS.SYS"[MAIN@LOOP+2]`, or `0:1234` outside
  every module), `DescribeAddress` (that, the absolute address, and the source
  line), `FormatModuleName` (a name as a location writes it), and
  `FormatStops`. Commands themselves, with their names, grammar, help, and hot
  keys, are the host's: in the Ozzy, `ozzy/app`'s.

```
// A physical address: a memory bank's index, and an address in it.
struct DebugAddress {
  int bank = 0;
  uint16_t address = 0;
};

// Where a module's segment is in memory.
struct DebugSegment {
  int bank = 0;
  uint16_t address = 0;
  int size = 0;  // In words, up to 64 Kiw.
};

// A module, as a host adds it.
struct DebugModule {
  std::string name;
  uint8_t cores = kAllCores;               // The cores it runs on.
  std::vector<DebugSegment> segments;      // The map's segments, in order.
  std::shared_ptr<const ProgramMap> map;  // Null without a map.
};

// What an address in memory is, in terms of the module that holds it.
struct DebugAddressInfo {
  int module = 0;   // The module's id.
  int segment = 0;  // The segment's index, in the module and its map.
  int offset = 0;   // In words, from the start of the segment.

  // The statement that wrote the word, partway through it or not
  // (ProgramMap::FindStatement), or null if no statement did or the module
  // has no map.
  const ProgramMap::Statement* statement = nullptr;

  // The label in the segment nearest at or before the word
  // (ProgramMap::FindLabel), or null if there is none or the module has no
  // map.
  const ProgramMap::Label* label = nullptr;
};

// An absolute address, or a location relative to a module (by name, or any
// module): a source line, a label and offset, or a segment and offset. Each
// relative one has an optional module, none for every module.
struct DebugLine { module; file; line; };
struct DebugLabel { module; label; offset; };
struct DebugSegmentOffset { module; segment; offset; };
using DebugLocation =
    std::variant<DebugAddress, DebugLine, DebugLabel, DebugSegmentOffset>;

// A core's instruction set syntax, for disassembly, on the cores in `cores`.
struct DebugSyntax {
  uint8_t cores = kAllCores;
  const InstructionSetSyntax* syntax = nullptr;
};

// Why a core stopped.
struct DebugStop {
  enum class Reason { kBreakpoint, kStep, kBreak };
  int core = 0;
  Reason reason;
  int breakpoint = 0;  // For kBreakpoint.
};

// Each core that stopped, by index. Empty while not stopped.
using DebugStops = std::vector<DebugStop>;

class Debugger final : public TrapHandler {
 public:
  Debugger();
  ~Debugger() override;  // Detaches.

  // Attaching. A debugger outlives the processors it debugs, attached to one at
  // a time, and keeps its breakpoints from one to the next. `syntax` gives the
  // syntax of the cores it names, which must outlive the attachment; any other
  // core's code is disassembled as words. Attaching to a processor that has a
  // trap handler fails a CHECK. Detaching removes every module and the stop.
  // The processor's destructor detaches it too, so either may go first.
  void Attach(Processor* processor, absl::Span<const DebugSyntax> syntax);
  void Detach();
  bool IsAttached() const;

  // Modules. Adding a module with an id already used replaces it, and
  // removes any module whose segments it overlaps.
  absl::Status AddModule(int id, DebugModule module);
  void RemoveModule(int id);

  // Returns what the address is, or nullopt if no module holds it.
  std::optional<DebugAddressInfo> FindAddress(DebugAddress address) const;

  // Returns every address `location` is in the current modules: none, if it
  // is in none of them.
  absl::StatusOr<std::vector<DebugAddress>> Resolve(
      const DebugLocation& location) const;

  // Breakpoints, by id. One on a location no module has is pending. Without
  // `cores`, a relative one stops its module's cores, and an absolute one
  // every core. Ids are kept through Detach and Attach.
  int AddBreakpoint(DebugLocation location, std::optional<uint8_t> cores = {});
  void RemoveBreakpoint(int id);
  void EnableBreakpoint(int id, bool enabled);  // Enabled when added.
  std::vector<DebugBreakpoint> GetBreakpoints() const;
  std::vector<int> FindBreakpoints(DebugAddress address) const;

  // Execution. These arm a stop, and the host runs the processor as it
  // always does; Execute returns early at the stop.
  void BreakAll();         // Before the next instruction any core runs.
  void Break(int core);    // Before `core`'s next instruction.
  void Step(int core);
  void StepOver(int core);
  void StepOut(int core);
  void Continue();         // Clears the stop, so the host runs on.
  const DebugStops& GetStops() const;

  // Disassembles `count` instructions from an address with a core's syntax,
  // each with its address, size, and text.
  std::vector<DebugInstruction> Disassemble(int core, DebugAddress address,
                                            int count) const;
};

// Finding a module's files, for a host that wants to.
absl::StatusOr<ProgramMap> FindMap(gb::FileSystem& file_system,
                                   absl::Span<const std::string> places,
                                   std::string_view module_name);
class SourceFiles { ... };  // Reads and keeps a map's source files, at their
                            // paths or found in folders, and holds the text
                            // of those the host adds itself.
```

- **The host runs the processor**, not the debugger. The debugger only says
  when to stop, through the cores' traps and its trap handler, so it fits any host's loop (a
  game's, or the Ozzy's pacing) without taking it over.
- **The debugger outlives its processors.** A host keeps one, and attaches it
  to each processor it makes, as the Ozzy app does at each power on, so
  breakpoints carry over with nothing to copy. Modules don't, as they describe
  one processor's memory. Most processors run one instruction set on every
  core, which is one `DebugSyntax` for `kAllCores`.
- **Modules** are kept in memory order for lookup. The newest wins where
  segments overlap, and adding one drops any it overlaps, so a program loaded
  where another was doesn't leave a stale module behind.
- **`Resolve` can find several addresses**, as one location can be in several
  places: a label or source line given without its module, in each module
  that has it (two programs built from one library's source); one module
  name loaded more than once (a program the OS runs on two cores, each its own
  module); and a line of a file included more than once, which each include
  writes. (A line in a macro's definition is not one: a map puts everything a
  macro's use writes at the line that uses it, so a line that writes several
  statements in a row is one place, at the first, which the map marks with
  `Statement::continues`. A file included twice in a row is still two places,
  though its lines' statements can be next to each other.) A breakpoint is set
  at each. A command that needs one address, such as `mem`, fails if there are
  several, listing them, so the user can name the module or give an address.
- **Breakpoints** are kept as the `DebugLocation` they were set with, never as
  an offset in a segment. A relative one matches modules by name, so it
  follows a module reloaded with a new id or at a new address.
- **What the handler checks** is only absolute: whenever a breakpoint or a
  module changes, every breakpoint is resolved again into physical addresses,
  collapsed into a sorted list for each core of the addresses it stops at,
  which a trap searches. A session has a handful of breakpoints, so that is a
  few comparisons in memory that stays in the cache, however the breakpoints
  were written. A table of a bit for each word of a bank (8 KiB a bank) is one
  load, but larger; CL5 measures both, with 1, 10, and 100 breakpoints, and
  keeps the table only if it is clearly faster. The debugger keeps the trap set
  on each core whose list isn't empty, and clears it on the others, so only the
  cores that can stop are asked.
- **Stops** are gathered through the cycle: the handler records why each core
  it stops stopped, and the processor's stopped cores say which did. A stop
  ends every step and break (at `OnStopped`, so none armed before it lingers),
  and leaves the trap set only on cores with breakpoints. Its reasons are
  cleared when the processor resumes (`OnResumed`).
- **Steps** set the trap on the core until the stop. `over` and `out` let the core
  run on at each trap until they reach where they stop, so they cost a call
  per instruction on that core. `out` keeps the core's `SP` and `IP` at each
  fetch, to tell at the next whether the instruction between returned.
- **Breaks** from the debug port name a core, so `Break(core)` stops that
  core's next instruction, as a step does. `BreakAll` stops every core's.
- Reading registers and memory while stopped takes no locks: registers through
  `CpuCore::GetRegisters`, and memory through `MemoryBank::GetMem` (const),
  which reads the bank's own words, not a memory-mapped device's. A lock
  request would wait until the processor runs again: a stopped core holds its
  `CODE` bank's lock and prevents locks on itself, and any core partway through
  an instruction may hold others.
- A program `ProgramLoader` loaded is added with a function that turns its
  `LoadedProgram` and map into a `DebugModule`.
- **`FindMap`** looks in each place in order: a map file whose name is the
  module's with the extension `.oz3m`, or a folder holding one, in any case.
  **`SourceFiles`** reads each source file once, when first asked for its
  lines (a span, empty for a file that doesn't read), and forgets every file
  once a module is given a new map, as a rebuild may have changed them, so
  each is read again. `SourceFiles::AddFile(path, text)` holds text the host
  gives it as the file maps name `path`: its lines are returned without
  reading a file, and are kept when the rest are forgotten. Neither is used by
  `Debugger` itself.

**Brittleness:** while attached, the processor holds the debugger as its trap
handler, a raw pointer, and the debugger holds the processor. Neither order of
destruction leaves either dangling: the debugger's destructor detaches it, and
the processor's tells it to (`OnProcessorDestroyed`). A processor has one
handler and a debugger one processor, both `CHECK`ed. What remains for the
host is that the instruction set syntax it attaches with outlives the
attachment, as it does when it is the instruction set's own, kept for the
program's life.

### The debug port (devices/debug_port)

A new device library, `devices/debug_port` (`oz3_devices_debug_port`), in tier
1, using `core`, as the other devices do. Its tests use `oz3_devices_testing`.

```
struct DebugPortModule {
  int id = 0;
  int drive = -1;
  std::string name;  // Unpacked, with its dot ("OZOS.SYS"), if it has an
                     // extension.
  uint8_t cores = kAllCores;  // The cores it may run on, at least one.
  std::vector<DebugPortSegment> segments;  // Bank, address, size in words.
};

struct DebugPortUnloaded {
  int id = 0;
};

struct DebugPortBreak {
  int core = 0;
};

// A record: a module loaded, a module unloaded, or a break.
using DebugPortRecord =
    std::variant<DebugPortModule, DebugPortUnloaded, DebugPortBreak>;

using DebugPortCallback = absl::AnyInvocable<void(const DebugPortRecord&)>;

class DebugPort final : public Device {
  // In the processor's context, as the power control's callback is.
  static GB_CONTEXT_CONSTRAINT(kConstraintDebugPortCallback, kInOptional,
                               DebugPortCallback);

  // The modules loaded and not unloaded, by id.
  const absl::flat_hash_map<int, DebugPortModule>& GetModules() const;
};
```

- Records stream through the port, as every device's arguments do, rather
  than the device reading them from memory: a device works through its ports,
  interrupts, and memory maps, and only a coprocessor reaches further into
  memory. Every field is a whole number of words, so a program can send a
  record from memory or from registers. The device keeps the record so far,
  knows where it ends from its kind and segment count, and checks its fields
  once its last word comes.
- The callback is optional, so a host that doesn't debug needs nothing in its
  context. It is called from inside `Processor::Execute`, so it must not run or
  destroy the processor.
- It is a device of its own, not part of the debugger, so a host can use it
  without the debugger, and the debugger without it.

### The Ozzy (ozzy/machine)

- `Ozzy` creates a `DebugPort` on port 5, and its machine table entry.
- `Ozzy::Run` returns the cycles run when the processor stops early, and drops
  the time left over.
- `boot_rom.oza` lays its record out in its ROM, starts it with `OUTS.ID`, and
  writes the rest with `OUTR.IW` in a loop on `S`. `loader.oza` has no room for
  that (it fills its 222 words exactly), so it writes its record with `OUT` and
  `OUTR` without waiting for each word, which the debug port's timing allows:
  the name from its words for `OPEN`, and the rest from registers. The boot ROM
  waits with `TSTP` for the last word to be taken before starting the code;
  the loader needs no wait, as the port takes the last word long before the OS
  runs, which leaves it 3 words of slack.
- `OzzySettings` reads the config's `debug` map, and keeps its `maps` as paths,
  resolved as an image's are. The machine doesn't use them.

### The panel's layout (ozzy/ui, ozzy/app, ozzy/term)

```
// oz3/ozzy/ui/view.h
enum class ViewArea {
  kHeader, kFooter,        // Rows across the console, stacked.
  kMain,                   // The space the others leave.
  kLeft, kRight, kBottom,  // Around the main view, in tabs, split.
  kFloating,               // Over the rest, centered.
};

// Where a view is: its area, the tab it is in (none in the header, footer,
// main, and floating), and its order in the tab or stack, lowest first (top,
// or left).
struct ViewPlacement {
  ViewArea area = ViewArea::kMain;
  std::string tab;
  int order = 0;
};

enum class ViewBottomLayout { kFull, kBetween };

// oz3/ozzy/ui/view_set.h
class ViewSet {
  // As now, and a view's placement given with it, which the set keeps.
  ViewRegistration Add(View* view, ViewPlacement placement);
  void SetPlacement(View* view, ViewPlacement placement);

  void SetAreaShown(ViewArea area, bool shown);  // Left, right, or bottom.
  bool IsAreaShown(ViewArea area) const;
  void SetBottomLayout(ViewBottomLayout layout);
  ViewBottomLayout GetBottomLayout() const;
  std::vector<std::string_view> GetTabs(ViewArea area) const;  // Shown ones.
  void SelectTab(ViewArea area, std::string_view tab);
  void SelectNextTab(ViewArea area, bool backward);
  std::string_view GetSelectedTab(ViewArea area) const;
  std::vector<const View*> GetDrawnIn(ViewArea area) const;  // In order.
  std::optional<ViewArea> GetFocusArea() const;
  ...
};
```

- **Placement moves from `View` to the set**, which keeps each view's, so the
  app can place a view again, as it does the memory and log views when the
  bottom's layout changes. A view still says what size it prefers
  (`GetPreferredTextSize`), now in both directions.
- **Borders move to the layout.** `View` keeps a `ViewBorder` only for a
  floating view; the tiled views lose theirs (the log's frame is now its
  area's). A frontend frames the areas and splits, writes the tabs' names in
  the top lines, and draws the focused area's frame in double lines
  (`ViewSet::GetFocusArea` says which area has focus, by its view's
  placement).
- **The tool views are the panel**, as now: everything but the main view, which
  the panel key shows and hides as a group. The areas' shown state, the
  bottom's layout, and each area's selected tab are the set's, and change its
  stamp, so a frontend redraws.
- **`LayOutConsole`** (ozzy/term), which takes the `ViewSet`, and gives each
  place the border it draws, places the header's views from the top row
  down and the footer's from the bottom row up, then the bottom, across the
  rows left (full) or after the left and right (between), then the left and
  right columns, and gives the main view the rest, each inside its frame. In
  each area, it splits the selected tab's views, with a line between each.
  `ComposeConsoleText` draws the frames, the shared lines and where they meet,
  the tabs' names in the top lines, and the focused area's frame in double
  lines.
- **`OzzyApp`** places the status in the header, the prompt in the footer, and
  the log in the bottom; registers `view`, `area`, and `layout`, with `area`'s
  and `layout`'s hot keys; and has the tab keys among the panel's hot keys,
  which it already takes only while the panel is open. `status` and `log`
  become `view status` and `view log`, and the manual's panel section says so.
  The `CommandRegistry` (ozzy/ui) gives a hot key arguments
  (`CommandHotKey`), so `area`'s keys each name an area, and Ctrl+L stays
  `view log`.
- The fake frontend lays nothing out, so the app's tests only see the set.

### The app's structure (ozzy/app)

`OzzyApp` was one class holding everything: the command line, the panel, the
Ozzy's power, and the frame. Its only state was whether the host was on, which
it checked wherever that mattered. Break mode makes three states that differ
in what a frame does, which commands there are, which views there are, and
where keys go, so the app becomes these parts, each in its own files with its
own tests:

- **`Panel`** is the host's controls, and knows nothing of the Ozzy or of the
  app's states. It owns the `ViewSet`, the `CommandRegistry`, and its own
  views (the status, log, prompt, and error), and is given the main view to
  add, which is the machine's. It takes each frame's keys and gives each to
  the first that takes it (the quit and panel keys, a modal view, its hot
  keys, then the view that has focus), runs a line entered at the prompt,
  adds what a command says to the log and shows its error, opens and closes,
  and registers its own commands: `view`, `area`, `layout`, `help`, and
  `quit`. Whatever else adds a view, registers a command, or writes to the
  log gets the `ViewSet`, the `CommandRegistry`, or the `LogView` from it.
- **`DiskCommands`** registers `insert`, `eject`, and `drives`, on the
  `OzzyHost` and the `CommandRegistry` alone, as they apply in every state.
- **`OzzyHost`** is the Ozzy, its power, its disks, and its debugger, as now.
- **The states** are `gb::GameState`s in a `gb::GameStateMachine`, each in its
  own files. The machine's context holds what they share, each under its own
  type: the `OzzyHost`, the `Panel`, its `ViewSet`, `CommandRegistry`, and
  `LogView`, the `MachineView`, the stats, and the power on callback. Each
  state's contract names only those it uses, and no state knows of `OzzyApp`.
  - **`OffState`:** the Ozzy is off. It opens the panel as it enters, so a
    shutdown, or a power on that failed, leaves the panel ready, and
    registers `on`, which changes to `OnState`.
  - **`OnState`:** the Ozzy is on. As it enters, it powers the host on,
    unless `on` did, to say whether it could; if that fails, it shows the
    error and changes to `OffState`. Otherwise it calls the power on
    callback, attaches the Ozzy to the machine view,
    registers the commands that need an Ozzy (`off` and `restart`, and from
    their CLs `break`, `bp`, `module`, and `mem`), and enters `RunState` as
    its child. As it exits, it drops them, detaches the Ozzy, and powers the
    host off. So everything that exists only while the Ozzy is on is paired
    in one place, and `RunState` and `BreakState` hold only what differs
    between them.
  - **`RunState`**, a child of `OnState`: each update runs the host for the
    frame's time, at most `kMaxRunTime`, and adds to the stats and the speed.
    A program's shutdown logs its exit code and changes to `OffState`; its
    restart restarts `OnState` (`OnState::Restart`), as `restart` does; and
    from CL9, a stop changes to `BreakState`.
  - **A restart** stays in `OnState` and its child: it powers the host off
    and on, calls the power on callback, and attaches the new Ozzy, and a
    power on that fails changes to `OffState`. A state that passes through
    another to enter `OnState` again would have `RunState` entered again in
    the same update, which `gb::GameStateMachine` updates again, running a
    second Ozzy in the frame.
  - **`BreakState`**, a child of `OnState`, from CL9 (see The app's debugger).
- **`OzzyApp`**, the `gb::Game`, is left with the command line and the config
  file, building the parts above and the frontend, and the frame: it gives
  the frontend's keys to the panel, updates the state machine, writes the
  status, and shows the views. It still writes the error that stopped it and
  the stats.

What follows from it:

- **Nothing asks which state is active.** A state changes what is registered
  and what a frame does, as it enters and exits.
- **A command exists while it applies**, as the debugger's do. So `on` is a
  command only while the Ozzy is off, and `off` and `restart` only while it
  is on, and `help` lists what can be run now. Today each is always there,
  and fails with `The Ozzy is on already.` or `The Ozzy is off already.`,
  and `restart` powers on an Ozzy that is off.
- **State changes are the state machine's.** A command's handler asks for
  one, and the machine makes it in the update that follows in the same
  frame, exiting and entering in order. The app never forces one.
- **The status** is the host's line, which the app writes (on or off, the
  clock rate, and the drives), with a part the active state sets: the speed
  while it runs, and the stop while it is stopped.
- **The app's tests** (`ozzy_app_test.cc`, through the fake frontend) stay as
  they are, as they test what the user sees, and show that the new structure
  keeps it. `Panel` is tested alone with fake views, and each state on a
  state machine whose context the test fills.

### The app's debugger (ozzy/app)

- **`OzzyHost`** keeps one `Debugger` for its life, and attaches it to each
  Ozzy as it powers on, with the default instruction set's syntax for every
  core, so the breakpoints carry through power cycles in the debugger. It
  keeps the maps `module map` gave, and puts the debug port's callback in its
  context (`kScoped`, as its power callback). In the callback, it turns
  a loaded record into a module, finding its map as above (reading the disk
  through the drive's disk while the Ozzy runs, and the config's `maps` with
  `FindMap`), and an unloaded record into removing it. A break record calls
  `Debugger::Break(core)`. `RunResult` says whether the machine stopped.
- **Built-in source.** `AssembleProgram` takes the name of its text's file,
  which its errors and its map give it ("program" when it is given none). The
  Ozzy assembles its boot ROM as `<boot_rom.oza>` and its default loader as
  `<loader.oza>`, and `ozzy/machine` gives each one's name and source text.
  The host adds both to its `SourceFiles` (`AddFile`), so the code view shows
  their source wherever their own maps are used: always for the boot ROM, and
  for a loader that is the default one and has no other map.
- **Break mode** is `BreakState`, a child of `OnState` (see The app's
  structure), in its own files. Its contract is the host, for the debugger and
  the processor, and the panel, command registry, log, machine view, the
  status's part, and the debugger's views. As it enters, it writes where each
  core that stopped is to the log, without showing the log, pauses the machine
  view, opens the panel if it is closed (through `Panel::OpenForStop` from
  CL13), and registers its commands and hot keys through `CommandRegistration`;
  as it exits, it drops them. `continue` and the steps arm the debugger and
  change to `RunState`, which runs the Ozzy until the next stop. Neither closes
  the panel: once open, it stays open until it is closed by hand, and nothing
  tracks what opened it. Each resume also asks the panel to give the machine
  view focus once it takes keys (`Panel::FocusMainViewOnceItTakesKeys`), which
  the panel settles as it takes the next frame's keys: if the Ozzy ran on, the
  machine view takes keys and gets focus, and if the step stopped again, it is
  paused, and focus stays. A stop moves focus off the paused machine view to the
  prompt, and from CL13 to the code view, as it does from a panel the stop opens
  (`Panel::OpenForStop`, the one rule for focus at a stop). Power changes move
  no focus. A restart leaves the new Ozzy unstopped, so at its next update
  `BreakState` changes to `RunState`, leaving the panel as it is. It gives the
  debugger's views the stop as it enters, and freezes them as it exits (see The
  views). `break` is `OnState`'s, as it applies while the Ozzy runs.
- **Hot keys while the panel is closed:** a hot key is the panel's while the
  panel is open, or while the main view takes no keys, as when the Ozzy is
  stopped. While the Ozzy has the keys, only a hot key marked for it
  (`CommandHotKey::always`) is the panel's, which `break`'s is. A frame whose
  typed keys ran such a hot key drops its key changes, so a program never sees
  the key. So the panel knows of the main view, and not of break mode.
- **Commands** turn their arguments into the debugger's actions, with the
  library's text functions for locations and what they print. A command with
  sub-commands (`bp`, `module`) is one registered command, whose grammar is a
  group of alternatives, each starting with its sub-command's name, so the
  `CommandRegistry` needs no change for them. Its usage and help list each
  sub-command.
- **The registry's lexer** (ozzy/ui) gains the symbols a location uses (`[`,
  `]`, `@`, `#`, `+`, and the rest of the usual punctuation), where it has only
  `:` now. A symbol used where a command doesn't expect it is then a parse
  error rather than a lexer error, which says as much. Identifiers are still
  read in lower case, so labels are matched in any case, and module names,
  which are strings, are compared in any case.
- **The views** (`ModulesView`, `CodeView`, `RegistersView`, and
  `MemoryView`) only read the debugger and the processor, and source lines
  through `SourceFiles`. They are tool views, so the panel's key closes them
  with the rest. `DebuggerViews` owns them, and the debugger's open or closed
  state, closed at first, and registers `debug`, which opens and closes it,
  for its life. It adds the views to the view set for the app's life, all
  shown, and enables them while the debugger is open (`ViewSet::SetEnabled`):
  a disabled view isn't drawn and takes no focus, whatever `view` last set,
  so opening and closing changes no view's own shown state, area, tab, or
  focus. What the views show is one `DebugTarget` (`debug_target.h`), which
  `DebuggerViews` owns, and each view is given at its construction and reads
  at its `Update`: the Ozzy's state, off, running, or stopped in the debugger
  (the only state with the debugger and the processor), and the current core.
  What a view keeps of an earlier stop is its own. The code view is also given
  the host's debugger, for its modules, maps, and breakpoints, and the host's
  `SourceFiles`, as its source needs no stop: only its disassembly and its
  next instruction read the target's processor. `DebuggerViews` is given the
  Ozzy's power and stops in four calls, which set it:
  - `SetRunning()`, from `OnState` as it powers the host on: the Ozzy is
    running, with no stop yet.
  - `Show(debugger, processor, core)`, from `BreakState` as it enters: opens
    the debugger if it is closed, and sets the Ozzy stopped; from CL13, it
    also shows the code view at the stopped line, the only view a stop
    shows, and returns it for `Panel::OpenForStop`, which focuses it where
    the Ozzy had the keys. `SetCore(core)`, from `core`, makes another core
    the current one.
  - `EndStop()`, from `BreakState` as it exits: a stopped Ozzy is running
    again, so the views keep what they show, and the registers and memory
    views draw it faint and take no keys, as the Ozzy runs on. An Ozzy that
    is off stays off, whichever state exits first.
  - `SetOff()`, from `OnState` as it powers the host off (in a restart, and
    as it exits): the Ozzy is off, and `DebuggerViews` updates its views
    then, so none keeps the old Ozzy's stop, even when a restart powers it
    on again before the view set next updates them.

  So the target holds a processor only while it is stopped, and the views
  read nothing else of it. `view` shows
  and hides a debugger view by its name, open or closed, as it does any view,
  and nothing keeps a list of them but the view set: `view` names the views
  in the header and the tabbed areas (not the main view, the footer's prompt,
  or a floating view), and without a name lists them. A disabled view is
  only shown or hidden, for when it is enabled, and `view` says so. While the
  Ozzy is stopped, the machine view takes no keys, so F6 passes over it.
  `CodeView` keeps its selected line's address, which `bp toggle` and `bp
  switch` read, and `MemoryView` the address of its first row.
- **Placing them:** the modules view is on the left; the code and registers
  views in a `Debug` tab on the right; and the memory view on the bottom, in a
  `Memory` tab of its own in both layouts, as the log is too narrow beside it
  in the between layout.
- `break`, `bp`, `module`, `code`, and `mem` are registered by `OnState`,
  while the Ozzy is on (`bp`, `module`, and `mem` as `DebugCommands`, which
  it creates), as they only read the debugger (`mem` says it needs a stop while
  the Ozzy runs); `debug` by `DebuggerViews`, for the app's life; and the
  others by `BreakState`, only in break mode.

### To confirm

- **CL1:** where in `CpuCore` the check goes so a stop adds no cycle, both
  before an ordinary fetch and before an interrupt handler's first (which goes
  from `kStartInterrupt` to `kFetchInstruction` without `StartInstruction`), and
  how resuming skips the check at the instruction it stopped before.
- **CL1:** what the other cores' registers show at a stop, as a core runs a
  whole instruction's microcode in one `Execute` and is ahead of the processor.
  Whether the views can say "partway through" from `CpuCore`'s state alone.
- **CL1:** where a core takes the trap it was given, so it is at the start of
  every instruction, interrupt handlers' first included.
- **CL4:** what paths a map holds for its source files (as given to the
  assembler, or resolved), and so where `SourceFiles` looks first.
- **CL5:** that `out`'s test (`SP` above where it started, and `IP` the word
  just popped) holds for the default instruction set's `RET`, `RET.A`, `RETC`,
  and `IRT`, and isn't met by `FEND`, `POP`, or `MVQ` to `SP`.
- **CL6:** how soon the device takes each word of a record, and when the host
  has the record.
- **CL7:** that the default loader has room for its record and the code that
  writes it (15 words of record after its kind, an `OUTS.ID` start, an
  `OUTR.IW` loop, and a `TSTP` wait, a few words more than one `OUTS` of an
  address) within its 224 words, and what changes in the boot
  ROM's and the loader's tests that count cycles.
- **CL8:** that a file can be read from a disk in a running drive, from the
  host, without disturbing the drive.
- **CL11:** which box characters join a double frame to the single lines it
  meets, where Unicode has no mixed junction for a cell, and whether a line
  two areas share is drawn double when either has focus.
- **CL19:** that a state which changes state as it enters (`OnState` after a
  power on that fails, and `RestartState`) is exited and its sibling entered
  within the same update, and whether a restart is better done inside
  `OnState` than through `RestartState`.
- **CL19:** that `on`, `off`, and `restart` being commands only in the states
  where they apply reads well in the panel, where a command that isn't there
  is reported as unknown.
- **CL10:** that Ctrl+Alt with an arrow reaches the app from Windows' console
  and the common terminals (the terminal key reader decodes xterm's modified
  arrows), and isn't AltGr typing a character on some layout.

## CLs

CL1, CL2, CL3, CL6, and CL10 can start at once.

### CL1 [x] core, manual: Stops

Depends on: nothing.

- `TrapHandler`, `Processor::SetTrapHandler`, `Processor::SetTrap` and
  `CpuCore::SetTrap`, `Execute` returning the cycles run, and
  `GetStoppedCores`. A core whose trap is set traps before each instruction
  (`State::kTrap`), and stops the processor unless the handler lets it run
  on.
- `ProgramLoader`'s comment no longer names `ProgramDebugger`.
- Manual: the `T` flag is removed, and stops are added to Specifications.
- Unused, so no visible change but the `T` flag's removal: bit 8 of `ST` is
  reserved.

**Verify**
- Standard checks (see CLAUDE.md).
- Unit tests: a trap before an ordinary instruction, an interrupt handler's
  first, and after a reset; a trap stopping before every instruction without
  a handler; a handler stopping at one address and letting the core run on at
  the others, cycle for cycle as a run without traps; two cores
  stopping in the same cycle, and the stopped cores reported; resuming running
  cycle for cycle as a run with no stops (registers, memory, and each core's
  cycles compared, with several cores contending for a bank); an idle core
  never stopping; the trap set and cleared on several cores at once, taking
  effect at each one's next instruction, and not in `ST`; the handler told
  when the processor is destroyed.
- Performance: a long run of the default instruction set's tests, before and
  after, with no core's trap set.

### CL2 [x] program: Segment placements

Depends on: nothing.

- `LoadedProgram` gains each segment's bank and start address.

**Verify**
- Standard checks.
- Unit tests: placements for fixed and any-page segments, and several banks.

### CL3 [x] cli/asm, manual: Map and listing extensions

Depends on: nothing.

- `oz3asm` writes `.oz3m` and `.oz3l`, and the manual, docs, and comments that
  name the old extensions change.

**Verify**
- Standard checks.
- Unit tests: `oz3asm`'s tests with the new extensions.

### CL4 [x] debugger: Modules, locations, and files

Depends on: CL2.

- The new library: `Debugger`'s construction, attaching and detaching, modules
  (add, replace, overlap, remove), `FindAddress`, `DebugLocation`, `Resolve`,
  the text functions, `Disassemble` with `DebugSyntax`, the function for a
  `LoadedProgram`, `FindMap`, and `SourceFiles`.
- CLAUDE.md: the library, its tier, and its dependencies.

**Verify**
- Standard checks.
- Unit tests: lookup with and without maps, overlapping modules, absolute and
  relative locations resolved in several modules, a label in several modules,
  a line in a macro's definition and a file included twice, modules dropped
  at detach, the processor destroyed first and the debugger first, locations
  parsed and formatted (each place with and without a module, a module name
  with any printable character, a label that is also a module's name, and a
  segment's offset beside a file's line), disassembly with the default
  instruction set, and maps and sources found in a memory file system by file
  and by folder.

### CL5 [x] debugger: Breakpoints and steps

Depends on: CL1, CL4.

- Breakpoints (set, pending, recomputed as modules change, on a module's cores
  or given ones, found by address, enabled and disabled, and kept through
  detaching and attaching again), `BreakAll`, `Break`, `Step`, `StepOver`,
  `StepOut`, `Continue`, and `GetStops`.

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
  without, cycle for cycle; breakpoints stopping a processor attached after
  the one they were set on; a disabled breakpoint stopping nothing, and
  stopping again once enabled.
- Performance: the handler's sorted lists against a bit table, with 1, 10, and
  100 breakpoints, keeping the table only if it is clearly faster.

### CL6 [x] devices/debug_port, manual: The debug port

Depends on: nothing.

- The device, its factory and settings, its records, its table, and its
  callback.
- Manual: `3.7-Debug-Port.md`, and the list in `3-Devices.md`.
- CLAUDE.md: the library, its tier, and its dependencies.

**Verify**
- Standard checks.
- Unit tests, with `DeviceProgramTest`: each kind of record, a name with
  characters a disk doesn't allow, a record replaced, unloaded, and out of
  range, each word taken the cycle after, a record added with its last
  word, a start dropping a record in progress, the table, and no
  callback in the context.

### CL7 [x] ozzy/machine, manual: The debug port in the Ozzy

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

### CL8 [x] ozzy/app: The app's debugger

Depends on: CL5, CL7.

- `OzzyHost`'s debugger, attached at each power on, its modules from the debug
  port with their maps, `module map`'s maps kept through power cycles (the
  boot ROM's map is always its own), and `RunResult`'s stop.
- CLAUDE.md: `ozzy/app`'s new dependencies.

**Verify**
- Standard checks.
- Unit tests: booting a disk with `OZOS.SYS` and `OZOS.OZ3M` gives the boot
  ROM, loader, and OS modules with maps; a map found in the config's `maps`
  instead; a disk with its own loader, which gets no map; a breakpoint in the
  OS set before power on stops it, and again after a restart; a program
  without a map; a map for the boot ROM's name refused.

### CL18 [x] ozzy/app: The panel

Depends on: nothing.

- `Panel`, taken out of `OzzyApp` with no change in behavior: the view set,
  the command registry, the status, log, prompt, and error views, key
  routing, running a line, the log and the error, opening and closing, and
  `view`, `area`, `layout`, `help`, and `quit`.
- `DiskCommands`: `insert`, `eject`, and `drives`.
- CLAUDE.md, and the summaries in `app-structure.md` and `panel.md`, where
  they describe `OzzyApp`.

**Verify**
- Standard checks.
- The app's tests pass unchanged.
- Unit tests of `Panel` alone, with fake views: each key's route (the quit
  and panel keys, a modal view, hot keys only while it is open, focus and tab
  keys, the focused view), a line run and logged, a command's error shown,
  opening and closing with focus, and each of its commands. Unit tests of
  `DiskCommands` on a host.

### CL19 [x] ozzy/app, manual: The app's states

Depends on: CL18.

- The state machine, with `OffState`, `OnState`, and `RunState`, each in its
  own files with its own contract, and a restart inside `OnState`. `OzzyApp`
  is left with the command line, building the parts, and the frame.
- `on` only while the Ozzy is off, and `off` and `restart` only while it is
  on.
- Manual: the panel's commands. `app-structure.md`'s summary, which says the
  app has no state machine.

**Verify**
- Standard checks.
- The app's tests pass, changed only where `on`, `off`, or `restart` is typed
  in a state that no longer has it.
- Unit tests of each state, on a state machine whose context the test fills:
  what each registers and drops, a power on that fails, a program's shutdown
  and restart, a restart whose power on fails, and the stats and speed of a
  run.

### CL21 [x] ozzy/ui, ozzy/app, manual: Command arguments, and hot keys while the panel is closed

Depends on: CL18.

- `CommandArgs`, which every command's handler takes: its parsed items, with
  `GetInt`, and `GetText` for the `Text` rule, a run of tokens with nothing
  between them read as typed, which a command hands a location in.
- The `CommandRegistry`'s lexer gains the symbols locations use, so the
  commands that take one (CL14's `mem`, and CL16's) need nothing more from it,
  and reads decimal integers itself (`%int`, `CommandArgs::GetInt`).
- `CommandHotKey::always`, and the panel's rule for hot keys while it is
  closed.
- Manual: what a command's line may hold, and when the panel's hot keys are
  its own.

**Verify**
- Standard checks.
- Unit tests: the lexer's new symbols and integers, `Text`, and the panel's
  hot keys with a main view that takes keys and one that doesn't.

### CL9 [x] ozzy/app, manual: Break mode and stepping

Depends on: CL8, CL19, CL21.

- `BreakState`, in its own files, and the status's stop. Without the views
  yet, a stop writes where it is to the log, without showing the log.
- `break`, registered by `OnState`, and `continue`, `step`, `over`, `out`, and
  `core`, by `BreakState`, with their hot keys.
- Manual: a Debugging section in Ozzy Computer, with stops and stepping.

**Verify**
- Standard checks.
- Unit tests, with the fake frontend: each command and hot key, break mode
  entered and left, the panel opened and closed with it, and keys not reaching
  the Ozzy while stopped. Unit tests of `BreakState` on a state machine whose
  context the test fills.
- By hand: stopping and stepping through the boot ROM and the default loader in
  `ozzyterm` (left for the user, and said so in the PR).

### CL16 [x] debugger, ozzy/app, manual: Breakpoint commands

Depends on: CL9.

- `bp`'s sub-commands (`set`, `clear`, `toggle`, `enable`, `disable`, `switch`,
  and `list`). Without the code view yet, `bp toggle` and `bp switch` need
  their location. A location in several places fails a command that needs
  one, listing them. They are `DebugCommands`, which `OnState` creates as it
  enters.
- `debugger`: `DescribeAddress` in `debug_text.h`, for the commands' text, so
  `ozzy/app` keeps no copy of the library's.
- Manual: the commands, in the Debugging section.

**Verify**
- Standard checks.
- Unit tests, with the fake frontend: each sub-command, `bp toggle` setting and
  clearing, `bp switch` disabling and enabling, a location in several places,
  and `bp` while the Ozzy runs and while it is stopped.
- By hand: setting breakpoints in the boot ROM and the default loader in
  `ozzyterm` (left for the user, and said so in the PR).

### CL26 [x] debugger, ozzy/app, manual: Module commands

Depends on: CL16.

- `module`'s sub-commands (`list` and `map`), in `DebugCommands`. `module map`
  calls `OzzyHost::SetModuleMap`, and refuses the boot ROM, whose map is built
  in.
- `debugger`: `FormatModuleName` in `debug_text.h`, a name as a location
  writes it.
- Manual: the commands, in the Debugging section.

**Verify**
- Standard checks.
- Unit tests, with the fake frontend: each sub-command, and `module map` kept
  through a power cycle.

### CL10 [x] ozzy/ui, ozzy/app, ozzy/term, manual: Areas and tabs

Depends on: nothing.

- `ozzy/ui`: `ViewArea`, `ViewPlacement` as a struct kept by the `ViewSet`,
  the areas' shown state, the bottom's layout, tabs, and the area with focus.
  Borders only on floating views, the tiled views' dropped. Hot keys with
  arguments in the `CommandRegistry`.
- `ozzy/app`: the status in the header, the prompt in the footer, and the log
  in the bottom. `view`, `area`, and `layout`, with their hot keys (Ctrl+Alt
  with an arrow, only while the panel is open), the tab keys, and `status` and
  `log` becoming `view status` and `view log`.
- `ozzy/term` only maps the new areas onto what it lays out now (the header
  above the main view, and the rest below it), framing the areas' views as it
  frames a bordered view now, so the panel looks as it did.
- Manual: the panel's commands and keys in Ozzy Computer.

**Verify**
- Standard checks.
- Unit tests: placing and placing again, tabs selected by name and in turn,
  a tab whose views are all hidden passed over, the areas shown and hidden
  through the panel closing and opening, the stamp changed by each, the area
  with focus as focus moves, and the
  app's commands, their hot keys taken only while the panel is open, and the
  tab keys.

### CL11 [x] ozzy/term, manual: Areas in the terminal

Depends on: CL10.

- `LayOutConsole` and `ComposeConsoleText` lay out the header, footer, left,
  right, and bottom, in both layouts, with their frames, shared lines, tabs'
  names in the top lines, splits, and the focused area's double frame.
- Manual: the panel's layout in Ozzy Computer.

**Verify**
- Standard checks.
- Unit tests: each area alone and together, both layouts, one and several
  tabs, the selected tab's name inverse, splits of one to three views with
  preferred and filling sizes, the lines where frames and splits meet, focus
  moving the double frame, hidden areas, and the panel with only the header,
  footer, and bottom, as it is now. Sizes: every area at
  its preferred size with room to spare; areas held to what lets the main view
  fit, the right growing to its full width before the left past a quarter; and
  a console too small for the main view, every area at most a quarter.
- By hand: `ozzyterm`'s panel, switching layouts and areas (left for the
  user).

### CL22 [x] ozzy/ui, ozzy/app, manual: Disabled views, and `view` by name

Depends on: CL9.

- `ozzy/ui`: `ViewSet::SetEnabled`, `GetViews`, and `GetPlacement`. A
  disabled view isn't drawn, its tab isn't among its area's, and it takes no
  focus, keeping its own shown state; revealing it only shows it.
- `ozzy/app`: the panel's `view` finds a view by its name in the view set,
  lists the views without a name, and only shows or hides a disabled view,
  for when it is enabled.
- Manual: `view`, in Ozzy Computer's panel.

**Verify**
- Standard checks.
- Unit tests: a disabled view in the view set, drawn again as it was when
  enabled, and revealed while disabled; `view` naming only the views in the
  header and the tabbed areas, listing them, and on a disabled view.

### CL23 [x] core, debugger, ozzy/app, manual: Where a core is, as text

Depends on: CL9 (and CL22 only by the stack).

- `debugger`: `FormatCoreState` (`debug_text.h`), where a core is while the
  processor is stopped: at an address while it is before an instruction (as
  in its module, with its source line), partway through the instruction at
  an address, idle, waiting, starting an interrupt, or returning from one.
  Break mode's log and `core` say it, in place of break mode's own copy.
- `core`: where a core's instruction is, in every state
  (`CpuCore::GetInstructionBank` and `GetInstructionAddress`): the one it is
  partway through, as it was fetched, as its `IP` has moved past it, or else
  the one it fetches next. It replaces `GetTrapBank` and `GetTrapAddress`.
- Manual: what `core` says of a core, in the Debugging section.

**Verify**
- Standard checks.
- Unit tests: `FormatCoreState` for a core idle, at an address in a module
  with a map, partway through an instruction, and waiting; a core's
  instruction before it starts, at a trap, and partway through one whose
  microcode moves `IP`.

### CL24 [x] ozzy/app: The registers view

Depends on: CL23 (and CL11 for the view framework).

- `DebugTarget` (`debug_target.h`): the Ozzy as the debugger's views see it,
  which each reads at its `Update`: off, running, or stopped in the debugger
  (the only state with the debugger and the processor), and the current core.
  Its owner sets it with `SetOff`, `SetRunning`, `SetStopped`, and `EndStop`
  (which leaves an Ozzy that is off, off), and updates the views each time it
  sets the Ozzy off.
- `IsBetweenInstructions` (`debug_text.h`), on the same split as
  `FormatCoreState`: a core before an instruction, idle, or waiting.
- `RegistersView`, reading a `DebugTarget`: the current core's state,
  registers, flags, and banks, the registers four to a row where its width
  allows and otherwise two. At a stop it reads them, with `????` for a core
  that isn't between instructions; while the Ozzy runs on it keeps them,
  faint; and off, or running before a stop, it shows `????`, faint. Nothing
  constructs it outside its tests until CL12. Left and Right, a core of its
  own, and scrolling are CL31.

**Verify**
- Standard checks.
- Unit tests, with `view_testing.h`: the registers view off and running before
  a stop, at a stop in both layouts, its preferred size by width, a core
  partway through an instruction and an idle one, faint while running on and
  read again at the next stop, and back to `????` when off. A `DebugTarget`
  off, running, and stopped, and a stop that ends after off.
  `IsBetweenInstructions` with `FormatCoreState`'s tests.

### CL12 [x] ozzy/app, manual: The debugger's views, opened by `debug` or a stop

Depends on: CL9, CL11, CL22, CL23, CL24.

- `DebuggerViews`, which holds the debugger's views and where each goes, the
  debugger's open or closed state, `debug`, and the `DebugTarget` the views
  read, which it is given the Ozzy's power and stops to set: `SetRunning`
  from `OnState` as it powers the host on, `Show` from `BreakState` as it
  enters (which opens it), `EndStop` as it exits, and `SetOff` from `OnState`
  as it powers the host off, which updates the views. It adds CL24's registers view, in the `Debug`
  tab on the right. The machine view takes no keys while stopped, so F6
  passes over it.
- Manual: the debugger, `debug`, and the registers view, in the Debugging
  section.

**Verify**
- Standard checks.
- Unit tests: the debugger closed at first, opened and closed by `debug`,
  opened by a stop (again once closed), and staying open through `continue`,
  steps, runs, and restarts, with no view's shown state, area, tab, or focus
  changing, and the log never shown; the registers read at a stop, faint as
  the Ozzy runs on, and `????` before a stop, after a restart (the old
  Ozzy's stop gone, even before the view set updates), and after power off; F6 passing over the machine view; and `view` hiding
  the registers through later stops, with the debugger open or closed.
- By hand: the registers at a stop in `ozzyterm` (left for the user).

### CL20 [x] program, asm, debugger, ozzy/machine: Built-in source

Depends on: CL4, CL8.

- `AssembleProgram` takes the name of its text's file, which its errors and
  its map give it ("program" when it is given none).
- The boot ROM and the default loader are assembled as `<boot_rom.oza>` and
  `<loader.oza>`, and `ozzy/machine` gives each one's name and source text.
- `SourceFiles::AddFile`, for text the host holds.

**Verify**
- Standard checks.
- Unit tests: a named text's errors and map name it, and text given no name
  is still "program"; the boot ROM's and the default loader's maps name their
  files; an added file's lines returned for its path, ahead of a file of that
  path in the file system, and after `ForgetFiles`.

### CL32 [x] program, debugger: Change stamps, and a map's file

Depends on: CL20.

- `Debugger::GetModulesStamp` and `GetBreakpointsStamp`, and
  `SourceFiles::GetStamp`: each changes whenever what it stamps does (a module
  added, replaced, or removed, detaching included; a breakpoint added,
  removed, enabled or disabled, or resolved to other addresses; a file added,
  or files that were read forgotten), and never on a call that changes
  nothing. A view that reads them keeps the stamps it last read, and reads
  them again only when one differs, so a frame in which nothing changed costs
  it a few compares. Two stamps on the debugger, as a breakpoint change needs
  only the code view's marks read again, not its modules and source.
- `ProgramMap::GetFile(file)`: a source file's path, or empty if the map has
  no such file, so callers need no range check of their own.

**Verify**
- Standard checks.
- Unit tests: each stamp changes on each kind of change, and not on a call
  that changes nothing (a module that fails to add or isn't there to remove,
  a breakpoint enabled that is enabled or a module that resolves none, a
  breakpoint that isn't there, forgetting no files read); `GetFile` in range
  and out of it.

### CL35 [x] debugger, ozzy/app: Line ranges, statement starts, and instruction steps

Depends on: CL32.

- `Debugger::GetLineRanges(module, file)`: the code each line of a module's
  source file wrote, as a `DebugFileCode`, whose `GetLine(line)` gives a line's
  `DebugCode` (an address, a size within its bank, and whether a statement
  starts there). It holds two vectors, every line's code grouped by line and
  each line's start, each sized once, as each line's code is counted before it
  is placed, so a file's code is two allocations however long it is. The code
  view keeps it and reads it again only when the modules change.
- `Debugger::FindStatementStart(address)`: where the statement that wrote a word
  starts, the statement's own address even where it continues the one before it.
  The word before an instruction's statement start is the one before it, so no
  query of its own is needed for that.
- `Debugger::StepInstructions(core, address, count)`: the address `count`
  instructions on, as `Disassemble` reads them, from their forms' sizes alone,
  with no text, so the code view steps through disassembly without disassembling
  pages it doesn't show.
- `GetLineRanges` shares the segment arithmetic `Resolve` uses
  (`GetSegmentAddress`), whose results stay in their segments; and
  `StepInstructions` shares `Disassemble`'s checks and its rule that a word that
  is no instruction is one word long.
- `ValidateModuleMap(map, segments)`: whether a map fits a module, as one with a
  segment for each of the module's, none of whose statements passes the end of
  its segment, which `AddModule` asks of a module's map, and the host asks of a
  map before giving it to a module (`module map`, and the maps it finds for the
  debug port's modules), so a map that doesn't fit is an error to the user, or
  passed over for the next that fits, not a module refused.
- `GetRelativeLocation(debugger, address)` (`debug_text.h`): the location
  `FormatAddress` writes, as a location (a label and an offset, a segment and an
  offset, or the address where no module holds it or its name isn't printable),
  for the code view's selected location; `FormatAddress` writes it.

**Verify**
- Standard checks.
- Unit tests: a statement's start from a word partway through it and in a
  statement that continues another, and none where no statement wrote the word
  or no module or map holds it; each line's code in a file and an included one,
  a macro's continuing statements not starting, a file whose statements are out
  of line order, a line out of range on either side, and none for a file or
  module that isn't there, or by default; a map fitting a module's segments, and
  not with too few segments or a segment too small; a module whose map doesn't
  fit refused; in the host, `SetModuleMap` failing for a map larger than the
  module, leaving its map, and a debug port module whose only map is larger
  added without one; a relative location at a label, at a segment offset, in no
  module, and in a module whose name isn't printable; `DebugCode::Contains` at
  the end of a bank; stepping by instructions of one and two words, past the end
  of a bank, over words that are no instruction, and for a core with no syntax.

### CL27 [x] ozzy/app: The code view

Depends on: CL20, CL24, CL32, CL35.

- `CodeView`, reading a `DebugTarget` for the Ozzy's state and the current core,
  and the host's `Debugger` (modules, maps, and breakpoints) and `SourceFiles`
  for the rest. It shows a module's source where its map and file allow, whether
  the Ozzy is stopped or running, with the next instruction marked while stopped
  and each line's breakpoints, enabled or disabled. Code with no source is one
  line saying so (`No source at 0:2000.`), and with nothing to show, `The Ozzy
  isn't stopped.`, faint. It shows the next instruction, an address, or a file's
  line when asked (`ShowNextInstruction`, `ShowAddress`, and `ShowFile`), and
  selects it. Source whose module goes, or gets a new map, or whose file no
  longer reads, gives way to the next instruction, or to nothing. Off, it drops
  everything it shows at its own `Update`, as a restart powers the Ozzy on again
  before the view set next updates it. It keeps the code each line wrote, from
  `Debugger::GetLineRanges` (CL35), with the modules stamp it was read at,
  reading it again only for another file or once the modules change, so a step
  in the same file doesn't. It reads the modules, the source files, and the
  breakpoints again only when their stamps change (CL32), so a frame in which
  nothing did costs it a few compares. Source tabs stop every 4 cells. Nothing
  constructs it outside its tests until CL13.

**Verify**
- Standard checks.
- Unit tests, with `view_testing.h`: the text at a stop with source, without a
  map, and without source files; breakpoints enabled and disabled; an address
  and a file shown; source while the Ozzy runs and with no stop; a module with a
  new map or removed; source read again when the modules change; a file read
  again shorter, keeping the selection in it; a stop in the same file, and one
  after its module moved; a file that no longer reads; an Update that changes
  nothing unless the modules, the files, or the breakpoints did; tabs after text
  and after a two-byte character; and off, running before a stop, stopped,
  running on, off after a stop (dropped), and a restart (off and running with
  only the view's own Update between).

### CL28 [x] ozzy/app: The code view's disassembly

Depends on: CL27, CL35.

- The code view's disassembly, for code with no source, with the current core's
  instruction set, an instruction a line, with its address and any label there.
  It reads memory, so it is read only at a stop, and only when the selection,
  the size, or the core changes, or at a new stop. As the Ozzy runs on, it keeps
  the rows it last read, faint, and off, it gives way to nothing. Code with no
  source while the Ozzy runs, before a stop or after, is still one line saying
  so. A word partway through an instruction selects the instruction, and
  decoding reaches the start of one known to be an instruction's (the next, or a
  statement's, from `Debugger::FindStatementStart`, CL35), however the words
  before it decode, stepping back a statement at a time and checking each step
  from the instructions' sizes alone (`Debugger::StepInstructions`, CL35), so
  only the rows shown are disassembled. A module change, or a file that reads,
  gives disassembly its source if it has some now.

**Verify**
- Standard checks.
- Unit tests, with `view_testing.h`: disassembly at a stop without a map, and
  with a map and no source; a word partway through an instruction; data
  before the next instruction; a bank that is no memory bank's; an address
  with no source; faint while running on, read again at the next stop, and
  gone off and across a restart; none before a stop; giving way to source
  when its module gets a map, and when its file reads; no source while the
  Ozzy runs, following the modules.

### CL29 [x] ozzy/app: The code view's keys

Depends on: CL28, CL35.

- The code view's keys: Up and Down, Page Up and Page Down, Ctrl+Home and
  Ctrl+End, Home, Ctrl+Left and Ctrl+Right, and Tab. Source moves whether or not
  the Ozzy is stopped; disassembly moves only at a stop, and Home and switching
  to disassembly need one. Code with no source is disassembled at a stop to move
  through, stepping forward by the instructions' sizes alone
  (`Debugger::StepInstructions`, CL35), so a key disassembles only the page it
  shows. Focus finds it in the same place whatever the Ozzy is doing, as it is
  in a tab (CL36), and a key with nothing to act on (nothing shown, disassembly
  or Home while the Ozzy runs, Tab with nothing to switch to) does nothing.
- `GetSelectedLocation`: the selected line as a location, for `bp toggle` and
  `bp switch` (CL17), as relative as the view can write it, with its module's
  name: the source line (its file named by its name, or by its whole path where
  another file of the module has that name), in disassembly the address relative
  to its module as `GetRelativeLocation` (CL35) gives it, the nearest label and
  an offset or its segment and offset, or the address, which it also is where no
  module holds it, its module's name isn't printable, or a relative location is
  in other places too. A source line with no code at or after it in its file is
  no location.

**Verify**
- Standard checks.
- Unit tests, with `view_testing.h`: scrolling through source and disassembly,
  by lines, pages, and to the start and end; Home; moving between a module's
  files, and none past the first or last; switching to disassembly and back; the
  keys while the Ozzy runs, before a stop and after one, and none off; a key
  that does nothing leaving code with no source; a line shown out of view of a
  page's top, and another then shown in view of it, a third of the way down; the
  selected location at a source line, a label, a segment offset, and an address,
  in several places, and in a module whose name isn't printable, and of a file
  named by its whole path where another file has its name.

### CL13 [x] ozzy/app, manual: The code view in the debugger

Depends on: CL14, CL29.

- `DebuggerViews` owns CL27's code view, and adds it in the `Debug` tab, above
  the registers. A stop (`DebuggerViews::Show`) shows it at the stopped line,
  with its area and tab, even where `view` or `area` hid them, the only view a
  stop shows, and returns it for the panel to focus. `SetCore` shows the new
  current core's next instruction. As the view reads the host's debugger and
  `SourceFiles`, `OzzyApp` creates `DebuggerViews` after the host, and
  destroys it first.
- Focus at a stop is one rule in one place, `Panel::OpenForStop`, which
  `BreakState` calls as it enters, in place of CL9's opening the panel and
  `MoveFocusOffMainView`: it opens the panel if it is closed, and gives the
  code view focus where the Ozzy had the keys (the panel was closed, or the
  main view had focus), or the prompt where the view isn't drawn; it is in a
  tab, so the view set gives it keys whatever it says of them (CL36). Focus
  anywhere else stays, so a `step` typed at the prompt that stops again leaves
  focus there. `MoveFocusOffMainView` goes, as this replaces its one caller.
- The host's `SourceFiles` is always there, with the boot ROM's and the
  default loader's source added, and reads files only with a file system.
- Manual: the code view, and focus at a stop, in the Debugging section.

**Verify**
- Standard checks.
- Unit tests: the code view drawn with the debugger, and shown with its tab
  selected at a stop when hidden or another tab is selected; focus at a stop
  to the code view from the machine view and from a closed panel, and staying
  on the prompt and the log; nothing else shown or hidden at a stop; the view
  with no stop after a restart and a power off; the boot ROM's source at a
  break with no map or source file on the host; `OpenForStop`, also for a view
  in a tab that takes no keys; and the host's boot ROM and loader source
  without a file system, kept through power on.
- By hand: stepping through the boot ROM and the loader in `ozzyterm` (left
  for the user).

### CL17 [x] ozzy/app, manual: The code command and breakpoint keys

Depends on: CL13.

- `code <location>`, one of `DebugCommands` beside `bp`, `module`, and `mem`,
  so it is there whenever the Ozzy is on: it shows the one address the
  location is at in the code view (`DebuggerViews::ShowCode`), opening the
  debugger and showing the view and its tab, as `mem` does, whether or not
  the Ozzy is stopped. A source line is shown at the code it writes, as the
  debugger resolves it, so one that writes nothing shows the next that does.
- `bp toggle` (F9) and `bp switch` (Ctrl+F9) take their location as
  optional: without one, they act at the code view's selected line
  (`DebuggerViews::GetSelectedCode`, which is `CodeView::GetSelectedLocation`
  while the debugger is open). The hot keys are `bp`'s, so they are there
  whenever it is.
- Manual: `code`, and the keys, beside `bp`, `module`, and `mem`.

**Verify**
- Standard checks.
- Unit tests: `code` only while the Ozzy is on; at a label while the Ozzy runs,
  selecting its tab; at a source line that writes nothing; at an address with no
  source, kept as the Ozzy runs and gone at a restart; its errors; F9 and
  Ctrl+F9 at a source line and at a label in disassembly, and `bp toggle` at an
  address; and the keys with the debugger closed or the view showing no code.
- By hand: setting breakpoints from the code view in `ozzyterm` (left for the
  user).

### CL25 [x] ozzy/app: The memory view

Depends on: CL24.

- `MemoryView`, reading a `DebugTarget`: 8 words a row from its address,
  with their bytes as characters and the labels in its modules' maps, read
  while the Ozzy is stopped. While it runs, the view keeps what it read at the
  last stop, faint, or with nothing read says `The Ozzy isn't stopped.`,
  faint; off, it drops what it read and goes back to 0:0000. It takes keys
  only at a stop: rows, pages, memory pages (1000h words), banks, and Home.
  Nothing constructs it outside its tests until CL14.

**Verify**
- Standard checks.
- Unit tests, with `view_testing.h`: the view's text with memory across a
  module's end, labels, words of single and packed characters, and words with
  no memory; scrolling by rows, pages, memory pages, and banks, and Home; off,
  running before a stop, stopped, running on after a stop (kept, faint, and
  taking no keys), off after a stop (dropped), and a restart (off and running
  with only the view's own Update between); and its address kept through
  stops.

### CL14 [x] ozzy/app, manual: The memory view in the debugger

Depends on: CL12, CL25.

- `DebuggerViews` adds CL25's memory view on the bottom, in its own `Memory`
  tab in both layouts, shown at first as the debugger's views are; and
  `ShowMemory`, which `mem` calls. `mem`, one of `DebugCommands` beside `bp`
  and `module`, moves the view at a stop, opening the debugger and showing the
  view and its tab, and says it needs a stop otherwise. Its location is held
  to one address by the member `bp toggle` and `bp switch` use, so the error
  is the same text.
- Manual: the memory view and `mem`, in the Debugging section.

**Verify**
- Standard checks.
- Unit tests: the memory view on the bottom, in its own tab in both layouts,
  shown at first, and kept hidden by `view` through stops and `debug`; `mem`
  at a stop moving it and selecting its tab without showing the log, with an
  absolute and a relative location, and its errors; `mem` saying it needs a
  stop while the Ozzy runs, with the view faint and passed over by F6; the
  view saying it has no stop after a restart; `view memory` with the debugger
  closed and open; and `mem` only while the Ozzy is on.
- By hand: the memory view in `ozzyterm`'s layouts (left for the user).

### CL30 [x] ozzy/app: The modules view

Depends on: CL17.

- `ModulesView`, reading the host's `Debugger` and `SourceFiles`, and its
  `DebugTarget` only for whether the Ozzy is off, as it needs nothing of a
  stop: the modules in memory order, each with its name and id, and, while
  open, its map's source files, those that don't read faint, whether or not
  the Ozzy is stopped; and `No modules are loaded.` with none, or while the
  Ozzy is off, as a restart sets the target off before the host drops the old
  Ozzy's modules. Its `Update` reads the modules again only when the
  debugger's modules stamp or the target's being off changes, and lays out
  again when the `SourceFiles` stamp changes; whether a file reads is asked
  only for the rows it lays out, and at Enter. Its keys, which the view set
  gives a view in a tab whatever it shows: Up and Down, Right and Left to
  open and close a module (kept closed by name), and Enter, which calls back
  to show a file or a module's start, each doing nothing with no modules.
  Nothing constructs it outside its tests until CL15.

**Verify**
- Standard checks.
- Unit tests, with `view_testing.h`: modules with and without maps, opened
  and closed, a file that doesn't read, the selection moving and scrolling,
  the list following modules added, replaced, and removed, its one line with
  none, the old Ozzy's modules gone through a restart, and Enter on a file and
  on a module; no change from an `Update` when nothing moved, and files read
  only as their rows are laid out.

### CL15 [x] ozzy/app, manual: The modules view in the debugger

Depends on: CL30.

- `DebuggerViews` owns CL30's modules view, and adds it on the left, in a
  `Modules` tab, shown at first as the debugger's views are. A stop neither
  shows, hides, nor focuses it. Its Enter shows a module's start as
  `DebuggerViews::ShowCode` does, and a file's start through a new sibling,
  `ShowFile(module, file)`, which shows the code view and its tab where the
  file reads, opening nothing. Either gives the code view focus, as the user
  asked in review; `code`, which shares `ShowCode`, leaves focus where it is.
- Manual: the view and its keys in the Debugging section, the left in the
  debugger's group, and `modules` in the panel's views and in `view`.

**Verify**
- Standard checks.
- Unit tests: the view on the left, shown at first, and not shown or focused
  by a stop; `ShowFile` showing a file with the code view and its tab, and
  nothing for a file the module doesn't have; Enter on a module and on a file
  focusing the code view, and `code` not; and, in the app, Enter on the boot
  ROM's file and on its module at a stop, each focusing the code view.
- By hand: finding and stepping through the OS's files in `ozzyterm` (left for
  the user).

### CL31 [x] ozzy/app, manual: The registers view's keys

Depends on: CL24, and CL15 (it is built at the top of the stack: a view that
takes keys joins the focus order, which the focus tests and the manual of
every CL above CL24 cover, and the code view's core exists only there).

- While the registers view has focus, Left and Right change the core it
  shows, and only that: the view's core is its own. It shows the debugger's
  current core again whenever that changes (a stop on another core, or `core
  N`, which changes both).
- Up and Down, and Page Up and Page Down, scroll it when it doesn't fit, as
  the log view.
- Manual: the registers paragraph, and its keys.

**Verify**
- Standard checks.
- Unit tests: the keys, the view following the current core when it changes,
  scrolling at a size too small, and the focus order with the view in it.

### CL33 [x] ozzy/app: The registers view, the memory view, and the status line do no work at rest

Depends on: CL31.

- `DebugTarget::GetStopCount`: how many times the Ozzy has stopped, counted at
  each `SetStopped`, which every stop, each step's included, goes through. A
  stopped processor's memory and registers change only between stops.
- At a stop, the registers view reads its core only when the stop count, its
  core, or the debugger's modules stamp changed since it last read; off and
  running, it builds nothing unless what it shows changes. The memory view
  reads its lines only when the stop count, its address, the rows to read, or
  the modules stamp changed.
- The status line is built only when what it shows changed:
  `OzzyHost::GetPowerAndDiskChangeCount` counts each power on and off and
  each disk inserted or ejected (the clock rate never changes), and
  `OzzyStatusPart`, now a class, counts each change of its text. Otherwise a
  frame costs it two compares.

**Verify**
- Standard checks.
- Unit tests: memory and registers changed within a stop aren't read again,
  and a new stop, a core change by key and by `core N`, a move, a new size,
  and a module added each read them; the counts move on each change and not
  on a call that changes nothing; the status follows the power and the disks,
  including a change while it is hidden.

### CL38 [x] debugger, manual: A source file's relative path is looked for in each folder

Depends on: CL33 (only for the manual's text; the code is independent).

- `SourceFiles::GetLines` reads a file that wasn't added at its path as the
  map holds it; then, if the path is relative, at that path under each of its
  folders in order (`<folder>/lib/io.oza`), with no search of subfolders; and
  only then by its name, in any case, in each folder. An absolute path is never
  joined to a folder, but is still found by name, as a path from another
  machine is.
- It still runs once per file until `ForgetFiles`, misses included, never per
  frame.
- The manual's code view says how a source file is found.

**Verify**
- Standard checks.
- Unit tests: a relative path found under a folder, in the folders' order; a
  relative path in a later folder beating a file of its name in an earlier
  one; an absolute path not joined to a folder, but found by name; the path as
  the map holds it beating a file of its name in a folder (absolute, as the
  in-memory file system has no current folder for a relative one).
