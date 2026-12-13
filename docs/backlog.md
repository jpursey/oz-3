# Backlog

Work that isn't being done yet. The worklogs in `docs/worklog/` describe what
was built; this is what has not been. See the workflow (imported by CLAUDE.md)
for how items are written and picked up.

The list is a rough stack rank: the order the items look worth doing, as a best
guess rather than a commitment. Re-order it freely. The large items near the
bottom are the rest of the roadmap in README.md and the manual.

Each item carries:

- **Layers**: the OZ-3 libraries it touches (`core`, `instructions`,
  `cli/disk`, and `apps` for executables), in tier order (see CLAUDE.md), and
  the manual if it changes the specification. More than one usually means more than
  one CL.
- **Size**: a guess. *Small* is a single CL. *Medium* is a few. *Large* is
  many, usually after a design.
- **Feature workflow**: whether the item follows the feature workflow, with a
  design and a `docs/worklog/` plan of CLs. Anything that comes down to one or
  two simple CLs doesn't, and is done as an ordinary change.
- **Depends on**: other items that should come first, or "nothing". Items in
  another project's backlog are named with the project, such as Game Bits
  *Fiber-safe thread locals*.
- **Requested by**: the project and item that need it, for items another
  project asked for. For ranking only.
- **Background**: where the context is, if anywhere.

## Ozzy OS

- **Layers:** ozzy, manual
- **Size:** large
- **Feature workflow:** yes
- **Depends on:** *Debugger*
- **Background:** [ozzy_design.md](ozzy_design.md) (The Ozzy OS),
  [booting-from-disk.md](worklog/booting-from-disk.md),
  [debugger.md](worklog/debugger.md)

The OS, in OZ-3 assembly: the loader in the boot area, the calls, the program
loader, running programs in the foreground and in parallel on other cores, and
the shell. It tells the debug port of each program it loads and unloads, with
ids from 3, so they can be debugged.

## Headless ozzyterm

- **Layers:** ozzy, apps, manual
- **Size:** small
- **Feature workflow:** no
- **Depends on:** *App structure*
- **Background:** [ozzy_design.md](ozzy_design.md) (Host application,
  `ozzyterm`), [app-structure.md](worklog/app-structure.md),
  [panel.md](worklog/panel.md); `oz3/ozzy/term/terminal_frontend.h`

`--headless`, a flag of `TerminalFrontendType`, runs an Ozzy in the
terminal app with no terminal, through a `Frontend` with no console, for scripts and
tests: `ozzyterm --headless test.ozzy < keys.txt > out.txt`. The standard input
is typed keys (its key state made up from them, as a terminal's is), the
teletype's output goes to the standard output, and a screen isn't shown. There
is no panel, so a shutdown from the power port exits with its exit code (the
frontend tells `OzzyApp` it wants that), a power on that fails (as the app
starts, or at a restart) writes its error and exits with 1, and a
signal (such as SIGTERM) quits, committing the drives as quitting does. The end
of the standard input ends nothing, as a program may run long after its input.
Errors and `--stats` go to the standard error, so the output is only the
teletype's.

## Kitty keyboard protocol

- **Layers:** ozzy, wiki
- **Size:** medium
- **Feature workflow:** no
- **Depends on:** nothing
- **Background:** `oz3/ozzy/term/posix_console.cc`;
  https://sw.kovidgoyal.net/kitty/keyboard-protocol/

In a terminal, `ozzyterm` only sees what is typed, so the keyboard's key state is
made up of taps: each typed key is pressed and released at once, a held key is
pressed again at the terminal's auto-repeat rate, and Shift is never seen for
a character. Terminals with the kitty keyboard protocol (kitty, foot, WezTerm,
Ghostty, Alacritty, recent iTerm2) report every key's press, repeat, and
release, with its key in the US PC-101 layout, which is how key codes are
defined. Turn it on where the terminal answers its query (`CSI ? u`), with the
flags for event types, alternate keys, and all keys as escape codes, and read
its `CSI ... u` keys into both typed key events and real key state, falling
back to taps elsewhere. Give it back when the console is destroyed (`CSI < u`).
It adds no dependencies, only escape sequences, but needs trying in those
terminals by hand.

## Path and location completion

- **Layers:** ozzy, manual
- **Size:** small
- **Feature workflow:** no
- **Depends on:** nothing
- **Background:** [prompt-editing.md](worklog/prompt-editing.md);
  `oz3/ozzy/ui/command_registry.h`, `oz3/ozzy/app/disk_commands.h`,
  `oz3/ozzy/app/debug_commands.h`, `oz3/debugger/debugger.h`

Tab at the panel's prompt completes commands' names and the fixed words their
arguments take, but not paths, locations, or modules. Add a `Completer` for
each, shared by the commands that take that kind of word, as the prompt editing
plan describes:
- **Paths,** for `insert`'s image (after the drive, with or without a space,
  so `insert` asks for the end of `a:"disks/` as the prefix) and `module map`'s
  map: the folders, then the files, of the folder typed up to its last slash,
  or the current folder, through the host's `gb::FileSystem` (`ListFolders` and
  `ListFiles`), in double quotes, a folder's path leaving its string open. The
  host's other protocols (such as `config:/`) follow where no folder is typed.
  Check by hand that an empty or relative folder lists the local protocol's
  current folder.
- **Locations,** for `bp set`, `bp toggle`, `bp switch`, `mem`, and `code`: a
  module's name, then its labels, and a source file's name, from the
  debugger's modules.
- **Module names,** for `module map`.

The manual's panel section lists what each completes.

## Views log and show errors

- **Layers:** ozzy
- **Size:** small
- **Feature workflow:** no
- **Depends on:** nothing
- **Background:** [prompt-editing.md](worklog/prompt-editing.md);
  `oz3/ozzy/app/panel.h`, `oz3/ozzy/app/prompt_view.h`,
  `oz3/ozzy/app/log_view.h`, `oz3/ozzy/app/error_view.h`

Any of the panel's views should be able to add to the log and bring up an error
itself, rather than handing what it has to the panel. The prompt is the first:
the panel still takes the line entered (`PromptView::TakeLine`), adds it to the
log, runs it, and shows what it says or its error (`Panel::RunLine` and
`ShowResult`). Give views a shared way to log and show an error, which the
panel provides, and move running the entered line into the prompt, so the
panel only manages the views, as listing Tab's words moved in Prompt editing.

## Window app

- **Layers:** ozzy, apps, manual
- **Size:** large
- **Feature workflow:** yes
- **Depends on:** nothing
- **Background:** [ozzy_design.md](ozzy_design.md) (Host application, `ozzy`);
  [app-structure.md](worklog/app-structure.md);
  [panel.md](worklog/panel.md);
  [console-devices.md](worklog/console-devices.md) (Pixels)

`ozzy`, an Ozzy in a window of its own, whatever devices it has, as a windowed
program (`gb_add_win_executable`), so starting it from the desktop opens no
console window. The window is a
`Frontend` and its type in a library of its own after `ozzy/term`, and the
app's `main` runs `OzzyApp` with that type, as `ozzyterm`'s does with
`TerminalFrontendType`. The window draws the
screen's picture as its pixels are, through Game Bits' SDL and renderer: the
pixels as an 8-bit texture with a three-color palette, each pixel twice as
tall as it is wide. So it shows what the terminal can't: the left and right
lines, redefined glyphs, the alternate character set, compact rows, and the
exact blink timing. Without a screen, the teletype's lines have a space of
their own in the window. Keys come from the window. The *Panel* opens over the
picture with the same key, and menus run its commands; while the machine is
off, the picture is dark, and a config file with errors opens the window with
the machine off and the errors in the panel, so `OzzyApp` creates such a
frontend before reading the config. The window places the app's views its own
way, the tiled ones as panes and the floating ones as windows, drawing the
machine view's image and the others' text in its font. If its menus stop the
machine while they are open, that is a mode, as the debugger's break mode is
(see [debugger.md](worklog/debugger.md)). The debugger's views are windows of
their own. Only `ozzy` links SDL and Vulkan,
so it is built only where the Vulkan SDK is, and CI installs the SDK for it, as
Game Bits' CI does with its `vulkan-sdk` action.

## Per-core stops

- **Layers:** core, debugger, ozzy, manual
- **Size:** large
- **Feature workflow:** yes
- **Depends on:** *Debugger*
- **Background:** [debugger.md](worklog/debugger.md)

The debugger stops the whole machine. Stop only the core that hit a breakpoint
or is being stepped, as debuggers' non-stop modes do, so the OS keeps serving
calls on core 0 while a program on another core is stepped. A stopped core
holds no lock and takes no interrupts until it runs again, and what a device or
another core waiting on it sees is decided then. Timing is no longer the same
as a run without stops, so the manual says so.

## Watchpoints

- **Layers:** core, debugger, ozzy, manual
- **Size:** medium
- **Feature workflow:** yes
- **Depends on:** *Debugger*
- **Background:** [debugger.md](worklog/debugger.md)

Stop the machine when a word in memory is written (or read), for finding what
overwrites it. A `MemoryBank` asks an observer before a store to a watched
page, as a core whose trap is set asks the `TrapHandler` before a fetch, so an
unwatched bank costs one branch. The stop comes after the instruction that wrote it, and
the panel gains `watch` commands beside `bp`.

## Breakpoints view

- **Layers:** debugger, ozzy, manual
- **Size:** small
- **Feature workflow:** no
- **Depends on:** *Debugger*
- **Background:** [debugger.md](worklog/debugger.md)

A view of the breakpoints in break mode, a line each as `bp list` shows it,
with `●` or `○` as the code view marks it, that takes focus: Enter shows the
selected one in the code view, Delete clears it, and Space disables or
enables it.

## Register offsets in mem

- **Layers:** ozzy/app, manual
- **Size:** small
- **Feature workflow:** no
- **Depends on:** nothing
- **Background:** [debugger.md](worklog/debugger.md) (`DebugCommands`), and
  the review of `mem` with registers (#202)

`mem R0+4` and `mem SP-2`: an offset in words from where a register points on
the current core, as a label's location takes one, wrapping in the register's
bank. `mem` reads a register only when it is the whole argument today, so a
register with an offset fails as a location.

## Negative label offsets

- **Layers:** debugger, ozzy/app, manual
- **Size:** small
- **Feature workflow:** no
- **Depends on:** nothing
- **Background:** [debugger.md](worklog/debugger.md); `ParseLocation` and
  `DebugLabel` in `oz3/debugger`

A label's location with an offset before it (`[LOOP-2]`, and `mem LOOP-2`),
as it takes one after it (`[LOOP+2]`), for the words just before a label, such
as a table's length. Locations take only `+` today, from 0 to FFFF. Every
command that takes a location would take it, and `FormatLocation` would still
write the nearest label at or before an address, so only what is typed
changes.

## Area sizes

- **Layers:** ozzy/app, ozzy/term, manual
- **Size:** small
- **Feature workflow:** no
- **Depends on:** *Debugger*
- **Background:** [debugger.md](worklog/debugger.md) (The panel's layout)

Resize the panel's left, right, and bottom areas, and the views split in
them, by hand: with keys while one has focus, and later by dragging the line
between them (*Mouse*). The app keeps the sizes given, in place of the views'
preferred sizes, through the panel closing and opening.

## Device state in the debugger

- **Layers:** core, devices, debugger, ozzy, manual
- **Size:** large
- **Feature workflow:** yes
- **Depends on:** *Debugger*
- **Background:** [debugger.md](worklog/debugger.md); `oz3/core/device.h`

A way for a device to describe its state to a debugger, so a stopped machine
shows each device's as it shows the cores': a screen's mode and cursor, a
timer's next tick, a keyboard's queued keys, a disk drive's command in
progress, its open files, and where it is in a transfer. Devices are open
ended, so this is a generic description that each device fills in (named
values, lists, and perhaps memory it owns) rather than something the debugger
knows of each device, and the debugger shows it without knowing the device.
The drive, the most complex, is the test of whether the description is
enough. It needs a design.

## Changing state in the debugger

- **Layers:** debugger, ozzy, manual
- **Size:** small
- **Feature workflow:** no
- **Depends on:** *Debugger*
- **Background:** [debugger.md](worklog/debugger.md)

While stopped, set a core's registers and write words to memory from the
panel (`set R1 1234h`, `write 0:1200 1, 2, 3`), and move a core's `IP` to
another instruction, and edit words in place in the memory view. The views
show the change at once.

## Debug print

- **Layers:** devices/debug_port, ozzy, manual
- **Size:** small
- **Feature workflow:** no
- **Depends on:** *Debugger*
- **Background:** [debugger.md](worklog/debugger.md) (The debug port)

A debug port record that prints a packed string to the host, as Bochs' port E9
does, for an OS to report what it is doing before it can drive the console. In
the Ozzy, it is added to the panel's log. It has nothing to do with the
debugger, and a host that doesn't take it ignores it.

## Running instances

- **Layers:** devices/debug_port, debugger, ozzy, manual
- **Size:** medium
- **Feature workflow:** no, unless it grows
- **Depends on:** *Debugger*
- **Background:** [debugger.md](worklog/debugger.md) (The debug port), and the
  user's review of its CL (#126)

Debug port records for an instance of a module starting and ending on a core,
as their own kinds beside loaded and unloaded, as loading a program and running
an instance of it (giving it a core) are two things. A loaded record says the
cores a module *may* run on; these say which it *is* running on, so the
debugger can trap only the cores that matter for a breakpoint in it, rather
than every core it may run on. The OS writes them as it starts and ends
programs.

## Mouse

- **Layers:** devices/mouse (new), ozzy, apps, manual
- **Size:** medium
- **Feature workflow:** yes
- **Depends on:** nothing
- **Background:** [ozzy_design.md](ozzy_design.md) (Host application);
  `oz3/ozzy/term/posix_console.cc`

A mouse device, and the Ozzy wired to it, on ports from the ones left free
(28 to 31 are together). It reports where the mouse is, its buttons, and its
wheel, with an interrupt when they change. The window app moves it by the
screen's pixels, and the terminal app by its cells, with the terminal's mouse
reporting (SGR, `CSI ? 1006 h`) on POSIX systems and the console's mouse events
on Windows, so programs work with either, more coarsely in a terminal.

## Rendering styles and themes

- **Layers:** ozzy, apps
- **Size:** medium
- **Feature workflow:** yes
- **Depends on:** *Window app*
- **Background:** [ozzy_design.md](ozzy_design.md) (Host application, `ozzy`)

Looks for the window app, chosen in its settings rather than the config file,
as they are the host's and not the machine's: the screen's colors (such as a
green, amber, or white phosphor), how its picture is drawn (sharp pixels, or a
monitor's scanlines, glow, and curve), and themes for the app's own windows and
panel.

## Constants' text in STR

- **Layers:** asm, manual
- **Size:** small
- **Feature workflow:** no
- **Depends on:** nothing
- **Background:** the manual's Program Source page (`STR` and `PSTR` in
  Directives, Macros)

`STR` of a constant's name could be the text of the expression that defined
it, so `.CONST LIMIT = 4 * 2` makes `STR(LIMIT)` `4 * 2`. In a macro, a
parameter's argument must still win: `ENTRY LIMIT`, with `.DW STR(name)` in
the body, writes `LIMIT`, not `4 * 2`. Parameters are replaced as text before
the body is read, so the expansion has to say which text came from an
argument (`MacroExpansion` knows where each run of its text came from).

## Case-sensitive programs

- **Layers:** syntax, asm, microasm, manual
- **Size:** small
- **Feature workflow:** no
- **Depends on:** nothing
- **Background:** [assembler_design.md](assembler_design.md) (Source)

An assembler option for case-sensitive names, which must then be written as
the instruction set and the specification write them. Without it, every name is
turned to upper case as it is read.

## Data only programs

- **Layers:** asm, manual
- **Size:** small
- **Feature workflow:** no
- **Depends on:** nothing
- **Background:** the manual's Program Files and Program Source pages

A program with no instances is data only, which no core starts (see Program
Files), but the assembler always gives a program at least one: `.INSTANCES` is
1 to 8, and 1 without it. Let a program say it has none (such as
`.INSTANCES 0`), which a program with no code or stack segment could, for data
an operating system loads for programs to share.

## Instruction set identity in program files

- **Layers:** program, asm, manual
- **Size:** small
- **Feature workflow:** no
- **Depends on:** nothing
- **Background:** [assembler_design.md](assembler_design.md) (Program file);
  the manual's Program Files page; `oz3/program/program_file.h`

A program file records which instruction set it was assembled for, such as a
fingerprint of its code word layout, so loading it for a core with a different
instruction set can be caught. It is a new version of the program file format,
which readers of version 1 reject.

## Same-file check through the file system

- **Layers:** cli/asm, cli/microasm, ozzy
- **Size:** small
- **Feature workflow:** no
- **Depends on:** Game Bits *Canonical local paths*
- **Background:** `ValidatePaths()` in `oz3/cli/asm/oz3asm.cc`, `Run()` in
  `oz3/cli/microasm/oz3ism.cc`, and `ValidateOzzySettings()` in
  `oz3/ozzy/machine/ozzy_settings.cc`

`oz3asm` won't write a file that is the source or another file it writes, nor
`oz3ism` one that is its input, but they only compare the paths as normalized
text. Two paths to one file that are
written differently get past the check, and the file is overwritten: a
relative and an absolute path, a drive and its `file:` form
(`file:/c/src/a.oza` is `C:\src\a.oza`), a difference in case where the file
system ignores it, or a link. The Ozzy's check that no two drives have one
image compares its paths the same way, so one image can get into two drives.
Ask the file system whether two paths are the same file instead, once Game
Bits' canonical paths resolve case and links, and `gb::FileSystem` lets a
caller ask for one.

## Order-independent lock handoff

- **Layers:** core
- **Size:** medium
- **Feature workflow:** yes
- **Depends on:** nothing
- **Background:** [devices-in-core.md](worklog/devices-in-core.md) (Devices,
  the lock handoff); `oz3/core/lockable.h`

Each cycle, the `Processor` runs its cores in index order, then its devices in
the order added. A lock released in a cycle is granted to the next component
waiting for it in that cycle, but one that has already run this cycle only
uses it in the next. So a core waiting on a lock a device (or a higher-index
core) releases loses a cycle that a device waiting on a core's lock doesn't.
Make the handoff the same whatever the order: whoever a released lock is
granted to can use it in that cycle. Do it only if it costs the processor loop
nothing measurable, as the run order was kept for speed. It changes cycle
counts where components contend for a lock, so the tests that pin the
handoff down change with it, as does the wake of a component asleep waiting
for a lock, which keeps it to the same handoff
(`ExecutionComponent::WakeInCycle`).

## Coprocessors

- **Layers:** core, manual
- **Size:** large
- **Feature workflow:** yes
- **Depends on:** nothing
- **Background:** the Coprocessors section of `2-Specifications.md`

Support for coprocessors in `core`: components that run alongside the cores,
with their own opcodes, which a core fetches and decodes and then hands to the
coprocessor to run. Then the two standard coprocessors the spec names, whose
sections are still TODO there: the DMA processor (block copies of pages between
memory banks) and the math processor (floating point, fast integer multiply and
divide, trig functions). The spec is written first, then built.

How coprocessors add opcodes is still to be designed. The likely shape is to
reserve the high bytes `0xF0` to `0xFF` of the code word as coprocessor
identifiers (up to 16 coprocessors), with the low byte as the coprocessor's own
opcode (up to 256 each). That would leave the core instruction sets, including
the default one, below `0xF0`.

Coprocessors raise interrupts as devices do, learning which cores they were
newly raised on (see `Processor::RaiseInterrupt`), can sleep while they have
nothing to do (see `ExecutionComponent::Sleep`), and join Ozzy's config once
they exist. Beyond what devices do:
- **Raising on chosen cores:** a coprocessor serves every core, so it raises
  an interrupt on the cores it picks, such as the one whose request it
  finished (the DMA processor's request registers are per core), from among
  those its line is wired to. So each opcode a core hands it says which core
  it came from, and its raise takes a mask of cores, limited to its wiring. A
  device could raise the same way, but none needs to yet.
- **Results through locks:** a coprocessor is shared, so cores take turns at
  it through its lock, and a core that needs a result (the math processor's)
  waits on the lock until it is done, as an x87's `FWAIT` does. Interrupts are
  for work that finishes on its own time (a DMA transfer), and perhaps errors.
- **Any free core:** work any one core may take raises a shared interrupt
  (see `Processor::RaiseSharedInterrupt`), as a device wired shared does.

## Shared interrupts from programs

- **Layers:** core, instructions, manual
- **Size:** small
- **Feature workflow:** no
- **Depends on:** nothing
- **Background:** the `INT` and `CLK` microcode in `2.1-Microcode.md`; `INTC`
  in `2.2-Default-Instruction-Set.md`; `Processor::RaiseSharedInterrupt`

Devices and the host can raise a shared interrupt, which only one of the cores
it is raised on handles, but a program can't. `INT` raises on one core, the
running one or the one locked with `CLK`, and `CLK` locks only one, so a raise
on a mask of cores can't be built from existing microcode. It needs a new op,
raising a shared interrupt on the cores in a register's mask, and a new
instruction at the end of the `.izm` that uses it. It would let a program hand
work to whichever core of a pool is free, such as a job queue waking one idle
worker. It adds microcode, so it waits until a program needs it.

## Shared I/O page

- **Layers:** core, manual
- **Size:** medium
- **Feature workflow:** yes
- **Depends on:** nothing
- **Background:** Main memory in the manual's `2-Specifications.md`, and its
  `3-Devices.md` (Wiring and settings)

A mapped page belongs wholly to its device, so a device with only a few words
to map takes a whole page, 4 Kiw of a bank's 64, and each such device takes
another. Ports suit small state a program reads and writes as registers (the
keyboard, the timer), and memory mapping suits bulk
data (the screen's cells), so no device needs this yet. One with more than
ports comfortably hold, such as sound or sprite registers, could share a page
instead: several devices mapped into one page, each at a range of words of its
own that it addresses from 0, as the C64's I/O area holds several chips. The
spec's "a mapped page belongs wholly to its device" becomes a range, and only a
shared page needs the range checked to find its device. Smaller pages aren't
an option, as a bank's 16-bit read and write masks fix it at 16 pages. It
waits until a device needs it.

## Typed keys from key state

- **Layers:** devices/keyboard, manual
- **Size:** small
- **Feature workflow:** no
- **Depends on:** nothing
- **Background:** [keyboard-key-state.md](worklog/keyboard-key-state.md)

A keyboard with typed keys needs its host to translate each key by its own
layout, and type it with `Keyboard::TypeKey`. A keyboard setting could have
the keyboard make its typed keys from its key state instead, as old keyboards
did from their own fixed layout, so a host (such as a game reporting only
where keys are) only sets key state. The keyboard would turn key codes into
characters by the US layout the codes are named for, with Shift and Ctrl
applied, and Caps Lock (which needs a key code and a lock state). It would
repeat a held key itself, after a delay and at a rate in real time turned into
cycles, so it repeats the same on every run. The cost is the layout: on any
other, keys type the US characters, so AZERTY's `A` types `q`.

## Disk tool failure reasons

- **Layers:** disk, cli/disk
- **Size:** small
- **Feature workflow:** no
- **Depends on:** *Disk tools*, and Game Bits *File system errors as
  absl::Status*
- **Background:** [disk-tools.md](worklog/disk-tools.md) (Behavior)

`DiskTool`'s file commands go through `gb::FileSystem`, whose calls say only
whether they failed, so a failure says what couldn't be done to the file
("HELLO.TXT: can't be written") but not why: a read-only file, a write
protected or full disk, or a broken one. Once Game Bits returns `absl::Status`,
`DiskFileProtocol` returns its `DiskStatus` as each call's error, and the file
commands pass it on, as in "work.ozd: HELLO.TXT: read-only", with nothing
worked out ahead of the call.
