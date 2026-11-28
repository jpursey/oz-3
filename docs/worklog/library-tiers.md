# Library Tiers

`oz3/tools` had grown into everything that isn't the machine: the program
model and its files, the source syntax both assemblers share, the program
assembler, the instruction set assembler, and the disk tool. The debugger would
have landed there too, and pulled in all of it, though it needs only program
maps, the loader, and the source syntax (for disassembly). `oz3/devices` was
one library for six devices that share nothing. And the libraries were
described as one chain (`core` → `disk` → `tools` → ...), which said less than
it seemed: most of them didn't use the one before.

So `tools` and `devices` are split into libraries that each do one thing, the
executables' command lines are libraries of their own so they are tested, and
the chain is replaced with tiers, as Game Bits' README describes its own: a
library depends freely on lower tiers, as little as possible within its tier,
and never on a higher one. CLAUDE.md's Directory Structure is the reference for
each library's tier and what it uses. This summary covers why they are as they
are.

## Behavior

Every executable takes the same command line and does the same thing as
before, with two fixes to `oz3asm`'s command line:
- **An instruction set is one of the files it checks.** `oz3asm` already
  refused a command line that names one file for two things (the source, the
  program, the map, the listing), as the manual's Program Source page says, but
  left out `--instruction-set`. So `oz3asm -i set.izm prog.oza set.izm` wrote
  the program over `set.izm`. It is now a usage error (exit code 2), and every
  file is left as it was.
- **`--define` checks a constant's name.** It checked the value but not the
  name, so `-D 1A` was a failed assembly (exit code 1) rather than a usage
  error (2), as `-D A=zz` is. It now checks the name with the assembler's own
  rule (`ReadAsmConstantName()` in `oz3/asm/program_assembler.cc`, which
  `DefineHostConstants()` uses too), so `-D 1A` and `-D R1` are usage errors. A
  name given twice is still the assembler's error, as each `-D` is checked
  alone.

`oz3asm` and `oz3ism` use `gb::CreateCliFileSystem()`, as `oz3dsk` does, rather
than building the same file system by hand (the OS root as `file`, the default,
which on Windows also names each drive letter), so paths, messages, and output
are the same as before on Windows and Linux.

## Design

### Tiers

| Tier | Libraries | Rules |
| ---- | --------- | ----- |
| 0, foundation | `core` | Uses nothing in OZ-3. |
| 1, common | `disk`, `program`, `instructions`, `devices/*` | The parts of a machine, and the formats it uses. Dependencies within the tier are few, and each is named in CLAUDE.md (such as `devices/disk_drive` → `disk`). |
| 2, tools | `syntax`, `asm`, `microasm`, and later `debugger` | Used by the tools and the machine's hosts. They use each other as they need to, without cycles. |
| 3, hosts | `cli/*`, `ozzy/*` | `cli/*` is each executable's command line. `ozzy/*` keeps its chain (`machine` → `app` → `term`). The two never use each other. |
| 4, apps | `apps` | Each executable is a `main` over its library, linking only what it uses. |

Only tests reach up a tier: a tier 1 library's tests, and its `*_testing`
library, may also use tier 2, as devices, instruction sets, programs, and disks
are tested by assembling programs. `program`'s listing tests assemble what they
list, `instructions`' tests run programs, every device's tests run programs
through `DeviceProgramTest`, and `disk`'s tests write a program file through
`DiskFileProtocol`. A tier 2 library's tests may use another in its tier as
its source may (`syntax`'s and `asm`'s tests build instruction sets with
`microasm`).

Nothing checks the tiers but review, as CMake catches only cycles. So CLAUDE.md
lists each library's tier and the OZ-3 libraries it and its tests use (its
`_DEPS` and `_TEST_DEPS`), and a change that adds a dependency changes that
list, where review sees it. A library's `_DEPS` names only what its own sources
include, and test-only targets go in `_TEST_DEPS`.

### Libraries

Every directory is flat under `oz3/` except `devices/`, `cli/`, and `ozzy/`,
which group libraries of one kind.

| Directory | Library | Tier | What |
| --------- | ------- | ---- | ---- |
| `core` | `oz3_core` | 0 | The runtime (unchanged) |
| `disk` | `oz3_disk` | 1 | The disk format, plus `DiskFileProtocol` and the host text transfer (`DiskTextFromHost`, `HostTextFromDisk`), from `tools` |
| `program` | `oz3_program` | 1 | A program once assembled, its files, and loading it: `Program`, `BareProgram`, `ProgramMap`, program and map files, listings, `ProgramLoader` |
| `instructions` | `oz3_instructions` | 1 | Ready-made instruction sets, the default one (was `instruction_sets`) |
| `devices/<device>` | `oz3_devices_<device>` | 1 | One device each: `teletype`, `keyboard`, `screen`, `timer`, `disk_drive`, `power_control` |
| `syntax` | `oz3_syntax` | 2 | How instructions are written in source: `InstructionSetSyntax`, `source_pattern`, `program_lexer` |
| `asm` | `oz3_asm` | 2 | The program assembler: `AssembleProgramFile`, `expression`, `program_grammar`, `program_macro` |
| `microasm` | `oz3_microasm` | 2 | The instruction set assembler: `InstructionAssembler`, `InstructionDefExporter` |
| `cli/disk` | `oz3_cli_disk` | 3 | `oz3dsk`'s command line, and `DiskTool` |
| `cli/asm` | `oz3_cli_asm` | 3 | `oz3asm`'s command line |
| `cli/microasm` | `oz3_cli_microasm` | 3 | `oz3ism`'s command line |

`tools` is gone. Headers are included by their path (`"oz3/program/program.h"`,
`"oz3/devices/screen/screen.h"`, `"oz3/cli/asm/oz3asm.h"`), and their guards
name it (`OZ3_PROGRAM_PROGRAM_H_`, `OZ3_DEVICES_SCREEN_SCREEN_H_`). Classes,
functions, and file names didn't change, and every file moved with `git mv`, so
history follows it.

Decisions worth keeping:
- **The host text transfer is in `disk`**, not `cli/disk`: it uses nothing
  else, and is how any host turns its text into a disk's bytes, as the manual's
  Disk Drive page offers it, not only `oz3dsk`. `DiskFileProtocol` is there
  for the same reason.
- **`DiskTool` is in `cli/disk`**, with the command line it runs, as nothing
  else uses it. A host that wants it links `oz3_cli_disk`.
- **`cli/microasm` never uses `instructions`**, so `oz3ism` still builds when
  the default instruction set's `.inc` doesn't compile (see CLAUDE.md, Default
  instruction set). `cli/asm` does, for its default instruction set.
- **`oz3_devices_testing`**, in `oz3/devices` itself, holds `DeviceProgramTest`,
  which every device's tests share, as `oz3_disk_testing` does for the disk's.
  Each device's tests are their own binary (`oz3_devices_screen_test`, ...).
  `gb_add_library` can't build a library of headers only (CMake can't determine
  the linker language of a library with no `.cc`), so it has
  `device_program_test.cc`, which `DeviceProgramTest`'s longer bodies moved
  into.

### Names

- **`instructions`**: ready-made instruction sets. `core`'s `instruction_def.h`
  and `instruction_compiler.h` are files, not a library, so they don't collide.
  Set aside: `isa` (too abstract), `isets`, and `opcodes` (it holds microcode
  and macros too).
- **`asm`**: the program assembler, the library behind `oz3asm`. Set aside:
  `assembler`, and `program_assembler` (too long).
- **`microasm`**: the instruction set assembler, a microassembler as the tool
  that assembled microcode was called. Set aside: `microcode`, which is `core`'s
  `microcode.h`, and `instruction_assembler` (too long). Its tool stays
  `oz3ism`.
- **`syntax`** and **`program`**: after `InstructionSetSyntax` and `Program`,
  which are in them.
- **`cli`**: the executables' command lines, built on Game Bits' `gb_cli`. Each
  is named for what its tool works on (`cli/disk`, `cli/asm`, `cli/microasm`),
  and its library has `cli` in its name, so `oz3_cli_disk` doesn't read as
  `oz3_disk`. Set aside: `dsk` (too close to `disk`), and `disk/cli` (it would
  put each tool's command line in a different place).

### Command line libraries

Each executable's command line (its flags, arguments, help, validators, and
what running it does) is in its library, behind one function:

```
// oz3/cli/asm/oz3asm.h
// oz3asm's command line, which gb::RunCommandLine runs. Its context holds the
// gb::FileSystem its paths are in (gb::kConstraintCliFileSystem), and may hold
// the gb::CliWriter it writes to.
const gb::CliCommand& GetOz3asmCommand();
```

`GetOz3dskCommand()` (`oz3/cli/disk/oz3dsk.h`) and `GetOz3ismCommand()`
(`oz3/cli/microasm/oz3ism.h`) are the same. A function rather than a `const`
global, as the command points at the other globals of its file, and a global in
another file would depend on the order they are initialized. The command and
its globals are private to that file.

So each `apps/<tool>_main.cc` is one statement, the same for all three:

```
return gb::RunCommandLine(
    gb::ContextBuilder().SetOwned(gb::CreateCliFileSystem()).Build(),
    &oz3::GetOz3asmCommand(), gb::GetMainArgs(argc, argv));
```

Each library is tested through `gb::RunCommandLine`, against files in a memory
file system, with Game Bits' `FakeCliWriter`: what it writes, and its errors
and exit codes. That needed one change to how a tool writes:
- **`oz3dsk` writes its reports to the `gb::CliWriter`.** It wrote `info`,
  `dir`, `attrib`, and `check` straight to stdout, which a test can't read, and
  `gb::CliText` has only `kHelp` and `kError`. So they are written as `kHelp`,
  asked-for output, as `OzzyApp` writes its stats, which writes the same bytes
  to stdout. `oz3asm` and `oz3ism` already wrote only through the writer.
- **`DiskTool` registers its protocol in the file system for good**, as a
  process makes one tool, so the tests give each run its own protocol name
  (`DiskTool::kKeyProtocolName`).
