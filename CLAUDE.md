# OZ-3

The OZ-3 is a 16-bit virtual CPU, made to be embedded in games as a programmable execution engine that "feels" like an old school CPU, where the CPU architecture is itself part of the gameplay. It is not a scripting language or an engine for one. The runtime simulates cores, memory banks, ports, and interrupts, with cycle counts derived from each instruction's microcode. Instruction sets are not fixed: they are written in microcode assembly, and each core can run its own.

This project depends only on the Game Bits shared C++ library (location defined by the GB_DIR environment variable), which must be present on the machine. It is developed on Windows with VS Code, built with CMake and LLVM's clang-cl (using MSVC's libraries from the Build Tools for Visual Studio 2026), and also builds and passes its tests on Linux with clang (see Linux below), where the `ozzyterm` app runs in a terminal. Nothing else builds against OZ-3, so it is developed freely in parallel git worktrees (see Local sessions), or in cloud sessions (see Cloud sessions).

See README.md for an overview, and the manual (see Manual) for the specification.

## Workflow

@E:/Projects/game-bits/docs/workflow.md

The workflow above is shared with Game Bits and every project built on it, and lives in Game Bits as `docs/workflow.md`. Imports can't read environment variables, so it is imported by absolute path. Game Bits is always checked out beside this project, so the path is the directory holding both repositories (`E:/Projects` today), followed by `game-bits/docs/workflow.md`, which is also `$GB_DIR/docs/workflow.md`. The extra directories in `.claude/settings.json` are absolute for the same reason, so they also work from a worktree. If the drive or machine changes, update the paths to match. A cloud session has no `E:` drive, so the import doesn't load there: it reads the workflow from its Game Bits clone, `../game-bits/docs/workflow.md`, before anything else (see Cloud sessions). Everything below is specific to OZ-3.

## Directory Structure

This is a CMake project, starting at the root. The directory structure is as follows:
```
  oz3/          -- All source code in this project, separated into libraries
                   (see below)
  docs/         -- Design docs, feature plans (worklog/), and the backlog
  docs/manual/  -- The manual, which holds the specification (see Manual)
  editors/      -- Editor support for OZ-3's source files: editors/vscode is a
                   VS Code extension highlighting .oza and .izm files
  configs/      -- Ozzy configs (.ozzy) for common machines, to run with ozzyterm.
                   oz3_ozzy_machine_test embeds and reads each one, so a new
                   config gets a test there too.
  bin/          -- Compiled binary files used by compilation or execution
  out/          -- Generated output from building locally. This is transient
                   and can get deleted at any time.
```

Libraries are in tiers, as Game Bits' are (see its README): a library uses lower tiers freely, its own tier as little as possible, and a higher tier never.
- Tier 0, foundation: `core`, which uses nothing in OZ-3.
- Tier 1, common: `disk`, `program`, `instructions`, and the devices (`devices/teletype`, `devices/keyboard`, `devices/screen`, `devices/timer`, `devices/disk_drive`, `devices/power_control`, and `devices/debug_port`), the parts of a machine and the formats it uses. Dependencies within the tier are few, and each is named here: `devices/disk_drive` uses `disk`, and its tests `oz3_disk_testing`; every device's tests use `oz3_devices_testing`, which uses `instructions` and `program`; and the tests of `disk` and `instructions` use `program`.
- Tier 2, tools: `syntax`, `asm`, `microasm`, and `debugger`, used by the tools and by the machine's hosts. Libraries in this tier may use each other as they need to, without cycles.
- Tier 3, hosts: `cli/asm`, `cli/disk`, and `cli/microasm`, each executable's command line, and `ozzy/machine`, `ozzy/ui`, `ozzy/app`, and `ozzy/term`, which keep their own chain: `ozzy/app` uses `ozzy/machine` and `ozzy/ui`, which don't use each other, and `ozzy/term` uses `ozzy/app`. The `cli` and `ozzy` libraries never use each other.
- Tier 4, apps: `apps`, each executable linking only what it uses.

Only tests reach up a tier: a tier 1 library's tests, and its `*_testing` library, may also use tier 2, as devices and instruction sets are tested by assembling programs. Nothing checks the tiers but review (CMake catches only cycles), so each library below gives its tier and the OZ-3 libraries it uses (its `CMakeLists.txt` `_DEPS` and `_TEST_DEPS`), and a change that adds a dependency changes this list, where review sees it:
- `core` (`oz3_core`), tier 0, uses nothing in OZ-3; its tests use `oz3_core_testing`: The runtime. `Processor` simulates a machine's `CpuCore`s, `MemoryBank`s, and `Port`s, configured by `ProcessorConfig`, with every access to a shared (`Lockable`) resource through a simulated lock. Each core is given an `InstructionSet`, compiled from an `InstructionSetDef`. Also `DateTime`, and `BaseCoreTest` (in `oz3_core_testing`).
- `disk` (`oz3_disk`), tier 1, uses `core`; its tests also use `oz3_disk_testing` and `program`: The disk format of `docs/disk_design.md`: `DiskImage`, `DiskFileProtocol` (a disk's files as a `gb::FileProtocol`), and text transfer (`disk_transfer.h`). `oz3_disk_testing` is the shared test support for disks.
- `program` (`oz3_program`), tier 1, uses `core`; its tests also use `oz3_core_testing`, `syntax`, `asm`, and `microasm`: An assembled `Program` (or `BareProgram`) and its `ProgramMap`, their files, listings, and `ProgramLoader`.
- `instructions` (`oz3_instructions`), tier 1, uses `core`; its tests also use `oz3_core_testing`, `program`, `syntax`, and `asm`: Ready-made instruction sets (see Default instruction set).
- The devices, tier 1, a library each under `oz3/devices/`: each a `Device` and its `DeviceFactory`, configured by a `<Device>Settings`, which a host finds with `Processor::GetDevice`. Their tests use `DeviceProgramTest`, from `oz3_devices_testing` (on `core`, `oz3_core_testing`, `instructions`, `program`, `syntax`, and `asm`).
  - `devices/teletype` (`oz3_devices_teletype`), uses `core`; its tests also use `oz3_devices_testing`: `Teletype`, text to the host.
  - `devices/keyboard` (`oz3_devices_keyboard`), uses `core`; its tests also use `oz3_devices_testing`: `Keyboard`, key events and key state.
  - `devices/screen` (`oz3_devices_screen`), uses `core`; its tests also use `oz3_devices_testing`: `Screen`, a memory mapped page of character cells.
  - `devices/timer` (`oz3_devices_timer`), uses `core`; its tests also use `oz3_devices_testing`: `Timer`, a periodic interrupt and the host's clock.
  - `devices/disk_drive` (`oz3_devices_disk_drive`), uses `core` and `disk`; its tests also use `oz3_devices_testing` and `oz3_disk_testing`: `DiskDrive` and its commands.
  - `devices/power_control` (`oz3_devices_power_control`), uses `core`; its tests also use `oz3_devices_testing`: `PowerControl`, a program's shutdown and restart requests, to the host.
  - `devices/debug_port` (`oz3_devices_debug_port`), uses `core`; its tests also use `oz3_devices_testing`: `DebugPort`, a program's records of the code it loads, and its breaks, to the host, and its table of modules.
- `syntax` (`oz3_syntax`), tier 2, uses `core`; its tests also use `microasm`: How instructions are written in source, shared by both assemblers: `InstructionSetSyntax`, `SourcePattern`, and the program lexer.
- `asm` (`oz3_asm`), tier 2, uses `core`, `program`, and `syntax`; its tests also use `microasm`: The program assembler, `AssembleProgramFile` (`program_assembler.h`).
- `microasm` (`oz3_microasm`), tier 2, uses `core` and `syntax`: The instruction set assembler, `InstructionAssembler`, and `InstructionDefExporter`, which writes an `InstructionSetDef` as C++.
- `debugger` (`oz3_debugger`), tier 2, uses `core`, `program`, and `syntax`; its tests also use `asm` and `instructions`: The debugger, `Debugger`, which holds a processor's modules (`DebugModule`) and resolves locations (`DebugLocation`) through them, and stops the processor at its breakpoints, steps, and breaks, as its `TrapHandler`; the text of locations, addresses, breakpoints, and segments (`debug_text.h`); and finding a module's map and source files on the host (`FindMap` and `SourceFiles`, in `debug_files.h`).
- `cli/asm` (`oz3_cli_asm`), tier 3, uses `core`, `program`, `instructions` for its default instruction set, `syntax`, `asm`, and `microasm`: `oz3asm`'s command line (`oz3asm.h`).
- `cli/disk` (`oz3_cli_disk`), tier 3, uses `disk` and `program`; its tests also use `oz3_disk_testing`: `oz3dsk`'s command line (`oz3dsk.h`), and `DiskTool`, its commands on any `gb::FileSystem`.
- `cli/microasm` (`oz3_cli_microasm`), tier 3, uses `microasm`, and never `instructions` (see Default instruction set): `oz3ism`'s command line (`oz3ism.h`).
- `ozzy/machine` (`oz3_ozzy_machine`), tier 3, uses `core`, `disk`, `program`, `instructions`, every device, `syntax`, and `asm`; its tests also use `oz3_disk_testing` and `oz3_ozzy_testing`: The Ozzy computer (`Ozzy`), its `OzzySettings` read from a `.ozzy` config, its machine table, and its boot ROM and default loader, assembled with the default instruction set's syntax (`boot_rom.h`). `oz3_ozzy_testing` is the shared test support for running programs on an Ozzy.
- `ozzy/ui` (`oz3_ozzy_ui`), tier 3, uses `devices/keyboard` and `devices/screen`: What an app's user interface is built from, knowing nothing of the Ozzy: the view framework (`View` in `view.h`, `ViewSet` and `ViewRegistration` in `view_set.h`, text content and the functions that write it in `text_content.h`, and `ImageContent` in `image_content.h`), keys (`keys.h`: `KeyChange`, `CtrlKey`, and `GetKeyName`), the movements a view's keys ask for (`movement.h`: `Movement`, `GetMovement`, `ApplyMovement`, and `KeepInView`), and `CommandRegistry`, which also completes a line's last word (`GetCompletionWords`), with the completers a command asks for (`completer.h`: `Completer`, `WordCompleter`, and `CompletionRequest`). Its tests' helpers, `view_testing.h` and `fake_view.h`, are shared with the tests of the libraries that use it.
- `ozzy/app` (`oz3_ozzy_app`), tier 3, uses `core`, `disk`, `program`, `devices/keyboard`, `devices/disk_drive`, `devices/power_control`, `devices/screen`, `devices/teletype`, `devices/debug_port`, `syntax`, `debugger`, `ozzy/machine`, and `ozzy/ui`; its tests also use `oz3_disk_testing` and `oz3_ozzy_testing`: What the Ozzy apps share (see `docs/worklog/app-structure.md` and `docs/worklog/panel.md`): `OzzyApp` (the app's logic, a `gb::Game`), `OzzyHost` (the Ozzy, its power, its disks, and its debugger, with the modules the debug port announces), `Panel` (the host's controls: the view set, the command registry, the panel's views and commands, and key routing), `DiskCommands` (the commands that change disks), the app's states (`OffState`, `OnState`, `RunState`, and `BreakState`, break mode, each a `gb::GameState` in a `gb::GameStateMachine` whose context holds what they share, in `app_state_context.h`), `Frontend` (how an app is presented) and its keys (`frontend_keys.h`), and the app's views (the machine and panel views).
- `ozzy/term` (`oz3_ozzy_term`), tier 3, uses `core`, `devices/keyboard`, `devices/screen`, `ozzy/machine`, `ozzy/ui`, and `ozzy/app`; its tests also use `oz3_ozzy_testing`: The terminal frontend, `TerminalFrontend`, which lays out and draws the app's views as text over a per-platform `Console` (see Linux).
- `apps`, tier 4: Every executable, each linking only what it needs: `oz3ism` uses `cli/microasm`; `oz3asm` uses `cli/asm`; `oz3dsk` uses `cli/disk`; and `ozzyterm` uses `ozzy/app` and `ozzy/term`.

### Default instruction set

The default instruction set's source is `oz3/instructions/default_instruction_set.izm`, written in the microcode assembly the manual describes. `oz3ism` assembles it into C++, `default_instruction_set.inc`, which is checked in and compiled into `oz3_instructions`. After changing the `.izm`, build, then regenerate the `.inc` from the repository root and check it in with the change:

```
bin/oz3ism.exe oz3/instructions/default_instruction_set.izm oz3/instructions/default_instruction_set.inc
```

On Linux the executable is `bin/oz3ism`, with no `.exe`, and needs nothing on PATH. It writes the same `.inc` byte for byte.

The build doesn't do this step, as running a Debug `oz3ism` needs the debug CRT, which not every machine has (see Test below). `oz3ism` doesn't link `oz3_instructions` (nor does `oz3_cli_microasm`, its command line), so it still builds when the `.inc` doesn't compile. Debug and Release both write `bin/oz3ism.exe`, so it is whichever was built last.

Programs depend on the default instruction set's code words, so they never change. Opcodes are numbered in the order instructions appear in the `.izm`, and each variant's code word comes from its instruction's argument and macro layout. So existing instructions are never reordered, removed, or given new variants, and their arguments and macros keep their layout. A new instruction goes at the end of the `.izm`, after the last opcode. `default_instruction_set_test.cc` fails if a pinned instruction's code words change, and new instructions are pinned too by raising `kPinnedInstructionCount` and updating `kPinnedFingerprint`. Microcode changes that keep every code word (fixes, cycle changes) are fine.

## Commands

Everything is driven directly by CMake using the Ninja generator, with the configurations in `CMakePresets.json` (the same presets as Game Bits'), which VS Code's CMake Tools uses too. Command line builds, IDE builds, and CI all use the same build. README.md ("On Windows") lists what a Windows machine needs installed.

### Developer environment (once per shell)

On Windows, CMake and Ninja need the Build Tools' x64 developer environment, for MSVC's libraries and the Windows SDK; nothing below works without it. Entering it prints that `vswhere.exe` is not recognized, which is harmless.

```
# PowerShell
Import-Module "C:\Program Files (x86)\Microsoft Visual Studio\18\BuildTools\Common7\Tools\Microsoft.VisualStudio.DevShell.dll"
Enter-VsDevShell -VsInstallPath "C:\Program Files (x86)\Microsoft Visual Studio\18\BuildTools" -DevCmdArguments "-arch=x64 -host_arch=x64" -SkipAutomaticLocation
```

### Configure

Each preset builds in `out/build/<preset>`. `x64-Debug` and `x64-Release` build with clang-cl, from LLVM on the PATH; `msvc-Debug` and `msvc-Release` build with MSVC's own compiler (cl.exe), as most of CI's Windows jobs do. The release presets are `RelWithDebInfo`, not `Release`.

```
cmake --preset x64-Debug
cmake --preset x64-Release
```

Configuring a new tree takes under a minute. CMake re-runs it automatically when a `CMakeLists.txt` changes.

If configure or build fails with a missing compiler, `rc.exe`, or Windows SDK path, the tree's cache is left over from an older toolset, or from another compiler (`x64-Debug` and `x64-Release` built with MSVC's compiler before they moved to clang-cl). Delete the build tree and configure again (in VS Code this is "CMake: Delete Cache and Reconfigure").

### Build

```
cmake --build out/build/x64-Debug
cmake --build out/build/x64-Debug --target oz3_core_test
```

Debug is the default build. The build includes the Game Bits libraries OZ-3 uses, and only those (Game Bits is added with `EXCLUDE_FROM_ALL`), so a full build takes under a minute; incremental builds take a few seconds.

OZ-3 code (everything under `oz3/`) compiles with warnings as errors (`/WX` on MSVC, `-Werror` on Clang).

### Test

Tests are GoogleTest binaries registered with ctest, one per library (`oz3_core_test`, `oz3_disk_test`, `oz3_program_test`, `oz3_syntax_test`, `oz3_asm_test`, `oz3_microasm_test`, `oz3_debugger_test`, `oz3_instructions_test`, `oz3_devices_teletype_test`, `oz3_devices_keyboard_test`, `oz3_devices_screen_test`, `oz3_devices_timer_test`, `oz3_devices_disk_drive_test`, `oz3_devices_power_control_test`, `oz3_devices_debug_port_test`, `oz3_cli_asm_test`, `oz3_cli_disk_test`, `oz3_cli_microasm_test`, `oz3_ozzy_machine_test`, `oz3_ozzy_ui_test`, `oz3_ozzy_app_test`, `oz3_ozzy_term_test`).

```
ctest --test-dir out/build/x64-Debug --output-on-failure
ctest --test-dir out/build/x64-Debug --output-on-failure -R oz3_core_test
```

To use GoogleTest flags, run the binary directly:

```
out/build/x64-Debug/oz3/instructions/oz3_instructions_test.exe --gtest_filter=InstructionTest.*
```

Debug binaries link the non-redistributable debug CRT (`vcruntime140d.dll`, `msvcp140d.dll`, and the Windows SDK's `ucrtbased.dll`). On a machine with the Build Tools it is in System32, at the toolset's version, as the release CRT is, so Debug programs and tests run from anywhere with nothing added to PATH. Where it isn't (as on CI's runners), they exit with `0xc0000135` (DLL not found); add the Build Tools' copy to PATH in a developer shell, as CI does:

```
# PowerShell
$env:PATH = (Get-Item "$env:VCToolsRedistDir\debug_nonredist\x64\Microsoft.VC*.DebugCRT").FullName + ";" + $env:PATH
```

### Linux

OZ-3 also builds and passes its tests on Linux with clang, as Game Bits does (see Linux in Game Bits' CLAUDE.md). It needs the Ubuntu packages Game Bits' build does, which Game Bits' `tools/install-linux-packages.sh` installs (`sudo ../game-bits/tools/install-linux-packages.sh`): clang, CMake, and Ninja, and the windowing headers SDL needs, as configuring OZ-3 configures all of Game Bits, and SDL fails to configure without them. It needs no developer environment or PATH changes:

```
cmake --preset linux-clang-Debug
cmake --preset linux-clang-RelWithDebInfo
cmake --build out/build/linux-clang-Debug
ctest --test-dir out/build/linux-clang-Debug --output-on-failure
out/build/linux-clang-Debug/oz3/instructions/oz3_instructions_test --gtest_filter=InstructionTest.*
```

Game Bits is found through `GB_DIR` as on Windows, or, when it isn't set, beside this checkout as `../game-bits` (see the root `CMakeLists.txt`), with its submodules checked out. A full build is about 430 steps, Game Bits' libraries included, and takes about 3 minutes on 4 cores. Executables and test binaries have no `.exe`. Every file is portable apart from the console: `win_console.cc` is only built on Windows, and `posix_console.cc`, a terminal with termios, everywhere else.

Clang rejects some things MSVC's compiler accepts, such as narrowing a non-constant in a braced initializer, braces around a scalar, and a `switch` over an enum that doesn't name every value. clang-cl accepts some of MSVC's extensions, and warns differently (its `/W3` turns on `-Wall`, which the Linux build doesn't), so a change that builds on Windows can still fail here (and in CI), and the other way around.

### Format

The reference clang-format is 19.1.5, installed from PyPI (`python -m pip install --user clang-format==19.1.5`), as cloud sessions also do (see Cloud sessions):

```
# PowerShell
$clangFormat = "$env:APPDATA\Python\Python314\Scripts\clang-format.exe"
& $clangFormat -i <files>                  # format in place
& $clangFormat --dry-run -Werror <files>   # check only
```

`Python314` changes with the Python version. The `clang-format` on PATH is LLVM's, a different version, so use this one. Style comes from `oz3/.clang-format` (Google style); clang-format finds it automatically for any file under `oz3/`. Only format files you actually touch.

### Checks

Every change is checked as follows:
- It builds cleanly (warnings are errors) in both Debug and Release, with clang-cl on Windows (`x64-Debug` and `x64-Release`). CI also builds with MSVC's compiler.
- `ctest` passes in Debug.
- A local session checks these on Windows, and a cloud session on Linux, leaving Windows to CI (see Cloud sessions).
- Touched files pass the clang-format check (see Format above).
- New and changed behavior has unit tests.
- A change to the default instruction set's `.izm` regenerates the `.inc` (see Default instruction set), and `git diff` of the `.inc` shows only what the change meant to change, with no existing opcode or code word changed.
- A change to behavior the manual specifies updates the manual to match (see Manual).
- A change to the syntax of program source or instruction set source updates the VS Code grammars to match (see Editor grammars).

## Manual

The specification lives in the manual, `docs/manual/`, whose `README.md` lists its pages: the history, the hardware specification (`2-Specifications.md`), the microcode reference (`2.1-Microcode.md`), the file formats, the devices, and the Ozzy computer. Read it before changing behavior it covers. Where the code and the manual disagree, say so rather than silently picking one.
- A change to specified behavior (the hardware model, microcode, the default instruction set, or tools the manual documents) updates the manual's pages in the same change, so the user reviews both together.
- Pages are numbered by section (`3-Devices.md`, `3.1-Teletype.md`), so they sort in order. Each starts with a `#` title, and a new page is added to the contents in `README.md`, and to its section's own list if it has one.
- Pages link to each other by file name (`[History](1-History.md)`, `[CMPT](2.2-Default-Instruction-Set.md#cmpt)`), and to the rest of the repository by relative path.

## Editor grammars

The VS Code extension in `editors/vscode` highlights program source (`.oza`) and instruction set source (`.izm`) with TextMate grammars, `syntaxes/oza.tmLanguage.json` and `syntaxes/izm.tmLanguage.json`. They are written by hand, and nothing checks them against the code, so a change to either syntax updates them in the same change, as it does the manual. Instruction names aren't in them (the first word of a `.oza` statement is shown as an instruction, whatever it is), so a new instruction needs no change. What they do name:
- `.oza`: the directives (from `asm/program_grammar.cc`), the number and string formats, the registers, the address forms `S()`, `D()`, and `E()`, the functions in expressions and directives (`SIZE`, `STR`, `PSTR`, `SIGNED`, `HEX`, `WORD`, and `DWORD` from `asm/program_grammar.cc`, and `LOW` and `HIGH` from `asm/expression.cc`), and the segment attributes.
- `.izm`: the `instruction`, `macro`, `values`, and `code` definitions and their options, the placeholders and value types of a source, the microcode operations (from `GetMicrocodeDefs()` in `microcode.cc`), and the microcode's registers, banks, status flags, conditions, and port modes.

The extension's `README.md` says how to install it and see the scopes it gives a token. A devcontainer installs it from the checkout each time VS Code attaches, so a change shows there on the next attach.

## Build system

- Each library or executable is defined by a `CMakeLists.txt` in its own directory using the `gb_add_library` / `gb_add_executable` commands from Game Bits (see `$GB_DIR/CMake/GameBitsTargetCommands.cmake`).
- New source and test files must be added to their module's `CMakeLists.txt` (`<target>_SOURCE` and `<target>_TEST_SOURCE`) or they will not be compiled.
- Defining `<target>_TEST_SOURCE` automatically creates a `<target>_test` executable that links GoogleTest/GoogleMock and registers a ctest test of the same name.
- `<target>_DEPS` is for other CMake targets in the build, which are built first and linked (Game Bits libraries like `gb_container`, and `absl::*`); `<target>_LIBS` is only linked (the existing libraries list `absl::check` and `absl::log` there).
- Executables are written to `bin/`.

## Conventions

These add to the C++ style in the workflow.
- Formatting strictly driven by clang-format in Google style via oz3/.clang-format
- All OZ-3 code is in the "oz3" namespace.
- Every file starts with the four line MIT copyright comment used everywhere in the tree, with the year the file was created.
- Headers use include guards of the form `OZ3_<DIR>_<FILE>_H_` (not `#pragma once`), and end with `}  // namespace oz3` followed by `#endif  // OZ3_<DIR>_<FILE>_H_`.
- Include order: the file's own header first, then C/C++ standard headers in angle brackets, then third-party, Game Bits, and OZ-3 headers in quotes (`"absl/..."`, `"gtest/gtest.h"`, `"gb/..."`, `"oz3/..."`), with blank lines between groups.
- Unit tests live next to the code they test as `<file>_test.cc`, written with GoogleTest/GoogleMock inside `namespace oz3 { namespace { ... } }`. Tests of the default instruction set are split by instruction group (`instruction_test_<group>.cc`), built on `InstructionTest` in `instruction_test.h`, and check results, flags, and exact cycle counts.
- Game Bits' libraries are in `$GB_DIR/src/gb/` (such as `gb/container`, `gb/file`, and `gb/parse`), and the third-party libraries it vendors are in `$GB_DIR/third_party/`.
- Some code predates the workflow's C++ style (`size_t` in a couple of places). Bring it in line when otherwise changing it, rather than in sweeping cleanups.
- C++20, built with clang-cl (and MSVC's compiler, in CI) on Windows and clang on Linux.

## Local sessions

These add to Local sessions in the workflow. A cloud session follows Cloud sessions below instead. Nothing builds against OZ-3's checkout, so any work can be done in its own worktree, and several sessions can run at once. CI on a PR's branch is started as Cloud sessions below describes.

EnterWorktree looks for the worktree in the repository that holds the session's working directory, and a `cd` in the shell moves that directory. Game Bits is a separate repository, so run git in it with `git -C <dir>` instead of `cd`. If the shell has left the main checkout, `cd` back before calling EnterWorktree.

The worktree builds against Game Bits through `GB_DIR` like the main checkout, so it needs no other setup. It has its own `out/` and `bin/`, so its first build in each configuration is a full build.

## Cloud sessions

These add to Cloud sessions in the workflow, which a cloud session reads from `../game-bits/docs/workflow.md` (see Workflow). It works in its own clone, so it needs no worktree. It builds and tests on Linux with the commands above (see Linux), leaving Windows to CI:
- Game Bits is cloned beside this clone, as `../game-bits`, at `origin/main`, with its submodules: `git clone https://github.com/jpursey/game-bits ../game-bits`, then `git -C ../game-bits submodule update --init --depth 1`. CMake finds it there without `GB_DIR`. Where the environment doesn't have Game Bits' packages (configuring fails in SDL), it installs them with `../game-bits/tools/install-linux-packages.sh`. Game Bits' own docs changes (a backlog item or the workflow) are PRs in Game Bits, which needs it attached to the session for push.
- It runs as root, so it runs the tests as an ordinary user it adds, who owns the build tree, as Game Bits does: `useradd -m gbtest` once, then `chown -R gbtest out/build/linux-clang-Debug` and `su gbtest -c "ctest --test-dir out/build/linux-clang-Debug --output-on-failure"` from the clone. Root ignores read-only permissions, so a test of a read-only file passes as root when it shouldn't, as in Game Bits.
- It formats with clang-format 19.1.5 from PyPI, installed in a virtual environment in the session's scratchpad: `python3 -m venv <dir>`, then `<dir>/bin/pip install clang-format==19.1.5`, then `<dir>/bin/clang-format` as in Format above.
- CI (`.github/workflows/cmake.yml`) builds and tests in Debug and Release on both Windows (with MSVC's compiler) and Linux (with clang), and in Debug on Windows with clang-cl, as five parallel jobs (`build-windows-debug`, `build-windows-release`, `build-windows-clang-debug`, `build-linux-debug`, `build-linux-release`), each against Game Bits' `main`, with the Linux jobs installing Game Bits' packages with its script. It runs by itself for pushes to `main` that change more than docs. On a PR's branch it runs only when started by hand (a `workflow_dispatch` run of the CMake workflow on that branch), which the session does as the workflow's Pull requests describes. A comment on the PR says that anything checked by running `ozzyterm` by hand is left for the user.

## Don't
- Don't add or modify code outside `oz3/` without asking. Game Bits code is changed only in Game Bits sessions (see the workflow).
- Don't edit `default_instruction_set.inc` by hand; regenerate it from the `.izm`.
- Don't generate or build Visual Studio solutions (`-G "Visual Studio 17 2022"`); build with Ninja as described above.
