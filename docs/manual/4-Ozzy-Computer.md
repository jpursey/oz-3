# Ozzy Computer

The **Ozzy** is a computer built on the OZ-3: a processor with its cores, memory banks, and ports, a console of a [screen, a keyboard, and a teletype](3-Devices.md), a [timer](3.4-Timer.md), up to four [disk drives](3.5-Disk-Drive.md), `A:` to `D:`, a [power control](3.6-Power-Control.md), which programs shut it down and restart it with, and a [debug port](3.7-Debug-Port.md), which programs tell a debugger on the host about the code they load with.

Ozzys aren't all alike. A config file says how fast an Ozzy is, how many cores and how much memory it has, and which devices it has. Programs find out what they are running on from the **machine table**, which the Ozzy puts in memory at power on. How each device is wired (its port, interrupt, and memory) is the same in every Ozzy, so programs can rely on it.

### The config file

An Ozzy is described by a `.ozzy` file. Everything has a default, so an empty file is the default Ozzy: 1 MHz, one core, 48 ports, one bank with 56 Kiw of RAM, a screen, a keyboard, and a timer, with no drives, and the power control and debug port every Ozzy has.

```
// hello.ozzy
clock_hz: 1000000,  // 1 Hz to 100 MHz
cores: 4,           // 1 to 8
ports: 48,          // 32 to 256
banks: [
  { ram: 0x7FFE },  // Bank 0: pages 1 to 14 (page 0 is always the boot ROM)
  { ram: 0xFFFF }   // Bank 1: every page
],
devices: [
  { type: "screen", columns: 80, rows: 24 },
  { type: "keyboard" },
  { type: "timer", tick_hz: 60 }
],
drives: [
  { preset: "floppy-1440k", image: "disks/system.ozd" },  // A:
  { preset: "hd-20m", image: "disks/work.ozd" }           // B:
],
debug: { maps: ["build", "tools/ozos.oz3m"] }
```

The format is like JSON, without the braces around the whole file: keys needn't be quoted, strings may be in single or double quotes, `//` and `/* */` comments are allowed, and numbers may be hexadecimal (`0x7FFE`). Unlike JSON, commas between entries are optional, so a file can have one entry a line without them, and a comma after the last entry is allowed.

| Key        | Default   | What                                                       |
| ---------- | --------- | ---------------------------------------------------------- |
| `clock_hz` | 1000000   | The clock rate, in Hz: 1 to 100,000,000                    |
| `cores`    | 1         | The cores: 1 to 8                                          |
| `ports`    | 48        | The ports: 32 to 256. Ports 0 to 31 are for devices.       |
| `banks`    | one bank  | The memory banks, 1 to 16 of them (see below)              |
| `devices`  | see below | The devices, each a map with a `type` and its own settings |
| `drives`   | none      | The disk drives, `A:` first, up to 4 (see below)           |
| `debug`    | none      | Where a debugger looks for programs' maps (see below)      |

The cores' [mailboxes](2-Specifications.md#mailboxes) are as well as the `ports`, so every Ozzy has them, one from each core to each core.

#### Banks

`banks` is a list of the Ozzy's banks, from bank 0. Each is a map with one key, `ram`: its RAM pages, as a mask with bit `n` for page `n`, as the read and write masks state pages (see [Specifications](2-Specifications.md#overview)). In hexadecimal, each digit is four pages. A bank with no `ram` has none. The default is one bank, `{ ram: 0x7FFE }`.

Page 0 of bank 0 is always the boot ROM, so bank 0's mask can't have bit 0. Page 1 of bank 0 must be RAM, so bank 0's mask must have bit 1, as the boot ROM's stack and the loader are there (see [The boot ROM's stack](#the-boot-roms-stack)).

#### Devices

`devices` is a list of the Ozzy's devices, each a map with a `type` of `"screen"`, `"keyboard"`, `"teletype"`, or `"timer"`, and its settings. A setting left out takes its default, so `{ type: "screen" }` is an 80 by 24 screen. Without `devices`, the Ozzy has a screen, a keyboard, and a timer, each with its defaults, and `devices: []` is an Ozzy with none. Every Ozzy has a power control and a debug port as well, which a config file doesn't list, as they have no settings and can't be left out.

An Ozzy has at most one of each device, as its console shows one screen and one teletype, it is typed on with one keyboard, and one timer is all its cores need.

Each device is wired the same way in every Ozzy, so a config file doesn't say how:

| Device   | Ports                                   | Interrupt               | Memory            |
| -------- | --------------------------------------- | ----------------------- | ----------------- |
| Power    | 0                                       | none                    | none              |
| Debug    | 5                                       | none                    | none              |
| Screen   | none                                    | 6, on every core        | Page 15 of bank 0 |
| Keyboard | 1 for typed keys, and 6 to 15 key state | 1, shared by every core | none              |
| Teletype | 2                                       | none                    | none              |
| Timer    | 3 for ticks, and 4 the clock            | 0, on every core        | none              |
| Drive A: | 16 to 18                                | 2, on core 0            | none              |
| Drive B: | 19 to 21                                | 3, on core 0            | none              |
| Drive C: | 22 to 24                                | 4, on core 0            | none              |
| Drive D: | 25 to 27                                | 5, on core 0            | none              |

The keyboard has both typed keys and key state (see [Keyboard](3.2-Keyboard.md)), and its interrupt is for typed keys. Its key state is on ports 6 to 15. Each drive has 3 ports, its command, data, and control ports (see [Ports](3.5-Disk-Drive.md#ports)), from port 16 for `A:`, leaving ports 28 to 31 for devices to come. An Ozzy's drives are lettered in order, from `A:`, so an Ozzy with drives always has an `A:`, which may be empty.

The keyboard's interrupt is shared, so each key is handled by only one core (see [Interrupts](2-Specifications.md#interrupts)). The screen's refresh and the timer's tick are news for every core, so they are not shared, and every core with a handler for them is told. A drive's completion is for core 0 alone, which boots the Ozzy and runs the operating system, as the operating system issues every drive command, and a completion can be read only once (see [The command protocol](3.5-Disk-Drive.md#the-command-protocol)). Another core can still use a drive by reading its control port, but only core 0 can wait for its interrupt.

So with a screen, page 15 of bank 0 must not be RAM.

A device's other keys are its settings, with the names, defaults, and ranges its own page gives: see [Screen](3.3-Screen.md#wiring-and-settings), [Teletype](3.1-Teletype.md#wiring-and-settings), and [Timer](3.4-Timer.md#wiring-and-settings). The keyboard has no settings, so it is only `{ type: "keyboard" }`. A timer's `tick_hz` is at most 65535, as the machine table holds it in a word, and at most `clock_hz`, as the timer ticks at most once a cycle. So an Ozzy slower than 60 Hz needs a slower timer than the default, or none.

#### Drives

`drives` is a list of the Ozzy's disk drives, lettered in order: the first is `A:`, the next `B:`, and so on, up to `D:`. They are a list of their own, as they are the one device an Ozzy has several of, and their order names them. A drive with no disk keeps its place, so an Ozzy whose only disk is in `B:` has an empty `A:` before it. There are no drives by default.

Each drive is a map with two keys of the Ozzy's own, and the drive's settings, with the names, defaults, and ranges its own page gives (see [Disk Drive](3.5-Disk-Drive.md#wiring-and-settings)):

| Key      | Default | What                                                                 |
| -------- | ------- | -------------------------------------------------------------------- |
| `preset` | none    | The drive's timing preset (below), which every drive names           |
| `image`  | none    | The disk image in the drive at power on, or none for an empty drive  |

The preset is the drive's kind, and the drive's other settings change what it gives, in any order, so `{ preset: "hd-20m", latency_ms: 30 }` is a 20 MB hard disk with a faster seek. The presets are the Disk Drive's [timing presets](3.5-Disk-Drive.md#timing-presets):

| Preset         | Approximates                            |
| -------------- | --------------------------------------- |
| `floppy-360k`  | 5¼″ 360 KB double-density floppy (1981) |
| `floppy-720k`  | 3½″ 720 KB double-density floppy (1986) |
| `floppy-1440k` | 3½″ 1.44 MB high-density floppy (1987)  |
| `hd-10m`       | 10 MB hard disk, PC/XT class (1983)     |
| `hd-20m`       | 20 MB hard disk (1984)                  |
| `hd-40m`       | 40 MB hard disk, AT class (1986)        |

An image is a host file, made with [`oz3dsk`](3.5-Disk-Drive.md#oz3dsk), whose path is written the host's way. A relative path is from the config file's folder, so a config and its disks move together. A path that starts with a protocol, as `file:disks/a.ozd` does, is kept as written, so a relative one is from that protocol's current folder instead. The host may give the config file's folder a protocol of its own: [`ozzyterm`](#running-ozzy) names it `config:`, so `config:/disks/a.ozd` is the same image as `disks/a.ozd`. Two drives can't have the same image, and while an Ozzy runs, nothing else may change its images (see [Disks coming and going](3.5-Disk-Drive.md#disks-coming-and-going)). A read-only image is a write-protected disk.

#### Debug

`debug` is a map of the settings for debugging the Ozzy's programs, which a debugger on the host uses, and the machine doesn't. It has one key, `maps`: a list of folders and [map files](2.5-Program-Source.md#oz3asm) (`.oz3m`) to look in for the maps of the modules programs tell the debug port about (see [The debug port's modules](#the-debug-ports-modules)), in the order to look. Each is a host path, written as a drive's `image` is, and relative to the config file's folder in the same way. There are none by default.

#### Errors

A config file with an error doesn't make an Ozzy. An unknown key, a value of the wrong type, and a value out of range are all errors, so a typo never goes unnoticed. Each error names the file, the line and column of the value it is about, and its setting, by its keys and list indexes:

```
hello.ozzy(12:5): devices[1].port: unknown key
hello.ozzy(2:8): cores: must be an int
hello.ozzy(15:3): drives[1]: missing preset
hello.ozzy(17:18): debug.maps[0]: must be a string
```

The Ozzy's own rules are checked once the whole file is read, so their errors name the file and the setting, but not a line:

```
hello.ozzy: banks[0]: RAM can't be on the boot ROM's page
hello.ozzy: banks[0]: page 1 must be RAM, for the boot ROM's stack
hello.ozzy: screen: page 15 of bank 0 is RAM
hello.ozzy: timer: tick_hz must be at most 65535
hello.ozzy: drive B: image disks/a.ozd is also drive A's
```

A device's settings that don't fit together (such as a screen of more than 4080 cells) are errors naming the device: `Screen`, `Teletype`, `Timer`, or a drive's letter, as in `Disk drive A: has 0 slots, but it must have 1 to 255`. So is an image that doesn't open: `Drive A: Disk image disks/system.ozd doesn't exist`.

### Memory

Each page of a bank is RAM, the boot ROM, a device's, or empty. An empty page has no memory: it reads 0, and writes to it are ignored.

| Bank 0 pages | What                                                                     |
| ------------ | ------------------------------------------------------------------------ |
| 0            | The boot ROM, with the machine table at F00h                             |
| 1            | RAM, always, with the loader at 1000h and the boot ROM's stack below 1200h (see [The boot ROM's stack](#the-boot-roms-stack)) |
| 2 to 14      | RAM, by default                                                          |
| 15           | The screen, if the Ozzy has one                                          |

* **The boot ROM** is page 0 of bank 0, in every Ozzy. Cores can read it, but not write it.
* **RAM** is the pages the config's `ram` masks give, and no others. It is all 0 at power on. Page 1 of bank 0 is always RAM, for the boot ROM's stack and the loader (see [The boot ROM's stack](#the-boot-roms-stack)).
* **A device's pages** are its own, as the screen's page is (see [Screen](3.3-Screen.md)). They are never RAM or the boot ROM, so the machine table says plainly what each page is. Without a screen, page 15 of bank 0 may be RAM.

### The machine table

At power on, the Ozzy writes the **machine table** into the boot ROM's page, at F00h in bank 0, so the boot ROM, and the operating system after it, learn the hardware from it. It is 256 words, and everything in it has a fixed place, so a program finds what it needs at a constant address:

| Words      | What                                  |
| ---------- | ------------------------------------- |
| F00h-F07h  | The header                            |
| F08h-F27h  | 16 bank entries, of 2 words each      |
| F28h-FA7h  | 16 device entries, of 8 words each    |
| FA8h-FFFh  | Reserved: 0                           |

| Word | Header                                     |
| ---- | ------------------------------------------ |
| 0    | Version: 1                                 |
| 1, 2 | Clock rate, in Hz: a dword, low word first |
| 3    | Cores                                      |
| 4    | Ports                                      |
| 5    | Banks                                      |
| 6    | Devices                                    |
| 7    | Reserved: 0                                |

Bank `n`'s entry is at `F08h + 2n`, with bit `p` for page `p`. A bank the Ozzy doesn't have is 0, 0: no ROM, and no RAM.

| Word | Bank entry                                   |
| ---- | -------------------------------------------- |
| 0    | ROM pages: 0001h for bank 0, and 0 otherwise |
| 1    | RAM pages                                    |

Device entry `n` is at `F28h + 8n`. The Ozzy's devices come first, in a fixed order: the power control, the debug port, the screen, the keyboard, the teletype, the timer, then the drives in letter order, for those it has. The entries after them are all 0.

| Word | Device entry                                                                                   |
| ---- | ---------------------------------------------------------------------------------------------- |
| 0    | Type: 1 for the screen, 2 the keyboard, 3 the teletype, 4 the timer, 5 a drive, 6 the power control, 7 the debug port, 0 for none |
| 1    | Port (the keyboard's typed keys, the timer's tick port, or a drive's command port), or FFFFh for none |
| 2    | Interrupt, or FFFFh for none                                                                   |
| 3    | Interrupt cores, with bit `n` for core `n`, and bit 15 if it is shared, or 0 for no interrupt  |
| 4    | Bank of the device's pages, or FFFFh for none                                                  |
| 5    | First page, or FFFFh for none                                                                  |
| 6, 7 | The type's own: the screen's columns and rows, the keyboard's first key state port (FFFFh for none) and 0, the timer's ticks a second and 0, a drive's letter (41h to 44h for `A` to `D`) and slots, and otherwise 0 |

* A device's port, interrupt, and pages are always the same (see [Devices](#devices)), but the table gives them anyway, so it describes the hardware whole.
* The interrupt cores are only cores the Ozzy has, so the screen's, every core, is 0001h on an Ozzy with one core, and the keyboard's, shared by every core, is 8001h.
* A program finds a device by its type, not its place in the table, as an Ozzy may not have every device. It reads the entries from F28h until the header's count of devices, or until an entry of type 0. Devices to come will have types of their own.
* What disk is in a drive, if any, isn't in the table, as it changes while the Ozzy runs. A program asks the drive (see [Disk](3.5-Disk-Drive.md#disk)).
* A program checks the version, which changes only if the table's layout does.

For example, the default Ozzy's table is:

| Words      | Values                               | What                                                            |
| ---------- | ------------------------------------ | --------------------------------------------------------------- |
| F00h-F07h  | 1, 4240h, 000Fh, 1, 30h, 1, 5, 0     | Version 1, 1 MHz, 1 core, 48 ports, 1 bank, and 5 devices       |
| F08h-F09h  | 0001h, 7FFEh                         | Bank 0: the boot ROM on page 0, and RAM on pages 1 to 14        |
| F0Ah-F27h  | 0                                    | Banks 1 to 15, which it doesn't have                            |
| F28h-F2Fh  | 6, 0, FFFFh, 0, FFFFh, FFFFh, 0, 0   | The power control, on port 0                                    |
| F30h-F37h  | 7, 5, FFFFh, 0, FFFFh, FFFFh, 0, 0   | The debug port, on port 5                                       |
| F38h-F3Fh  | 1, FFFFh, 6, 0001h, 0, 0Fh, 50h, 18h | The screen: interrupt 6 on core 0, page 15 of bank 0, 80 by 24  |
| F40h-F47h  | 2, 1, 1, 8001h, FFFFh, FFFFh, 6, 0   | The keyboard: typed keys on port 1 with interrupt 1 shared on core 0, and key state on ports 6 to 15 |
| F48h-F4Fh  | 4, 3, 0, 0001h, FFFFh, FFFFh, 3Ch, 0 | The timer: ticks on port 3 with interrupt 0 on core 0, and the clock on port 4, at 60 ticks a second |
| F50h-FFFh  | 0                                    | No more devices, and the reserved words                         |

### The boot ROM

At power on, core 0 runs the boot ROM from its start, and the other cores are idle. The boot ROM reads the machine table to find the screen, the keyboard, the teletype, and drive `A:`, shows the banner, and then:

* **With a keyboard**, it shows the prompt, `Press Enter to Boot...`, and waits for Enter, to boot from the disk in `A:` (see [Booting](#booting)).
* **Without one**, it halts, as nothing could answer a prompt.

It shows everything on the screen, or without one, on the teletype, or with neither, nowhere, though it still boots.

**The banner** is the boot ROM's version, then a blank line, then the Ozzy's hardware from the machine table: its cores, RAM, and clock rate, and its drives, by letter. The RAM is in K, as old machines wrote it: on an Ozzy, K is 1024 words (1 Kiw), so a page is 4K. The clock rate is in the largest of Hz, kHz, and MHz that it is a whole number of (`4770 kHz`, or `32768 Hz`). Without drives, the drives line is `Drives: none`.

**On the screen**, the boot ROM clears the screen, filling every cell with a space, and shows the banner at the top, each line a column in, in a box drawn with the cells' edge lines (see [Screen](3.3-Screen.md)), so the box takes no cells of its own. The box is the banner's four rows, from the first column to the blank column after its widest line: its top row's cells have the top line, its bottom row's the bottom line, its first column's the left line, and its last column's the right line, so the corners have two. Then come a blank row, the prompt, another blank row, and the **status row**, empty until Enter. While the boot ROM waits, the cursor, a slow blinking underline, is after the prompt. The default Ozzy shows this (with the box drawn here in line characters):

```
┌────────────────────────┐
│ Ozzy 1.0               │
│                        │
│ 1 core  56K RAM  1 MHz │
│ Drives: none           │
└────────────────────────┘

Press Enter to Boot...
```

The screen never scrolls, and no line wraps: on a screen too small for it, what passes the right edge or the bottom row isn't drawn.

**On the teletype**, the banner and the prompt are the same without the box, each line ending with a carriage return and a line feed, and each status is a line of its own after the prompt. After an error, it prints a blank line and the prompt again:

```
Ozzy 1.0

1 core  56K RAM  1 MHz
Drives: A

Press Enter to Boot...
Loading...
ERROR: No disk in drive A:

Press Enter to Boot...
Loading...
```

#### Waiting for Enter

With a keyboard, the boot ROM is the keyboard's interrupt handler, for interrupt 1 on core 0, and waits with `WAIT`, which each key's interrupt ends. The other cores have no handler for it, so each drops its own copy. It reads the keys from port 1 (see [Keyboard](3.2-Keyboard.md)), and ignores every one but Enter, echoing nothing. Only the key counts, not the modifier keys held with it, so `Ctrl` with `M`, which is Enter (0Dh), boots too. Keys pressed while the boot ROM shows the banner wait in the keyboard, and count once it prompts. Keys pressed while it boots are thrown away, so they neither count toward the next prompt nor reach the loader.

Interrupts are enabled only while it waits. The boot ROM sets no handler for any other interrupt, so a core 0 interrupt from another device, such as the screen's refresh or the timer's tick, is dropped.

#### Booting

On Enter, the boot ROM hides the cursor and shows `Loading...`. Then it reads the boot area of the disk in `A:` (see [Superblock](3.5-Disk-Drive.md#superblock)) with `READ BOOT` to 1000h to 10DFh of bank 0, just below its stack, and checks that its last two words are the **boot signature**, `"BOOT"` packed: 4F42h, 544Fh. If they are, it tells the debug port about the code in the boot area, the **loader**, as module 1 (see [The debug port's modules](#the-debug-ports-modules)), and starts it (see [The loader](#the-loader)). If anything fails, it shows why and waits for Enter again:

| Why                                     | Status                       |
| --------------------------------------- | ---------------------------- |
| The Ozzy has no drive `A:`              | `ERROR: No drive A:`         |
| **no disk** (20h)                       | `ERROR: No disk in drive A:` |
| **unformatted** (23h)                   | `ERROR: Disk not formatted`  |
| The last two words aren't the signature | `ERROR: Not a system disk`   |
| Any other status, such as **I/O error** | `ERROR: Disk error 25h`      |

Each status replaces the last on the status row, which is cleared first. The boot ROM boots only from `A:`, whatever disks the other drives hold. It resets the drive first, so it starts from idle whatever ran before, and polls the drive's ports, never taking its interrupt (see [Disk Drive](3.5-Disk-Drive.md)). A disk can be put in `A:` while the boot ROM waits, and Enter tries again.

#### The loader

A disk whose boot area holds a loader is a **system disk**. The loader is the disk's own code, so what it loads, and how, is up to it, such as an operating system file, with the drive's ordinary commands. It is a bare program of at most 224 words, ending with the boot signature, which `oz3asm --bare` assembles and `oz3dsk boot` writes (see [Bare programs](2.4-Program-Files.md#bare-programs) and [oz3dsk](3.5-Disk-Drive.md#oz3dsk)):

```
; boot.oza: assembled with oz3asm --bare, then written with
;   oz3dsk system.ozd boot boot.oz3
    .STACK 0                ; It runs on the boot ROM's stack
    ...                     ; The loader
    .DS 222 - $             ; Padding up to word 222
    .DW "BOOT"              ; The boot signature, in the last two words
```

The boot ROM starts it with `RST SELF, CODE | STACK | DATA | EXTRA` (see [RST](2.2-Default-Instruction-Set.md#rst)), so:

* Every bank is bank 0.
* `BC` and `BD` are 1000h, the loader's first word: it starts at `IP` 0, and reads its own words as `D(n)`.
* `BS` is 1200h, the end of the boot ROM's stack, with `SP` 0, so the loader's stack starts empty at the top of the boot ROM's.
* `BE` is 0, so the machine table is at `E(F00h)`.
* `R0` is the boot drive's command port (16 for `A:`), and `R1` its number (0 for `A:`).
* No interrupt handlers are set and interrupts are disabled, as `RST` of `CODE` leaves them, and its notify flag (`N`) is set, so its first `WAIT` ends at once.
* The keyboard is empty, as the boot ROM throws away the keys pressed while it boots, and no interrupt its own work raised is pending, such as the drive's for `READ BOOT`, so the loader's first drive interrupt is for its own command.
* RAM is as at power on, but for the loader itself and the boot ROM's stack, which the loader now owns, so it may use all of 1000h to 11FFh.

The other cores are still idle, as at power on, until the loader or what it loads starts them.

A loader that fails hands back to the boot ROM: it puts an error code from 1 to FFh in `R0`, and jumps to the boot ROM's **exit**, at 0002h of bank 0, which is `JP 0F002h` from the loader's `BC` of 1000h. The exit restarts the boot ROM with `RST SELF, CODE | STACK | DATA`, keeping `R0`, so the boot ROM starts again as at power on, but for showing `ERROR: Loader error XXh`, the code as a hex byte (only `R0`'s low byte), as the status, below the prompt. Enter boots again, from whatever disk is in `A:` by then. Keys pressed while the loader ran are thrown away. RAM isn't cleared, and the loader may leave the drive busy, as the boot ROM resets it before it reads. The loader needs to know nothing about the screen, teletype, or keyboard to report its error, as the boot ROM shows it. An error code of 0 is the boot ROM starting at power on, so it shows no error.

#### The boot ROM's stack

The boot ROM's stack is in page 1 of bank 0, which is always RAM, and ends at 1200h, just after the loader's 224 words at 1000h.

* Core 0's `STACK` bank is bank 0, and `BS` is 1200h, so the stack grows down from 11FFh. The host sets `BS` at power on, and the boot ROM's exit sets it again.
* The boot ROM's variables are the first 9 words it pushes, at the top of the stack (11F7h to 11FFh), and its stack is below them, above the loader.
* The rest of RAM the boot ROM leaves alone, so all of it from 1200h is free for what the loader loads.

The boot ROM's source is `oz3/ozzy/machine/boot_rom.oza`, written for the [default instruction set](2.2-Default-Instruction-Set.md), which `oz3asm` assembles for a listing (see [Program Source](2.5-Program-Source.md#oz3asm)).

#### The default loader

The default loader, `oz3/ozzy/machine/loader.oza`, is the loader a system disk is given by default. It loads `OZOS.SYS`, the operating system, from the boot drive and starts it. The file is a [bare program](2.4-Program-Files.md#bare-programs), which the loader puts just after itself and the boot ROM's stack, in bank 0: from 1200h, through as many of the pages after page 1 as its contents and stack fill. If those pages aren't all RAM in the [machine table](#the-machine-table), or it would pass the end of bank 0, the loader puts it at 0 in the first of banks 1 to 15 whose pages are RAM from page 0 to where it ends. Either way, its contents and stack are at most FFFFh words, as the header says them in a word.

The loader opens the file, reads all of it with one `READ PACKED`, sending each data block's words straight to where they go as they arrive, and closes it (see [Disk Drive](3.5-Disk-Drive.md)). It writes the blocks with `EXTRA` set to where the operating system goes. Then it tells the debug port about it, as module 2 (see [The debug port's modules](#the-debug-ports-modules)), and starts it as a bare program at its first word, `b` (1200h in bank 0, or 0 in another bank), with `RST SELF, CODE | STACK | DATA | EXTRA` (see [RST](2.2-Default-Instruction-Set.md#rst)), so:

* `CODE`, `STACK`, and `DATA` are its bank, which it can read from `MB`. `BC` and `BD` are `b`, and `BS` is `b` plus its contents and stack words, with `IP` and `SP` 0.
* `EXTRA` is bank 0 at base 0, so the machine table is at `E(F00h)`.
* `R0` and `R1` are the boot drive's command port and number, as the loader was given them.
* `R2` is the pages of its bank the operating system is in, from its first (page 1 in bank 0) to its last, a bit for each (bit 0 for page 0), so that it doesn't put programs over itself. The loader and the boot ROM's stack, at 1000h to 11FFh of bank 0, are free once it starts, and so is every RAM page `R2` leaves out.
* Interrupts are disabled with no handlers set, and the notify flag is set, as `RST` of `CODE` leaves them.

If it can't load the file, it fails with an error code, which the boot ROM shows as `ERROR: Loader error XXh` (see [The loader](#the-loader)):

| Error code | Why                                                                                       |
| ---------- | ----------------------------------------------------------------------------------------- |
| 01h to 25h | The drive's status for a command that failed, such as **not found** (10h) for no `OZOS.SYS`, or **I/O error** (25h) (see [Disk Drive](3.5-Disk-Drive.md)) |
| F1h        | The file isn't a bare program                                                             |
| F2h        | The file isn't exactly as long as its header and blocks say, or a block ends past its contents |
| F3h        | The file doesn't fit: not in bank 0 from 1200h, nor in any other bank from 0             |

A block that ends past the contents fails before any of its words are written, so the loader never writes outside the RAM it found for the operating system. It doesn't check the rest of what makes a bare program valid, such as blocks being in order and not overlapping, which can't write outside it.

### The debug port's modules

Code that loads other code tells the [debug port](3.7-Debug-Port.md) what it loaded, as a module with an id of its own, so a debugger on the host can follow it. Booting an Ozzy loads two modules, which keep their ids:

| Id | Module     | Announced by                                  | Drive          | Cores  | Segment                                                                 |
| -- | ---------- | --------------------------------------------- | -------------- | ------ | ----------------------------------------------------------------------- |
| 1  | `<LOADER>` | The boot ROM, before it starts the loader     | `A:` (0)       | Core 0 | The boot area's 224 words at 1000h of bank 0                            |
| 2  | `OZOS.SYS` | The default loader, before it starts the OS   | The boot drive | Core 0 | The OS's contents and stack, at `b` in its bank (see [The default loader](#the-default-loader)) |

The boot ROM waits for the debug port to take the record's last word before it starts the loader. The default loader doesn't wait, as it needs no wait: the debug port takes each word the cycle after it is written. Either way, the host knows of the code before it runs. An operating system with no contents or stack has no words to announce, so the debug port ignores the default loader's record of it, as a segment of size 0 is 64 Kiw, which doesn't fit after 1200h. A disk's own loader may announce what it loads too, as module 2. So the operating system picks the ids of the programs it loads from 3.

`ozzyterm` drops two kinds of record the debug port takes, as it can't act on them, and says so in the panel's log, which it doesn't show for them: a module its debugger can't follow, as its segments overlap each other, which also drops the module with that id before it (`Debug port: module "AB" (id 5) dropped: Segment 1 of AB overlaps segment 0.`), and a break for a core the Ozzy doesn't have (`Debug port: break for core 5 dropped: the Ozzy has 2 cores.`). Only the first 10 of these after each power on (a restart included) are logged, and then one line saying no more are (`Debug port: more records dropped, which aren't logged until the Ozzy powers on again.`), so a program that writes such records over and over can't push everything else out of the log.

### Running Ozzy

`ozzyterm` runs an Ozzy in the console (the Windows console, or a terminal on Linux and other POSIX systems), from its config file, or the default Ozzy without one:

```
ozzyterm [--stats] [config file]
```

The repository's [configs](../../configs) folder has configs to start from: `console.ozzy`, the default Ozzy written out with two empty floppy drives, and `teletype.ozzy`, an Ozzy with a teletype in place of its screen.

Paths are written the operating system's way, absolute or relative to the current directory, or start with a protocol, as `file:/home/me/a.ozzy` does. The config file's folder is also the `config:` protocol, or the current directory without a config file, so `config:/disks/a.ozd` is `disks/a.ozd` in the config's folder wherever `ozzyterm` runs from. A relative path in it is from that folder too: `config:disks/a.ozd` is `config:/disks/a.ozd`.

It runs at the Ozzy's clock rate, drawing the console 60 times a second. If the host falls behind, the Ozzy slows down rather than racing to catch up. A config file with an error prints it and doesn't run. A power on that fails, such as for a disk image that doesn't open, leaves the Ozzy off, with why in the [panel](#the-panel), where the disk can be changed and the Ozzy powered on again. With `--stats`, once it quits, it says how it ran while the Ozzy was on: the frames it drew a second, the time each took on average to run the Ozzy and draw it, and the Ozzy's cycles a second, which is below its clock rate if the host fell behind.

* **The console** is the Ozzy's, and its panel's, while it runs, whatever devices the Ozzy has. It shows the Ozzy in place of what the console showed, which is back once `ozzyterm` quits, so nothing the Ozzy showed stays in the console.
* **The screen** is drawn as text. Each character is drawn as the Unicode character closest to its glyph, with the inverse, half intensity, blink, and top and bottom line attributes. The cursor is drawn in its cell as the screen draws it, blinking as the screen's does: underlined for an underline cursor (or inverted, where the cell is underlined already), and inverted for the others. Text can't show the left and right lines, redefined glyphs, the alternate character set, or compact rows, so those are left out. The console needs to be at least as large as the screen: while it is smaller, it says how large it needs to be in place of the screen. In a larger console, the screen is centered, and every cell around it is a faint light shade (░). A font with Unicode's sextants (such as Cascadia Mono) draws them.
* **The teletype**, in an Ozzy without a screen, prints in a view the size of the console, which the Ozzy doesn't know of, as on a teletype's paper: the line being printed is the bottom row, with the lines before it above, so they scroll up from the bottom as lines are added, and the cursor is where the next character prints. A line wraps at the console's width, and is wrapped again when the console resizes. A carriage return goes back to the start of the line, a line feed to a new line in the same column, a backspace one column left, a tab to the next column that is a multiple of 8, and a bell rings the console's. Other control characters are dropped. The view keeps the last 1000 lines, of up to 1000 columns each, and at the last column, each character prints over the one before, as at a teletype's right margin. In an Ozzy with a screen, the teletype's output isn't shown, and with neither, the console says so.
* **The keyboard** takes the console's keys, as typed keys, with the key events [Keyboard](3.2-Keyboard.md#key-events) lists, and as key state, each key held from its press to its release, by where it is on the keyboard (see [Key codes](3.2-Keyboard.md#key-codes)). Every key is typed, Ctrl+C too, but for the keys that quit, which are still in the key state. When the console loses focus, every key held is released, as the console doesn't see keys released elsewhere. A terminal sends only the characters typed, so there a character holds no Shift, and the key state is made up from each typed key: its key is where it is on a US keyboard (`!` is the 1 key), pressed and released at once, with the left Shift, Ctrl, and Alt its modifiers say. So a program sees each key pressed but never held, and a key held down pressed again as the terminal repeats it.
* **The drives** have the disks the config gives them until the panel's `insert` and `eject` change them, whether the Ozzy is on or off. A disk stays in its drive through restarts until it is ejected. Each drive writes back to its image what it hadn't yet when the Ozzy powers off, while ejecting a disk loses it, as pulling a floppy would (see [Disks coming and going](3.5-Disk-Drive.md#disks-coming-and-going)). Closing the Windows console's window gives `ozzyterm` only the few seconds Windows allows before ending it, which may not be long enough for a large write-back, so quit with Ctrl+Alt+Q to be sure. While a disk is in a drive, nothing else may change its image, not even `oz3dsk`.
* **The timer's date and time**, and the drives' file stamps, are the host's, in its local time zone. They keep the host's time even when the Ozzy doesn't keep up with its clock rate, so then they drift from the timer's ticks and milliseconds.
* **Powering off** is a program's to ask for, on the power port (see [Power Control](3.6-Power-Control.md)). A restart powers the Ozzy off and on again at once: RAM is cleared, every device starts as at power on (so the teletype's view starts empty), the drives write back and keep their disks, and the boot ROM starts over, and the panel's log says `The Ozzy restarted.` A shutdown powers it off, and leaves it off, with the panel open and its log saying so with the exit code (`The Ozzy shut down, exit code 3.`), until the panel's `on` powers it on again, or `ozzyterm` quits, which exits with 0. If a program asks more than once before the Ozzy powers off, which takes up to a frame, the first request is the one acted on.
* **Quitting** is Ctrl+Alt+Q, Ctrl+Break in the Windows console, closing the console's window, or the panel's `quit`, each of which exits with 0. AltGr is Ctrl+Alt, so where AltGr with Q types a character (such as @), it types it rather than quitting.

#### The panel

The panel is the host's controls for the Ozzy, as the switches and drive slots on the front of a machine were. Ctrl+Alt+P (Shift may be held too) opens and closes it, whether the Ozzy is on or off, and AltGr with P types its character where it has one, as with Q. While it is open, the Ozzy keeps running in the space it leaves, and keys go to the panel. It is views in areas around the Ozzy's, as an editor's are: the header, rows across the top; the footer, rows across the bottom; and the left, right, and bottom areas around the Ozzy. Each of the left, right, and bottom holds tabs, each a group of views, and shows one tab at a time; an area whose views are all hidden isn't drawn. Outside the debugger, the left and right hold nothing. While the panel is closed, the Ozzy has the whole console, unframed.

While it is open, the Ozzy and each of the left, right, and bottom that has a view to show are framed, sharing the lines between them. The bottom is either across the whole width, below the others (`layout full`), or below the Ozzy only, with the left and right running from the header to the footer (`layout between`). The names of an area's tabs are in the top line of its frame, the selected one inverse, and an area of one tab has its name there as a title. The selected tab's views split its area, stacked in the left and right and side by side in the bottom, with a line between each. A view stacked below another may have a title, as the registers do, which is in the line above it, as a tab's name is. The view that has focus is framed as a whole box of double lines, the lines it shares included, and the single lines that reach it stop just short of it. The box is around that view only, so where views share a tab, it shows which of them the keys go to.

```
 layout full                           layout between
  header                                header
 ┌ Left ─┬─────────────────┬ Right ┐   ┌ Left ─┬─────────────────┬ Right ┐
 │ view  │                 │ view  │   │ view  │                 │ view  │
 ├───────┤      Ozzy       │       │   ├───────┤      Ozzy       │       │
 │ view  │                 │       │   │ view  │                 │       │
 ├ Tab 1 ─ Tab 2 ──────────┴───────┤   │       ├ Tab 1 ─ Tab 2 ──┤       │
 │ view    │ view                  │   │       │ view   │ view   │       │
 └─────────┴───────────────────────┘   └───────┴────────┴────────┴───────┘
  footer                                footer
```

Each of the left, right, and bottom is as big as its views want, up to a quarter of the console's width (the left and right) or height (the bottom), and bigger only with room the Ozzy's view doesn't need, the right growing before the left. The Ozzy's view needs its screen's size, kept while the Ozzy is off, or with a teletype or neither, the whole console.

| View    | Where                     | Keys | What                                                                                                      |
| ------- | ------------------------- | ---- | --------------------------------------------------------------------------------------------------------- |
| machine | Among the others, framed  | Ctrl+O | The Ozzy itself, always shown, which takes the keys while it has focus and the Ozzy is on and running, with a keyboard |
| status  | The header, in inverse    |      | Whether the Ozzy is on, its clock rate, its speed over the last second (once one has run) or why it stopped (see [Debugging](#debugging)), and each drive's disk |
| log     | The bottom, in a Log tab  | Ctrl+L, Ctrl+Alt+L | What commands said and what the Ozzy did, the last 1000 lines, newest at the bottom; hidden until `view log`, `focus log`, or `help` shows it, each of which shows the bottom and selects the log's tab too |
| modules | The left, in a Modules tab | Ctrl+U, Ctrl+Alt+U | While the debugger is open, the Ozzy's modules and their source files, to show in the code view (see [Debugging](#debugging)) |
| code    | The right, in a Debug tab, above the registers | Ctrl+D, Ctrl+Alt+D | While the debugger is open, the code of the Ozzy's modules, as source or disassembly, with where the current core is at a stop and the breakpoints (see [Debugging](#debugging)) |
| registers | The right, in a Debug tab, below the code, under a `Registers` title | Ctrl+R, Ctrl+Alt+R | While the debugger is open, a core's registers, the current core's unless moved off it, read at a stop (see [Debugging](#debugging)) |
| memory  | The bottom, in a Memory tab | Ctrl+E, Ctrl+Alt+E | While the debugger is open, memory from an address, read at a stop (see [Debugging](#debugging)) |
| prompt  | The footer                | Ctrl+P | `> ` and the command being typed                                                                          |
| choice  | Over everything, framed   |      | A choice a command asks for, such as where `mem` shows a location that is in several places: a question, then the options, the selected one in inverse, which Up, Down, PageUp, PageDown, Home, and End move, until Enter chooses it, running what the command does with it, or Escape cancels it |
| error   | Over everything, framed, over the choice |      | A command's error, or why a power on failed, until Enter or Escape dismisses it, open panel or not        |

A view's keys are among the panel's hot keys, after its commands': the first (Ctrl with a letter) focuses the view, as `focus` does, and the second (Ctrl+Alt with the letter) shows or hides it, as `view` does. `focus` and `view` with no name list the views with their keys. The prompt has only the first, as Ctrl+Alt+P opens and closes the panel, and so does the machine, which is always shown. AltGr is Ctrl+Alt, so where AltGr with one of the letters types a character (such as € with E), it types it rather than running the key, as with P and Q, though the prompt takes only ASCII. Where a desktop takes one of the Ctrl+Alt keys for itself (as some take Ctrl+Alt+L to lock the screen, or Ctrl+Alt+D to show the desktop), `view` still works.

In a console the screen's size, the status, the prompt, and the Ozzy's frame take four of its rows and two of its columns, so the screen doesn't fit beside them, and the console says so until it is made larger or the panel closes.

Each typed key goes to the first that takes it: Ctrl+Alt+Q, which quits; Ctrl+Alt+P; the error or the choice, which has focus while it is shown and takes every key; the panel's hot keys (those of its commands below, and F6 and Shift+F6, which move focus to the next or previous view, which is any view in the left, right, or bottom, in any of its tabs, the prompt, or the Ozzy while it takes keys, selecting the tab of the view they move to, which stays selected as focus moves on); and then the view that has focus. F6 goes through the views in the same order whichever tabs are selected: the Ozzy, the log, the memory, the prompt, the modules, the code, and the registers, passing over those that are hidden. The panel's hot keys are the panel's while it is open, or while the Ozzy takes no keys (as while it is off), so while it is closed and the Ozzy is on, the Ozzy gets them, Ctrl+Alt with an arrow and the views' keys included. Where a desktop takes Ctrl+Alt with an arrow for itself (as some do to switch workspaces), `area` and `layout` still work. Opening the panel focuses the prompt, and closing it the Ozzy, and F6 can focus the Ozzy, or a view of the left, right, or bottom, with the panel still open, as can a view's key (Ctrl+O for the Ozzy). Dismissing the error, or making or canceling the choice, gives focus back to the view that had it. The prompt edits its line (at most 1000 characters) as a shell does: a typed character is inserted at the cursor, Backspace and Delete take off the character before and after it, Left, Right, Home, and End move it, Ctrl+Left and Ctrl+Right move it to the start of the word before it and the end of the word after it (a word being letters, digits, and `_`), and Escape clears the line. Shift with any of these keys is the same key. A line wider than the prompt shows the part around the cursor. Enter runs the line as a command, adding it to the log, and Up and Down go back and forth through the last 100 lines entered (each blank line left out, and a line entered twice in a row kept once), Down past the last giving back the line that was being typed. Tab completes the word before the cursor: to the only word it may be, followed by a space unless it leaves a string open or a space follows already (the cursor then going past it), or else as far as the words it may be agree, ignoring case. A Tab that can't complete it further, or would make the line too long, lists those words in the log, showing it. The first word completes to a command's name, and `view`, `focus`, `area`, and `layout` complete what each names, `help` a command's name, `insert` and `eject` a drive, `bp` its action, then a breakpoint's id or `all` after `clear`, `enable`, and `disable`, or `core` or `all` after `set`'s location, and `module` its action. A path and a location complete to nothing yet. The log scrolls with Up, Down, PageUp, PageDown, Home, and End. When the Ozzy loses focus, every key it holds is released, so a program never sees a key held that it can't see released. Keys pressed and released in a frame where focus moves to another view are dropped, so the keys that moved it (such as Ctrl+Alt+P) don't reach the view that has it now. While the Ozzy has the keys, only Ctrl+Alt+B (`break`) is the panel's, and keys pressed in a frame that ran it are dropped, so the Ozzy never sees it, though its keys released still reach it. So are the keys pressed in a frame that ran any hot key while the Ozzy had focus with the panel open, as a view's show or hide key does. While the Ozzy is stopped, it takes no keys, so all the hot keys are the panel's, open or not.

A command's name and a drive are written in any case, and a drive with or without its colon (`a`, `B:`). An image is a path in double quotes, read as written with no escapes, so `"C:\disks\a.ozd"` needs no doubled backslashes, and is a path as on the command line (see above). A `""` in it is read as written too, as two quotes. A number is a decimal integer. A location, for the debugger's commands, is written with nothing between its parts, as `"OZOS.SYS"[MAIN@LOOP+2]`, and its strings follow the debugger's rule, where `""` is a `"` (see [Debugging](#debugging)). Punctuation a command doesn't take is a parse error. What a command says is added to the log, and its error is shown in the error.

A command is there only while it applies: `on` while the Ozzy is off, and `off`, `restart`, `bp`, and `module` while it is on. One typed where it isn't there is an unknown command, as any other is, and `help` lists only those there now. Powering the Ozzy on, or restarting it, leaves the panel as it was.

| Command                    | Hot key    | What                                                                                                                  |
| -------------------------- | ---------- | --------------------------------------------------------------------------------------------------------------------- |
| `on`                       |            | Powers the Ozzy on, while it is off                                                                                   |
| `off`                      |            | Powers the Ozzy off, as at a clean shutdown, while it is on                                                           |
| `restart`                  |            | Powers the Ozzy off, then on, while it is on                                                                          |
| `insert <drive> "<image>"` |            | Puts a disk image in an empty drive, at once, whether the Ozzy is on or off, failing if it doesn't open as a disk, or is in another drive |
| `eject <drive>`            |            | Takes the disk out of a drive, as a floppy pulled, losing what the Ozzy's file system hadn't written to it            |
| `drives`                   |            | Lists each drive and the path of its disk                                                                             |
| `stats`                    |            | Says how the Ozzy has run so far, as `--stats` does, and its clock rate and speed                                     |
| `view [<name>]`            | Each view's Ctrl+Alt key (see the views above) | Shows or hides a view, wherever it is, showing its area and selecting its tab too: one in the header, the left, the right, or the bottom (`status`, `log`, `modules`, `code`, `registers`, and `memory`), or without a name, lists them with their keys. Hiding the view that has focus focuses the prompt; any other leaves focus where it is. While the panel is closed, its key opens the panel and shows the view, focusing the prompt, except for one that isn't available now (below), for which the panel stays closed. One that isn't available now, as the debugger's aren't while it is closed, is only set to be shown or hidden once it is, leaving its area and tab as they are |
| `focus [<name>]`           | Each view's Ctrl key (see the views above) | Focuses a view, showing it as `view` does if it is hidden, and opening the panel if it is closed: the Ozzy's, the prompt, or one in the left, the right, or the bottom (`machine`, `log`, `prompt`, `modules`, `code`, `registers`, and `memory`), or without a name, lists them with their keys. `machine` fails while the Ozzy takes no keys. One of the debugger's opens the debugger, as `code` and `mem` do |
| `area left \| right \| bottom` | Ctrl+Alt+Left, Right, Down | Shows or hides an area, which stays as it was set while the panel is closed and opened  |
| `layout [full \| between]` | Ctrl+Alt+Up | Lays the bottom out across the whole width (full), or below the Ozzy only, between the left and right (between), or without either, switches between them |
| `help [<command>]`         | Ctrl+H, F1 | Lists the commands, or says how to use one, in the log, which it shows                                                |
| `break`                    | Ctrl+Alt+B | Stops the Ozzy before the next instruction any core runs, while it is on, with the panel open or closed (see [Debugging](#debugging)) |
| `quit`                     |            | Powers the Ozzy off, and quits, exiting with 0                                                                        |

#### Debugging

`ozzyterm` debugs the Ozzy whenever it is on, with nothing to turn on, and a program can't tell: it runs the same, cycle for cycle, however often it is stopped. The one thing a stop changes is the keyboard: the keys held as it stops are released, as the Ozzy gets no keys while stopped. The debugger knows the code in memory as **modules**: the boot ROM's, `<BOOTROM>`, from power on, and those programs tell the [debug port](#the-debug-ports-modules) about, each with its map where one is found: beside it on its disk, with the extension `OZ3M` (`OZOS.OZ3M` beside `OZOS.SYS`), in the config's [`debug` maps](#debug), or, for the default loader, its own.

The debugger **stops** the whole Ozzy at once: every core and device, before the next instruction a core runs. `break` (Ctrl+Alt+B) stops it, and a program can ask it to stop a core with the debug port's break. An idle or waiting core runs no instruction, so while every core is, a break waits until one runs again. A stop puts `ozzyterm` in **break mode**, which opens the panel if it is closed, and shows the code view (see below) where the current core stopped, the only view a stop shows: nothing else is shown or hidden. Where the Ozzy had the keys, as the panel was closed or the Ozzy had focus, the code view gets focus; anywhere else, focus stays where it was. The status says why each core that stopped did (`Ozzy: on, 1 MHz, stopped: core 0 at breakpoint 2, core 2 stepped`), and the log, which a stop doesn't show (`view log` does), says that, and where each of them is: where it is in its module, by the nearest label before it if its module has a map, the address, and the source line, if its map has one (`Core 0 is at "OZOS.SYS"[MAIN@LOOP+2] (2:1012), kernel.oza:42.`). The first of them is the **current core**, which the steps run.

The **debugger** is a group of views in the panel: the modules, on the left, the code and the registers, in a `Debug` tab on the right, the code above, and the memory, on the bottom. The memory is in a `Memory` tab of its own, beside the log's, in both layouts. It is closed at first, and `debug` opens and closes it. A stop opens it if it is closed, and it stays open as the Ozzy runs on, steps, restarts, and powers off, until `debug` closes it. Within it, each view is shown or hidden as `view` last set it, open or closed, and all are shown at first, but a stop shows the code view, with the right and its tab, even where `view` or `area` hid them. Opening or closing it changes no other view, area, tab, or focus: the left and right hold nothing else, so they appear with the debugger, unless `area` hid them.

The **modules** view lists the Ozzy's modules, in memory order, each with its name and id, and under each that is open, the source files its map names, in the map's order. An open module is marked `▾`, and a closed one `▸`; one without a map, or whose map names no files, has no mark. A file that doesn't read, or has no lines, is faint. It works whether the Ozzy is stopped or runs, following modules as programs load and unload, and keeping its selection on the same module and file where it can. Modules are open until closed, and a module stays closed by its name, so a program loaded again keeps how it was. With no modules, as while the Ozzy is off, it says `No modules are loaded.`, and its keys do nothing.

```
▾ <BOOTROM> 0
    <boot_rom.oza>
▸ <LOADER> 1
▾ OZOS.SYS 2
    kernel.oza
    memory.oza
```

Its selected line is inverse. While it has focus, Up and Down move it a line, PageUp and PageDown a page, and Home and End to the first and last line. Right opens the selected module, and Left closes it, or on a file selects its module. Enter shows the selected file in the code view from its start, or a module's start, its first segment's first word, showing the code view, with the right and its tab, and giving it focus, to read and step through. Enter on a faint file does nothing, leaving focus where it is. `code` shows code without moving focus.

The **code** view shows the code of a module, a line each, with a column of marks: `→` at the current core's next instruction (or the one it is partway through) at a stop, and `●` at a breakpoint, or `○` where every breakpoint there is disabled. Its first line names the module and the file. Where the module's map says which source file wrote the code, and the file reads (by its path, or, in the folders of the config's [`debug` maps](#debug), by its relative path under each, and then by its name in each), it shows the file's lines, those that wrote nothing faint, whether the Ozzy is stopped or runs. The boot ROM's and the default loader's source is always there, as `ozzyterm` holds it. Otherwise it shows the code's disassembly at a stop, an instruction a line with its address, read from memory with the current core's instruction set. Each label at an instruction, in the map of the module that holds it, is a faint line of its own above the instruction's, with no address, so the instructions stay in their columns. A label line is never selected. As the Ozzy runs on, it keeps the disassembly it last read, faint, and code with no source is one line saying so (`No source at 0:2000.`). Powering the Ozzy off, or restarting it, leaves nothing of the old Ozzy in the view. With nothing to show, it says `The Ozzy isn't stopped.`, faint. The view is as wide as the console has room for beside the Ozzy's (see the sizes above), and a longer line is cut at its edge. It is in a tab, so F6 finds it in the same place whatever the Ozzy is doing, and a key with nothing to act on does nothing.

```
"OZOS.SYS" kernel.oza
   1000     MVQ R0, 1
●→ 1001     CALL FUNC
   1003     JMP LOOP
```

Its selected line is inverse. While it has focus, Up and Down move it, PageUp and PageDown a page, Ctrl+Home and Ctrl+End go to the file's start and end (in disassembly, the segment's), Home goes back to the next instruction, Ctrl+Left and Ctrl+Right go to the module's previous and next source file, and Tab switches between the source and the disassembly at the selected line. Disassembly that Tab switched to from source stays as modules are added, removed, or given maps, until Tab switches back, or the view shows code again (a stop, Home, Ctrl+Left or Ctrl+Right, `code`, `core`, or Enter in the modules view), which shows source where there is some. Disassembly of code with no source, whether shown at a stop or by a key, shows the source once there is some. Disassembly moves, and Home goes back, only at a stop. In disassembly, Up and Down move an instruction at a time, past its label lines, PageUp and PageDown by the instructions shown, and L hides the labels, or shows them again, whether or not the Ozzy is stopped (shown at first, and kept until `ozzyterm` exits; it is the letter alone, with Caps Lock on or off, and not Shift+L where the console reports Shift). F9 and Ctrl+F9 set or clear, and disable or enable, the breakpoints at the selected line (`bp toggle` and `bp switch`, below), and `code` shows a location in it.

The **registers** view shows a core, the current core unless its keys moved it off it: where it is, as the log says, its registers in hexadecimal, its status flags, and its banks. Where the view is wide enough (34 columns), its sixteen registers are four to a row (`R0` to `R3`, `R4` to `R7`, `IP SP FP MB`, and `BC BS BD BE`), and otherwise two. The flags are `ZSCOIWN` (see [Flags](2-Specifications.md#flags)), each its letter while set, or `-`, after `ST`'s word. The last line is `MB` read as the core's `CODE`, `STACK`, `DATA`, and `EXTRA` banks, so `C:2` is a `CODE` bank of 2. With the code view above it, the view is as wide as that is. By itself it is 60 columns wide where the console has room for it beside the Ozzy's (see the sizes above). Either way its width is whatever its lines, so it doesn't change from one stop to the next, and a longer first line is cut at its edge. It reads them at a stop, when a core between instructions (before one, idle, or waiting) has its values. A core partway through an instruction, starting an interrupt, or returning from one shows `????` in place of each value, as its registers are partway changed. While the Ozzy runs, the view keeps what it showed at the last stop, faint, so the panel doesn't move and the last values stay readable. Before any stop, and once a restart or power off ends the Ozzy it showed, it shows `????` for every value, faint, and says the core is `running` or `off`.

```
Core 0: at "OZOS.SYS"[MAIN+4] (2:1004), kernel.oza:12
R0 0000  R1 0001  R2 0000  R3 0000
R4 0000  R5 0000  R6 0000  R7 0000
IP 0004  SP FFF2  FP 0000  MB 0222
BC 1000  BS 2000  BD 3000  BE 0000
ST 0011  Z---I--
MB C:2 S:2 D:2 E:0
```

It is in a tab, so F6 finds it in the same place whatever the Ozzy is doing: after the code view, which it shares the tab with, and the double frame moves from the code to the registers, below the `Registers` title. At a stop, while it has focus, Ctrl+Left and Ctrl+Right show the core before and the core after, stopping at the first and the last. They change only the view's core, not the current core, which the steps still run, so after Ctrl+Right from core 0, a step on core 0 leaves the view showing core 1. It shows the current core again whenever that changes, at a stop on another core or with `core`, which shows its core there even if it was the current core already. Where its lines don't fit, Up and Down scroll it a line, PageUp and PageDown a page, and Home and End go to its first and last lines. While the Ozzy isn't stopped, Ctrl+Left and Ctrl+Right do nothing, as there is no stop to read, but the other keys still scroll what it shows. Once a restart or power off ends the Ozzy, it shows the current core again, from its first line.

The **memory** view shows a bank's memory at a stop, 8 words a row, from an address: each row's address, a letter for its kind of memory, its words in hexadecimal, and the words' bytes as characters, low byte first, as packed strings are, with a faint `.` for a byte that isn't printable ASCII (20h to 7Eh). So a string of a character a word reads `H.e.l.l.o.`, and a packed one `Hello.`. The letter is `R` for memory a program can read but not write (ROM), such as the boot ROM's page, `W` for memory it can write (a page it can only write, which a config can make but the Ozzy doesn't, is `W` too), `M` for a page a device maps, such as the screen's, whether or not the device has anything there to show, and `-` for a page a program can neither read nor write, with no map, as where the bank has no memory. It is for the page of the row's first word: a row from an address that isn't a multiple of 8 can cross a page boundary, or wrap around the end of the bank, and its words after the boundary can be of another kind. A word the bank has no memory for is `----`. A page a device maps, such as the screen's, shows the device's words there, faint in both the hexadecimal and the characters, as they aren't the bank's own memory; reading them at a stop changes nothing the Ozzy sees. A label in the map of the module that holds a word gets a faint line of its own above the word's row, with the word's address, and the word is underlined, both its digits and its characters, so in the example below `0048` and `H.` are, and `6548` and `He`. `mem <location>` shows memory from a location (see below) at a stop, opening the debugger, showing the view, and selecting its tab; while the Ozzy runs, it says it needs a stop. The view keeps its address through stops. Like the registers, it keeps the last stop's memory, faint, while the Ozzy runs. Before the first stop, and once a restart or power off ends the Ozzy it showed, it says `The Ozzy isn't stopped.`, faint, and the next Ozzy's memory is shown from `0:0000` again.

```
0:1000    MAIN:
0:1006    PACKED:
0:1000 W  0048 0065 006C 006C 006F 0000 6548 6C6C  H.e.l.l.o...Hell
0:1008 W  006F 0000 0000 0000 0000 0000 0000 0000  o...............
```

At a stop, while it has focus (F6), Up and Down scroll it a row, PageUp and PageDown a page of the rows it shows, Ctrl+Up and Ctrl+Down a memory page (1000h words), Ctrl+PageUp and Ctrl+PageDown to the previous and next memory page boundary, and Shift+Left and Shift+Right a word, so each row starts a word earlier or later, each within the bank, wrapping around its end. Ctrl+Left and Ctrl+Right go to the same address in the previous and next bank, Home goes back to where `mem` last put it, and L hides the labels, with their underlines, or shows them again (shown at first, and kept until `ozzyterm` exits; it is the letter alone, with Caps Lock on or off, and not Shift+L where the console reports Shift). C, D, and E go to where the current core's (the one a stop or `core` chose, even while the registers view shows another) `BC`, `BD`, and `BE` point, in its `CODE`, `DATA`, and `EXTRA` banks (from its `MB`), and S and F to where its `SP` and `FP` point in its `STACK` bank (`BS` plus the register, wrapping in the bank), each to that exact address, so the first row starts there. Each is the letter alone, as L is. They move the view as scrolling does, so Home still goes back to where `mem` last put it, and while the current core is partway through an instruction, or starting or returning from an interrupt, when the registers view shows `????` for it, they do nothing. While the Ozzy runs, its keys do nothing.

While it is stopped, the Ozzy stays where it stopped, and gets no keys, with the panel open or not, so F6 passes over it. Every core but those that stopped is wherever it was in its own instruction, as a core may be partway through one. Continuing, or a step, leaves break mode, and the Ozzy runs on exactly as if it had never stopped. Neither closes the panel: once a stop opens it, it stays open until it is closed by hand, with the prompt's line as it was, however long the Ozzy runs. Once the Ozzy runs on from a stop with the panel open, after continuing or a step that doesn't stop again at once, the Ozzy has focus, so what is typed goes to it, and the next stop gives the code view focus, unless focus was moved elsewhere meanwhile. A step that stops again at once, as most do, leaves focus where it was. A stop ends every step in progress, so a core stepped over a call while another stops the Ozzy is left where it got to. Powering the Ozzy off leaves break mode too, and so does restarting it, which leaves the panel as it is, and runs the new Ozzy.

The Ozzy's view shows its screen as it is at each stop, so after a step it shows what the step wrote, rather than waiting for the screen's next refresh. That isn't a refresh: the frame counter, the blinks, and when the next refresh comes are as they were, so the program runs the same. Its teletype's lines, without a screen, show what it printed by each stop too.

| Command    | Hot key   | What                                                                                       |
| ---------- | --------- | ------------------------------------------------------------------------------------------ |
| `continue` | F5        | Runs the Ozzy from where it stopped                                                        |
| `step`     | Ctrl+F11  | Runs the current core's next instruction                                                   |
| `over`     | F10       | Steps the current core over calls and interrupts (see below)                               |
| `out`      | Shift+F11 | Runs the current core until the function it is in returns (see below)                      |
| `core <n>` |           | Makes core `n` the current core, shows it in the registers, and says where it is           |
| `debug`    |           | Opens or closes the debugger                                                               |

`core` says where the core is: at an address while it is before an instruction (as the log writes one), or else partway through the instruction at an address, idle, waiting, starting an interrupt, or returning from one. A core partway through an instruction has run some of its microcode: its `IP` is already past the instruction, and its registers, `ST` included, are as that microcode left them.

These commands, and their hot keys, are only there in break mode, but for `debug`, which is always there. A step stops the core before the instruction after the one it runs next, wherever it is: a core partway through an instruction finishes it, and an idle or waiting core runs nothing until it is woken, so the Ozzy runs on until then.

`over` and `out` don't know which instructions call or return, as instruction sets differ, so they go by what each instruction does to the stack:
* `over` stops at the first instruction the core is about to run whose address is the one after the current instruction, or whose `SP` is at or above where it was. A call pushes its return address, so what it calls, and what an interrupt runs, is below where it was, and runs through until it returns. So it stops at a jump's target, and in the caller after a return, and a recursive call that reaches the same address deeper in the stack stops there too.
* `out` stops after the first instruction that leaves `SP` above where it was, and `IP` the word just below the new `SP`, which it popped. So it stops in the caller after [RET](2.2-Default-Instruction-Set.md#ret), [RETC](2.2-Default-Instruction-Set.md#retc), or [IRT](2.2-Default-Instruction-Set.md#irt), however the function used its stack, and not after [FEND](2.2-Default-Instruction-Set.md#fend), which pops `FP`.

A **location**, in the debugger's commands, is absolute or relative to a module. A relative one is always in brackets, after its module's name if it gives one, so it is never read as an address, and a label is never read as a module's name:
* **Absolute:** an address, `<bank>:<address>` in hexadecimal (`0:1200`).
* **Relative:** `["<module>"] "[" <place> "]"`, where the module's name is a string, as a name can hold any printable character (`"<LOADER>"`), matched in any case. The place is one of:
  * a source line, `"<file>":<line>`, the line in decimal, matched against the end of each module's source file paths (`["loader.oza":42]`), which is the first line at or after it that wrote code;
  * a label, `<label>` or `<label>+<n>`, the offset in hexadecimal (`[MAIN@LOOP+2]`), matched in any case;
  * an offset in a segment, `<segment>:<offset>`, the segment's index from 0 in decimal, and the offset in hexadecimal (`"OZOS.SYS"[0:1A0]`).

Without a module, a place is in every module that has it (`[MAIN@LOOP]`), and with one, only in that module (`"OZOS.SYS"[MAIN@LOOP+2]`), or in each module of that name. In a module's name or a file, `""` is a `"`, as in program source, so any name can be written.

A **breakpoint** stops the Ozzy before a core runs the instruction at its location, wherever that is in each place it is. Each has an id, which never changes, and the next one set gets the next id. A breakpoint is kept as it was written, and found again whenever a module of its name loads, is replaced, or gets a map, so it follows a program that is rebuilt and loaded somewhere else: one on a label follows the label, one on a source line the line, one on a segment's offset stays at that offset, and an absolute one at its address. One on a module, label, or line that isn't loaded is **pending**, until one that has it loads. They are kept through restarts and power cycles, so one set in the operating system stops it on every boot. A relative breakpoint stops only the cores its module runs on, an absolute one any core, and either can be given a core of its own, or all. A disabled breakpoint stops nothing, but is kept, and found again as the others are.

| Command                             | What                                                                                          |
| ----------------------------------- | --------------------------------------------------------------------------------------------- |
| `bp set <location> [core <n> \| all]` | Sets a breakpoint, on its module's cores, on core `n`, or on all, and says its id and where it is |
| `bp clear <id> \| all`              | Clears a breakpoint, or all of them                                                           |
| `bp toggle [<location>]`            | Clears every breakpoint at the location's address, or sets one there if there are none; without a location (F9), at the code view's selected line |
| `bp enable <id> \| all`             | Enables a breakpoint, or all of them                                                          |
| `bp disable <id> \| all`            | Disables a breakpoint, or all of them, keeping it to enable again                             |
| `bp switch [<location>]`            | Disables every breakpoint at the location's address, or enables them if all are disabled; without a location (Ctrl+F9), at the code view's selected line |
| `bp list`                           | Lists the breakpoints, in the log: each one's id, location, cores if it was given them, and where it is set (`2: "OZOS.SYS"[MAIN@LOOP], set at 2:1012`), or that it is pending, or disabled |
| `module list`                       | Lists the modules, in the log: each one's id, name, cores, the words its segments cover, and whether it has a map (`2: "OZOS.SYS", core 0, at 2:1000-11FF, with a map`) |
| `module map "<name>" "<map>"`       | Gives the modules of that name the map file `map` on the host, now and whenever one loads, through restarts and power cycles, before the places it would be found; not `<BOOTROM>`, whose map is built in |
| `mem <location>`, `mem <label>`, `mem <register>` | Shows memory from the location's address in the memory view, at a stop, opening the debugger, showing the view, and selecting its tab. A label alone, as the views write it (`LOOP`, `MAIN@LOOP+2`), is the label in any module (`[LOOP]`). A 16-bit register a program names (`R0` to `R7`, `BC`, `BS`, `BD`, `BE`, `MB`, `IP`, `SP`, and `FP`), in any case, is where it points on the current core (see below) |
| `code <location>`                   | Shows the location's address in the code view, stopped or not, opening the debugger, showing the view, and selecting its tab |

These commands are there whenever the Ozzy is on, in break mode or not. `bp toggle` and `bp switch` act on the breakpoints at one address, however they were written, so a location in several places fails them, listing where it is (each place's module, label, address, and source line), to name its module or give an address. So does `code`, which also fails at a location in no module, as does `mem`, and `mem` while the Ozzy runs, as it needs a stop. `mem` instead takes a location that names no module in the module of the code view's selected line, where it is there and the debugger is open, so `mem LOOP` shows the `LOOP` of the code being viewed, and asks in the choice where to show one that is still in several places, listing each place's module, label, address, and source line. `mem` with a 16-bit register shows where it points on the current core (the one a stop or `core` chose, even while the registers view shows another), in the bank its `MB` gives the register (see [Registers](2-Specifications.md#registers)): `R0` to `R3` from `BD` plus the register in its `DATA` bank, `R4` and `R5` from `BE` plus the register in its `EXTRA` bank, `R6`, `R7`, `SP`, and `FP` from `BS` plus the register in its `STACK` bank, and `IP` from `BC` plus `IP` in its `CODE` bank, each wrapping in the bank, so `mem R0` shows `BD+R0` in the `DATA` bank `MB` gives. A base register (`BC`, `BS`, `BD`, or `BE`) shows the start of its bank's memory, where the register itself points, as the memory view's C, D, and E do. `MB` points nowhere, so `mem MB` fails, as does any register while the current core is partway through an instruction, or starting or returning from an interrupt, when the registers view shows `????` for it. `code` shows the source line that wrote the address, so a source line that writes nothing shows the next that does, as a breakpoint there stops at it, and an address with no source shows its disassembly at a stop, or the line that says it has none while the Ozzy runs. At a location that isn't loaded, they act on the pending breakpoints written as it is, in any case, so `bp toggle` sets one there, and clears it again. `bp switch` keeps the breakpoints, so one given a core of its own isn't lost. Without a location, `bp toggle` and `bp switch` act at the code view's selected line, while the debugger is open: a breakpoint set there is written as relative as the view can write it, with its module's name: the source line where it shows source (its file named by its name, or by its whole path where another file of the module has that name); in disassembly, the nearest label at or before it and an offset, or, before any label or where the module has no map, its segment and offset; or else the address, as it is where no module holds it, where the module's name can't be written in a location, or where a relative location is in other places too. A source line with no code at or after it in its file has nowhere to set one. F9 and Ctrl+F9 are the panel's while it is open or the Ozzy is stopped, as its other hot keys are, so set breakpoints as the Ozzy runs with the panel open. In `module map`, the name is written as in a location, with `""` for a `"`, and the map as an image is.
