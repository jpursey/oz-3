# Devices

A **device** is hardware outside the OZ-3 itself, such as a screen or a keyboard, that runs beside the cores (see [Specifications](2-Specifications.md)). These pages describe the ready-made devices that come with the OZ-3, as an OZ-3 program sees them: their ports, interrupts, memory, and timing.

The ready-made devices are general purpose. Any OZ-3 processor can have them, with whatever wiring and settings suit it. The [Ozzy Computer](4-Ozzy-Computer.md) is one machine built from them, with its own fixed wiring.

| Device                                | Ports        | Interrupts | Pages | What                                                                         |
| ------------------------------------- | ------------ | ---------- | ----- | ---------------------------------------------------------------------------- |
| [Teletype](3.1-Teletype.md)           | 1            | none       | none  | A port that writes text to the host                                          |
| [Keyboard](3.2-Keyboard.md)           | 1, 10, or 11 | 1 or none  | none  | A port of typed keys with an interrupt for each, ports of key state, or both |
| [Screen](3.3-Screen.md)               | none         | 1          | 1     | A page of character cells and control words                                  |
| [Timer](3.4-Timer.md)                 | 2            | 1          | none  | A periodic interrupt, and a port of the cycle count, time, and date          |
| [Disk Drive](3.5-Disk-Drive.md)       | 3            | 1          | none  | A smart drive that a program asks for files by name, on disk images          |
| [Power Control](3.6-Power-Control.md) | 1            | none       | none  | A port that shuts the machine down, with an exit code, or restarts it        |
| [Debug Port](3.7-Debug-Port.md)       | 1            | none       | none  | A port that tells the host about code in memory, for a debugger              |

### Wiring and settings

The host application makes each device with its **wiring** and its **settings**:

* **The wiring** is what the device is connected to: its ports, its interrupt lines, the cores each is connected to, and whether it raises a shared interrupt (which only one of those cores handles, see [Interrupts](2-Specifications.md#interrupts)), and the bank and page of its memory. It is the machine's choice, not the device's, so a device works the same wherever it is wired. Each device's page says what it needs.
* **The settings** are how the device behaves: a screen's size, or a teletype's baud rate. Each device's page lists them, with their defaults.

A device that needs something from the host application itself, rather than from its settings, gets it from the machine as a whole, so every device in the machine shares it. The only such thing is the host's **clock**, its date and time, which the [timer](3.4-Timer.md#the-clock-port) answers programs with and the [disk drive](3.5-Disk-Drive.md) stamps files with. In C++, it is a `HostClock` (see `oz3/core/date_time.h`) in the context the host creates the `Processor` with, and each device takes it from there. A host that gives none gives its local time, and one that gives an empty clock gives those devices no date.

A device can also give something back to the host application through the machine. There are two such things:

* The [power control](3.6-Power-Control.md)'s request to shut down or restart: in C++, it calls a `PowerRequestCallback` (see `oz3/devices/power_control/power_control.h`) that the host puts in the same context, with a `PowerRequest`, and every machine with a power control needs one.
* The [debug port](3.7-Debug-Port.md)'s records: in C++, it calls a `DebugPortCallback` (see `oz3/devices/debug_port/debug_port.h`) with each `DebugPortRecord`, if the host puts one in the same context. A host that doesn't debug needs none.

Each call comes while the processor runs, so the host notes what it is told then, and acts on it once the processor's run returns.

A program learns how its machine's devices are wired from the machine itself, such as from the Ozzy's [machine table](4-Ozzy-Computer.md#the-machine-table).

### Timing

Devices run in step with the cores, cycle by cycle, and use ports and memory banks through their locks as cores do (see [Synchronization](2-Specifications.md#synchronization)), so everything a device does is in cycles of the machine's clock. A setting in real time, such as a refresh rate or a baud rate, is turned into cycles with the processor's clock rate, so a device works the same at any clock rate.
