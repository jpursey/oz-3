# Panel

The host's controls for the machine, from [ozzy_design.md](../ozzy_design.md)
(Host application), as the switches and drive slots on the front of a machine
were. Ctrl+Alt+P opens the panel in `ozzyterm` and closes it again. While it
is open it takes the whole console in place of the screen's picture or the
teletype's view, and shows the machine's status, its messages, and a command
line:

```
Ozzy: on, 1 MHz, 100% speed                            Ctrl+Alt+P closes
A: /home/me/ozzy/disks/system.ozd
B: empty
--------------------------------------------------------------------------
> drives
A: /home/me/ozzy/disks/system.ozd
B: empty
> insert B: config:disks/work.ozd
B: has /home/me/ozzy/disks/work.ozd
> _
```

Its commands are `on`, `off`, `restart`, `insert` and `eject` a disk, `drives`,
`help`, and `quit`. While the panel is open, keys go to it and the machine
keeps running. While the machine is off, the panel stays open. The commands,
and what they do to the machine's state, are `OzzyApp`'s and are tested against
the fake frontend. The `Frontend` is only given the panel to show, so the
*Window app* can present the panel too, over its picture.

Paths are written as at a shell. The new `config:` protocol is the config
file's folder, a `LocalFileProtocol` rooted there, so `insert A:
config:disks/work.ozd` takes a disk from beside the config.

## Behavior

What the manual's [Ozzy Computer](../manual/4-Ozzy-Computer.md) page (Drives,
and Running Ozzy) says changes to match, in the CL that changes each part.

### Paths

- **The `config:` protocol** is the config file's folder, or the current
  directory when there is no config file. A path with no protocol is as typed at
  a shell: absolute, or relative to the current directory.
- **A config's image paths** keep their meaning. A relative one is from the
  config's folder, as now, which is the same as `config:`. An image path with
  a protocol is kept as written, so `file:disks/a.ozd` is relative to the
  current directory, and `config:disks/a.ozd` is from the config's folder. Today
  a protocol path is joined onto the config's folder instead (`file:x.ozd` in
  `/cfg/a.ozzy` is `file:/cfg/x.ozd`), or rejected if the two protocols differ.
- Typed keys are ASCII (see `keyboard.h`), so a path typed in the panel is
  ASCII. A config can still name any path.

### The panel

- **Opening and closing:** Ctrl+Alt+P (Shift may be held too) opens the panel
  and closes it again. Ctrl+Alt+Q still quits at once. As with Q, where AltGr
  with P types a character, it types it instead. While the machine is off, the
  panel stays open and Ctrl+Alt+P does nothing.
- **Keys** are taken in the order they were typed, so in a frame with
  Ctrl+Alt+P, the keys before it go where keys went until then, and the keys
  after it go where it now sends them. While the panel is open, key changes are
  dropped. When it opens, the app releases each key it holds in the
  keyboard, so no key stays held while the program can't see its release. Key
  changes in a frame where Ctrl+Alt+P was typed are dropped, so the P key's tap
  doesn't reach the keyboard. In a terminal every key is a tap, so nothing else
  is lost.
- **The command line:** a printable character (20h to 7Eh) is added to the end
  of the line, Backspace takes the last one off, Escape clears the line, and
  Enter runs it, unless it is blank, and clears it. Other keys do nothing. A
  line holds at most 1000 characters.
- **Messages** are lines, and the panel keeps the last 100. Each line entered is
  added as `> <line>`, followed by what its command says.
- **The status** is whether the machine is on, its clock rate, and how fast it
  is running: the cycles it ran in the last second as a percent of its clock
  rate, updated once a second, and left out until a second has passed since
  power on. Then each drive and the image in it, or `empty`.

### The commands

A command's name is case-insensitive, and so is a drive (`A:`, `a:`, or `a`).
A wrong number of words gives the command's usage (`Usage: eject <drive>`),
and a name that isn't a command gives `Unknown command "x". Type help to list
the commands.`

| Command                  | What it does, and says                                                                                                        |
| ------------------------ | ----------------------------------------------------------------------------------------------------------------------------- |
| `on`                     | Powers the machine on and closes the panel. Says `The Ozzy is already on.`, or why it failed to power on, leaving it off.     |
| `off`                    | Powers it off, as at a clean shutdown: `The Ozzy is off.` Or says `The Ozzy is already off.`                                      |
| `restart`                | Powers it off if it is on, then on as `on` does.                                                                               |
| `insert <drive> <image>` | Puts the image in the drive: `B: has <path>`. The image is the rest of the line, so it may hold spaces, and may be in quotes.  |
| `eject <drive>`          | Takes the disk out, as a floppy pulled: `Ejected <path> from A:`.                                                              |
| `drives`                 | Lists each drive and its image, or `The Ozzy has no drives.`                                                                   |
| `help`                   | Lists the commands, a line each.                                                                                               |
| `quit`                   | Powers the machine off and quits, with exit code 0.                                                                            |

- **Disks** are part of the machine's state, so they outlive the machine. A
  disk inserted while the machine is on goes into the running drive. Either way
  it stays in its drive through restarts until it is ejected. The drives are the
  config's: `insert` and `eject` name one it has (`The Ozzy has no drive
  C:.`).
- **`insert`** opens the image as a disk at once, even while the machine is
  off, and says why if it can't (it doesn't exist, or isn't a disk image). A
  drive that has a disk must have it ejected first (`A: has <path>; eject it
  first.`), as ejecting loses what the file system hadn't committed. An image
  can't go into two drives (`<path> is in B:.`), as in the config. Paths are
  compared once made absolute and normalized, so two spellings of one file
  through a link aren't caught, as in the config.
- **`eject`** is a floppy pulled, as `DiskDrive` has it: what the file system
  hadn't committed is lost, and the OS commits with `CLOSE` and `FLUSH`.
  Ejecting an empty drive says `A: is empty.`
- **A program's power requests:** a shutdown powers off, adds `The Ozzy shut
  down, exit code 3.`, and opens the panel. This replaces the shutdown message
  that was shown in place of the screen. A restart adds `The Ozzy restarted.`
  and leaves the panel as it is.
- **A power on that fails** once the app is running (at a program's restart,
  `on`, or `restart`) leaves the machine off, with why in the panel, rather
  than ending the app with exit code 1. The user can eject the disk that failed
  and power on again. Failures before the app takes over the console are as
  they were: they are written to the console, and the app exits with 1.
- `--stats` is unchanged.

## Design

### Names

- **`Panel`**: the panel's state, as ozzy_design.md calls it. Nothing in OZ-3
  is named panel yet. Other candidates: `ControlPanel`, which is longer and says
  nothing more, and `HostPanel`. Recommended: `Panel`.
- **`PanelStatus`**: the status line's facts, which the app sets each second.
- **`config:`**: the protocol, as ozzy_design.md names it.
- **`InsertDisk`** and **`EjectDisk`** on `OzzyHost`, after the commands.
  `DiskDrive`'s `AttachImage` and `DetachImage` are the drive's own, which these
  call while the machine is on.
- **`UpdateHidden`** on `ConsoleDisplay`: keeps up with the Ozzy without drawing
  it. Another candidate: `Update(bool shown)`, whose call sites don't say what
  the bool means. Recommended: `UpdateHidden`.
- **`DrawConsolePanel`**: the console text of the panel, beside
  `DrawConsoleText` and `DrawConsoleLines`.

### Image paths with a protocol (ozzy/machine)

`OzzySettingsReader::ReadImage` joins a path onto the config's folder only if it
is relative and has no protocol. Otherwise it keeps the normalized path as
written, and the file system resolves a relative one against its protocol's
current folder. `ReadOzzySettings`'s comment, and the manual's Drives section,
say so.

### The config: protocol (ozzy/app)

- `OzzyApp::Start` registers `config` in the context's file system once it has
  read the config: `gb::LocalFileProtocol::Create(folder)`, where the folder is
  the one `ReadOzzySettings` joins relative images onto
  (`RemoveFilename(NormalizePath(path))`), or `""` with no config file, which
  `LocalFileProtocol` makes the current directory. A command line's paths are
  the operating system's, as the context's file system opens them (see
  `gb::CreateCliFileSystem`), so the folder is a local one.
- A file system that already has `config` keeps it. `gb::FileSystem` can't
  unregister a protocol, so the app's stays for the file system's life, past the
  app's. A host that embeds the app with a file system of its own may give it
  its own `config`. Tests do this: their memory protocol is registered under
  both `mem` and `config`, so `config:/a.ozd` is `mem:/a.ozd`, which is beside
  `mem:/test.ozzy`. One test runs the app against a real temporary folder with
  no `config`, to check the one the app registers.
- A `config` that fails to be created (a folder that no longer exists) fails
  the app, with the error, as a config that can't be read does.
- `OzzyApp::Contract`'s file system comment says that the app adds `config`.

**Brittleness:** keeping an existing `config` means a second app in one file
system uses the first app's folder. Only tests run two apps in one file system,
and they register their own `config`. The contract's comment says so.

### OzzyHost's disks (ozzy/app)

```
class OzzyHost final {
 public:
  // Returns the drives, from the settings, which never change.
  int GetDriveCount() const;

  // Returns the path of the image in drive `drive` (0 for A:), or empty for
  // none. It is the config's until a disk is inserted or ejected, and stays
  // through restarts.
  std::string_view GetDiskImage(int drive) const;

  // Puts the image at `path` in `drive`, which must be empty: opens it, and
  // while the Ozzy is on, attaches it to the running drive. `path` is made
  // absolute against its protocol's current folder, and normalized. Returns
  // an error if the drive doesn't exist or has a disk, another drive has the
  // image, or it doesn't open as a disk image, changing nothing.
  absl::Status InsertDisk(int drive, std::string_view path);

  // Takes the disk out of `drive`, as a floppy pulled (see
  // DiskDrive::DetachImage) while the Ozzy is on. Returns an error if the
  // drive doesn't exist or is empty.
  absl::Status EjectDisk(int drive);
};
```

- `settings_` stops being const: each drive's `image` is the disk in it, so
  `PowerOn` creates the Ozzy with the disks as they are now. That is what makes
  them outlive a restart, with nothing else to keep in step.
- While the Ozzy is off, `InsertDisk` opens the image and drops it, so a typo
  is caught at once rather than at the next power on. A power on can still fail
  if the image goes away in between, and then says which drive failed, as
  `Ozzy::Create` does.
- A relative path is made absolute with `FileSystem::GetCurrentFolder` of its
  protocol (or the default one), so the status shows where the disk is, and the
  two-drive check compares like with like. Config images are absolute already.

**Brittleness:** the running drive and the settings each hold the disk. Both
change only in `InsertDisk` and `EjectDisk`, together. The Ozzy's drives are
never changed other than through the host. `Ozzy::GetDrive` is still public,
and a caller that attaches an image through it would leave the settings behind.
`OzzyHost`'s comment says to change disks through the host.

### Panel (ozzy/app)

```
// What the panel's status shows, which the app sets.
struct PanelStatus {
  bool operator==(const PanelStatus&) const = default;

  bool on = false;
  int64_t clock_hz = 0;
  std::optional<int> speed_percent;  // None until a second has run.
  std::vector<std::string> drives;   // Each drive's image, or empty.
};

// The panel's state: whether it is open, the command line being typed, its
// messages, and the status. It knows nothing of the commands, which are the
// app's: it gives back each line entered for the app to run.
class Panel final {
 public:
  static constexpr int kMaxMessages = 100;
  static constexpr int kMaxCommandLineSize = 1000;

  bool IsOpen() const;
  void SetOpen(bool open);

  // Types `key` (a typed key event) into the command line, and returns the
  // line if the key was Enter and the line isn't blank, clearing it.
  std::optional<std::string> TypeKey(uint16_t key);
  std::string_view GetCommandLine() const;

  // Adds `text` to the messages, a line for each line in it, dropping the
  // oldest past kMaxMessages.
  void AddMessage(std::string_view text);
  const std::deque<std::string>& GetMessages() const;

  void SetStatus(PanelStatus status);
  const PanelStatus& GetStatus() const;

  // Returns a count that changes whenever anything above does, so a
  // frontend draws the panel again only when it changed.
  int64_t GetChangeCount() const;
};
```

- It is plain state, with no `gb::GameStateMachine`. The app's states are the
  panel open or closed and the machine on or off, two bools that the app reads
  each frame. A state machine would add a class per state with nothing to put
  in them.
- `SetStatus` doesn't count a status equal to the last one as a change, so the
  panel is drawn again only once a second while nothing else changes.
- Unused, so no visible change.

**Brittleness:** frontends redraw by the change count, so every change must
count. Every setter counts it itself, and the state is private.

### The panel in the console (ozzy/term)

- `DrawConsolePanel(const Panel& panel, ConsoleSize size)` returns the text
  that clears the console and draws the panel at `size`: the status rows (the
  first with `Ctrl+Alt+P closes` at the right edge while the machine is on), a
  rule, the messages, and the command line as its last row, with the cursor
  shown after it. The messages fill the rows between, bottom aligned, each
  wrapped at the width by code point, and the oldest are left off as they
  don't fit. A command line wider than the console shows its end. A console
  too small for the status keeps the command line, then the first status row,
  then the rest.
- `ConsoleDisplay::UpdateHidden()` does what `Update()` does, apart from
  drawing: it gives the teletype's output to the view (so no output is lost
  while the panel is open, and the bell still rings) and notes the screen's
  frame count. The next `Update()` draws whole, as after a resize.
- Unused, so no visible change.

### The app's panel (ozzy/app, ozzy/term)

- **`Frontend::Update(const Panel& panel)`** replaces `Update()`: "Shows the
  panel, in place of the attached Ozzy, while it is open, and otherwise what
  changed in the attached Ozzy." The panel is the app's, and lives longer than
  the frontend. There is no other panel call, so there is nothing to pair.
- **`Frontend::Detach()`** loses its exit code, as the shutdown is now a panel
  message. `ShowOzzyShutDown` goes, and so does its test.
- **`TerminalFrontend::Update`** with the panel open calls `UpdateHidden` on the
  display, if there is one, and writes `DrawConsolePanel` when the change count
  or the console's size differs from what it last drew. With the panel closed,
  it updates the display, which draws whole after a hidden update. Its help
  says that Ctrl+Alt+P opens the panel, and that disks are changed there.
- **`IsPanelKey(uint16_t key)`**, in `frontend_keys.h`, is Ctrl+Alt+P with or
  without Shift, as `IsQuitKey` is Q in `console.h`. The app takes it from the
  typed keys, so every frontend opens the panel the same way.
- **`OzzyApp`** owns the `Panel`. In `Update`, it:
  1. Takes the frontend's keys and sends each typed key to the keyboard or the
     panel in order, toggling at the panel key, and runs each line the panel
     gives back (`RunPanelCommand`). The key changes go to the keyboard while
     it is closed, unless the panel key was typed in this frame.
  2. Runs the Ozzy if it is on, as now, and acts on a power request.
  3. Sets the panel's status, with the speed once a second.
  4. Updates the frontend with the panel.
- **The commands** are a table of `{name, usage, help, run}` with a member
  function each, run by `RunPanelCommand(std::string_view line)`. The line is
  split into the command's name and the rest. `insert` takes the drive's word
  and the rest of the line as the image, without surrounding quotes. Other
  candidates were `gb_cli`, whose help and usage name a program and `<flags>`,
  which the panel doesn't have, and `gb_parse`, whose lexers have no token for
  a path as typed. The commands' words are few enough to split by hand.
- **Powering on and off** stay in the app's `PowerOn` and `PowerOff`, which
  attach and detach the frontend beside the host's, so the commands and a
  program's requests share them. `PowerOn` no longer fails the app once it has
  started. It adds the error to the panel and leaves the machine off, and
  `Start`'s first power on keeps failing the app as before.
  `PowerOff` opens the panel. `quit` sets a flag that `Update` returns false
  on.
- **Held keys:** the app keeps the keys it has pressed in the keyboard and not
  yet released, from the key changes, and releases them when the panel opens or
  the machine powers off.

**Brittleness:**
- A command that powers off must detach the frontend first. Every path goes
  through `PowerOff`, which does both, as now.
- The panel must be open whenever the machine is off. `PowerOff` opens it,
  `Panel` has no way to close it but `SetOpen(false)`, and the app calls that
  only from the panel key while the machine is on, and from `on` and `restart`
  once it is on.

### Later

- The *Window app* draws the same `Panel` over its picture. Its menus run the
  same commands, which may make `RunPanelCommand` public then.
- *Headless ozzyterm* has no panel, so powering off exits. It decides what a
  failed restart does there, which is an error exit.
- Editing within the line (Left, Right, Home, End) and a history of lines (Up,
  Down) are left out. They are added to the backlog when the feature is
  summarized, if wanted.

### To confirm

- CL1: what `ReadImage` does with a path that has a protocol. Checked:
  `JoinPath("/cfg", "file:x.ozd")` is `file:/cfg/x.ozd`, and joining paths with
  different protocols gives an empty path, which is rejected. So CL1 is needed.
- CL2: `LocalFileProtocol::Create` with a config's folder as normalized (with a
  drive's protocol on Windows, which CI checks), and with `""`. Also that one
  protocol can be registered under two names (`FileSystem::Register` with a
  list says it can).
- CL3: `FileSystem::GetCurrentFolder` for the memory protocol in tests, which
  may have no current folder. If so, the path is kept as written.
- CL6: that a terminal sends Ctrl+Alt+P as a typed key the way it does
  Ctrl+Alt+Q (`terminal_keys.cc`), in both consoles.

## CLs

### CL1 [ ] ozzy/machine, manual: Image paths with a protocol are kept as written

Depends on: nothing.

- `ozzy_settings.cc`: `ReadImage` joins only relative paths with no protocol.
- `ozzy_settings.h`: `ReadOzzySettings`'s comment.
- Manual: Drives (a relative image is from the config's folder, and one with a
  protocol is as written).

**Verify**
- Standard checks (see CLAUDE.md).
- `ozzy_settings_test.cc`: `file:x.ozd` and `mem:/x.ozd` in a config with a
  folder are kept as written, and `x.ozd` is still joined.

### CL2 [ ] ozzy/app, manual: The config: protocol

Depends on: CL1.

- `ozzy_app.cc`: `Start` registers `config` unless the file system has one, and
  fails if it can't be created.
- `ozzy_app.h`: the contract's comment.
- `ozzy_app_test.cc`: the fixture registers its memory protocol as `mem` and
  `config` too.
- `terminal_frontend.cc`: the help's sentence on paths names `config:`.
- Manual: Drives (`config:` in an image path), and Running Ozzy (paths).

**Verify**
- Standard checks.
- `ozzy_app_test.cc`: a config image at `config:a.ozd` is attached to its drive;
  a run against a real temporary folder, with no `config`, registers one rooted
  at the config's folder, and with no config file, at the current directory; a
  `config` the file system has is kept.

### CL3 [ ] ozzy/app: OzzyHost holds the disks

Depends on: nothing.

- `ozzy_host.h` and `ozzy_host.cc`: `GetDriveCount`, `GetDiskImage`,
  `InsertDisk`, and `EjectDisk`, and `settings_` that changes.
- Unused, so no visible change.

**Verify**
- Standard checks.
- `ozzy_host_test.cc`: the config's images are the disks; inserting into an
  empty drive while off is in the Ozzy at power on, and while on, is in the
  running drive (a program reads it) and still after a restart; ejecting while
  on discards what wasn't committed, and the drive is empty after a restart;
  errors for a drive that doesn't exist, a drive with a disk, an image in
  another drive, an image that doesn't open, and ejecting an empty drive, each
  changing nothing; a relative path is made absolute.

### CL4 [ ] ozzy/app: Panel

Depends on: nothing.

- `panel.h` and `panel.cc`: `PanelStatus` and `Panel`.
- Unused, so no visible change.

**Verify**
- Standard checks.
- `panel_test.cc`: typing builds the line, Backspace, Escape, and a full line;
  Enter returns the line and clears it, and a blank one returns nothing; other
  keys do nothing; messages split at newlines and keep the last 100; the change
  count moves on each change, and not for an equal status or a key that does
  nothing.

### CL5 [ ] ozzy/term: The panel in the console

Depends on: CL4.

- `console_panel.h` and `console_panel.cc`: `DrawConsolePanel`.
- `console_display.h` and `console_display.cc`: `UpdateHidden`.
- Unused, so no visible change.

**Verify**
- Standard checks.
- `console_panel_test.cc`: the layout at a typical size, on and off; messages
  bottom aligned, wrapped, and the oldest left off; a long command line shows
  its end; a console too small keeps the command line; the cursor follows the
  line.
- `console_display_test.cc`: a teletype's output while hidden is in the view
  when next drawn, the bell rings while hidden, and the screen is drawn whole
  after a hidden update.

### CL6 [ ] ozzy/app, ozzy/term, manual: The app's panel

Depends on: CL2, CL3, CL4, CL5.

- `frontend.h`: `Update(const Panel&)` and `Detach()`. `frontend_keys.h`:
  `IsPanelKey`.
- `ozzy_app.h` and `ozzy_app.cc`: the panel, its keys, its commands, its status,
  and powering on and off as above. `fake_frontend.h`: records the panel it is
  given.
- `terminal_frontend.h` and `terminal_frontend.cc`: the panel, and the help.
  `console_display.h` and `console_display.cc`: `ShowOzzyShutDown` goes.
- Manual: Running Ozzy: a section for the panel (opening it, its keys, its
  status, and its commands), and the drives and powering off as above.
- ozzy_design.md (The panel's commands): `insert` into a full drive, and a power
  on that fails.

**Verify**
- Standard checks.
- `ozzy_app_test.cc`, through typed keys from the fake frontend:
  - Ctrl+Alt+P opens and closes the panel, the frontend is given it each
    frame, keys go to the panel while it is open and the machine keeps
    running, keys before and after the panel key in a frame go to each side,
    and held keys are released when it opens.
  - Each command: `on`, `off`, `restart`, `insert` (and a disk inserted while
    on is still in its drive after a restart), `eject`, `drives`, `help`,
    `quit` (exit code 0), an unknown command, and a wrong number of words, each
    with its messages.
  - A program's shutdown opens the panel with the exit code, which stays open
    until `on`. A power on that fails at a restart leaves the machine off with
    the error, and the app runs on.
  - The status has the speed once a second has run, and each drive's disk.
- `terminal_frontend_test.cc`: the panel is drawn while open, and only when it
  changes or the console resizes, and the Ozzy is drawn whole once it closes.
  A teletype's output while the panel is open is shown once it closes.
- By hand (left for the user): `ozzyterm` with `configs/console.ozzy` and
  `configs/teletype.ozzy`: open and close the panel, run each command, insert
  and eject a disk while a program runs, and resize the console with the panel
  open.
