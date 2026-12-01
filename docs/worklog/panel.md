# Panel

The host's controls for the machine, from [ozzy_design.md](../ozzy_design.md)
(Host application), as the switches and drive slots on the front of a machine
were. Ctrl+Alt+P opens the panel, which is a set of views laid over the
machine, which keeps running: a command prompt that pops up from the bottom, a
status row above the machine, and a log that can be shown. An error pops up
over everything until it is dismissed. In `ozzyterm`:

```
Ozzy: on, 1 MHz, 100%   A: system.ozd   B: empty              <- status
+--------------------------------------------------------------------+
| (the Ozzy's screen or teletype, still running)                     |
|                                                                    |
|          +------------------------------------------+              |
|          | Failed to open "nope.ozd": No such file  |  <- error    |
|          +------------------------------------------+              |
|                                                                    |
+--------------------------------------------------------------------+
> insert B: "config:disks/work.ozd"_                          <- prompt
```

The commands are `on`, `off`, `restart`, `insert` and `eject` a disk, `drives`,
`stats`, `status`, `log`, `help`, and `quit`. Each is registered with the
panel's command registry, with its arguments as a gb_parse grammar and
optionally a hot key, so later parts of the app (such as the debugger) register
their own.

The panel holds no state of the machine's. Whether the machine is on and the
disk in each drive are `OzzyHost`'s, and which views are shown is `OzzyApp`'s.
The panel's parts are a command prompt, a command registry, a log, and an error
pop-up, and none of them knows what the machine is. The app gives the frontend
the views to show, in order. Each view lays out its own content at the size the
frontend gives it, and the frontend decides where each view goes and draws it.
So the terminal and the window app place the same views their own way, and a
new view needs no new frontend call.

Paths are written as at a shell. The new `config:` protocol is the config
file's folder, a `LocalFileProtocol` rooted there.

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

### The views

Each view is shown or not, and the frontend draws the shown ones over the
machine in this order:

| View    | Shown                                             | In `ozzyterm`                                                      |
| ------- | ------------------------------------------------- | ------------------------------------------------------------------ |
| Machine | Always: the Ozzy, or that it is off               | The whole console, as now                                          |
| Status  | While the panel is open, unless `status` hid it   | The top row                                                        |
| Log     | While the panel is open, once `log` or Ctrl+L showed it | The rows between the status and the prompt, over the machine |
| Prompt  | While the panel is open                           | The bottom row                                                     |
| Error   | From an error until it is dismissed, panel or not | A box in the middle, sized to its text, over everything            |

- **The machine view** is the Ozzy's screen or teletype, as now. While the
  machine is off, it says `The Ozzy is off.` and how to open the panel. The
  shutdown message that took its place before is now in the log.
- **The status** is whether the machine is on, its clock rate, how fast it is
  running (the cycles of the last second as a percent of the clock rate, shown
  once a second has run since power on), and each drive's image by file name.
  It is cut off at its width.
- **The log** holds what commands say and what the app does (`The Ozzy shut
  down, exit code 3.`, `The Ozzy restarted.`), the last 1000 lines. Each line
  entered at the prompt is added to it as `> <line>`. It shows its newest lines
  at the bottom, wrapped at its width. Scrolling back is left for later.
- **The prompt** is `> ` and the line being typed, with the cursor after it. A
  line wider than the view shows its end.
- **The error** is the message of a command that failed, or of a power on that
  failed. It is also added to the log. Enter or Escape dismisses it. A new error
  replaces the one shown.
- The machine view keeps running underneath: a teletype's output while the log
  covers it is in its view once the log is hidden, and the bell still rings.

### Keys

- **Ctrl+Alt+P** (Shift may be held too) opens and closes the panel, whether the
  machine is on or off. Ctrl+Alt+Q still quits at once. As with Q, where AltGr
  with P types a character, it types it instead.
- Each typed key goes to the first that takes it:
  1. Ctrl+Alt+P.
  2. The error, while it is shown: Enter and Escape dismiss it. It passes on
     other keys.
  3. The panel, while it is open: first its hot keys (Ctrl+L shows and hides
     the log), then the prompt. The prompt takes every key: a printable
     character (20h to 7Eh) is added to the end of the line, Backspace takes
     the last one off, Escape clears the line, and Enter runs the line (unless
     it is blank) and clears it. Other keys do nothing. Tab is kept for
     completion later. A line holds at most 1000 characters.
  4. The keyboard, if the machine is on and has one.
- Keys are taken in order, so in a frame with Ctrl+Alt+P, the keys before it go
  where keys went until then, and the keys after it where they go now.
- Key changes go to the keyboard only while the panel is closed, and not in a
  frame where Ctrl+Alt+P was typed, so its tap doesn't reach the keyboard. When
  the panel opens, the app releases every key it holds in the keyboard, so no
  key stays held while the program can't see its release.

### The commands

Commands are parsed with one grammar made from every registered command. A
command's name, and a drive, are case-insensitive. An image is a string in
double quotes, read as written (with no escapes), so `"C:\disks\a.ozd"` needs no
doubled backslashes, and a path can't hold `"`. A line that doesn't parse says
why and where, and a name that isn't a command says `Unknown command "x".
Type help to list the commands.` Each goes to the error pop-up.

| Command                  | Hot key | What it does, and says                                                                                    |
| ------------------------ | ------- | --------------------------------------------------------------------------------------------------------- |
| `on`                     |         | Powers the machine on and closes the panel. Fails if it is on, or with why it didn't power on.            |
| `off`                    |         | Powers it off, as at a clean shutdown: `The Ozzy is off.` Fails if it is off.                             |
| `restart`                |         | Powers it off if it is on, then on as `on` does.                                                          |
| `insert <drive> "<image>"` |       | Puts the image in the drive: `B: has <path>.`                                                             |
| `eject <drive>`          |         | Takes the disk out, as a floppy pulled: `Ejected <path> from A:.`                                         |
| `drives`                 |         | Lists each drive and its image's path, or `The Ozzy has no drives.`                                       |
| `stats`                  |         | What `--stats` writes so far, with the clock rate and the speed over the last second.                     |
| `status`                 |         | Shows or hides the status.                                                                                |
| `log`                    | Ctrl+L  | Shows or hides the log.                                                                                   |
| `help`                   |         | Lists the commands, a line each, with their hot keys.                                                     |
| `quit`                   |         | Powers the machine off and quits, with exit code 0.                                                       |

- **Disks** are part of the machine's state, so they outlive the machine. A
  disk inserted while the machine is on goes into the running drive. Either way
  it stays in its drive through restarts until it is ejected. The drives are the
  config's: `insert` and `eject` name one it has (`The Ozzy has no drive
  C:.`).
- **`insert`** opens the image as a disk at once, even while the machine is
  off, and fails with why if it can't (it doesn't exist, or isn't a disk
  image). A drive that has a disk must have it ejected first (`A: has <path>;
  eject it first.`), as ejecting loses what the file system hadn't committed.
  An image can't go into two drives (`<path> is in B:.`), as in the config.
  Paths are compared once made absolute and normalized, so two spellings of one
  file through a link aren't caught, as in the config.
- **`eject`** is a floppy pulled, as `DiskDrive` has it: what the file system
  hadn't committed is lost, and the OS commits with `CLOSE` and `FLUSH`.
  Ejecting an empty drive fails (`A: is empty.`).

### Power

- **A program's shutdown** powers off, logs `The Ozzy shut down, exit code
  3.`, and opens the panel, so the prompt is ready for `on`. A restart logs
  `The Ozzy restarted.` and leaves the panel as it is.
- **A power on that fails** leaves the machine off and shows why in the error,
  rather than ending the app with exit code 1, so the user can eject the disk
  that failed and power on again. That includes the first power on as the app
  starts (such as a config's image that doesn't exist): the app starts with the
  machine off, the panel open, and the error shown. A config with errors, or a
  frontend that can't be set up or created, still writes its error to the
  console and exits with 1, as there is nothing to run.
- `--stats` is unchanged.

## Design

### Names

- **`Panel`** stays the feature's name, for the user. In the code there is no
  `Panel` class: its parts are named for what they are.
- **`TextView`**: a view whose content is text that it lays out at a size it is
  given. Other candidates: `Window`, which the window app's windows will be, and
  `Pane`. Recommended: `TextView`, as `TeletypeView` is already a view of the
  same shape.
- **`TextPicture`**: a text view's content at a size, beside `ScreenPicture`,
  the screen's.
- **`ViewSize`**: columns and rows, as `ConsoleSize` is the console's. It is in
  `ozzy/app`, so both frontends use it.
- **`LogView`**, **`PromptView`**, **`StatusView`**, and **`ErrorView`**: the
  panel's text views.
- **`CommandRegistry`**, **`CommandDef`**, **`CommandArgs`**, and
  **`CommandRegistration`**: the commands, what defines one, what a run gets,
  and the handle that keeps one registered. Other candidates: `PanelCommands`,
  which ties it to the panel, when the debugger's commands will be in it too.
- **`config:`**: the protocol, as ozzy_design.md names it.
- **`InsertDisk`** and **`EjectDisk`** on `OzzyHost`, after the commands.
  `DiskDrive`'s `AttachImage` and `DetachImage` are the drive's own, which these
  call while the machine is on.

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

**Brittleness:** keeping an existing `config` means a second app in one file
system uses the first app's folder. Only tests run two apps in one file system,
and they register their own `config`. `OzzyApp::Contract`'s comment says so.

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
  protocol (or the default one), so `drives` shows where the disk is, and the
  two-drive check compares like with like. Config images are absolute already.

**Brittleness:** the running drive and the settings each hold the disk. Both
change only in `InsertDisk` and `EjectDisk`, together. `Ozzy::GetDrive` is still
public, and a caller that attaches an image through it would leave the settings
behind. `OzzyHost`'s comment says to change disks through the host.

### Text views (ozzy/app)

```
// A size in character cells.
struct ViewSize {
  int columns = 0;
  int rows = 0;
};

// A cell in a view, from its top left.
struct ViewPosition {
  int column = 0;
  int row = 0;
};

// A text view's content, laid out at a size: exactly `size.rows` lines, each
// UTF-8 of at most `size.columns` code points, each a cell.
struct TextPicture {
  ViewSize size;
  std::vector<std::string> lines;
  std::optional<ViewPosition> cursor;  // Shown here, if the view has one.
};

// What a view is, which says where a frontend puts it.
enum class ViewKind { kStatus, kLog, kPrompt, kError };

// Content that is text, which a frontend shows at a size of its choosing. The
// view lays out its content at that size: what to wrap, what to cut off, and
// where the cursor is. So every frontend shows a view's content the same way,
// and only where it goes, and how it looks, is the frontend's.
class TextView {
 public:
  virtual ~TextView() = default;

  ViewKind GetKind() const;

  // Returns the size the view wants within `max`, for a frontend that sizes the
  // view to its content (such as the error's box). The default is `max`.
  virtual ViewSize GetPreferredSize(ViewSize max) const;

  // Returns the content laid out at `size`. A frontend asks again whenever the
  // size or the change count changes, so a resize is only a new size.
  virtual TextPicture GetPicture(ViewSize size) const = 0;

  // Returns a count that changes whenever the content does.
  int64_t GetChangeCount() const;

 protected:
  explicit TextView(ViewKind kind);

  // Counts a change, which every change to the content calls.
  void Changed();
};
```

- The size isn't stored in the view: each `GetPicture` is given it, as
  `TeletypeView::GetPicture(ConsoleSize)` is. A view that needs state that
  depends on the size (such as a scroll position, later) keeps it in a form
  that doesn't (lines from the bottom), so a resize can't leave it stale.
- The four views are the only subclasses, each a leaf:
  - **`LogView`**: `AddLines(std::string_view text)`, a line each, keeping the
    last 1000. Its picture is the newest lines, wrapped at the width by code
    point, bottom aligned.
  - **`PromptView`**: the line being typed. `TypeKey(uint16_t key)` edits it as
    the Keys section says, and returns the line when Enter is typed on one that
    isn't blank, clearing it. Its picture is `> ` and the end of the line that
    fits, with the cursor after it.
  - **`StatusView`**: `SetText(std::string_view text)`, which counts a change
    only when the text differs, so it changes once a second at most. Its
    picture is the text cut at the width, on its first row.
  - **`ErrorView`**: `Show(std::string_view message)` and `Dismiss()`, and
    `IsShown()`. Its preferred size fits the message wrapped at most at
    `max.columns` (at most 60 columns), and its picture is the message wrapped.
- None of them knows what the machine is. The app writes what they say.
- Wide characters (two cells) aren't handled: each code point is one cell.

**Brittleness:** a frontend redraws by the change count, so every change must
count. The content is private to each view, and each setter calls `Changed()`.

### The command registry (ozzy/app)

```
// What a command's handler gets: the values its grammar named.
class CommandArgs {
 public:
  // Returns the text of the identifier or string named `name`, or empty if the
  // grammar's optional part wasn't given.
  std::string_view GetText(std::string_view name) const;
};

// A command: its name, its arguments as a rule body in gb_parse program text
// (such as `$drive=%ident ":"? $image=%string`), its help, and optionally a
// hot key, which runs it with no arguments while the panel is open. Its
// handler returns what it says, for the log, or an error.
struct CommandDef {
  std::string name;
  std::string args;   // Program text; empty for none.
  std::string usage;  // How to write it, for help ("insert <drive> \"<image>\"").
  std::string help;   // One line.
  std::optional<uint16_t> hot_key;
  std::function<absl::StatusOr<std::string>(const CommandArgs& args)> run;
};

class CommandRegistry final {
 public:
  // Registers `def`, which is unregistered when the returned handle is
  // destroyed. Its name, and its hot key, must not be another's.
  CommandRegistration Register(CommandDef def);

  // Parses `line` with every command's grammar and runs the one it names.
  // Returns what the command said, or the parse error, or the command's error.
  absl::StatusOr<std::string> Run(std::string_view line);

  // Runs the command with `hot_key`, if one has it.
  std::optional<absl::StatusOr<std::string>> RunHotKey(uint16_t hot_key);

  // Returns the help for every command, a line each, in the order registered.
  std::string GetHelp() const;
};
```

- **One grammar:** the registry builds one `ParserProgram` from every command:
  a `line` rule that is one of each command's rules, then `%end`, and a rule per
  command, its name as a literal followed by its arguments. It is built when
  `Run` is first called after the commands changed, and kept. A command whose
  grammar is wrong is a bug, so building `CHECK`s that it succeeds, and the
  registry's tests build every command the app registers.
- **The lexer** forces identifiers to lower case (`kIdentForceLower`), so names
  and drives are case-insensitive, and reads double-quoted strings without
  decoding escapes. Its symbols are `:` and whatever else the commands need.
- **Registration** returns an RAII handle, as the workflow prefers for paired
  calls, so a command can't outlive what its handler refers to. A part of the
  app that is active for a while (later the debugger) holds its registrations
  for as long as it is.
- **Errors:** an unknown name is found before parsing (the line's first word
  isn't a command's name), so it gets the friendlier message. Otherwise a parse
  error is the parser's message, with the column.
- `oz3_ozzy_app` gains a dependency on `gb_parse`, which Game Bits already
  builds for the program assembler.

**Brittleness:** a command's handler refers to whatever registered it. The
handle ties the registration to that owner's life, so nothing has to remember
to unregister.

### The views in the terminal (ozzy/term)

- **`ConsoleLayout`** places the shown views in a console of a size: the status
  on the top row, the prompt on the bottom row, the log on the rows between
  them, and the error in the middle at its preferred size (within the console,
  less two columns and rows for its border). Each gets its `ViewSize`, and the
  machine keeps the whole console underneath.
- **The console's picture is composed**, rather than drawn piece by piece: the
  terminal makes one picture of the console, of text cells with attributes. It
  holds the machine's picture (the screen's, the teletype view's, or the
  machine-off message), then each shown text view's picture at its place: the
  status and the prompt in inverse, and the error with a border. Then it draws
  only the rows that differ from the last composed picture, as
  `DrawConsoleText` does now. So a view laid over the machine never fights the
  machine's own redraws, and hiding a view redraws only its rows. The cursor is
  the prompt's while it is shown, and otherwise the screen's.
- `ConsoleDisplay` gives the machine's picture rather than writing it: its
  `Update` returns the screen's or the teletype view's picture for the
  console's size (as `TeletypeView::GetPicture` does), with the teletype's
  output taken and its bell rung as now. `DrawConsoleText` draws a composed
  picture of text cells, with the screen's characters turned to text (as
  `GetCharacterText` does) as the machine's picture is put in it.
- To confirm in its CL: a composed picture is not slower to draw than now for
  an unchanged screen, which compares cells, as now.

### The app's panel (ozzy/app, ozzy/term)

- **`Frontend::Update(absl::Span<const TextView* const> views)`** replaces
  `Update()`: the shown text views, in order, which the frontend shows over the
  attached Ozzy, or over the machine-off view while none is attached.
  `Detach()` loses its exit code, as the shutdown is now in the log, and
  `ShowOzzyShutDown` goes.
- **`IsPanelKey(uint16_t key)`**, in `frontend_keys.h`, is Ctrl+Alt+P with or
  without Shift, as `IsQuitKey` is Q in `console.h`. The app takes it from the
  typed keys, so every frontend opens the panel the same way.
- **`OzzyApp`** owns the four views, the registry, its own registrations, and
  whether the panel is open and the status and log are shown. In `Update`, it:
  1. Takes the frontend's keys and gives each typed key to the first that takes
     it, as the Keys section says. It runs each line the prompt returns, and
     each hot key, adding what the command says to the log, or showing its
     error.
  2. Runs the Ozzy if it is on, as now, and acts on a power request.
  3. Sets the status's text, with the speed once a second.
  4. Updates the frontend with the shown views, in order.
- **Powering on and off** stay in the app's `PowerOn` and `PowerOff`, which
  attach and detach the frontend beside the host's, so the commands and a
  program's requests share them. A power on that fails shows the error and
  leaves the machine off, and no longer fails the app. `Start` creates the
  frontend before the first power on, so that one can fail into the panel too.
- **Held keys:** the app keeps the keys it has pressed in the keyboard and not
  yet released, from the key changes, and releases them when the panel opens or
  the machine powers off.
- `quit` sets a flag that `Update` returns false on.

**Brittleness:**
- A command that powers off must detach the frontend first. Every path goes
  through `PowerOff`, which does both, as now.
- The views shown are worked out each frame from the app's few flags (panel
  open, status shown, log shown, error shown), so they can't disagree with
  them.

### Later

- **Game states.** The app has no `gb::GameStateMachine` now: what changes
  with the panel is only which views are shown and where keys go, which the
  flags above and the order of the views decide, within the frame that a key
  asks. If a mode that stops the machine arrives (the debugger's break and
  step, or the window app's menus), a `GameState` would hold what a mode sets:
  the views it shows, and its command registrations with their hot keys, held
  from `OnEnter` to `OnExit`. The registrations' handles, and views that are
  shown by what holds them, are made so that a state can own them without any
  change to the registry or the views. Whether the debugger replaces views or
  adds its own is decided then.
- **The window app** places the same views its own way (windows or overlays),
  sized in its font's cells.
- **Prompt editing:** completion with Tab, moving within the line (Left, Right,
  Home, End), and a history of lines (Up, Down). **The log:** scrolling back.
  Each goes to the backlog when the feature is summarized, if still wanted.
- *Headless ozzyterm* has no panel, so powering off exits, and a power on that
  fails is an error exit.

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
- CL5: that a literal in a rule matches an identifier forced to lower case, and
  that a string read without `kDecodeEscape` keeps its backslashes.
- CL6: drawing a composed picture costs no more than now for a screen that
  didn't change.
- CL7: that a terminal sends Ctrl+Alt+P and Ctrl+L as typed keys the way it
  does Ctrl+Alt+Q (`terminal_keys.cc`), in both consoles.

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

### CL4 [ ] ozzy/app: Text views

Depends on: nothing.

- `text_view.h` and `text_view.cc`: `ViewSize`, `TextPicture`, `ViewKind`, and
  `TextView`.
- `panel_views.h` and `panel_views.cc`: `LogView`, `PromptView`, `StatusView`,
  and `ErrorView`.
- Unused, so no visible change.

**Verify**
- Standard checks.
- `panel_views_test.cc`, each at several sizes and after a resize: the log
  wraps, keeps the last 1000 lines, and shows the newest at the bottom; the
  prompt's editing keys, its line returned and cleared on Enter (and nothing for
  a blank one), its end shown when too wide, and its cursor; the status cut at
  its width, and no change for the same text; the error's preferred size and
  wrapping, and dismissing it; the change count moves on each change, and only
  then.

### CL5 [ ] ozzy/app: The command registry

Depends on: nothing.

- `command_registry.h` and `command_registry.cc`: `CommandArgs`, `CommandDef`,
  `CommandRegistry`, and `CommandRegistration`.
- `CMakeLists.txt`: `gb_parse`. CLAUDE.md's entry for `ozzy/app` names the
  registry.
- Unused, so no visible change.

**Verify**
- Standard checks.
- `command_registry_test.cc`: a command with no arguments, with an identifier,
  with a string (with backslashes kept), and with an optional part; names in any
  case; an unknown name; a parse error's message; a handler's error; hot keys;
  a destroyed registration's command is gone, and the grammar is rebuilt;
  `GetHelp` in registration order.

### CL6 [ ] ozzy/term: Views in the console

Depends on: CL4.

- `console_layout.h` and `console_layout.cc`: `ConsoleLayout`.
- `console_text.h` and `console_text.cc`: a composed picture of text cells, and
  drawing it.
- `console_display.h` and `console_display.cc`: the machine's picture returned
  rather than drawn.
- `terminal_frontend.cc`: draws through the composed picture, with no text views
  yet, so no visible change.

**Verify**
- Standard checks.
- `console_layout_test.cc`: each view's place and size, at a typical size and a
  small one, and the error's box.
- `console_text_test.cc`: text views composed over a screen's picture, and only
  changed rows drawn; hiding a view redraws its rows from the machine.
- `console_display_test.cc` and `terminal_frontend_test.cc` keep passing, with
  their expectations of the machine's picture unchanged.

### CL7 [ ] ozzy/app, ozzy/term, manual: The app's panel

Depends on: CL2, CL3, CL4, CL5, CL6.

- `frontend.h`: `Update(views)` and `Detach()`. `frontend_keys.h`:
  `IsPanelKey`.
- `ozzy_app.h` and `ozzy_app.cc`: the views, the registry and the app's
  commands, the keys, the status, and powering on and off as above.
  `fake_frontend.h`: records the views it is given.
- `terminal_frontend.h` and `terminal_frontend.cc`: the views, the machine-off
  view, and the help. `console_display.h` and `console_display.cc`:
  `ShowOzzyShutDown` goes.
- Manual: Running Ozzy: a section for the panel (its views, its keys, and its
  commands), and the drives and powering off as above.
- ozzy_design.md (The machine, its state, and the panel; The panel's commands):
  the views, and the commands as they are.

**Verify**
- Standard checks.
- `ozzy_app_test.cc`, through typed keys from the fake frontend:
  - Ctrl+Alt+P opens and closes the panel, on or off; the frontend is given the
    shown views in order each frame; keys go to the prompt while it is open and
    the machine keeps running; keys before and after the panel key in a frame
    go to each side; held keys are released when it opens.
  - Each command, with what it logs or its error: `on`, `off`, `restart`,
    `insert` (and a disk inserted while on is still in its drive after a
    restart), `eject`, `drives`, `stats`, `status`, `log` and Ctrl+L, `help`,
    `quit` (exit code 0), an unknown command, and a line that doesn't parse.
  - The error is shown over the panel and dismissed with Enter or Escape, and
    other keys pass it.
  - A program's shutdown logs the exit code and opens the panel. A power on
    that fails at a restart, or as the app starts, leaves the machine off with
    the error shown, and the app runs on.
  - The status has the speed once a second has run, and each drive's disk.
- `terminal_frontend_test.cc`: each view drawn in its place over the screen and
  the teletype, the machine-off view, and the machine drawn again where a view
  was hidden. A teletype's output while the log covers it is shown once it
  hides.
- By hand (left for the user): `ozzyterm` with `configs/console.ozzy` and
  `configs/teletype.ozzy`: open and close the panel, run each command, insert
  and eject a disk while a program runs, show the log, see an error and dismiss
  it, and resize the console with the panel open.
