# Panel

The host's controls for the machine, from [ozzy_design.md](../ozzy_design.md)
(Host application), as the switches and drive slots on the front of a machine
were. Ctrl+Alt+P opens the panel: views tiled around the machine, which keeps
running in the space left to it. These are a status line above the machine, a
command prompt below it, and a log that can be shown between the machine and
the prompt. An error floats over everything until it is dismissed. In
`ozzyterm`:

```
Ozzy: on, 1 MHz, 100%   A: system.ozd   B: empty              <- status
(the Ozzy's screen or teletype, still running)                <- machine

          ╔══════════════════════════════════════════╗
          ║ Failed to open "nope.ozd": No such file  ║        <- error
          ╚══════════════════════════════════════════╝

┌─────────────────────────────────────────────────────────┐   <- log
│ > drives                                                │
│ A: config:/disks/system.ozd                             │
└─────────────────────────────────────────────────────────┘
> insert B: "config:/disks/work.ozd"_                         <- prompt
```

The commands are `on`, `off`, `restart`, `insert` and `eject` a disk, `drives`,
`stats`, `status`, `log`, `help`, and `quit`. Each is registered with a command
registry, with its arguments as a gb_parse grammar, and optionally hot keys, so
later parts of the app (such as the debugger) can register their own.

The panel was built from parts the rest of the app shares, and the window app
will too:
- **Views.** The machine itself is a view, as are the panel's status, log,
  prompt, and error. A view lays out its own content as text at the size it is
  given, and may also have an image (the screen's pixels). It takes keys while
  it has focus, and says how a frontend should place it and whether it has a
  border. A frontend only places and draws the views, so `ozzyterm` and the
  window app show the same views their own way, and a new view needs no new
  frontend call.
- **Focus.** Keys go first to the app's own keys, then to a modal view, then to
  the panel's hot keys, and then to the focused view. A modal view takes focus
  while it is shown, and gives it back once hidden.
- **Commands.** A registry builds one grammar from the registered commands, and
  each registration is held by its owner.
- **State.** The panel holds none of the machine's. Whether the machine is on
  and the disk in each drive are `OzzyHost`'s, and what is shown is the
  `ViewSet`'s.

The manual's [Ozzy Computer](../manual/4-Ozzy-Computer.md) page (Drives, and
Running Ozzy with its section The panel) is the specification of what the app
does. This summary covers how it is built, and the decisions behind it. It was
built in nine CLs (jpursey/oz-3 #109 to #117), with two follow-ups once Game
Bits had what they needed (#118 and #119, on Game Bits' *Canonical paths in
FileSystem* and *Folder protocol*).

## Behavior

Beyond the panel itself, what the app does changed in these ways:
- **Paths.** The config file's folder is the `config:` protocol, or the current
  folder without a config file, so `config:/disks/a.ozd` is the same disk
  wherever `ozzyterm` runs from. A config's image path with a protocol is kept
  as written, where it was joined onto the config's folder (or rejected) before.
  A relative path without one is still from the config's folder.
- **Power.** A power on that fails, as the app starts, at a restart, or from
  `on`, leaves the Ozzy off with the error shown and the panel open, rather than
  ending the app with exit code 1. So the frontend is created before the first
  power on. A program's shutdown leaves the app running with the Ozzy off, the
  panel open, and the log showing `The Ozzy shut down, exit code N.`, until
  `on` or a quit. A config with errors, or a frontend that can't be set up or
  created, still writes its error and exits with 1, as there is nothing to run.
- **Disks** outlive the Ozzy: `insert` and `eject` change them whether it is on
  or off, and a disk stays in its drive through restarts until it is ejected.
- **The machine view.** In a console larger than the screen, the screen is
  centered, with a single-line frame where there is room. The screen's cursor
  is drawn in its cell, blinking as the screen's does, with or without a
  keyboard. While the Ozzy is off, the view says `The Ozzy is off.` and that
  Ctrl+Alt+P opens the panel.
- **Quitting.** The consoles type Ctrl+Alt+Q as any other key, and the app
  quits on it (`IsQuitKey`), so every frontend quits the same way. A
  frontend's `IsQuitRequested` is left for quits that aren't keys: closing the
  window, Ctrl+Break, and signals.

## Design

### Names

- **Panel** is the feature's name, as ozzy_design.md calls the host's controls.
  There is no `Panel` class: its parts are named for what they are, and the
  panel's views are the set's *tool views*.
- **`View`**, **`ViewSet`**, and **`ViewRegistration`**: something an app shows,
  the views it shows with which are drawn and which has focus, and the handle
  that keeps a view in its set.
- **`TextContent`**, **`TextCell`**, **`TextSize`**, **`TextPosition`**,
  **`TextCursorMode`**, and **`ImageContent`**: a view's content as text and as
  an image, the two forms a frontend draws. `ScreenPicture` stays the screen
  device's own, which the machine view turns into both.
- **`ViewPlacement`**, **`ViewBorder`**, and **`ViewInput`**: how a frontend
  places a view it doesn't know by name, its frame, and whether it is modal.
- **Shown** and **drawn**: a view is shown by its own flag, and drawn when the
  set's rules allow it as well (see Views).
- **`MachineView`**, **`StatusView`**, **`LogView`**, **`PromptView`**,
  **`ChoiceView`**, and **`ErrorView`**: the app's views. The choice is modal,
  as the error is, and `Panel::Choose` sets one, returning a `ChoiceHandle`
  that cancels it as it is destroyed, so its callback never outlives what it
  calls.
- **`CommandRegistry`**, **`CommandDef`**, and **`CommandRegistration`**: the
  commands, what defines one, and the handle that keeps one registered.
- **`config:`**, the protocol, as ozzy_design.md names it.
- **`InsertDisk`** and **`EjectDisk`** on `OzzyHost`, after the commands.
  `DiskDrive`'s `AttachImage` and `DetachImage` are the drive's own, which these
  call while the Ozzy is on.

### Paths (ozzy/machine, ozzy/app)

- **A config's images.** `OzzySettingsReader::ReadImage` joins a path onto the
  config's folder only if it is relative and has no protocol. Otherwise it keeps
  the normalized path as written, and the file system resolves a relative one
  against its protocol's current folder.
- **The `config:` protocol** is a folder protocol (`gb::FileSystem::Register(folder,
  name)`): the folder seen through whichever protocol holds it, so it is the
  same in a memory file system as on disk. Its current folder is its root, which
  the app never changes, so `config:disks/a.ozd` is `config:/disks/a.ozd`.
  `OzzyApp::Start` registers it for the config file's folder, or with no config
  file, for the default protocol's current folder, or none if that protocol has
  none (`RegisterConfigProtocol`).
- **A file system runs one app.** A protocol can't be unregistered, so the
  app's `config` outlives it. A file system that has `config` already fails the
  app, rather than one app quietly using another's folder. `OzzyApp::Contract`
  says so, and tests give each app its own file system.
- **The config's path is kept as written,** normalized, so a relative config
  gives relative images, which open from the current folder as the config did.

The first version (CL2) registered a `gb::LocalFileProtocol` rooted at the
config's folder, made absolute by a helper that repeated what `gb::FileSystem`
does privately, and kept an existing `config`. Game Bits' folder protocols
replaced both (#118).

### OzzyHost's disks (ozzy/app)

```
// Disks are changed only through InsertDisk and EjectDisk, which keep the
// settings and the running drive together.
int64_t GetClockHz() const;
int GetDriveCount() const;
std::string_view GetDiskImage(int drive) const;
absl::Status InsertDisk(int drive, std::string_view path);
absl::Status EjectDisk(int drive);
```

- **The settings hold the disks.** `settings_` isn't const: each drive's
  `image` is the disk in it now, so `PowerOn` creates the Ozzy with the disks as
  they are. That is what makes them outlive a restart, with nothing else to
  keep in step.
- **`InsertDisk`** opens the image at once, even while the Ozzy is off (where it
  is dropped again), so a typo is caught at once rather than at the next power
  on. While the Ozzy is on, it attaches the image to the running drive.
- **Paths are kept as written,** normalized, so a relative path stays relative
  and is opened from its protocol's current folder at each power on. Whether
  another drive has the image is asked of the file system, by each path's
  canonical path (`gb::FileSystem::GetCanonicalPath`, #119), so a drive's
  relative path, its absolute one, and its `file:` form are one image. Canonical
  paths don't resolve case or links yet, so two spellings that differ that way
  still get past, as in the config (see the backlog's *Same-file check through
  the file system*).
- **`EjectDisk`** is a floppy pulled, as `DiskDrive::DetachImage` has it.

**Brittleness:** the running drive and the settings each hold the disk. Both
change only in `InsertDisk` and `EjectDisk`, together. `Ozzy::GetDrive` is still
public, and a caller that attaches an image through it leaves the settings
behind, so the disk changes back at the next power on. `OzzyHost`'s comment
says to change disks through the host.

### Views (ozzy/ui)

A small view framework, which knows nothing of the Ozzy: `view.h`,
`view_set.h`, `text_content.h`, and `image_content.h`.

- **Content.** A `TextContent` is cells (`TextCell`: a `char32_t` code point and
  8 bits of attributes, which are a screen cell's high byte, so a screen's cells
  keep theirs), a size, and a cursor. Each code point is one cell, held decoded,
  so a cell is 8 bytes with nothing on the heap; a frontend encodes each cell it
  draws. Wide characters aren't handled. An `ImageContent` is gray levels
  (0 to 255), with a pixel aspect, which a frontend tints and scales.
- **Writing functions** (`ResetTextContent`, `WriteText`, `WriteCenteredText`,
  `SetTextAttributes`, `WriteTextFrame`, `GetTextCellCount`, `GetTextCells`)
  are what views lay out with, cut at the content's edges, decoding UTF-8 once
  (an invalid byte is a cell of U+FFFD).
- **`View::GetText(size)`** isn't virtual. It lays the text out again, through
  the protected `LayOutText`, only when the size differs from the last call's or
  the view called `Changed()` since, into the same `TextContent`, starting from
  blank content. So a screen that changes every frame is written in place with
  no allocation, one that doesn't change costs nothing to ask for, and no view
  can get the caching wrong. The size isn't the view's state: a view whose state
  depends on it keeps it in a form that doesn't (the log's scroll position is
  lines from the bottom), so a resize can't leave it stale.
- **Stamps rather than dirty flags.** Each `Changed()`, and each change to which
  views are in the set, drawn, or focused, takes the next number of one sequence
  for the whole set. A frontend keeps one number, the newest stamp it drew, and
  reading a stamp clears nothing, so any number of frontends or tests can read
  them.
- **Placement.** Tiled views (`kMain`, `kAbove`, `kBelow`) never overlap, and a
  `kFloating` view is drawn over them. Several with one placement stack outward
  from the main view in the set's order, so the log, added before the prompt,
  is between the machine and the prompt. A frontend may place a view it knows by
  name its own way, and places the rest by placement, so a new view needs no
  frontend change. Alignment is each view's own: a view is given its whole area
  and lays out its content in it, so frontends can't differ on it. Only an image
  is scaled and centered by the frontend, which alone knows its pixels.
- **Shown and drawn.** A view is drawn while it is shown and it is the main
  view, modal, or a tool view while the tool views are shown
  (`SetToolViewsShown`). The tool views are every other view, so the panel is
  opened and closed as a group, keeping which of its views are shown (the log
  stays as `log` left it). `GetDrawn` gives a frontend the drawn views bottom
  up.
- **Focus** is the one notion of where keys go: a drawn view, or none.
  A view in the left, right, or bottom can always have focus, and is given
  keys while it has it, whatever it does with them, so its area's tabs can
  always be selected. A view elsewhere says whether it takes keys now
  (`TakesKeys`), which can change (the machine view takes keys only while an
  Ozzy with a keyboard is attached), so a focused view that takes none keeps
  focus and gets keys once it does, and `FocusNext` passes over it.
  `GetKeyFocus()` is the focused view if it is given keys, which is where keys
  go and whose focus cursor a frontend shows. A view that stops being drawn
  loses focus to the first in its area that can have it, or else to the next,
  as `FocusNext` finds it.
  Views are told when they gain or lose it (`OnFocusChange`, a protected
  virtual that does nothing by default).
- **Modal views are a stack.** Showing a modal view gives it focus, remembering
  the focus it had, and hiding it gives that back, so the open modal views are a
  stack with focus on the last opened. `FocusNext` never moves off a modal view
  or onto one, and `SetFocus` while one is open sets the focus given back. A
  view can hide itself (`View::Close`), as the error does on Enter or Escape.
- **Cursors.** `TextCursorMode::kFocus` is where typing goes (the prompt's and
  the teletype's), which a frontend shows with its own cursor only for the key
  focus. `kCustom` is part of what the view shows (the screen's), drawn in the
  view's cells whatever has focus, and blinked by the view switching between
  `kNone` and `kCustom`.

**Brittleness:** every change to what a view shows must call `Changed()`, or a
frontend won't draw it; each view's content is private, and each of its setters
calls it. A view must outlive its registration, which the app ties to its own
life (the views and their handles are its members, the handles declared
after). Misuse is a `CHECK` failure: a view destroyed while in a set, a set
destroyed with views in it, a view added to two sets, a name used twice, and
adding or removing a view during `ViewSet::Update`. `OnFocusChange` must not
change the set.

### The machine view (ozzy/app)

- `MachineView` is the `kMain` view of the Ozzy attached, or of none while it is
  off. The app attaches the Ozzy as it powers on and detaches it before it
  powers off, in `PowerOn` and `PowerOff`, which every path goes through.
- **Its text** is the screen's cells as of its last refresh, each character as
  the Unicode code point closest to its glyph (`GetCharacterCodePoint`), with
  its attributes, and its cursor as a custom cursor while the screen draws it
  (`Screen::IsCursorOn`), centered with a frame where there is room, or the
  message saying the screen doesn't fit. Without a screen, it is the teletype's
  lines (`TeletypeView`), with a focus cursor. Both moved here from `ozzy/term`.
- **Its image** is the screen's pixels as gray levels (0, 128, and 255), when the
  screen draws them. `ozzyterm` turns them off, so the terminal never sees one.
- **`Update`** takes the teletype's output into its lines and notes a screen's
  refresh, whether or not it is drawn, so nothing is lost while the error
  covers it.
- **Keys** go to the keyboard: typed keys, and key changes. It keeps the keys it
  holds down, and releases them when it loses focus (`OnFocusChange`) and at
  `Detach`, so no key stays held while the program can't see its release.
- `TakeBell()` returns whether the teletype printed a bell, which the app has
  the frontend ring after drawing.

### The panel's views (ozzy/app)

- **`StatusView`** (`kAbove`, one row): `SetText`, a change only when the text
  differs, so setting it every frame redraws it only when the status changes.
  Its text is on the left, cut at its width, and the row is inverse.
- **`LogView`** (`kBelow`, normal border): `AddLines`, keeping the last 1000.
  It prefers a third of the rows it is offered, at least 3. Its newest lines
  are at the bottom, wrapped at its width, scrolled back by the lines from the
  bottom it keeps, which its keys change and an added line clears.
- **`PromptView`** (`kBelow`, one row): the line being typed, with a focus
  cursor after it and a faint hint while it is empty. `TakeLine()` returns a
  line entered with Enter, which the app runs.
- **`ErrorView`** (`kFloating`, bold border, modal): `SetMessage`. It prefers
  the message's size wrapped at 60 columns, each line centered, and closes
  itself on Enter or Escape.
- None of them knows what the machine is. The app writes what they say.

### The command registry (ozzy/ui)

- **`CommandDef`** is a command's name, its arguments as rule items in gb_parse
  program text (`$drive=%ident [^":"] $image=%string`), its usage, summary, and
  description for help, its hot keys, and its handler, which gets the parsed
  line (`const gb::ParsedItem&`) and returns what it says or an error. A hot key
  runs it with an empty item.
- **One grammar.** The registry builds one `ParserProgram` from every command, a
  rule each, built when a command is first run after the commands changed, and
  kept. `Run` parses the rule of the command the line's first word names, so an
  unknown name gets its own message, and otherwise a parse error is the
  parser's, with where. A command whose grammar is wrong is a bug, so building
  `CHECK`s, and the app's tests run every command it registers.
- **The lexer** reads identifiers in lower case, so names and drives are
  case-insensitive, and double-quoted strings as written, with no escapes, so
  `"C:\disks\a.ozd"` needs no doubled backslashes.
- **`CommandRegistration`** is an RAII handle, so a command can't outlive what
  its handler refers to. Each command has its own allocation, so one that runs
  stays put while its handler registers or unregisters others.

**Brittleness:** a handler that destroys its own command's registration while
it runs, even through another command it runs, would leave the registry using a
freed command. That is a caller's bug: each command has a flag set while its
handler runs (in `Run` and `RunHotKey`, which can nest), and unregistering it
then fails a `CHECK` ("A command can't unregister itself while it runs").

### Frontends and the terminal (ozzy/app, ozzy/term)

- **`Frontend::Update(const ViewSet&)`** replaced `Update()`, `Attach`, and
  `Detach`: the frontend draws the drawn views, as they are placed, whenever the
  set's stamp is newer than the one it drew or its size changed. The Ozzy is the
  machine view, so a frontend no longer holds the Ozzy or its devices, and
  `ShowOzzyShutDown` went. `RingBell()` rings its bell.
- **`frontend_keys.h`** has what every frontend shares about keys: `IsQuitKey`
  and `IsPanelKey` (Ctrl+Alt+Q and Ctrl+Alt+P, with or without Shift, where
  AltGr doesn't type a character). `CtrlKey` and `GetKeyName`, which help names
  hot keys with, are in `ozzy/ui`'s `keys.h`, with `KeyChange`.
- **`LayOutConsole`** places the drawn views in a console: those below the main
  view from the bottom row up, then those above it from the top row down, each
  starting with the furthest from the main view, so the prompt keeps its row on
  a short console. Each is offered the rows left, so the last placed get fewer,
  or none. The main view gets the rows between them, and a floating view is
  centered at its preferred size. A border takes a cell on each side.
- **`ComposeConsoleText`** composes the console's picture, bottom up, each
  view's text at its place with its border, and each custom cursor drawn in its
  cell (an underline as an underline, unless the cell is underlined already,
  and the others by inverting the cell). The console's cursor is the key focus's
  focus cursor, unless a view placed after it covers it. **`DrawConsoleText`**
  then writes only the rows that differ from the last picture, so a floating
  view never fights the machine's redraws, and hiding one redraws only its
  rows. `ConsoleDisplay` went: what it laid out is the machine view's, and what
  it drew is the composed picture.

### The app's panel (ozzy/app)

- **`Panel`**, in its own files, owns the set, the registry, its views, and
  their registrations, as members, and is given the main view, which is the
  `OzzyApp`'s machine view. The panel is the set's tool views, so it keeps no
  flags of what is shown: `SetOpen` shows or hides the tool views and focuses
  the prompt or the main view, and `view status` and `view log` toggle their
  views' own shown state. Others reach its `ViewSet`, `CommandRegistry`,
  `StatusView`, and `LogView` through it, and add to them through handles that
  remove what they added.
- **Keys** (`Panel::HandleKeys`, given the frontend's keys by the app): the quit key, then the panel key, then, if the focused
  view is modal, the set (so the error takes every key ahead of the hot keys),
  then the panel's hot keys while the tool views are shown (F6 and Shift+F6 move
  focus, and the commands' hot keys), then the set's focused view. A line the
  prompt entered is run, adding `> line` to the log. Key changes go to the
  focused view, but are dropped in a frame where the typed keys moved focus, so
  the tap that moved it doesn't reach the view that has it now.
- **Commands** are member functions (`RunView`, `RunInsert`, `RunOn`, ...)
  registered with `std::bind_front`: the panel's own (`view`, `area`,
  `layout`, `help`, and `quit`), `DiskCommands`' (`insert`, `eject`, and
  `drives`, on the `OzzyHost`), and the app's (`on`, `off`, `restart`, and
  `stats`). What one says goes to the log, and its error to the error view and
  the log (`ShowResult`, `ShowError`).
- **Power** stays in the app's `PowerOn` and `PowerOff`, which attach and detach
  the machine view beside the host, so the commands and a program's requests
  share them. A power on that fails shows its error and opens the panel
  (`ShowPowerOnError`).
- **The status** is set by the app each frame while it is drawn: whether the Ozzy is on,
  its clock rate, its speed (the cycles of the last second as a percent of the
  clock rate, once a second has run since power on), and each drive's image by
  file name.
- **`ShowViews`**, the app's, updates the views, then the frontend with the set, then rings
  its bell if the machine view has one.

**Brittleness:** a command that powers off must detach the machine view first.
Every path goes through `PowerOff`, which does both.

### Building blocks

What other parts of the app can build on:
- **The view framework** (in `ozzy/ui`): views, their content, the set's
  drawing and focus rules, and the writing functions.
- **`CommandRegistry`** (in `ozzy/ui`), for any part of the app with commands of
  its own, such as the debugger, held through registrations for as long as that
  part is active.
- **`LayOutConsole`**, **`ComposeConsoleText`**, and **`DrawConsoleText`**, for
  any view drawn in a console.
- **`keys.h`** in `ozzy/ui`, and **`frontend_keys.h`**, for a new frontend's
  keys.
- **Test support:** `view_testing.h` in `ozzy/ui` (the text content helpers:
  `Utf8`, `MakeContent`, `GetRowText`, `GetRows`, `GetRowAttributes`, and
  `ViewInSet`), `fake_view.h` in `ozzy/ui`, and `fake_frontend.h`, whose
  frontend gives each `TakeKeys` a frame's keys from a queue and records what
  each `Update` drew.

### Testing

- `view_test.cc` covers the framework: the set's order, registrations, drawing
  with and without the tool views, focus and its rules, the modal stack,
  `Close`, `OnFocusChange`, stamps, and `GetText`'s caching, and each writing
  function at the content's edges.
- Each view has its own test, at several sizes and after a resize.
- `command_registry_test.cc` covers arguments, case, unknown names, parse
  errors, hot keys, unregistering, help, and the death of a command that
  unregisters itself.
- `console_layout_test.cc` and `console_text_test.cc` cover placement, composing
  and drawing only what changed, and cursors.
- `ozzy_app_test.cc` drives the app through typed keys from the fake frontend:
  opening and closing the panel, focus, held keys, each command, the error, a
  shutdown and a power on that fails, and the status. `ozzy_host_test.cc`
  covers the disks, and `terminal_frontend_test.cc` the panel's views in a
  console.
- By hand, in `ozzyterm` with `configs/console.ozzy` and
  `configs/teletype.ozzy`: opening and closing the panel, each command,
  inserting and ejecting a disk while a program runs, the log, focus on the
  machine with the panel open, the error, and resizing with the panel open.
