# Panel

The host's controls for the machine, from [ozzy_design.md](../ozzy_design.md)
(Host application), as the switches and drive slots on the front of a machine
were. Ctrl+Alt+P opens the panel: views tiled around the machine, which keeps
running in the space left to it. These are a command prompt below the machine,
a status line above it, and a log that can be shown between the machine and the
prompt. An error floats over everything until it is dismissed. In `ozzyterm`:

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
registry, with its arguments as a gb_parse grammar, and optionally a hot key, so
later parts of the app (such as the debugger) register their own.

This builds what the panel is made of in a form the rest of the app shares:
- **Views.** The machine itself is a view, as are the panel's status, log,
  prompt, and error. A view lays out its own content as text at the size it is
  given, and may also have an image (the screen's pixels). It takes keys while
  it has focus, and says how a frontend should place it and whether it has a
  border. The frontend only places and draws the views, so `ozzyterm` and the
  window app show the same views their own way, and a new view needs no new
  frontend call.
- **Input.** Keys go first to the global keys, then to a modal view, then to
  the active mode's hot keys, and then to the focused view.
- **Commands.** A registry builds one grammar from the registered commands, and
  each registration is held by its owner.
- **State.** The panel holds none of the machine's. Whether the machine is on
  and the disk in each drive are `OzzyHost`'s, and what is shown is
  `OzzyApp`'s.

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
  current directory, and `config:/disks/a.ozd` is from the config's folder. Today
  a protocol path is joined onto the config's folder instead (`file:x.ozd` in
  `/cfg/a.ozzy` is `file:/cfg/x.ozd`), or rejected if the two protocols differ.
- **`config:` paths are written from its root** (`config:/disks/a.ozd`). A
  protocol's relative paths are from its current folder, which for a
  `LocalFileProtocol` rooted at a folder would be the current directory's place
  in it, or none when the current directory is outside it. So `config` has no
  current folder (no `kCurrentPath`), and a relative one (`config:disks/a.ozd`)
  is invalid. The app doesn't rewrite relative `config:` paths, so a path means
  the same wherever the file system opens it.
- Typed keys are ASCII (see `keyboard.h`), so a path typed in the panel is
  ASCII. A config can still name any path.

### The views

From the bottom up, as they are drawn:

| View      | Placement | Border | Takes keys        | Shown                                               |
| --------- | --------- | ------ | ----------------- | --------------------------------------------------- |
| `machine` | Main      | None   | Yes: the keyboard | Always                                              |
| `status`  | Above     | None   | No                | While the panel is open, unless `status` hid it     |
| `log`     | Below     | Normal | Yes: scrolling    | While the panel is open, once `log` showed it       |
| `prompt`  | Below     | None   | Yes: the line     | While the panel is open                             |
| `error`   | Floating  | Bold   | Modal: all keys   | From an error until it is dismissed, panel or not   |

- **The machine view** is the Ozzy's screen or teletype, as `ozzyterm` shows it
  now, in the space the other tiled views leave it. A screen is centered in it,
  with a single-line frame around it where there is room. Where the screen
  doesn't fit, it says so, as now: how much room there is, how big the screen
  is, and to make the console bigger. With the panel open, that is so in a
  console the screen's size, which needs a row more for the status and another
  for the prompt to show the screen too. A teletype has no fixed size, so its
  lines fill the view from the top left, at any size. While the machine is
  off, it says `The Ozzy is off.` and that Ctrl+Alt+P opens the panel. The
  shutdown message that took its place before is now in the log. It keeps
  running while the error covers it, and a teletype's lines are laid out again
  at each size, so none are lost.
- **The status** is whether the machine is on, its clock rate, how fast it is
  running (the cycles of the last second as a percent of the clock rate, shown
  once a second has run since power on), and each drive's image by file name.
  It is on the left, in inverse across the whole width, and cut off at its
  width.
- **The log** holds what commands say and what the app does (`The Ozzy shut
  down, exit code 3.`, `The Ozzy restarted.`), the last 1000 lines. Each line
  entered at the prompt is added to it as `> <line>`. It takes a third of the
  rows the machine would otherwise have (at least 3), and shows its newest lines
  at the bottom, wrapped at its width. While it has focus, Up, Down, PageUp,
  PageDown, Home, and End scroll it, and a line added scrolls it to the bottom.
- **The prompt** is `> ` and the line being typed, with the cursor after it. A
  line wider than the view shows its end. While the line is empty, a faint hint
  follows: `help (Ctrl+H) lists the commands`.
- **The error** is the message of a command that failed, or of a power on that
  failed. It is also added to the log, and is shown in a box sized to it, at
  most 60 columns wide, each line centered. Enter or Escape dismisses it. A
  new error replaces the one shown.

`ozzyterm` places them as a tiling window manager does. The views above and
below the main view take their preferred heights from the console's edges
inward (the prompt at the bottom, the log just above it), and the main view
gets the rows left. A floating view is drawn over them, centered at its
preferred size. Borders are box characters (single for normal, double for bold),
outside the view's size, so a view's content never allows for one.

### Keys

Each typed key goes to the first that takes it:
1. **Global keys:** Ctrl+Alt+P (Shift may be held too) opens and closes the
   panel, whether the machine is on or off. Ctrl+Alt+Q still quits at once,
   from the console. As with Q, where AltGr with P types a character, it types
   it instead.
2. **A modal view:** the error, while it is shown, takes every key. Enter and
   Escape dismiss it.
3. **The active mode's hot keys:** while the panel is open, its commands' hot
   keys (Ctrl+L `log`, Ctrl+H and F1 `help`), and F6 and Shift+F6, which move
   focus to the next or previous shown view that takes keys.
4. **The focused view.** Opening the panel focuses the prompt, and closing it
   focuses the machine. The machine view types keys into the keyboard, if the
   machine is on and has one. The log scrolls. The prompt edits its line: a
   printable character (20h to 7Eh) is added to the end, Backspace takes the
   last one off, Escape clears the line, and Enter runs it (unless it is blank)
   and clears it. Tab is kept for completion later. A line holds at most 1000
   characters.

- Keys are taken in order, so in a frame with Ctrl+Alt+P, the keys before it go
  where keys went until then, and those after it where they go now.
- Key changes go to the focused view, which the machine view gives to the
  keyboard, but not in a frame where focus moves to another view (such as
  with Ctrl+Alt+P or F6), so the tap that moved it doesn't reach the
  keyboard. When the machine view loses focus, it releases every key it holds
  in the keyboard (`View::OnFocusChange`), so no key stays held while the
  program can't see its release. A modal view takes focus while shown, and
  gives it back once hidden.
- **Cursors.** A view's cursor is a focus cursor or a custom one. A focus
  cursor is where typing goes (the teletype's line, and the prompt's), which a
  frontend shows with its own cursor (the terminal's), only while the view is
  the input view. A custom cursor is part of what the view shows (the
  screen's), drawn in the view's cells whatever has focus, so the screen's
  shows with or without a keyboard.

### The commands

Commands are parsed with one grammar made from every registered command. A
command's name, and a drive, are case-insensitive. An image is a string in
double quotes, read as written (with no escapes), so `"C:\disks\a.ozd"` needs no
doubled backslashes, and a path can't hold `"`. A line that doesn't parse says
why and where, and a name that isn't a command says `Unknown command "x".
Type help to list the commands.` Each goes to the error.

| Command                    | Hot key     | What it does, and says                                                                                 |
| -------------------------- | ----------- | ------------------------------------------------------------------------------------------------------ |
| `on`                       |             | Powers the machine on and closes the panel. Fails if it is on, or with why it didn't power on.         |
| `off`                      |             | Powers it off, as at a clean shutdown: `The Ozzy is off.` Fails if it is off.                          |
| `restart`                  |             | Powers it off if it is on, then on as `on` does.                                                       |
| `insert <drive> "<image>"` |             | Puts the image in the drive: `B: has <path>.`                                                          |
| `eject <drive>`            |             | Takes the disk out, as a floppy pulled: `Ejected <path> from A:.`                                      |
| `drives`                   |             | Lists each drive and its image's path, or `The Ozzy has no drives.`                                    |
| `stats`                    |             | What `--stats` writes so far, with the clock rate and the speed over the last second.                  |
| `status`                   |             | Shows or hides the status.                                                                             |
| `log`                      | Ctrl+L      | Shows or hides the log.                                                                                |
| `help [<command>]`         | Ctrl+H, F1  | Lists the commands, each with its summary and hot keys, or one command's usage and description. Shows the log. |
| `quit`                     |             | Powers the machine off and quits, with exit code 0.                                                    |

Every command but `help`, `status`, and `log` adds what it says to the log,
which isn't shown unless it was. A command's error goes to the error view.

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

- **`Panel`** stays the feature's name, as ozzy_design.md calls the host's
  controls, and Ctrl+Alt+P opens it. In the code there is no `Panel` class: its
  parts are named for what they are.
- **`View`**: something an app shows, which lays out its content as text at a
  size, and may have an image. Other candidates: `TextView`, which the machine
  view's image outgrows, `FrontendView`, which is longer and says nothing more
  (only frontends draw views), and `Window`, which the window app's windows will
  be. Recommended: `View`.
- **`ViewSet`**: the views an app shows, in order, with which are shown and
  which one has focus.
- **`TextContent`** and **`ImageContent`**: a view's content as text and as an
  image, the two forms a frontend draws. `ScreenPicture` stays the screen
  device's own (cells, cursor mode, and pixels), which the machine view turns
  into both.
- **`TextCell`**, **`TextSize`**, and **`TextPosition`**: a cell of text
  content, and a size and position in cells, as `ConsoleSize` is the console's.
  An image's size is in pixels, in `ImageContent`. Other candidates:
  `TextViewSize` and `TextViewPosition`, which read as belonging to a
  `TextView` type, which there isn't, and `CellSize`, which reads as one cell's
  size in pixels. Recommended: `TextSize` and `TextPosition`, which go with
  `TextContent` and `TextCell`.
- **`ViewPlacement`** and **`ViewBorder`**: how a frontend places a view it
  doesn't know by name, and its frame.
- **`MachineView`**, **`LogView`**, **`PromptView`**, **`StatusView`**, and
  **`ErrorView`**: the app's views.
- **`CommandRegistry`**, **`CommandDef`**, and **`CommandRegistration`**: the
  commands, what defines one, and the handle that keeps one registered. A run
  gets the command's parsed line, a `gb::ParsedItem`. `PanelCommands` was the other
  candidate, which ties them to the panel, when the debugger's will be there
  too.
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
- The config's path is made absolute against its protocol's current folder (or
  the default protocol's) before it is read, so relative images are joined onto
  an absolute folder. The root of `config` is the folder as written, not that
  absolute path: on Windows, `gb::CreateCliFileSystem`'s `file` gives its
  current folder as `/c/src`, which isn't an operating system path, and
  `LocalFileProtocol` makes a relative root absolute against the same current
  directory.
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

### Views (ozzy/app)

```
// A size, and a position from the top left, in cells. These and the content
// structs below have a defaulted operator==, for tests and for comparing rows.
struct TextSize { int columns = 0; int rows = 0; };
struct TextPosition { int column = 0; int row = 0; };

// The attributes of a text cell, which are a screen cell's high byte, so the
// machine view copies a screen's cells' attributes as they are. These are the
// ones text shows; a frontend leaves out the rest (the alternate glyphs, and
// the left and right lines).
inline constexpr uint8_t kTextInverse = kScreenInverse >> 8;
inline constexpr uint8_t kTextFaint = kScreenHalfIntensity >> 8;
inline constexpr uint8_t kTextBlink = kScreenBlink >> 8;
inline constexpr uint8_t kTextUnderline = kScreenLineBottom >> 8;
inline constexpr uint8_t kTextOverline = kScreenLineTop >> 8;

// A cell of text content: one code point, and its attributes (the kText
// constants). 8 bytes, with no allocation; a frontend encodes the code point
// as it draws it.
struct TextCell {
  char32_t code_point = U' ';
  uint8_t attributes = 0;
};

// How text content's cursor is shown: none; a focus cursor, where typing
// goes, which a frontend shows with its own cursor only while the view is the
// input view, blinking if `cursor_blinks`; or a custom cursor, part of what
// the view shows, which a frontend draws in the view's cells in its style
// whatever has focus, and which a view blinks by changing between kNone and
// kCustom.
enum class TextCursorMode { kNone, kFocus, kCustom };

// A view's content as text at a size: size.columns * size.rows cells, row by
// row, and its cursor, if it has one where it is shown. Content is kept and
// written in place (see ResetTextContent), so its cells' storage is reused
// from one layout to the next.
struct TextContent {
  TextSize size;
  std::vector<TextCell> cells;
  TextCursorMode cursor_mode = TextCursorMode::kNone;
  TextPosition cursor;  // Meaningless while cursor_mode is kNone.
  ScreenCursorStyle cursor_style = ScreenCursorStyle::kBlock;
  bool cursor_blinks = true;  // For kFocus only.
};

// A view's content as an image: width * height gray levels (0 black to 255
// full), row by row from the top, which a frontend tints and scales. A pixel
// is `pixel_aspect` times as tall as it is wide. A view keeps its own, and
// updates its levels in place.
struct ImageContent {
  int width = 0;
  int height = 0;
  float pixel_aspect = 1.0f;
  std::vector<uint8_t> levels;
};

// How a frontend places a view it doesn't know by name, as a tiling window
// manager does. The tiled views (main, above, and below) share the area
// without overlapping, and a floating view is drawn over them.
enum class ViewPlacement {
  kMain,      // Tiled: the area the other tiled views leave.
  kAbove,     // Tiled: above the main view, at its preferred height.
  kBelow,     // Tiled: below the main view, at its preferred height.
  kFloating,  // Over the tiled views, centered at its preferred size.
};

// The frame a frontend draws around a view, outside its size.
enum class ViewBorder { kNone, kNormal, kBold };

// Whether a shown view takes every key, ahead of the focused view.
enum class ViewInput { kFocused, kModal };

// Something an app shows. A view lays out its content as text at the size a
// frontend gives it, and may also have an image, which a frontend that draws
// pixels uses in place of the text. It takes keys while it has focus, or while
// it is shown if it is modal.
class View {
 public:
  virtual ~View() = default;

  // What the view is, which never changes: its name, unique in its set (such
  // as "log"), its placement, its border, and whether it is modal.
  std::string_view GetName() const;
  ViewPlacement GetPlacement() const;
  ViewBorder GetBorder() const;
  bool IsModal() const;

  // Called once a frame, before the views are drawn, whether or not it is
  // shown. Does nothing by default.
  virtual void Update();

  // Whether the view takes keys now, which may change. A view that doesn't is
  // given none, and focus moves past it. False by default.
  virtual bool TakesKeys() const;

  // Input, while the view has focus or is modal. Each returns whether the view
  // took the key.
  virtual bool HandleKey(uint16_t key);
  virtual bool HandleKeyChange(const KeyChange& change);

  // Returns the text size the view wants within `max`: its height for a view
  // above or below the main view, and its size for a floating view. The
  // default is `max`.
  virtual TextSize GetPreferredTextSize(TextSize max) const;

  // Returns the view's text laid out at `size`, which the view owns. It is
  // laid out again (see LayOutText) only when the size differs from the last
  // call's, or the view changed since; otherwise it is the same content,
  // untouched. A view keeps one layout, at the last size asked for, so it is
  // valid until the view's next GetText, or its destruction: a frontend asks at
  // one size, uses it while drawing, and doesn't keep it.
  const TextContent& GetText(TextSize size) const;

  // Returns the view's image, or null if it has none (the default), such as
  // the screen's pixels. Its size is its own: a frontend scales it to the
  // view's area. The view owns it, and it is valid while the view lives (and
  // returns it), its levels changing in place at Update or a change.
  virtual const ImageContent* GetImage() const;

  // Returns the stamp of the view's last change (see ViewSet::GetStamp), or 0
  // if it has never been in a set.
  int64_t GetStamp() const;

 protected:
  View(std::string_view name, ViewPlacement placement, ViewBorder border,
       ViewInput input = ViewInput::kFocused);

  // Stamps a change of the view's text or image, which every change calls.
  // The text is laid out again at the next GetText.
  void Changed();

  // Lays out the view's text in `content`, which ResetTextContent has made the
  // size asked for, all spaces with no cursor.
  virtual void LayOutText(TextContent& content) const = 0;
};

// Keeps a view in its ViewSet, and removes it when destroyed. Move-only; an
// empty one (default constructed, moved from, or reset) holds nothing. It must
// be destroyed before both the view and the set.
class ViewRegistration final {
 public:
  ViewRegistration() = default;
  ViewRegistration(ViewRegistration&& other);
  ViewRegistration& operator=(ViewRegistration&& other);
  ~ViewRegistration();

  void Reset();  // Removes the view it holds, if any.
};

// The views an app shows, in drawing order (bottom up), which are shown, and
// which has focus. It must outlive every registration it gives.
class ViewSet final {
 public:
  // Adds `view` on top of the others, hidden. It is removed when the handle is
  // destroyed, which must be before `view` is, and focus moves as if it were
  // hidden. `view` must not be in a set, and its name must not be another's.
  ViewRegistration Add(View* view);

  // Hiding the focused view moves focus as FocusNext does, or to none.
  void SetShown(View* view, bool shown);

  // Focus is on a shown view, or none. A focused view that doesn't take keys
  // at the moment keeps focus, and is given keys once it does.
  void SetFocus(View* view);  // Must be shown, or null.
  View* GetFocus() const;

  // Among the shown views that take keys and aren't modal (a modal view takes
  // keys without focus), wrapping around. Unchanged if there is no other.
  void FocusNext(bool backward);

  // Gives `key` to the topmost shown modal view, or else the focused view if
  // it takes keys. Returns whether one took it. A modal view that doesn't take
  // a key still keeps it from the focused view.
  bool HandleKey(uint16_t key);
  bool HandleKeyChange(const KeyChange& change);

  // Calls every view's Update, bottom up. A view's Update must not add or
  // remove views.
  void Update();

  // Returns the shown views, bottom up, the view whose cursor is shown (the
  // one keys go to: the topmost shown modal view, or else the focused view if
  // it takes keys), and the newest stamp of any view, or of a change to which
  // views are in the set, shown, or focused. Stamps come from one sequence for
  // the whole set, so a frontend keeps a single number: the newest stamp it
  // drew.
  std::vector<const View*> GetShown() const;
  const View* GetInputView() const;
  int64_t GetStamp() const;
};

// Writing text content, which views lay out their text with, cut at the
// content's edges. Each code point of `text` is one cell, and a byte that
// isn't valid UTF-8 is one cell of U+FFFD.

// Makes `content` of `size`, every cell a space with no attributes, and no
// cursor. Its cells' storage is reused, so it allocates only to grow.
void ResetTextContent(TextContent& content, TextSize size);
void WriteText(TextContent& content, TextPosition position,
               std::string_view text, uint8_t attributes = 0);

// Centered in the content's width, with any odd cell on the right. Text wider
// than the content shows its middle.
void WriteCenteredText(TextContent& content, int row, std::string_view text,
                       uint8_t attributes = 0);
void SetTextAttributes(TextContent& content, int row, uint8_t attributes);

// Writes a frame of box characters (single-line for kNormal, double-line for
// kBold) around the area at `position` of `size`, in the cells just outside it,
// with no attributes.
void WriteTextFrame(TextContent& content, TextPosition position, TextSize size,
                    ViewBorder border);
```

- **The size isn't stored in a view's state.** Each `GetText` is given it, as
  `TeletypeView::GetPicture(ConsoleSize)` is. A view that keeps state that
  depends on the size (the log's scroll position) keeps it in a form that
  doesn't (lines from the bottom), so a resize can't leave it stale.
- **A view owns its laid out text,** and the caching is the base class's, so no
  view can get it wrong. `GetText` is not virtual: it lays the text out again,
  through the protected `LayOutText`, only when the size or the view changed,
  into the same `TextContent`, whose cells' storage is reused. So a screen that
  changes every frame is written in place with no allocation, and one that
  doesn't change costs nothing to ask for. The reference is valid until the
  next `GetText`, so a frontend uses it while drawing and doesn't keep it. No
  maximum size is needed: a larger size grows the storage once. Each layout
  starts from blank content, so no view has to clear what it wrote before.
  `ImageContent` is the view's own in the same way, with its levels updated in
  place. `GetText` is const, so the cached content is `mutable`, and views are
  used on the app's thread only. A view keeps one layout, so one frontend asks
  at one size; two at different sizes would lay it out at each call.
- **Stamps rather than dirty flags.** Reading a stamp clears nothing, so any
  number of frontends (or tests) can read them, with no "draw, then clear" to
  pair up. A sequence rather than the frame count, so a change made after the
  frontend drew in the same frame isn't missed, and views need no frame. The
  set gives each view its sequence when it is added (a view is in one set at a
  time).
- **Tiled and floating.** Tiled views never overlap, so a frontend draws each
  in its own area, and only a floating view is drawn over others. Several views
  with one placement stack outward from the main view in the set's order, so
  the log, added before the prompt, is between the machine and the prompt.
  `kLeft` and `kRight` come when a view needs them (the debugger's registers,
  say). A floating view isn't modal unless it says so, so a later floating view
  that only shows something (a watch) doesn't take the keys.
- **Placement by name or by placement.** A frontend can place a view it knows by
  name specially, and places the rest by their placement, so a new view (such as
  a debugger's) needs no frontend change.
- **Input.** The set does only the modal and focus part. Global keys and a
  mode's hot keys come before it, which the app does (see The app's panel).
  Modal is the view's own, fixed when it is made, so showing it is all that
  makes it take the keys, and hiding it gives them back. A modal view takes
  keys without focus, so focus never moves onto one. Focus can't land on a
  hidden view: hiding or removing the focused view moves focus to the next
  shown view that takes keys and isn't modal, or to none.
- **Focus and whether a view takes keys.** `TakesKeys` can change (the machine
  view takes keys only while the Ozzy is on), so focus is on a shown view
  whatever it takes now. A focused view that takes no keys keeps focus, is
  given no keys, and isn't the input view (whose focus cursor is shown) until
  it takes them again. So closing the panel focuses the machine view even while
  the Ozzy is off, and it has the keys once the Ozzy is on.
- **Alignment is each view's own.** A view is given its whole area, and lays
  out its content in it as suits it: the machine's screen centered, the
  status, prompt, and log on the left, and the error's lines centered. A
  frontend never aligns text, so the terminal and the window app can't differ
  on it, and no set of alignments has to fit every view. The writing functions
  above are what views share. An image is the exception: only a frontend knows
  its pixels, so it scales an image to fit the view's area, keeping its aspect,
  and centers it.
- **Text in cells, not lines,** so the machine view's screen keeps its
  attributes and every view is drawn the same way, and any cell can be written
  in place. Each code point is one cell, held as a `char32_t` rather than as
  UTF-8, so a cell is 8 bytes with nothing on the heap. The writing functions
  decode UTF-8 once, and a frontend encodes each cell it draws
  (`gb::AppendUtf8`). A cell could be packed into 4 bytes (21 bits of code
  point and 8 of attributes), at the cost of accessors, if size ever matters
  more. Wide characters (two cells) aren't handled.
- **An image in gray levels,** as the screen has three (off, dim, and bright),
  which the machine view makes 0, 128, and 255, and a frontend picks the color.
  Colors come when a device has them.

**Brittleness:** every change to a view's text must be stamped, or a frontend
won't draw it. The content is private to each view, and each setter calls
`Changed()`. A view must outlive its registration in the set, which the handle
ties to the owner of both (the app owns its views and their handles together,
handles declared after views and the set). Misuse is a `CHECK` failure: a view
destroyed while in a set, a set destroyed with views in it, a view added to two
sets, a name used twice, and adding or removing a view during
`ViewSet::Update`.

### The machine view (ozzy/app)

- `MachineView` is a `kMain` view of the Ozzy, or of none while it is off. The
  app attaches the Ozzy when it powers on and detaches it before it powers off,
  as it does the frontend's now, in the same two places.
- **Its text** is what `ConsoleDisplay` draws today, laid out at the size it is
  given:
  - With a screen: the screen's cells as of its last refresh, each character as
    the Unicode code point closest to its glyph (`GetCharacterCodePoint`, from
    `ozzy/term`'s `GetCharacterText`, moved and returning a `char32_t`, as a
    cell holds), with its attributes and the screen's cursor (a custom cursor
    while the screen draws it this frame, `Screen::IsCursorOn`, so it blinks
    as the screen's does), centered in the view. Where there are two columns and two rows more than the
    screen, a single-line frame is drawn around it (`WriteTextFrame`), so its
    edge shows. Where the screen doesn't fit, the message `ConsoleDisplay`
    shows now, centered, saying how many cells there are and how big the
    screen is.
  - Without a screen: the teletype's lines laid out at the size (`TeletypeView`,
    moved from `ozzy/term`).
  - With neither, or while the Ozzy is off: a message saying so, centered.
- **Its image** is the screen's pixels as gray levels, when the screen draws
  them (`draw_pixels`), updated in place at each refresh. `ozzyterm` turns them off, as now,
  so the terminal never sees one.
- **`Update`** takes the teletype's output into its lines, and notes a screen
  refresh, each stamping a change, whether or not it is shown. So nothing is
  lost while the error covers it.
- **Keys:** it takes keys while the Ozzy is on and has a keyboard. Typed keys
  and key changes go to the keyboard. It keeps the keys it holds down, and
  `ReleaseKeys()` releases them, which the app calls when it loses focus or the
  Ozzy powers off.
- The bell: `TakeBell()`, which the frontend rings after drawing, as now.

### The panel's views (ozzy/app)

- **`LogView`** (`kBelow`, normal border): `AddLines(std::string_view text)`,
  a line each, keeping the last 1000. Its preferred height is a third of what
  it is offered, at least 3 rows. Its text is the newest lines wrapped at its
  width, bottom aligned, scrolled back by the lines from the bottom it
  keeps, which scrolling keys change and an added line clears.
- **`PromptView`** (`kBelow`, one row): the line being typed. `HandleKey`
  edits it, and `TakeLine()` returns a line entered with Enter, if one was,
  which the app runs. Its text is `> ` and the end of the line that fits, on
  the left, with the cursor after it, and the faint hint while the line is
  empty.
- **`StatusView`** (`kAbove`, one row): `SetText(std::string_view text)`,
  which stamps only when the text differs, so it changes once a second at
  most. Its text is on the left, cut at its width, and the whole row is in
  inverse.
- **`ErrorView`** (`kFloating`, bold border, modal):
  `SetMessage(std::string_view message)`. Its preferred size fits the message
  wrapped at most at 60 columns, and each line is centered in it. Enter and
  Escape dismiss it: `TakeDismissed()` returns whether one did since
  it was last asked, and the app hides it, as it runs the prompt's line.
- None of them knows what the machine is. The app writes what they say.

### The command registry (ozzy/app)

```
// A command: its name, its arguments as rule items in gb_parse program text
// (such as `$drive=%ident [":"] $image=%string`), its usage, a one-line
// summary and an optional description, and its hot keys, which run it with no
// arguments while its mode is active. Its handler gets the parsed line and
// reads what the grammar named from it (`GetString("drive")`, an identifier
// in lower case or a string's text between its quotes, empty if not given),
// and returns what it says, or an error. A hot key passes an empty item.
struct CommandDef {
  std::string name;
  std::string args;         // Program text; empty for none.
  std::string usage;        // As written: "insert <drive> \"<image>\"".
  std::string summary;      // One line, for `help`.
  std::string description;  // More, for `help <command>`; may be empty.
  std::vector<uint16_t> hot_keys;
  absl::AnyInvocable<absl::StatusOr<std::string>(const gb::ParsedItem& args)>
      run;
};

class CommandRegistry final {
 public:
  // Registers `def`, which is unregistered when the returned handle is
  // destroyed. Its name, and its hot keys, must not be another's.
  CommandRegistration Register(std::unique_ptr<CommandDef> def);

  // Parses `line` with the grammar of the command its first word names, and
  // runs it.
  // Returns what the command said, or the parse error, or the command's error.
  absl::StatusOr<std::string> Run(std::string_view line);

  // Runs the command with `hot_key`, if one has it.
  std::optional<absl::StatusOr<std::string>> RunHotKey(uint16_t hot_key);

  // Returns every command's usage, summary, and hot keys, a line each, in the
  // order registered, or one command's usage and description.
  std::string GetHelp() const;
  absl::StatusOr<std::string> GetHelp(std::string_view name) const;
};
```

- **One grammar:** the registry builds one `ParserProgram` from every command:
  a rule per command, its name as a literal followed by its arguments, then
  `%end`. `Run` parses the rule of the command the line's first word names, so
  there is no rule that is one of every command's. It is built when a command
  is first run after the commands changed, and kept. A command whose
  grammar is wrong is a bug, so building `CHECK`s that it succeeds, and the
  app's tests build every command the app registers.
- **The lexer** forces identifiers to lower case (`kIdentForceLower`), so names
  and drives are case-insensitive, and reads double-quoted strings without
  decoding escapes. Its symbols are `:` and whatever else the commands need.
- **Registration** returns an RAII handle, as the workflow prefers to paired
  calls, so a command can't outlive what its handler refers to. A part of the
  app that is active for a while (later the debugger) holds its registrations
  for as long as it is. The registry is the panel's mode's: its hot keys are
  live while the panel is open.
- **Errors:** an unknown name is found before parsing (the line's first word
  isn't a command's name), so it gets the friendlier message. Otherwise a parse
  error is the parser's message, with the column.
- `oz3_ozzy_app` gains a dependency on `gb_parse`, which Game Bits already
  builds for the program assembler.

**Brittleness:** a command's handler refers to whatever registered it. The
handle ties the registration to that owner's life, so nothing has to remember
to unregister.

### Views in the terminal (ozzy/term)

- **`ConsoleLayout`** places the shown views in a console of a size, by their
  placement. The views above the main view take their preferred heights from
  the top row down, and those below it from the bottom row up, each in the
  set's order, nearest the main view first. Each is offered what is left, so on
  a console too short for them all, the last to be placed get fewer rows, or
  none. The main view gets the rows left between them. A floating view is
  centered at its preferred size, within the console less its border. A border
  takes a cell on each side from the view's area. Views it knows by name get
  nothing special yet.
- **The console's picture is composed**, rather than drawn piece by piece: each
  frame something is newer than the stamp drawn, or the console resized, the
  terminal makes one picture of the console's cells, which it keeps and resets
  in place (`ResetTextContent`), as views do. Each shown view's text is put at
  its place, bottom up, with its border (`WriteTextFrame`). Then it
  draws only the rows that differ from the last composed picture, as
  `DrawConsoleText` does now. So a floating view never fights the machine's
  own redraws, and hiding a view redraws only the
  rows that changed. Each view's custom cursor is drawn in its cell, which stops
  blinking (an underline as underline, unless the cell is underlined already,
  and the others by inverting the cell, so it always shows), so a view placed
  later covers it. The terminal's cursor is the input view's focus
  cursor, unless a view placed later covers it, or else hidden.
- `DrawConsoleText` draws a picture of `TextCell`s rather than a
  `ScreenPicture`, encoding each cell's code point as UTF-8. `ConsoleDisplay` goes: what it laid out is the machine
  view's, and what it drew is the composed picture. `TerminalFrontend` rings the
  console's bell when the machine view has one.

### The app's panel (ozzy/app, ozzy/term)

- **`Frontend::Update(const ViewSet& views)`** replaces `Update()`, `Attach`,
  and `Detach`: the frontend draws the shown views, as they are placed, whenever
  the set's stamp is newer than the one it drew. The machine is the machine
  view, so the frontend no longer holds the Ozzy or its devices, and
  `ShowOzzyShutDown` goes.
- **`IsPanelKey(uint16_t key)`**, in `frontend_keys.h`, is Ctrl+Alt+P with or
  without Shift, as `IsQuitKey` is Q in `console.h`. The app takes it from the
  typed keys, so every frontend opens the panel the same way.
- **`OzzyApp`** owns the views, the set, the registry, and its registrations,
  and whether the panel is open. In `Update`, it:
  1. Takes the frontend's keys and gives each typed key to the first that takes
     it, as the Keys section says: the panel key, a shown modal view, the
     panel's hot keys while it is open, then the set's focused view. It runs
     the line the prompt entered, if any, or the hot key's command, adding what
     it says to the log, or showing its error.
  2. Runs the Ozzy if it is on, as now, and acts on a power request.
  3. Sets the status's text, with the speed once a second.
  4. Updates the views (`ViewSet::Update`), and then the frontend with the set.
- **Powering on and off** stay in the app's `PowerOn` and `PowerOff`, which
  attach and detach the machine view beside the host's, so the commands and a
  program's requests share them. A power on that fails shows the error and
  leaves the machine off, and no longer fails the app. `Start` creates the
  frontend before the first power on, so that one can fail into the panel too.
- `quit` sets a flag that `Update` returns false on.

**Brittleness:**
- A command that powers off must detach the machine view first. Every path goes
  through `PowerOff`, which does both, as now.
- What is shown follows the app's few flags (panel open, status shown, log
  shown) through one function that sets the set's shown views from them, called
  whenever one changes.

### Later

- **Game states.** The app has no `gb::GameStateMachine` now: what changes
  with the panel is only which views are shown and where keys go, which the
  view set and the app's few flags decide within the frame a key asks. If a
  mode that stops the machine arrives (the debugger's break and step, or the
  window app's menus), a `GameState` would hold what a mode sets: the views it
  adds and shows, and its command registrations with their hot keys, held from
  `OnEnter` to `OnExit`. Views and commands are registered through handles so
  that a state can own them with no change to the set or the registry. Whether
  the debugger replaces views or adds its own is decided then.
- **The window app** places the same views its own way (tiled panes and
  floating windows), drawing the machine view's image and the others' text in
  its font.
- **Prompt editing:** completion with Tab, moving within the line (Left, Right,
  Home, End), and a history of lines (Up, Down). **Focus by name:** a `focus
  <view>` command. Each goes to the backlog when the feature is summarized, if
  still wanted.
- *Headless ozzyterm* has no panel, so powering off exits, and a power on that
  fails is an error exit.

### To confirm

- CL1: what `ReadImage` does with a path that has a protocol. Checked:
  `JoinPath("/cfg", "file:x.ozd")` is `file:/cfg/x.ozd`, and joining paths with
  different protocols gives an empty path, which is rejected. So CL1 is needed.
- CL2: `LocalFileProtocol::Create` with a config's folder as normalized (with a
  drive's protocol on Windows, which CI checks), and with `""`. Also that one
  protocol can be registered under two names (`FileSystem::Register` with a
  list says it can). Checked: both work, and one protocol is registered as
  `mem` and `config` in the tests. A relative `config:` path isn't from the
  root (see Paths), and the root is the folder as written (see The config:
  protocol).
- CL3: `FileSystem::GetCurrentFolder` for the memory protocol in tests, which
  may have no current folder. If so, the path is kept as written.
- CL7: that a literal in a rule matches an identifier forced to lower case, and
  that a string read without `kDecodeEscape` keeps its backslashes. Checked:
  both hold, and the string's text is without its quotes.
- CL8: drawing a composed picture costs no more than now for a screen that
  didn't change.
- CL9: Ctrl+H, Ctrl+L, F1, F6, and Shift+F6 reach the app as typed keys in both
  consoles. A POSIX terminal sends 7Fh for Backspace and 08h for Ctrl+H, which
  `terminal_keys.cc` already tells apart. A terminal set to send 08h for
  Backspace makes Backspace Ctrl+H, which F1 still covers.

## CLs

### CL1 [x] ozzy/machine, manual: Image paths with a protocol are kept as written

Depends on: nothing.

- `ozzy_settings.cc`: `ReadImage` joins only relative paths with no protocol.
- `ozzy_settings.h`: `ReadOzzySettings`'s comment.
- Manual: Drives (a relative image is from the config's folder, and one with a
  protocol is as written).

**Verify**
- Standard checks (see CLAUDE.md).
- `ozzy_settings_test.cc`: `file:x.ozd` and `mem:/x.ozd` in a config with a
  folder are kept as written, and `x.ozd` is still joined.

### CL2 [x] ozzy/app, manual: The config: protocol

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
- `ozzy_app_test.cc`: a config image at `config:/a.ozd` is attached to its drive;
  a run against a real temporary folder, with no `config`, registers one rooted
  at the config's folder, and with no config file, at the current directory; a
  `config` the file system has is kept.

### CL3 [x] ozzy/app: OzzyHost holds the disks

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

### CL4 [x] ozzy/app: Views

Depends on: nothing.

- `view.h` and `view.cc`: `TextSize`, `TextPosition`, `TextCell`,
  `TextContent`, `ImageContent`, `ViewPlacement`, `ViewBorder`, `ViewInput`,
  `View`, `ViewSet`, `ViewRegistration`, and the functions that write text
  content.
- Unused, so no visible change.

**Verify**
- Standard checks.
- `view_test.cc`, with test views: adding, showing, and the shown views in
  order; a registration destroyed removes its view; focus among the shown views
  that take keys, forward and back, and moving off a view that hides; a shown
  modal view takes every key, the topmost of two, and its cursor is the one
  shown, and hiding it gives keys back to the focused view; keys to the focused
  view, and none when nothing takes them; stamps from one sequence, newest
  across views, and for showing, hiding, and focus; `GetText` laid out again
  only after a change or a new size, into the same content and storage.
- `view_test.cc`, for writing text content: text cut at each edge, a code
  point per cell (UTF-8 of several bytes), centered text of odd and even
  widths and wider than the content, a row's attributes, and each frame, with
  an area at the content's edge cut off.

### CL5 [x] ozzy/app, ozzy/term: The machine view

Depends on: CL4.

- `machine_view.h` and `machine_view.cc`: `MachineView`.
- `teletype_view.*` and the character text of `console_text.*`
  (`GetCharacterText`) move from `ozzy/term` to `ozzy/app`, with their tests,
  the latter as `GetCharacterCodePoint`, returning a `char32_t`.
- Unused by the app yet: the terminal still draws with `ConsoleDisplay`, so no
  visible change.

**Verify**
- Standard checks.
- `machine_view_test.cc`: a screen's cells as text with their attributes and
  cursor, after a refresh and not before; the screen centered at a larger
  size, with its frame where there is room for one and without where there
  isn't; the message, centered, at a size smaller than the screen in either
  direction; the teletype's lines at several sizes; neither device, and no
  Ozzy; output and refreshes taken in `Update` stamp a change; typed keys and
  key changes reach the keyboard; `ReleaseKeys` releases what is held; the
  image is the screen's pixels as gray levels when drawn, and none otherwise.
- The moved tests pass in their new library.

### CL6 [x] ozzy/app: The panel's views

Depends on: CL4.

- `log_view.*`, `prompt_view.*`, `status_view.*`, and `error_view.*`:
  `LogView`, `PromptView`, `StatusView`, and `ErrorView`, a pair of files each.
- Unused, so no visible change.

**Verify**
- Standard checks.
- `log_view_test.cc`, `prompt_view_test.cc`, `status_view_test.cc`, and
  `error_view_test.cc`, each at several sizes and after a resize: the log
  wraps, keeps the last 1000 lines, shows the newest at the bottom, scrolls with
  its keys, and returns to the bottom when a line is added; the prompt's editing
  keys, its line taken on Enter (and none for a blank one), its end shown when
  too wide, its cursor, and its hint while empty; the status cut at its width,
  and no stamp for the same text; the error's preferred size and wrapping, and
  Enter and Escape dismissing it; a stamp for each change, and only then.

### CL7 [x] ozzy/app: The command registry

Depends on: nothing.

- `command_registry.h` and `command_registry.cc`: `CommandDef`,
  `CommandRegistry`, and `CommandRegistration`.
- `CMakeLists.txt`: `gb_parse`. CLAUDE.md's entry for `ozzy/app` names the
  registry, the views, and the new dependency.
- Unused, so no visible change.

**Verify**
- Standard checks.
- `command_registry_test.cc`: a command with no arguments, with an identifier,
  with a string (with backslashes kept), and with an optional part; names in any
  case; an unknown name; a parse error's message; a handler's error; hot keys;
  a destroyed registration's command is gone, and the grammar is rebuilt; help
  for every command in registration order, and for one, with its description.

### CL8 [x] ozzy/app, ozzy/term, apps: Frontends draw views

Depends on: CL5.

- `frontend.h`: `Update(const ViewSet&)`, in place of `Update`, `Attach`, and
  `Detach`.
- `ozzy_app.cc`: a set with the machine view alone, attached and detached as the
  frontend was. A program's shutdown shows the machine view's off message,
  with the exit code in it until the panel's log holds it (CL9).
  `fake_frontend.h` records the set's shown views and stamps.
- `ozzy/term`: `console_layout.*` (`LayOutConsole`), the composed picture in
  `console_text.*`, and `TerminalFrontend` drawing the set. `ConsoleDisplay`,
  and `ShowOzzyShutDown`, go.
- `view.h`: `TextCursorMode`, which the teletype and prompt views give as
  focus cursors, and the machine view the screen's as a custom one.
  `Screen::IsCursorOn` is public.
- Visible changes: the shutdown message's wording, a console larger than the
  screen shows it centered, with a frame where there is room, and the screen's
  cursor is drawn in its cell, blinking as the screen's does, with or without a
  keyboard.

**Verify**
- Standard checks.
- `console_layout_test.cc`: each placement's place and size, at a typical
  size and a small one; two views below stacking in order; a console too short
  for them all; a floating view centered with its border.
- `console_text_test.cc`: views composed bottom up with their borders, and only
  changed rows drawn; a floating view hidden redraws its rows from the views
  below it; a custom cursor drawn in each style whatever has focus, a focus
  cursor shown only for the input view, and either hidden by a view over it.
- `machine_view_test.cc`: the screen's cursor custom while drawn, through a
  blink, without a keyboard, and none when off; the teletype's a focus cursor.
- `terminal_frontend_test.cc`: the screen and the teletype drawn as before,
  through the machine view; the bell rung; nothing drawn when no stamp is newer.
- `ozzy_app_test.cc`: the machine view attached at power on and detached
  before power off, across a restart and a shutdown.

### CL9 [x] ozzy/app, ozzy/term, manual: The app's panel

Depends on: CL2, CL3, CL6, CL7, CL8.

- `frontend_keys.h`: `IsPanelKey`.
- `ozzy_app.h` and `ozzy_app.cc`: the panel's views, the registry and the app's
  commands, the keys and focus, the status, and powering on and off as above.
- `terminal_frontend.cc`: the help, which names Ctrl+Alt+P.
- Manual: Running Ozzy: a section for the panel (its views, its keys, and its
  commands), and the drives and powering off as above.
- ozzy_design.md (The machine, its state, and the panel; The panel's commands):
  the views, and the commands as they are.

**Verify**
- Standard checks.
- `ozzy_app_test.cc`, through typed keys from the fake frontend:
  - Ctrl+Alt+P opens and closes the panel, on or off, with the views shown in
    order; keys go to the prompt while it is open and the machine keeps
    running; keys before and after the panel key in a frame go to each side;
    F6 and Shift+F6 move focus, so keys reach the keyboard with the panel open,
    and the log scrolls; held keys are released when the machine view loses
    focus.
  - Each command, with what it logs or its error: `on`, `off`, `restart`,
    `insert` (and a disk inserted while on is still in its drive after a
    restart), `eject`, `drives`, `stats`, `status`, `log` and Ctrl+L, `help`
    (and `help insert`, Ctrl+H, and F1, which show the log), `quit` (exit code
    0), an unknown command, and a line that doesn't parse.
  - The error takes every key until Enter or Escape dismisses it.
  - A program's shutdown logs the exit code and opens the panel. A power on
    that fails at a restart, or as the app starts, leaves the machine off with
    the error shown, and the app runs on.
  - The status has the speed once a second has run, and each drive's disk.
- `terminal_frontend_test.cc`: the panel's views tiled around the screen and
  the teletype, the machine view's message in a console the screen's size, the
  error floating with its border, and the machine drawn whole again once the
  panel closes.
- By hand (left for the user): `ozzyterm` with `configs/console.ozzy` and
  `configs/teletype.ozzy`: open and close the panel, run each command, insert
  and eject a disk while a program runs, show and scroll the log, move focus to
  the machine and type, see an error and dismiss it, and resize the console with
  the panel open.
