# Prompt editing

The panel's prompt only adds characters to the end of its line, takes the last
one off with Backspace, and clears it with Escape. This makes it edit as a
shell's does: a cursor that moves within the line, typing and deleting at it, a
history of the lines entered, and Tab completion of the word before the cursor,
of commands' names and of their arguments, host paths included. Nothing an OZ-3
program sees changes: this is the host's panel only.

## Behavior

The prompt, while it has focus:
- **Editing:** Left, Right, Home, and End move the cursor within the line (at
  most 1000 characters). A typed character goes in at the cursor, and Backspace
  and Delete take off the character before and after it. Escape clears the
  line. Shift with any of these keys is the same key.
- **History:** Enter runs the line, as it does now, and keeps it. Up and Down go
  back and forth through the last 100 lines entered, a blank line left out and
  a line entered twice in a row kept once. Down past the last gives back the
  line that was being typed, as Up first left it.
- **A wide line** shows the part around the cursor, scrolling only as far as the
  cursor needs, as the code view keeps its selected line in view.
- **Tab** completes the word before the cursor: to the only word it may be,
  taking the place of its string's closing quote if one follows, and followed
  by a space unless it leaves a string open (a folder's path) or a space
  follows already; or else as far as the words it may be agree, ignoring case.
  A Tab that can't complete further lists those words in the log, showing it.

What a word completes to:
- **The first word:** a command's name.
- **`view` and `focus`:** the views each names, in the order they list them.
- **`area` and `layout`:** their names. **`help`:** a command's name.
- **`insert` and `eject`:** a drive (`A:` and on). **`insert`'s image,** after
  the drive: a path.
- **`bp`:** its actions, then the breakpoints' ids and `all` after `clear`,
  `enable`, and `disable`, or `core` and `all` after `set`'s location.
- **`module`:** its actions, then a path for `map`'s map, after the module's
  name.
- **A path,** in double quotes: the folders, then the files, of the folder
  typed up to its last slash, or the current folder, each sorted ignoring case,
  as the folder is typed followed by the name. Where no folder is typed yet, the
  host's other protocols (such as `config:/`) follow. Names starting with a dot
  are left out until the name typed starts with one.

A debugger location (`bp set`, `bp toggle`, `bp switch`, `mem`, and `code`)
and `module map`'s module name complete to nothing yet. That is a new backlog
item, *Location completion*, added by CL4.

`help`'s description and the manual's panel section
([Ozzy Computer](../manual/4-Ozzy-Computer.md)) describe the keys.

## Design

### Names

- `CommandCompletion`: what a line may be completed with, `start` and `words`.
  Not to be confused with a command's `CommandArgs` (what its grammar parsed).
- `CompletionWords` and `GetCompletionWords`: a line's words as completion reads
  them.
- `CommandDef::complete`: a command's completer, beside its `run` handler.
- `CompletePath`: a path's completions from a `gb::FileSystem`.
- `PromptView::TakeListedWords`: the words a Tab listed, beside `TakeLine`.

### ozzy/ui: completion in the registry

```
struct CommandCompletion {
  int start = 0;                   // Where the word being completed starts.
  std::vector<std::string> words;  // What may replace it.
};

// The words of a line typed up to its cursor, split at spaces outside
// strings, in which "" is a quote. The last is the word being completed,
// starting at the quote of a string it leaves open.
struct CompletionWords {
  std::vector<std::string_view> words;
  int last_start = 0;
  bool last_open = false;
};
CompletionWords GetCompletionWords(std::string_view text);

struct CommandDef {
  ...
  // Given the arguments typed before the word, already split, and what is
  // typed of the word, returns the words that may go there, in order.
  absl::AnyInvocable<std::vector<std::string>(
      absl::Span<const std::string_view> args, std::string_view word)>
      complete;
};

class CommandRegistry {
  ...
  // The first word completes to the commands' names, a later one to its
  // command's completer's words, keeping those that begin with what is typed,
  // in any case, in their order.
  CommandCompletion Complete(std::string_view text);
  std::vector<std::string> GetNames() const;  // Sorted.
};
```

- The registry owns the command line's syntax, so it splits the line, once, by
  the lexer's rules for strings, and completers get the arguments already
  split. A completer decides from how many arguments there are and what they
  are, and never parses text itself. A location such as `["main.oza":12]` is
  one word.
- The registry filters by what is typed, so a completer that doesn't need the
  word returns every word that may go there.
- Cost: only on Tab, a scan of the line and the completer's work.

**Brittleness:** a completer must return words in the form they are typed (a
string with its quotes), as the registry and the prompt read quotes from them.
Its order is the order listed, so it sorts where its source doesn't.

### ozzy/app: the prompt

```
class PromptView final : public View {
 public:
  static constexpr int kMaxLineSize = 1000;
  static constexpr int kMaxHistorySize = 100;

  // Completes words from `commands`, which must outlive it.
  explicit PromptView(CommandRegistry* commands);

  std::optional<std::string> TakeLine();
  std::vector<std::string> TakeListedWords();
  ...
};
```

- It keeps the line, the cursor, the first column shown, the history, which
  line of it is shown, and the line being typed while Up shows another. The
  first column is kept in view of the cursor at each change, with
  `KeepInView` from `movement.h`, measured at the size last laid out, so the
  view scrolls only as far as the cursor needs. Layout clamps it again at the
  size it is given, so a resize needs nothing more.
- Tab calls `CommandRegistry::Complete` on the line up to the cursor. The prompt
  knows nothing of the syntax but what `GetCompletionWords` tells it (whether a
  word leaves a string open).
- The words a Tab lists are handed to the panel as the line entered is, through
  `TakeListedWords`, which the panel adds to its log, showing it.
- The panel's `CommandRegistry` is declared before its prompt, which uses it.
- Cost: each key is constant work on the line; nothing runs per frame.

**Brittleness:** the panel must take the listed words after each key, as it
takes the line. It does both in one place, `Panel::HandleKey`.

### ozzy/app: completers

- The panel's commands complete from what they already name: `view` and
  `focus` from the views each names (shared with the list they give with no
  name), and `area` and `layout` from a table each, which `layout` also runs
  from, as `area` does now.
- `DiskCommands` completes drives, and `insert`'s image with `CompletePath`.
  `DebugCommands` completes `bp`'s and `module`'s actions (kept beside their
  grammars), breakpoints' ids, and `module map`'s map with `CompletePath`.
- `CompletePath(gb::FileSystem*, word)`, in `path_completion.h`, lists the
  folder through `ListFolders` and `ListFiles`, which resolve a relative folder
  against the protocol's current folder. It lives in `ozzy/app`, as what it adds
  to `gb::FileSystem` is the command line's quoting and protocol forms.
- `OzzyHost::GetFileSystem` returns the file system the host opens images in,
  from its context.

### To confirm

- That `gb::FileSystem::ListFolders` and `ListFiles` of an empty or relative
  folder list the default protocol's current folder, for the local file
  protocol as for a folder protocol. CL4's tests check it on a folder protocol
  in memory; trying `insert a: "` with Tab in `ozzyterm` checks it on the
  host, which is left for the user.

## CLs

CL1 and CL2 don't depend on each other, so both open once the plan merges. Each
later CL opens once its dependencies merge.

### CL1 [ ] ozzy/app: The prompt edits its line as a shell does

Depends on: nothing.

- `PromptView`: the cursor, editing at it, Delete, the history (Up and Down),
  and showing the part of a wide line around the cursor.
- `help`'s description and the manual's panel section describe the keys.

**Verify**
- Standard checks (see CLAUDE.md).
- Unit tests: moving the cursor and typing and deleting at it, with nothing to
  change taken; history through Up and Down, back to the line being typed, its
  size, and lines kept once in a row; scrolling only as far as the cursor needs,
  and at other widths; the line's size at the cursor.
- Manual updated.

### CL2 [ ] ozzy/ui: The registry completes a line's last word

Depends on: nothing.

- `CommandCompletion`, `CompletionWords`, `GetCompletionWords`,
  `CommandDef::complete`, `CommandRegistry::Complete` and `GetNames`.
- Unused, so no visible change.

**Verify**
- Standard checks.
- Unit tests: splitting words at spaces and strings, `""` included, a location
  one word, and a string left open starting its own word; completing names; a
  completer given the arguments split, and its words kept in order, filtered
  ignoring case; a command without a completer, and no command.

### CL3 [ ] ozzy/app: Tab completes at the prompt

Depends on: CL1, CL2.

- `PromptView` takes the registry and completes on Tab, and `TakeListedWords`.
- `Panel` declares its registry before the prompt, adds listed words to the log
  and shows it, and completes `view`, `focus`, `area`, `layout`, and `help`
  (`layout` runs from its new table).
- `help`'s description and the manual's panel section describe Tab.

**Verify**
- Standard checks.
- Unit tests: the only word with its space, or none where a space follows or a
  string is left open; over a closing quote; the common start ignoring case;
  listing where it can't complete further; the line's size; Tab through the
  panel, and the listing in the log; each panel command's words.
- Manual updated.

### CL4 [ ] ozzy/app: Drives, paths, and the debugger's commands complete

Depends on: CL3.

- `CompletePath` in `path_completion.h`, and `OzzyHost::GetFileSystem`.
- `DiskCommands` completes `insert` and `eject`, and `DebugCommands` completes
  `bp` and `module`.
- The manual's panel section lists what each completes.
- Adds the backlog item *Location completion*: a debugger location's module
  name and labels, and `module map`'s module name.

**Verify**
- Standard checks.
- Unit tests: paths in the current folder and a typed one, folders then files
  sorted ignoring case, other protocols, dot names, backslashes, and nothing for
  what isn't a string; drives and an image after a drive (with or without its
  colon) and nothing after the image; `bp`'s actions, ids, and `core` and `all`
  after a location, a source line's included; `module`'s actions and its map
  after the name.
- By hand, in `ozzyterm` (left for the user): Tab in `insert a: "` lists the
  current folder, and completes into a folder and a file.
- Manual updated.
