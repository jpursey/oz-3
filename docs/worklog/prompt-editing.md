# Prompt editing

The panel's prompt only adds characters to the end of its line, takes the last
one off with Backspace, and clears it with Escape. This makes it edit as a
shell's does: a cursor that moves within the line, by character or by word,
typing and deleting at it, a history of the lines entered, and Tab completion
of the word before the cursor, of commands' names and of the fixed words their
arguments take. Completion is built so that a command says what kind of thing a
word is and what of it is typed, and a completer for that kind, shared by every
command that takes one, finds the words. Paths, debugger locations, and module
names are kinds left for a backlog item. Nothing an OZ-3 program sees changes:
this is the host's panel only.

## Behavior

The prompt, while it has focus:
- **Editing:** Left, Right, Home, and End move the cursor within the line (at
  most 1000 characters), and Ctrl+Left and Ctrl+Right move it to the start of
  the word before it and the end of the word after it, a word being letters,
  digits, and `_`, as in an editor. A typed character is inserted at the
  cursor, moving what follows it to the right (or added, at the end of the
  line), and Backspace and Delete take off the character before and after the
  cursor. Escape clears the line. Shift with any of these keys is the same key.
- **History:** Enter runs the line, as it does now, and keeps it. Up and Down go
  back and forth through the last 100 lines entered, a blank line left out and
  a line entered twice in a row kept once. Down past the last gives back the
  line that was being typed, as Up first left it.
- **A wide line** shows the part around the cursor, scrolling only as far as the
  cursor needs, as the code view keeps its selected line in view.
- **Tab** completes the word before the cursor: to the only word it may be,
  taking the place of its string's closing quote if one follows, and followed
  by a space unless it leaves a string open or a space follows already; or else
  as far as the words it may be agree, ignoring case. A Tab that can't complete
  further lists those words in the log, showing it.

What a word completes to:
- **The first word, and `help`'s:** a command's name.
- **`view` and `focus`:** the views each names, in the order they list them.
- **`area` and `layout`:** their names.
- **`insert` and `eject`:** a drive (`A:` and on).
- **`bp`:** its actions, then the breakpoints' ids and `all` after `clear`,
  `enable`, and `disable`, or `core` and `all` after `set`'s location.
- **`module`:** its actions.

Anything else completes to nothing yet: `insert`'s image and `module map`'s map
(paths), a debugger location (`bp set`, `bp toggle`, `bp switch`, `mem`, and
`code`), and `module map`'s module name. They are the backlog item *Path and
location completion*, which this plan adds.

`help`'s description and the manual's panel section
([Ozzy Computer](../manual/4-Ozzy-Computer.md)) describe the keys.

## Design

### Names

- `Completer`: a kind of completion, independent of any command: given what is
  typed of a word (its prefix), the words it may be.
- `WordCompleter`: the completer that picks between given words, fixed or read
  when asked, by their prefix.
- `CompletionRequest`: what a command asks for to complete a word: the
  completer, and the prefix it is given.
- `CommandCompletion`: what a line may be completed with, `start` and `words`.
  Not to be confused with a command's `CommandArgs` (what its grammar parsed).
- `CompletionWords` and `GetCompletionWords`: a line's words as completion reads
  them.
- `CommandDef::complete`: a command's completion, beside its `run` handler.
- `View::Reveal`: a view revealing itself in its set, as `ViewSet::Reveal` does.

### ozzy/ui: completers and the registry

```
// A kind of completion, which every command that takes that kind of word
// shares. Given what is typed of the word, returns the words that may replace
// it, each beginning with it (ignoring case), in the order they are listed.
class Completer {
 public:
  virtual ~Completer() = default;
  virtual std::vector<std::string> Complete(std::string_view prefix) const = 0;
};

// Completes to the given words that begin with the prefix, ignoring case, in
// their order. The words are fixed, or read from `get_words` on each Tab.
class WordCompleter final : public Completer {
 public:
  explicit WordCompleter(std::vector<std::string> words);
  explicit WordCompleter(
      absl::AnyInvocable<std::vector<std::string>() const> get_words);
  std::vector<std::string> Complete(std::string_view prefix) const override;
};

// What a command asks for to complete the word at the cursor.
struct CompletionRequest {
  const Completer* completer = nullptr;  // Nothing completes the word if null.
  std::string_view prefix;  // The end of the word, which the words replace.
};

struct CommandCompletion {
  int start = 0;                   // Where the text being replaced starts.
  std::vector<std::string> words;  // What may replace it.
};

// The words of a line typed up to its cursor, split at spaces outside
// strings, in which "" is a quote. The last is the word being completed.
struct CompletionWords {
  std::vector<std::string_view> words;
  int last_start = 0;
  bool last_open = false;  // The last word leaves a string open.
};
CompletionWords GetCompletionWords(std::string_view text);

struct CommandDef {
  ...
  // Given the arguments typed before the word, already split, and what is
  // typed of the word, says what completes it.
  absl::AnyInvocable<CompletionRequest(
      absl::Span<const std::string_view> args, std::string_view word)>
      complete;
};

class CommandRegistry {
  ...
  // The first word completes to the commands' names, a later one with what its
  // command's completion asks for.
  CommandCompletion Complete(std::string_view text);
  const Completer* GetNameCompleter() const;  // The commands' names, sorted.
};
```

- **The command says what kind, the completer finds the words.** A command's
  `complete` decides from how many arguments there are and what they are which
  completer the word needs, and what of the word it completes: the whole word,
  or its end where the word starts with something else (such as a drive's
  `A:` before an image's path, in the backlog item). It never lists words
  itself. A completer knows nothing of commands, so one completer serves every
  command that takes its kind of word: `view` and `focus` share the views'
  names, `insert` and `eject` the drives, and the first word and `help` the
  commands' names. The backlog item's completers (paths, locations, module
  names) are more `Completer`s, asked for the same way.
- **Completers live with what they read.** The registry keeps the commands'
  names; the panel the views' and the areas' and layouts' names; `DiskCommands`
  the drives; `DebugCommands` the breakpoints' ids and its commands' actions. A
  command reaches a completer it doesn't keep through whoever makes it, as it
  reaches anything else it uses. A `WordCompleter` with `get_words` reads its
  words on each Tab, so words that change (the breakpoints' ids) need nothing
  kept up to date.
- The registry owns the command line's syntax, so it splits the line, once, by
  the lexer's rules for strings, and completions get the arguments already
  split. A location such as `["main.oza":12]` is one word.
- The registry replaces from the start of the prefix, so the prefix is a view
  into the word that ends where the word does (checked).
- Cost: only on Tab, a scan of the line and the completer's work.

**Brittleness:** a completer must return words in the form they are typed (a
string with its quotes), as the prompt reads quotes from them, and each must
begin with the prefix, as the prompt completes as far as they agree. Its order
is the order listed, so it sorts where its source doesn't.

### ozzy/app: the prompt

```
class PromptView final : public View {
 public:
  static constexpr int kMaxLineSize = 1000;
  static constexpr int kMaxHistorySize = 100;

  // Completes words from `commands`, listing them in `log`, which must outlive
  // it.
  PromptView(CommandRegistry* commands, LogView* log);

  std::optional<std::string> TakeLine();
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
- The prompt lists the words a Tab may complete to in the log itself, and shows
  it with `View::Reveal`, which a view asks of its set: listing is the prompt's
  work, not the panel's.
- The panel's `CommandRegistry` and log are declared before its prompt, which
  uses them.
- Cost: each key is constant work on the line, or a scan of it for a word;
  nothing runs per frame.

**Brittleness:** the panel must take the listed words after each key, as it
takes the line. It does both in one place, `Panel::HandleKey`.

### ozzy/app: the commands' completions

- The panel keeps a `WordCompleter` for the views' names, read from the views
  each command names (shared with the list `view` and `focus` give with no
  name), and one each for `area`'s and `layout`'s names, from a table each,
  which `layout` also runs from, as `area` does now. `help` asks for the
  registry's names.
- `DiskCommands` keeps one for the drives, and `DebugCommands` one for each
  command's actions (kept beside their grammars) and one reading the
  breakpoints' ids.

## CLs

CL1 and CL2 don't depend on each other, so both open once the plan merges. Each
later CL opens once its dependencies merge.

### CL1 [x] ozzy/app: The prompt edits its line as a shell does

Depends on: nothing.

- `PromptView`: the cursor, moving it by word, inserting and deleting at it,
  the history (Up and Down), and showing the part of a wide line around the
  cursor.
- `help`'s description and the manual's panel section describe the keys.

**Verify**
- Standard checks (see CLAUDE.md).
- Unit tests: moving the cursor, by character and by word (across spaces and
  punctuation, and at either end), and inserting and deleting at it, with
  nothing to change taken; history through Up and Down, back to the line being
  typed, its size, and lines kept once in a row; scrolling only as far as the
  cursor needs, and at other widths; the line's size at the cursor.
- Manual updated.

### CL2 [x] ozzy/ui: Completers, and the registry completes a line's last word

Depends on: nothing.

- `Completer`, `WordCompleter`, `CompletionRequest`, `CommandCompletion`,
  `CompletionWords`, `GetCompletionWords`, `CommandDef::complete`,
  `CommandRegistry::Complete` and `GetNameCompleter`.
- Unused, so no visible change.

**Verify**
- Standard checks.
- Unit tests: a `WordCompleter`'s words, fixed and read, kept in order and
  filtered ignoring case; splitting words at spaces and strings, `""` included,
  a location one word, and a string left open; completing names; a command's
  completion given the arguments split, and a prefix that is the end of the
  word replacing only that; a command without a completion, a request without
  a completer, and no command.

### CL3 [x] ozzy/app: Tab completes at the prompt

Depends on: CL1, CL2.

- `View::Reveal` in `ozzy/ui`, and `PromptView` takes the registry and the log,
  completes on Tab, and lists words in the log, showing it.
- `Panel` declares its registry before the prompt, and completes `view`,
  `focus`, `area`, `layout`, and `help` (`layout` runs from its new table).
- `help`'s description and the manual's panel section describe Tab.

**Verify**
- Standard checks.
- Unit tests: the only word with its space, or none where a space follows or a
  string is left open; over a closing quote; the common start ignoring case;
  listing where it can't complete further; the line's size; Tab through the
  panel, and the listing in the log; each panel command's words.
- Manual updated.

### CL4 [x] ozzy/app: Drives and the debugger's commands complete

Depends on: CL3.

- `DiskCommands` completes `insert`'s and `eject`'s drive, and `DebugCommands`
  completes `bp` and `module`.
- The manual's panel section lists what each completes.

**Verify**
- Standard checks.
- Unit tests: drives for both commands, and nothing after `insert`'s drive;
  `bp`'s actions, ids (read as they change), and `core` and `all` after a
  location, a source line's included; `module`'s actions.
- Manual updated.
- By hand, in `ozzyterm` (left for the user): editing and Tab at the prompt.
