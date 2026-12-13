# Prompt editing

The panel's prompt used to only add characters to the end of its line, take the
last one off with Backspace, and clear it with Escape. Now it edits as a
shell's does: a cursor that moves within the line, by character or by word,
typing and deleting at it, a history of the lines entered, and Tab completion
of the word before the cursor, of commands' names and of the fixed words their
arguments take.

Completion is built so that a command says what kind of thing a word is and
what of it is typed, and a completer for that kind, shared by every command
that takes one, finds the words. Paths, debugger locations, and module names
are kinds still to add, in the backlog item *Path and location completion*.
Nothing an OZ-3 program sees changed: this is the host's panel only.

The manual is the specification of what the prompt does (see Behavior). This
summary covers how it is built, and the decisions behind it. It was built in
four CLs after the plan (jpursey/oz-3 #196, #199, #200, #201, and #203).

## Behavior

The manual's panel section ([Ozzy Computer](../manual/4-Ozzy-Computer.md)), and
`help`'s description, say what the prompt's keys do and what each command
completes. In short:
- **Editing:** Left, Right, Home, and End move the cursor, and Ctrl+Left and
  Ctrl+Right move it by word (letters, digits, and `_`). A typed character is
  inserted at the cursor, Backspace and Delete take off the character before
  and after it, and Escape clears the line, of at most 1000 characters. Shift
  with any of these keys is the same key.
- **History:** Up and Down go through the last 100 lines entered, blank lines
  left out and a line entered twice in a row kept once, and Down past the last
  gives back the line that was being typed.
- **A wide line** shows the part around the cursor, scrolling only as far as the
  cursor needs.
- **Tab** completes the word before the cursor: to the only word it may be,
  taking the place of its string's closing quote if one follows, then a space
  unless it leaves a string open (where a space follows already, the cursor
  goes past it); or else as far as the words it may be agree, ignoring case. A
  Tab that can't complete further, or would make the line too long, lists those
  words in the log, showing it.
- **What completes:** the first word and `help` to a command's name, `view` and
  `focus` to the views each names, `area` and `layout` to their names, `insert`
  and `eject` to a drive, `bp` to its action, then a breakpoint's id or `all`
  after `clear`, `enable`, and `disable`, or `core` or `all` after `set`'s
  location, and `module` to its action.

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
- `CommandDef::complete`: a command's completion, beside its `run` handler, and
  `CompleteFirstArgument`, the completion of a command that completes only its
  first argument.
- `View::Reveal`: a view revealing itself in its set, as `ViewSet::Reveal` does.

### Completers and the registry (ozzy/ui)

`completer.h` holds `Completer`, `WordCompleter`, and `CompletionRequest`, and
`command_registry.h` the rest:

```
class Completer {
 public:
  virtual ~Completer() = default;
  // The words that may replace `prefix`, each beginning with it (ignoring
  // case), in the form they are typed, in the order they are listed.
  virtual std::vector<std::string> Complete(std::string_view prefix) const = 0;
};

class WordCompleter final : public Completer {
 public:
  explicit WordCompleter(std::vector<std::string> words);
  explicit WordCompleter(
      absl::AnyInvocable<std::vector<std::string>() const> get_words);
  ...
};

struct CompletionRequest {
  const Completer* completer = nullptr;  // Nothing completes the word if null.
  std::string_view prefix;  // The end of the word, which the words replace.
};

struct CommandDef {
  ...
  absl::AnyInvocable<CompletionRequest(
      absl::Span<const std::string_view> args, std::string_view word)>
      complete;
};

CompletionRequest CompleteFirstArgument(const Completer* completer,
                                        absl::Span<const std::string_view> args,
                                        std::string_view word);

class CommandRegistry {
  ...
  CommandCompletion Complete(std::string_view text);
  const Completer* GetNameCompleter() const;  // The commands' names, sorted.
};
```

- **The command says what kind, the completer finds the words.** A command's
  `complete` decides, from how many arguments there are and what they are,
  which completer the word needs, and what of the word it completes: the whole
  word, or its end, where the word starts with something else (as an image's
  path will after a drive's `A:`). It never lists words itself. A completer
  knows nothing of commands, so one serves every command that takes its kind
  of word: `view` and `focus` share the views' names, `insert` and `eject` the
  drives, and the first word and `help` the commands' names.
- **Completers live with what they read.** The registry keeps the commands'
  names, the panel the views', areas', and layouts' names, `DiskCommands` the
  drives, and `DebugCommands` its commands' actions and the breakpoints' ids. A
  `WordCompleter` with `get_words` reads its words on each Tab, so words that
  change (the views, the breakpoints' ids) need nothing kept up to date. Each
  owner declares its completers before the registrations of the commands that
  point at them, so the commands go first.
- **The registry owns the line's syntax.** `GetCompletionWords` splits the line,
  once, at spaces outside strings, by the lexer's rules for strings (a comment
  at the lexer's config points to it), so a location such as
  `"A"["main.oza":12]` is one word, and says whether the last word leaves a
  string open. Completions get the arguments already split.
- `Complete` gives the first word to the name completer, and a later one to its
  command's completion, matching the command's name in any case. It replaces
  from the start of the prefix, so the prefix must be a view into the word that
  ends where the word does, which it checks.
- Cost: only on Tab, a scan of the line and the completer's work.

**Brittleness:** a completer must return words in the form they are typed (a
string with its quotes), as the prompt reads quotes from them, and each must
begin with the prefix, as the prompt completes as far as they agree. Its order
is the order listed, so it sorts where its source doesn't.

### The prompt (ozzy/app)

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
  line of it is shown, and the line being typed while Up shows another (an
  earlier line changed after Up goes back to how it was entered when Up or Down
  moves off it). The first column is kept in view of the cursor at each change,
  with `KeepInView` from `movement.h`, measured at the size last laid out, so
  the view scrolls only as far as the cursor needs. Layout clamps it again at
  the size it is given, so a resize needs nothing more.
- Tab asks `CommandRegistry::Complete` about the line up to the cursor, and
  replaces what is typed of the word. The prompt knows nothing of the syntax
  but what `GetCompletionWords` tells it: whether the only word leaves a string
  open, worked out from the line before the word and the word, as a completer
  may complete only the word's end. The common start of several words is found
  ignoring case, as the first word has it.
- Listing is the prompt's work: it adds the words to the log and shows it, with
  `View::Reveal`. The panel's `CommandRegistry` and log are declared before its
  prompt, which uses them.
- The panel still takes the line entered (`TakeLine`) and runs it, as running a
  line shows its error in the panel's error view. The backlog item *Views log
  and show errors* moves it into the prompt.
- Cost: each key is constant work on the line, or a scan of it for a word;
  nothing runs per frame.

### The commands' completions (ozzy/app)

- The panel keeps a `WordCompleter` for the views that `view` names and one for
  those that `focus` names, read from the view set on each Tab, and one each
  for `area`'s and `layout`'s names, from the tables `kAreaNames` and
  `kLayoutNames`, which the commands also run from and build their errors
  from. `help` asks for the registry's names.
- `DiskCommands` keeps one for the drives the host has, which never change.
- `DebugCommands` keeps one for each command's actions and one for the words
  after `set`'s location, built from constants beside the grammars `kBpArgs`
  and `kModuleArgs`, and one reading the breakpoints' ids. `CompleteBp` picks
  between them from the arguments before the word.
- `view`, `focus`, `area`, `layout`, `help`, `insert`, `eject`, and `module`
  complete only their first argument, with `CompleteFirstArgument`.

## Building blocks

What later work can build on:
- **`Completer`**, for any new kind of word: a command asks for it with a
  `CompletionRequest`, and every command that takes the kind shares it. The
  paths, locations, and module names of the backlog item are more of them.
- **`WordCompleter`**, for any fixed set of words, or words read when asked.
- **`CompleteFirstArgument`**, for any command that completes only its first
  argument.
- **`GetCompletionWords`**, for anything that reads a command line's words as
  the registry does.
- **`View::Reveal`**, for any view that shows itself, or another it holds.

## Testing

No mocks: each test runs the real registry and views.
- **ozzy/ui:** `completer_test.cc` covers `WordCompleter`'s prefixes, case,
  words read on each completion, and strings with their quotes.
  `command_registry_test.cc` covers `GetCompletionWords` (spaces, strings, and
  an open string), `Complete` for names and a command's completion,
  `CompleteFirstArgument`, a command with no completion or none for the word,
  and the death of a prefix that isn't the end of the word. `view_set_test.cc`
  covers `View::Reveal`.
- **ozzy/app:** `prompt_view_test.cc` covers moving the cursor by character and
  by word, inserting and deleting at it, the history, scrolling a wide line,
  the line's size, and Tab: the only word with its space or none, over a
  closing quote, a word completed in part, the common start, listing in the
  log, and a completion too long for the line. `panel_test.cc` covers Tab at
  the panel's prompt, listing in the log and showing it, and the panel's
  commands' completions. `disk_commands_test.cc` and `debug_commands_test.cc`
  cover the drives, `bp`'s actions, ids as they change, and the words after a
  location, a source line's included, and `module`'s actions.
- **ozzy/term:** `terminal_frontend_test.cc` draws the prompt as before.
- **By hand,** in `ozzyterm`: editing and Tab at the prompt.
