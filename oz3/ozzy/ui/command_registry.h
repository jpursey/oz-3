// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_UI_COMMAND_REGISTRY_H_
#define OZ3_OZZY_UI_COMMAND_REGISTRY_H_

#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

#include "absl/functional/any_invocable.h"
#include "absl/status/statusor.h"
#include "absl/types/span.h"
#include "gb/parse/lexer.h"
#include "gb/parse/parse_result.h"
#include "gb/parse/parser_program.h"
#include "oz3/ozzy/ui/completer.h"

namespace oz3 {

class CommandRegistry;

//==============================================================================
// CommandArgs
//==============================================================================

// A command's arguments, as its handler gets them: what its grammar matched,
// by the names the grammar gave them (see CommandDef). Anything not given (an
// optional part of the grammar) reads as empty. It is valid only during the
// handler's call.
class CommandArgs final {
 public:
  // Arguments of which nothing was given.
  CommandArgs() = default;

  // The arguments `item` holds, which `lexer` read. Both must outlive them.
  CommandArgs(const gb::ParsedItem* item, const gb::Lexer* lexer)
      : item_(item), lexer_(lexer) {}

  // Returns the item named `name`, or null if it wasn't given.
  const gb::ParsedItem* GetItem(std::string_view name) const;

  // Returns the value of the token named `name` (see CommandDef), or empty if
  // it wasn't given.
  std::string_view GetString(std::string_view name) const;

  // Returns the integer named `name`, or 0 if it wasn't given.
  int64_t GetInt(std::string_view name) const;

  // Returns the text named `name` (a `Text`), as typed, or empty if it wasn't
  // given.
  std::string_view GetText(std::string_view name) const;

 private:
  const gb::ParsedItem* item_ = nullptr;
  const gb::Lexer* lexer_ = nullptr;
};

//==============================================================================
// CommandCompletion
//==============================================================================

// What a line's text before its cursor may be completed with (see
// CommandRegistry::Complete): where the text being replaced starts in it, and
// the words that may replace it.
struct CommandCompletion {
  int start = 0;
  std::vector<std::string> words;

  bool operator==(const CommandCompletion&) const = default;
};

// The words of a line typed up to its cursor, as completion reads them: split
// at spaces outside strings, in which "" is a quote. The last is the word
// being completed, which may be empty.
struct CompletionWords {
  std::vector<std::string_view> words;
  int last_start = 0;      // Where the last word starts in the line.
  bool last_open = false;  // Whether the last word leaves a string open.
};

// Returns the words of `text`, which they view.
CompletionWords GetCompletionWords(std::string_view text);

//==============================================================================
// CommandHotKey
//==============================================================================

// A key that runs a command: a typed key event (see keyboard.h), and the
// arguments it runs the command with, as they are typed after its name, or
// none if empty. One marked `always` runs even where the registry's owner
// gives other keys to something else, such as a panel's main view while the
// panel is closed.
struct CommandHotKey {
  uint16_t key = 0;
  std::string args;
  bool always = false;
};

//==============================================================================
// CommandDef
//==============================================================================

// A command: its name, its arguments' grammar, how it is described in help,
// its hot keys, and its handler.
//
// The name is a lower case identifier (a letter, then letters, digits, and
// underscores), which is typed in any case.
//
// The arguments are a sequence of rule items in gb_parse program text (see
// gb/parse/parser_program.h), matched after the name, such as
// `$drive=%ident [":"] $image=%string`. Alternatives are a group, in
// parentheses, as there is no `;`. The tokens are:
// - Identifiers (`%ident`): letters, digits, and underscores, not starting
//   with a digit, read in lower case.
// - Integers (`%int`): decimal and not negative, read with
//   CommandArgs::GetInt.
// - Strings (`%string`): in double quotes, read as written, with no escapes.
// - Symbols: each ASCII punctuation character but the backtick, backslash, and
//   quotes, alone (`":"`, `"["`).
//
// The rule `Text` (`$where=Text`) matches a run of tokens with nothing between
// them, whose text the handler reads as typed (see CommandArgs::GetText), to
// read by rules of its own, such as a location for the debugger, where `""` in
// a string is a `"`.
//
// The handler gets the command's parsed arguments (see CommandArgs), and
// returns what the command says, which may be empty, or an error.
//
// The hot keys each run the command with their arguments, which must parse,
// or with no arguments if they have none.
//
// The completion, if it has one, says what completes the argument being typed
// (see CommandRegistry::Complete), given `args`, the words of the arguments
// typed before it (see GetCompletionWords), and `word`, what is typed of it
// so far: the completer for its kind of word, which it decides from how many
// arguments there are and what they are, and the part of `word` to give it
// (see CompletionRequest). It lists no words itself.
struct CommandDef {
  std::string name;
  std::string args;         // Program text; empty for none.
  std::string usage;        // As written: "insert <drive> \"<image>\"".
  std::string summary;      // One line, for help.
  std::string description;  // More, for help on the command; may be empty.
  std::vector<CommandHotKey> hot_keys;
  absl::AnyInvocable<absl::StatusOr<std::string>(const CommandArgs& args)> run;
  absl::AnyInvocable<CompletionRequest(absl::Span<const std::string_view> args,
                                       std::string_view word)>
      complete;
};

// A CommandDef's completion that asks `completer` to complete the command's
// first argument, all of what is typed of it, and nothing after it. A command
// binds it to its completer: std::bind_front(&CompleteFirstArgument, &names).
CompletionRequest CompleteFirstArgument(const Completer* completer,
                                        absl::Span<const std::string_view> args,
                                        std::string_view word);

//==============================================================================
// CommandRegistration
//==============================================================================

// Keeps a command registered with a CommandRegistry until it is destroyed (or
// reset), so a command can't outlive what its handler refers to. Owners hold
// it for as long as the command should run.
//
// A command can't unregister itself while it runs: a handler that destroys or
// resets its own command's registration, even through another command it
// runs, fails a CHECK.
class CommandRegistration final {
 public:
  // Creates a handle with no command.
  CommandRegistration() = default;

  CommandRegistration(CommandRegistration&& other);
  CommandRegistration& operator=(CommandRegistration&& other);

  // Unregisters the command, if any.
  ~CommandRegistration();

  // Unregisters the command, if any, leaving the handle with none.
  void Reset();

  // Returns whether the handle has a command.
  explicit operator bool() const { return def_ != nullptr; }

 private:
  friend class CommandRegistry;

  CommandRegistration(CommandRegistry* registry, const CommandDef* def)
      : registry_(registry), def_(def) {}

  CommandRegistry* registry_ = nullptr;
  const CommandDef* def_ = nullptr;
};

//==============================================================================
// CommandRegistry
//==============================================================================

// The commands that can be run, by a line of text or by hot key. Every
// command's grammar is parsed as one gb_parse program.
//
// The registry must outlive every registration it returns, and a command can't
// be unregistered while it runs (see CommandRegistration).
class CommandRegistry final {
 public:
  //----------------------------------------------------------------------------
  // Construction / Destruction
  //----------------------------------------------------------------------------

  CommandRegistry() = default;
  CommandRegistry(const CommandRegistry&) = delete;
  CommandRegistry& operator=(const CommandRegistry&) = delete;
  ~CommandRegistry();

  //----------------------------------------------------------------------------
  // Commands
  //----------------------------------------------------------------------------

  // Registers `def`, which is unregistered when the returned handle is
  // destroyed. Its name, and each of its hot keys, must not be another
  // registered command's, and it must have a handler. Its arguments' grammar
  // must be valid, which is checked (by CHECK) when a command is next run.
  [[nodiscard]] CommandRegistration Register(std::unique_ptr<CommandDef> def);

  // Parses `line` with the grammar of the command its first word names, and
  // runs the command. Returns what the command said, or the command's error.
  // Returns an InvalidArgument error if the first word isn't a command's name
  // or the rest of the line doesn't parse, with where.
  absl::StatusOr<std::string> Run(std::string_view line);

  // Runs the command with `hot_key` (see keyboard.h), with the hot key's
  // arguments, and returns what it said or its error. Returns nullopt if no
  // command has it.
  std::optional<absl::StatusOr<std::string>> RunHotKey(uint16_t hot_key);

  // Returns whether a command has `hot_key` marked `always`.
  bool IsAlwaysHotKey(uint16_t hot_key) const;

  //----------------------------------------------------------------------------
  // Completion
  //----------------------------------------------------------------------------

  // Returns what `text`, a line typed up to its cursor, may be completed with:
  // the words that may replace its last word (see GetCompletionWords), or the
  // end of it. The first word completes to the commands' names, and a later
  // one with what its command's completion asks for (see CommandDef), or to
  // nothing if it has none. A completion's prefix must be the end of the word,
  // or this fails a CHECK.
  CommandCompletion Complete(std::string_view text);

  // Returns the completer of the commands' names, sorted, for commands that
  // take one (as help does).
  const Completer* GetNameCompleter() const { return &name_completer_; }

  //----------------------------------------------------------------------------
  // Help
  //----------------------------------------------------------------------------

  // Returns a line for each command, in the order registered: its usage, its
  // summary, and its hot keys, with the summaries aligned. A hot key with
  // arguments is named with the line it runs ("Ctrl+L: view log").
  std::string GetHelp() const;

  // Returns the command named `name` (in any case): its usage, summary,
  // description, and hot keys. Returns a NotFound error if there is no such
  // command.
  absl::StatusOr<std::string> GetHelp(std::string_view name) const;

 private:
  friend class CommandRegistration;

  // A registered command, and whether its handler is running.
  struct Command {
    std::unique_ptr<CommandDef> def;
    bool running = false;
  };

  Command* FindCommand(std::string_view name) const;
  std::vector<std::string> GetNames() const;  // Sorted.
  // Returns the command with `hot_key`, and sets `found` to the hot key, or
  // returns null if no command has it.
  Command* FindHotKey(uint16_t hot_key,
                      const CommandHotKey** found = nullptr) const;
  void Unregister(const CommandDef* def);
  std::shared_ptr<const gb::ParserProgram> GetProgram();

  // Runs `command`'s handler with `args`, noting that it runs.
  static absl::StatusOr<std::string> RunCommand(Command* command,
                                                const CommandArgs& args);

  // Each command is kept in its own allocation, so one that runs stays where
  // it is while its handler registers or unregisters others.
  std::vector<std::unique_ptr<Command>> commands_;

  // Reads the names from `commands_`, on each completion.
  WordCompleter name_completer_{[this] { return GetNames(); }};

  // Built from the commands when a command is next run after they change.
  std::shared_ptr<const gb::ParserProgram> program_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_UI_COMMAND_REGISTRY_H_
