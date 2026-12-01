// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_COMMAND_REGISTRY_H_
#define OZ3_OZZY_APP_COMMAND_REGISTRY_H_

#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

#include "absl/functional/any_invocable.h"
#include "absl/status/statusor.h"
#include "gb/parse/parse_result.h"
#include "gb/parse/parser_program.h"

namespace oz3 {

class CommandRegistry;

//==============================================================================
// CommandArgs
//==============================================================================

// What a command's handler gets: the values its arguments' grammar named.
class CommandArgs final {
 public:
  // Creates arguments with no values, as a hot key runs a command with.
  CommandArgs() = default;

  CommandArgs(const CommandArgs&) = delete;
  CommandArgs& operator=(const CommandArgs&) = delete;
  ~CommandArgs() = default;

  // Returns the text of the identifier or string named `name`, or empty if it
  // wasn't given (an optional part of the grammar, or a hot key). An
  // identifier is in lower case, and a string is as written between its
  // quotes, with no escapes.
  std::string_view GetText(std::string_view name) const;

 private:
  friend class CommandRegistry;

  // Creates arguments from `item`, the command's parsed line, which must
  // outlive this.
  explicit CommandArgs(const gb::ParsedItem* item) : item_(item) {}

  const gb::ParsedItem* const item_ = nullptr;
};

//==============================================================================
// CommandDef
//==============================================================================

// A command: its name, its arguments' grammar, how it is described in help,
// its hot keys, and its handler.
//
// The name is a lower case identifier (letters, then letters, digits, and
// underscores), which is typed in any case.
//
// The arguments are a sequence of rule items in gb_parse program text (see
// gb/parse/parser_program.h), matched after the name, such as
// `$drive=%ident [":"] $image=%string`. Alternatives are a group, in
// parentheses, as there is no `;`. Identifiers are read in lower case, and
// strings in double quotes are read as written, with no escapes. The only
// symbol is ":". Names the grammar gives are read with CommandArgs::GetText.
//
// The hot keys are typed key events (see keyboard.h), which run the command
// with no arguments.
//
// The handler returns what the command says, which may be empty, or an error.
struct CommandDef {
  std::string name;
  std::string args;         // Program text; empty for none.
  std::string usage;        // As written: "insert <drive> \"<image>\"".
  std::string summary;      // One line, for help.
  std::string description;  // More, for help on the command; may be empty.
  std::vector<uint16_t> hot_keys;
  absl::AnyInvocable<absl::StatusOr<std::string>(const CommandArgs& args)> run;
};

//==============================================================================
// CommandRegistration
//==============================================================================

// Keeps a command registered with a CommandRegistry until it is destroyed (or
// reset), so a command can't outlive what its handler refers to. Owners hold
// it for as long as the command should run.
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
// The registry must outlive every registration it returns, and a handler must
// not destroy its own command's registration.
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
  // must be valid, which is only checked when the commands are next run.
  [[nodiscard]] CommandRegistration Register(std::unique_ptr<CommandDef> def);

  // Parses `line` with the grammar of the command its first word names, and
  // runs the command. Returns what the command said, or the command's error.
  // Returns an InvalidArgument error if the first word isn't a command's name
  // or the rest of the line doesn't parse, with where.
  absl::StatusOr<std::string> Run(std::string_view line);

  // Runs the command with `hot_key` (see keyboard.h), with no arguments, and
  // returns what it said or its error. Returns nullopt if no command has it.
  std::optional<absl::StatusOr<std::string>> RunHotKey(uint16_t hot_key);

  //----------------------------------------------------------------------------
  // Help
  //----------------------------------------------------------------------------

  // Returns a line for each command, in the order registered: its usage, its
  // summary, and its hot keys, with the summaries aligned.
  std::string GetHelp() const;

  // Returns the command named `name` (in any case): its usage, summary,
  // description, and hot keys. Returns a NotFound error if there is no such
  // command.
  absl::StatusOr<std::string> GetHelp(std::string_view name) const;

 private:
  friend class CommandRegistration;

  CommandDef* FindCommand(std::string_view name) const;
  CommandDef* FindHotKey(uint16_t hot_key) const;
  void Unregister(const CommandDef* def);
  std::shared_ptr<const gb::ParserProgram> GetProgram();

  std::vector<std::unique_ptr<CommandDef>> commands_;

  // Built from the commands when they are next run after they change.
  std::shared_ptr<const gb::ParserProgram> program_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_COMMAND_REGISTRY_H_
