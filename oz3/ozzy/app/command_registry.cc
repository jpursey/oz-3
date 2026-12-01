// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/command_registry.h"

#include <algorithm>
#include <utility>

#include "absl/algorithm/container.h"
#include "absl/base/no_destructor.h"
#include "absl/log/check.h"
#include "absl/status/status.h"
#include "absl/strings/ascii.h"
#include "absl/strings/str_cat.h"
#include "absl/strings/str_format.h"
#include "absl/strings/str_join.h"
#include "gb/parse/lexer.h"
#include "gb/parse/lexer_config.h"
#include "gb/parse/lexer_program.h"
#include "gb/parse/parser.h"
#include "gb/parse/token.h"
#include "oz3/devices/keyboard/keyboard.h"

namespace oz3 {

namespace {

//==============================================================================
// Grammar
//==============================================================================

constexpr gb::Symbol kSymbols[] = {':'};

constexpr gb::LexerConfig kLexerConfig = {
    .flags = {gb::LexerFlag::kIdentForceLower,
              gb::LexerFlag::kIdentNonLeadDigit,
              gb::LexerFlag::kIdentNonLeadUnderscore,
              gb::LexerFlag::kDoubleQuoteString},
    .symbols = kSymbols,
};

// Ends every command's rule, after its arguments.
constexpr std::string_view kEndItem =
    R"(%end:"Unexpected text after the command")";

std::shared_ptr<const gb::LexerProgram> CreateLexerProgram() {
  std::string error_message;
  std::shared_ptr<const gb::LexerProgram> program =
      gb::LexerProgram::Create(kLexerConfig, &error_message);
  CHECK(program != nullptr) << error_message;
  return program;
}

std::shared_ptr<const gb::LexerProgram> GetLexerProgram() {
  static const absl::NoDestructor<std::shared_ptr<const gb::LexerProgram>>
      s_program(CreateLexerProgram());
  return *s_program;
}

// Returns the name of the rule that matches the command named `name`, from its
// name to the end of the line.
std::string GetCommandRule(std::string_view name) {
  return absl::StrCat("command_", name);
}

// Returns whether `name` is a lower case identifier, which the lexer reads the
// same in any case.
bool IsCommandName(std::string_view name) {
  if (name.empty() || !absl::ascii_islower(name[0])) {
    return false;
  }
  return std::all_of(name.begin(), name.end(), [](char ch) {
    return absl::ascii_islower(ch) || absl::ascii_isdigit(ch) || ch == '_';
  });
}

std::string UnknownCommandMessage(std::string_view name) {
  return absl::StrFormat(
      "Unknown command \"%s\". Type help to list the commands.", name);
}

//==============================================================================
// Hot keys
//==============================================================================

struct KeyName {
  uint16_t key;
  std::string_view name;
};

constexpr KeyName kKeyNames[] = {
    {kKeyBackspace, "Backspace"},
    {kKeyTab, "Tab"},
    {kKeyEnter, "Enter"},
    {kKeyEscape, "Escape"},
    {' ', "Space"},
    {kKeyDelete, "Delete"},
    {kKeyUp, "Up"},
    {kKeyDown, "Down"},
    {kKeyLeft, "Left"},
    {kKeyRight, "Right"},
    {kKeyHome, "Home"},
    {kKeyEnd, "End"},
    {kKeyPageUp, "PageUp"},
    {kKeyPageDown, "PageDown"},
    {kKeyInsert, "Insert"},
};

// Returns the name of the typed key event `key`, such as "Ctrl+L" or "F1".
std::string GetKeyName(uint16_t key) {
  std::string name;
  if ((key & kKeyCtrl) != 0) {
    name = "Ctrl+";
  }
  if ((key & kKeyAlt) != 0) {
    absl::StrAppend(&name, "Alt+");
  }
  if ((key & kKeyShift) != 0) {
    absl::StrAppend(&name, "Shift+");
  }
  const int code = key & 0xFF;

  // Ctrl with A to Z is the control codes, which include Backspace, Tab, and
  // Enter, so with Ctrl they are named as the letters.
  if ((key & kKeyCtrl) != 0 && code >= 1 && code <= 'Z' - 'A' + 1) {
    name.push_back(static_cast<char>('A' + code - 1));
    return name;
  }
  if (code >= kKeyF1 && code <= kKeyF12) {
    absl::StrAppend(&name, "F", code - kKeyF1 + 1);
    return name;
  }
  for (const KeyName& key_name : kKeyNames) {
    if (key_name.key == code) {
      absl::StrAppend(&name, key_name.name);
      return name;
    }
  }
  if (code > ' ' && code < kKeyDelete) {
    name.push_back(static_cast<char>(code));
    return name;
  }
  absl::StrAppend(&name, absl::Hex(code, absl::kZeroPad2), "h");
  return name;
}

std::string GetHotKeyNames(const CommandDef& def) {
  return absl::StrJoin(def.hot_keys, ", ", [](std::string* out, uint16_t key) {
    absl::StrAppend(out, GetKeyName(key));
  });
}

}  // namespace

//==============================================================================
// CommandArgs
//==============================================================================

std::string_view CommandArgs::GetText(std::string_view name) const {
  if (item_ == nullptr) {
    return {};
  }
  return item_->GetString(name);
}

//==============================================================================
// CommandRegistration
//==============================================================================

CommandRegistration::CommandRegistration(CommandRegistration&& other)
    : registry_(std::exchange(other.registry_, nullptr)),
      def_(std::exchange(other.def_, nullptr)) {}

CommandRegistration& CommandRegistration::operator=(
    CommandRegistration&& other) {
  if (this != &other) {
    Reset();
    registry_ = std::exchange(other.registry_, nullptr);
    def_ = std::exchange(other.def_, nullptr);
  }
  return *this;
}

CommandRegistration::~CommandRegistration() { Reset(); }

void CommandRegistration::Reset() {
  if (def_ == nullptr) {
    return;
  }
  registry_->Unregister(def_);
  registry_ = nullptr;
  def_ = nullptr;
}

//==============================================================================
// CommandRegistry
//==============================================================================

CommandRegistry::~CommandRegistry() {
  CHECK(commands_.empty())
      << "Command \"" << commands_.front()->name
      << "\" is still registered as its registry is destroyed";
}

CommandRegistration CommandRegistry::Register(std::unique_ptr<CommandDef> def) {
  CHECK(def != nullptr);
  CHECK(IsCommandName(def->name))
      << "Command name \"" << def->name << "\" isn't a lower case identifier";
  CHECK(FindCommand(def->name) == nullptr)
      << "Command \"" << def->name << "\" is already registered";
  CHECK(def->run != nullptr)
      << "Command \"" << def->name << "\" has no handler";
  for (uint16_t key : def->hot_keys) {
    for (const auto& command : commands_) {
      CHECK(!absl::c_linear_search(command->hot_keys, key))
          << "Hot key " << GetKeyName(key) << " of command \"" << def->name
          << "\" is command \"" << command->name << "\"'s";
    }
  }
  const CommandDef* registered = def.get();
  commands_.push_back(std::move(def));
  program_.reset();
  return CommandRegistration(this, registered);
}

void CommandRegistry::Unregister(const CommandDef* def) {
  auto it = std::find_if(commands_.begin(), commands_.end(),
                         [def](const std::unique_ptr<CommandDef>& command) {
                           return command.get() == def;
                         });
  CHECK(it != commands_.end());
  commands_.erase(it);
  program_.reset();
}

CommandDef* CommandRegistry::FindCommand(std::string_view name) const {
  for (const auto& command : commands_) {
    if (command->name == name) {
      return command.get();
    }
  }
  return nullptr;
}

std::shared_ptr<const gb::ParserProgram> CommandRegistry::GetProgram() {
  if (program_ != nullptr) {
    return program_;
  }
  std::string text;
  for (const auto& command : commands_) {
    absl::StrAppend(&text, GetCommandRule(command->name), " { \"",
                    command->name, "\" ", command->args, " ", kEndItem,
                    "; }\n");
  }
  std::string error_message;
  program_ = gb::ParserProgram::Create(GetLexerProgram(), text, &error_message);
  CHECK(program_ != nullptr)
      << "Invalid command grammar: " << error_message << "\n"
      << text;
  return program_;
}

absl::StatusOr<std::string> CommandRegistry::Run(std::string_view line) {
  std::shared_ptr<gb::Lexer> lexer = gb::Lexer::Create(GetLexerProgram());
  const gb::LexerContentId content = lexer->AddContent(std::string(line));
  if (content == gb::kNoLexerContent) {
    return absl::InvalidArgumentError("The line is too long.");
  }
  const gb::Token first = lexer->NextToken(content, /*advance=*/false);
  if (first.IsEnd()) {
    return absl::InvalidArgumentError("Type help to list the commands.");
  }
  CommandDef* def = first.IsIdent() ? FindCommand(first.GetString()) : nullptr;
  if (def == nullptr) {
    return absl::InvalidArgumentError(
        UnknownCommandMessage(lexer->GetTokenText(first)));
  }
  std::unique_ptr<gb::Parser> parser = gb::Parser::Create(lexer, GetProgram());
  gb::ParseResult result = parser->Parse(content, GetCommandRule(def->name));
  if (!result.IsOk()) {
    const gb::ParseError& error = result.GetError();
    return absl::InvalidArgumentError(absl::StrCat(
        error.GetMessage(), " (column ", error.GetLocation().column + 1, ")"));
  }
  return def->run(CommandArgs(result.GetItem()));
}

std::optional<absl::StatusOr<std::string>> CommandRegistry::RunHotKey(
    uint16_t hot_key) {
  for (const auto& command : commands_) {
    if (absl::c_linear_search(command->hot_keys, hot_key)) {
      return command->run(CommandArgs());
    }
  }
  return std::nullopt;
}

std::string CommandRegistry::GetHelp() const {
  int usage_width = 0;
  for (const auto& command : commands_) {
    usage_width =
        std::max(usage_width, static_cast<int>(command->usage.size()));
  }
  std::vector<std::string> lines;
  lines.reserve(commands_.size());
  for (const auto& command : commands_) {
    std::string line = absl::StrFormat("%-*s  %s", usage_width, command->usage,
                                       command->summary);
    if (!command->hot_keys.empty()) {
      absl::StrAppend(&line, " (", GetHotKeyNames(*command), ")");
    }
    lines.push_back(std::move(line));
  }
  return absl::StrJoin(lines, "\n");
}

absl::StatusOr<std::string> CommandRegistry::GetHelp(
    std::string_view name) const {
  const CommandDef* def = FindCommand(absl::AsciiStrToLower(name));
  if (def == nullptr) {
    return absl::NotFoundError(UnknownCommandMessage(name));
  }
  std::string help = absl::StrCat(def->usage, "\n", def->summary);
  if (!def->description.empty()) {
    absl::StrAppend(&help, "\n", def->description);
  }
  if (!def->hot_keys.empty()) {
    absl::StrAppend(&help, "\nHot keys: ", GetHotKeyNames(*def));
  }
  return help;
}

}  // namespace oz3
