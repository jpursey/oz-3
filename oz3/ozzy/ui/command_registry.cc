// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/ui/command_registry.h"

#include <algorithm>
#include <memory>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/algorithm/container.h"
#include "absl/base/no_destructor.h"
#include "absl/log/check.h"
#include "absl/status/status.h"
#include "absl/strings/ascii.h"
#include "absl/strings/str_cat.h"
#include "absl/strings/str_format.h"
#include "absl/strings/str_join.h"
#include "absl/types/span.h"
#include "gb/parse/lexer.h"
#include "gb/parse/lexer_config.h"
#include "gb/parse/lexer_program.h"
#include "gb/parse/parser.h"
#include "gb/parse/token.h"
#include "oz3/ozzy/ui/keys.h"

namespace oz3 {

namespace {

//==============================================================================
// Grammar
//==============================================================================

// A word that starts with a digit and has letters, such as 1A0, which isn't a
// decimal integer or an identifier, so only a Text holds it (a location's
// hexadecimal numbers). The lexer takes a decimal integer ahead of it, as user
// tokens lose a tie, so it never appears in a command's grammar.
constexpr gb::TokenType kTokenDigitWord = gb::kTokenUser + 0;

constexpr gb::LexerConfig::UserToken kUserTokens[] = {
    {.name = "number", .type = kTokenDigitWord, .regex = "([0-9][0-9A-Za-z]*)"},
};

// GetCompletionWords reads strings by these rules too, by hand, as it reads a
// string left open, which the lexer doesn't.
constexpr gb::LexerConfig kLexerConfig = {
    .flags = {gb::LexerFlag::kInt64, gb::LexerFlag::kDecimalIntegers,
              gb::LexerFlag::kIdentForceLower,
              gb::LexerFlag::kIdentNonLeadDigit,
              gb::LexerFlag::kIdentUnderscore,
              gb::LexerFlag::kDoubleQuoteString,
              gb::LexerFlag::kQuoteQuoteEscape},
    .symbols = gb::kCharSymbols,
    .user_tokens = kUserTokens,
};

// Starts the program with the rules any command may use. Text is its first
// token, and the rest that touch it (see CommandArgs::GetText).
constexpr std::string_view kProgramStart = R"(
  Text { $first=!%end $rest=^!%end*; }
)";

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

// Returns whether `name` is a lower case identifier that starts with a letter,
// which the lexer reads the same in any case.
bool IsCommandName(std::string_view name) {
  if (name.empty() || !absl::ascii_islower(name[0])) {
    return false;
  }
  std::unique_ptr<gb::Lexer> lexer = gb::Lexer::Create(GetLexerProgram());
  const gb::LexerContentId content = lexer->AddContent(std::string(name));
  if (content == gb::kNoLexerContent) {
    return false;
  }
  const gb::Token token = lexer->NextToken(content);
  return token.IsIdent(name) && lexer->GetTokenText(token) == name &&
         lexer->NextToken(content).IsEnd();
}

std::string UnknownCommandMessage(std::string_view name) {
  return absl::StrFormat(
      "Unknown command \"%s\". Type help to list the commands.", name);
}

std::string GetHotKeyNames(const CommandDef& def) {
  return absl::StrJoin(def.hot_keys, ", ",
                       [&def](std::string* out, const CommandHotKey& key) {
                         absl::StrAppend(out, GetKeyName(key.key));
                         if (!key.args.empty()) {
                           absl::StrAppend(out, ": ", def.name, " ", key.args);
                         }
                       });
}

}  // namespace

//==============================================================================
// CommandArgs
//==============================================================================

const gb::ParsedItem* CommandArgs::GetItem(std::string_view name) const {
  if (item_ == nullptr) {
    return nullptr;
  }
  return item_->GetItem(name);
}

std::string_view CommandArgs::GetString(std::string_view name) const {
  if (item_ == nullptr) {
    return {};
  }
  return item_->GetString(name);
}

int64_t CommandArgs::GetInt(std::string_view name) const {
  if (item_ == nullptr) {
    return 0;
  }
  return item_->GetInt(name);
}

std::string_view CommandArgs::GetText(std::string_view name) const {
  const gb::ParsedItem* text = GetItem(name);
  if (text == nullptr) {
    return {};
  }
  const gb::Token first = text->GetToken("first");
  const absl::Span<const gb::ParsedItem> rest = text->GetItems("rest");
  gb::Token last = first;
  if (!rest.empty()) {
    last = rest.back().GetToken();
  }
  return lexer_->GetTokenRangeText(first, last);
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
      << "Command \"" << commands_.front()->def->name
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
  for (const CommandHotKey& hot_key : def->hot_keys) {
    const uint16_t key = hot_key.key;
    CHECK(absl::c_count_if(def->hot_keys,
                           [key](const CommandHotKey& other) {
                             return other.key == key;
                           }) == 1)
        << "Hot key " << GetKeyName(key) << " of command \"" << def->name
        << "\" is listed more than once";
    const Command* other = FindHotKey(key);
    CHECK(other == nullptr)
        << "Hot key " << GetKeyName(key) << " of command \"" << def->name
        << "\" is command \"" << other->def->name << "\"'s";
  }
  const CommandDef* registered = def.get();
  commands_.push_back(
      std::make_unique<Command>(Command{.def = std::move(def)}));
  program_.reset();
  return CommandRegistration(this, registered);
}

void CommandRegistry::Unregister(const CommandDef* def) {
  auto it = std::find_if(commands_.begin(), commands_.end(),
                         [def](const std::unique_ptr<Command>& command) {
                           return command->def.get() == def;
                         });
  CHECK(it != commands_.end());
  CHECK(!(*it)->running) << "A command can't unregister itself while it runs";
  commands_.erase(it);
  program_.reset();
}

CommandRegistry::Command* CommandRegistry::FindCommand(
    std::string_view name) const {
  for (const auto& command : commands_) {
    if (command->def->name == name) {
      return command.get();
    }
  }
  return nullptr;
}

CommandRegistry::Command* CommandRegistry::FindHotKey(
    uint16_t hot_key, const CommandHotKey** found) const {
  for (const auto& command : commands_) {
    for (const CommandHotKey& key : command->def->hot_keys) {
      if (key.key != hot_key) {
        continue;
      }
      if (found != nullptr) {
        *found = &key;
      }
      return command.get();
    }
  }
  return nullptr;
}

std::shared_ptr<const gb::ParserProgram> CommandRegistry::GetProgram() {
  if (program_ != nullptr) {
    return program_;
  }
  std::string text(kProgramStart);
  for (const auto& command : commands_) {
    const CommandDef& def = *command->def;
    absl::StrAppend(&text, GetCommandRule(def.name), " { \"", def.name, "\" ",
                    def.args, " ", kEndItem, "; }\n");
  }
  std::string error_message;
  program_ = gb::ParserProgram::Create(GetLexerProgram(), text, &error_message);
  CHECK(program_ != nullptr)
      << "Invalid command grammar: " << error_message << "\n"
      << text;
  return program_;
}

absl::StatusOr<std::string> CommandRegistry::Run(std::string_view line) {
  if (line.find('\n') != std::string_view::npos) {
    return absl::InvalidArgumentError("A command is one line.");
  }
  std::shared_ptr<gb::Lexer> lexer = gb::Lexer::Create(GetLexerProgram());
  const gb::LexerContentId content = lexer->AddContent(std::string(line));
  if (content == gb::kNoLexerContent) {
    return absl::InvalidArgumentError("The line is too long.");
  }
  const gb::Token first = lexer->NextToken(content, /*advance=*/false);
  if (first.IsEnd()) {
    return absl::InvalidArgumentError("Type help to list the commands.");
  }
  Command* command = first.IsIdent() ? FindCommand(first.GetString()) : nullptr;
  if (command == nullptr) {
    return absl::InvalidArgumentError(
        UnknownCommandMessage(lexer->GetTokenText(first)));
  }
  std::unique_ptr<gb::Parser> parser = gb::Parser::Create(lexer, GetProgram());
  gb::ParseResult result =
      parser->Parse(content, GetCommandRule(command->def->name));
  if (!result.IsOk()) {
    const gb::ParseError& error = result.GetError();
    return absl::InvalidArgumentError(absl::StrCat(
        error.GetMessage(), " (column ", error.GetLocation().column + 1, ")"));
  }
  return RunCommand(command, CommandArgs(result.GetItem(), lexer.get()));
}

std::optional<absl::StatusOr<std::string>> CommandRegistry::RunHotKey(
    uint16_t hot_key) {
  const CommandHotKey* key = nullptr;
  Command* command = FindHotKey(hot_key, &key);
  if (command == nullptr) {
    return std::nullopt;
  }
  if (!key->args.empty()) {
    return Run(absl::StrCat(command->def->name, " ", key->args));
  }
  return RunCommand(command, CommandArgs());
}

bool CommandRegistry::IsAlwaysHotKey(uint16_t hot_key) const {
  const CommandHotKey* key = nullptr;
  return FindHotKey(hot_key, &key) != nullptr && key->always;
}

absl::StatusOr<std::string> CommandRegistry::RunCommand(
    Command* command, const CommandArgs& args) {
  // A command may run again within its own handler, so it is still running
  // once the inner run returns.
  const bool was_running = std::exchange(command->running, true);
  absl::StatusOr<std::string> result = command->def->run(args);
  command->running = was_running;
  return result;
}

CommandCompletion CommandRegistry::Complete(std::string_view text) {
  const CompletionWords line = GetCompletionWords(text);
  const std::string_view word = line.words.back();
  if (line.words.size() == 1) {
    return {.start = line.last_start, .words = name_completer_.Complete(word)};
  }
  Command* const command =
      FindCommand(absl::AsciiStrToLower(line.words.front()));
  if (command == nullptr || command->def->complete == nullptr) {
    return {.start = line.last_start};
  }
  const absl::Span<const std::string_view> args =
      absl::MakeConstSpan(line.words).subspan(1, line.words.size() - 2);
  const CompletionRequest request = command->def->complete(args, word);
  if (request.completer == nullptr) {
    return {.start = line.last_start};
  }

  CHECK(request.prefix.data() + request.prefix.size() ==
            word.data() + word.size() &&
        request.prefix.size() <= word.size())
      << "Command \"" << command->def->name
      << "\" asked to complete a prefix that isn't the end of \"" << word
      << "\"";
  return {.start = line.last_start +
                   static_cast<int>(word.size() - request.prefix.size()),
          .words = request.completer->Complete(request.prefix)};
}

std::vector<std::string> CommandRegistry::GetNames() const {
  std::vector<std::string> names;
  names.reserve(commands_.size());
  for (const auto& command : commands_) {
    names.push_back(command->def->name);
  }
  absl::c_sort(names);
  return names;
}

std::string CommandRegistry::GetHelp() const {
  int usage_width = 0;
  for (const auto& command : commands_) {
    usage_width =
        std::max(usage_width, static_cast<int>(command->def->usage.size()));
  }
  std::vector<std::string> lines;
  lines.reserve(commands_.size());
  for (const auto& command : commands_) {
    const CommandDef& def = *command->def;
    std::string line =
        absl::StrFormat("%-*s  %s", usage_width, def.usage, def.summary);
    if (!def.hot_keys.empty()) {
      absl::StrAppend(&line, " (", GetHotKeyNames(def), ")");
    }
    lines.push_back(std::move(line));
  }
  return absl::StrJoin(lines, "\n");
}

absl::StatusOr<std::string> CommandRegistry::GetHelp(
    std::string_view name) const {
  const Command* command = FindCommand(absl::AsciiStrToLower(name));
  if (command == nullptr) {
    return absl::NotFoundError(UnknownCommandMessage(name));
  }
  const CommandDef* def = command->def.get();
  std::string help = absl::StrCat(def->usage, "\n", def->summary);
  if (!def->description.empty()) {
    absl::StrAppend(&help, "\n", def->description);
  }
  if (!def->hot_keys.empty()) {
    absl::StrAppend(&help, "\nHot keys: ", GetHotKeyNames(*def));
  }
  return help;
}

//==============================================================================
// Completion words
//==============================================================================

CompletionRequest CompleteFirstArgument(const Completer* completer,
                                        absl::Span<const std::string_view> args,
                                        std::string_view word) {
  if (!args.empty()) {
    return {};
  }
  return {.completer = completer, .prefix = word};
}

CompletionWords GetCompletionWords(std::string_view text) {
  CompletionWords result;
  int start = 0;
  bool in_string = false;
  const int size = static_cast<int>(text.size());
  for (int i = 0; i < size; ++i) {
    const char c = text[i];
    // A "" in a string, a quote, ends the string and starts it again.
    if (c == '"') {
      in_string = !in_string;
    } else if (!in_string &&
               absl::ascii_isspace(static_cast<unsigned char>(c))) {
      if (i > start) {
        result.words.push_back(text.substr(start, i - start));
      }
      start = i + 1;
    }
  }
  result.words.push_back(text.substr(start));
  result.last_start = start;
  result.last_open = in_string;
  return result;
}

}  // namespace oz3
