// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/debugger/debug_text.h"

#include <cstdint>
#include <memory>
#include <optional>

#include "absl/algorithm/container.h"
#include "absl/base/no_destructor.h"
#include "absl/log/check.h"
#include "absl/status/status.h"
#include "absl/strings/ascii.h"
#include "absl/strings/numbers.h"
#include "absl/strings/str_cat.h"
#include "absl/strings/str_format.h"
#include "absl/strings/str_replace.h"
#include "gb/parse/lexer.h"
#include "gb/parse/lexer_config.h"
#include "gb/parse/parse_error.h"
#include "gb/parse/parse_result.h"
#include "gb/parse/parser.h"
#include "gb/parse/parser_program.h"
#include "oz3/core/core_types.h"
#include "oz3/program/program_map.h"

namespace oz3 {

namespace {

//==============================================================================
// Grammar
//==============================================================================

// A word is a name or a number, which the grammar can't tell apart, as
// hexadecimal numbers have no prefix, and labels may have digits, '@', and
// '#'. Which it is depends on where it is, so the reader decides.
constexpr gb::TokenType kTokenWord = gb::kTokenUser + 0;

constexpr gb::Symbol kSymbols[] = {'[', ']', ':', '+'};

constexpr gb::LexerConfig::UserToken kUserTokens[] = {
    {.name = "word", .type = kTokenWord, .regex = R"-(([0-9A-Za-z_@#]+))-"},
};

// A string can hold any character, with "" for a '"', as program source does.
constexpr gb::LexerConfig kLexerConfig = {
    .flags = {gb::LexerFlag::kDoubleQuoteString,
              gb::LexerFlag::kQuoteQuoteEscape, gb::LexerFlag::kDecodeEscape},
    .symbols = kSymbols,
    .user_tokens = kUserTokens,
};

// The place's alternatives are tried in order, so a word followed by ':' is a
// segment, and any other word a label.
constexpr std::string_view kProgram = R"---(
  %word = 0;

  Location {
    [$module=%string] "[" $place=Place "]"
        %end:"Unexpected text after the location";
    $bank=%word ":" $address=%word:"Expected an address"
        %end:"Unexpected text after the address";
  }
  Place {
    $file=%string ":" $line=%word:"Expected a line number";
    $segment=%word ":" $offset=%word:"Expected an offset";
    $label=%word ["+" $offset=%word:"Expected an offset"];
  }
)---";

std::shared_ptr<const gb::ParserProgram> CreateProgram() {
  std::string error_message;
  std::shared_ptr<const gb::ParserProgram> program =
      gb::ParserProgram::Create(kLexerConfig, kProgram, &error_message);
  CHECK(program != nullptr) << error_message;
  return program;
}

std::shared_ptr<const gb::ParserProgram> GetProgram() {
  static absl::NoDestructor<std::shared_ptr<const gb::ParserProgram>> s_program(
      CreateProgram());
  return *s_program;
}

//==============================================================================
// Reading words
//==============================================================================

// Reads the words of a parsed location as numbers and names, reporting an
// error at the word at fault.
class WordReader final {
 public:
  explicit WordReader(const gb::Lexer* lexer) : lexer_(lexer) {}

  // Returns the hexadecimal number `token` writes, if it is at most `max`.
  absl::StatusOr<int> ReadHex(const gb::Token& token, int max,
                              std::string_view what) const {
    std::string_view text = token.GetString();
    uint32_t value = 0;
    if (text.size() > 8 || !absl::c_all_of(text, absl::ascii_isxdigit) ||
        !absl::SimpleHexAtoi(text, &value) ||
        value > static_cast<uint32_t>(max)) {
      return Error(token, absl::StrFormat("%s must be a hexadecimal number "
                                          "up to %X",
                                          what, max));
    }
    return static_cast<int>(value);
  }

  // Returns the decimal number `token` writes, if it is from `min` to `max`.
  absl::StatusOr<int> ReadDecimal(const gb::Token& token, int min, int max,
                                  std::string_view what) const {
    std::string_view text = token.GetString();
    int value = 0;
    if (text.size() > 9 || !absl::c_all_of(text, absl::ascii_isdigit) ||
        !absl::SimpleAtoi(text, &value) || value < min || value > max) {
      return Error(token, absl::StrCat(what, " must be a number from ", min,
                                       " to ", max));
    }
    return value;
  }

  // Returns the label `token` writes, which doesn't start with a digit.
  absl::StatusOr<std::string> ReadLabel(const gb::Token& token) const {
    std::string_view text = token.GetString();
    if (absl::ascii_isdigit(text[0])) {
      return Error(token, absl::StrCat(text, " isn't a label"));
    }
    return std::string(text);
  }

 private:
  absl::Status Error(const gb::Token& token, std::string_view message) const {
    return absl::InvalidArgumentError(
        gb::ParseError(lexer_->GetTokenLocation(token), message)
            .FormatMessage());
  }

  const gb::Lexer* const lexer_;
};

// Reads the place of a relative location from `place` into `location`.
absl::Status ReadPlace(const WordReader& reader, const gb::ParsedItem& place,
                       DebugLocation& location) {
  if (const gb::ParsedItem* file = place.GetItem("file"); file != nullptr) {
    location.kind = DebugLocation::Kind::kLine;
    location.file = std::string(file->GetToken().GetString());
    absl::StatusOr<int> line =
        reader.ReadDecimal(place.GetToken("line"), 1, 999'999'999, "A line");
    if (!line.ok()) {
      return line.status();
    }
    location.line = *line;
    return absl::OkStatus();
  }

  if (const gb::ParsedItem* segment = place.GetItem("segment");
      segment != nullptr) {
    location.kind = DebugLocation::Kind::kSegment;
    absl::StatusOr<int> index = reader.ReadDecimal(
        segment->GetToken(), 0, kMemoryBankMaxSize - 1, "A segment");
    if (!index.ok()) {
      return index.status();
    }
    location.segment = *index;
  } else {
    location.kind = DebugLocation::Kind::kLabel;
    absl::StatusOr<std::string> label =
        reader.ReadLabel(place.GetToken("label"));
    if (!label.ok()) {
      return label.status();
    }
    location.label = *std::move(label);
  }
  if (const gb::ParsedItem* offset = place.GetItem("offset");
      offset != nullptr) {
    absl::StatusOr<int> value =
        reader.ReadHex(offset->GetToken(), kMemoryBankMaxSize - 1, "An offset");
    if (!value.ok()) {
      return value.status();
    }
    location.offset = *value;
  }
  return absl::OkStatus();
}

// Returns whether `text` is printable ASCII, which a string can hold.
bool IsPrintable(std::string_view text) {
  return absl::c_all_of(text, [](char c) { return c >= ' ' && c <= '~'; });
}

// Appends `value` to `text` as a string, with each '"' in it doubled.
void AppendString(std::string_view value, std::string& text) {
  absl::StrAppend(&text, "\"", absl::StrReplaceAll(value, {{"\"", "\"\""}}),
                  "\"");
}

}  // namespace

//==============================================================================
// Text functions
//==============================================================================

absl::StatusOr<DebugLocation> ParseLocation(std::string_view text) {
  std::unique_ptr<gb::Parser> parser = gb::Parser::Create(GetProgram());
  gb::Lexer& lexer = parser->GetLexer();
  const gb::LexerContentId content = lexer.AddContent(std::string(text));
  if (content == gb::kNoLexerContent) {
    return absl::InvalidArgumentError("A location is one line");
  }
  gb::ParseResult result = parser->Parse(content, "Location");
  if (!result.IsOk()) {
    return absl::InvalidArgumentError(result.GetError().FormatMessage());
  }

  const WordReader reader(&lexer);
  DebugLocation location;
  if (const gb::ParsedItem* place = result->GetItem("place");
      place != nullptr) {
    if (const gb::ParsedItem* module = result->GetItem("module");
        module != nullptr) {
      location.module = std::string(module->GetToken().GetString());
    }
    if (absl::Status status = ReadPlace(reader, *place, location);
        !status.ok()) {
      return status;
    }
    return location;
  }

  absl::StatusOr<int> bank =
      reader.ReadHex(result->GetToken("bank"), kMaxMemoryBanks - 1, "A bank");
  if (!bank.ok()) {
    return bank.status();
  }
  absl::StatusOr<int> address = reader.ReadHex(
      result->GetToken("address"), kMemoryBankMaxSize - 1, "An address");
  if (!address.ok()) {
    return address.status();
  }
  location.address = {*bank, static_cast<uint16_t>(*address)};
  return location;
}

std::string FormatLocation(const DebugLocation& location) {
  if (location.kind == DebugLocation::Kind::kAddress) {
    return absl::StrFormat("%X:%04X", location.address.bank,
                           location.address.address);
  }
  std::string text;
  if (location.module.has_value()) {
    AppendString(*location.module, text);
  }
  text.push_back('[');
  switch (location.kind) {
    case DebugLocation::Kind::kAddress:
      break;
    case DebugLocation::Kind::kLine:
      AppendString(location.file, text);
      absl::StrAppend(&text, ":", location.line);
      break;
    case DebugLocation::Kind::kLabel:
      absl::StrAppend(&text, location.label);
      if (location.offset != 0) {
        absl::StrAppendFormat(&text, "+%X", location.offset);
      }
      break;
    case DebugLocation::Kind::kSegment:
      absl::StrAppendFormat(&text, "%d:%X", location.segment, location.offset);
      break;
  }
  text.push_back(']');
  return text;
}

std::string FormatAddress(const Debugger& debugger, DebugAddress address) {
  DebugLocation location = {.address = address};
  const std::optional<DebugAddressInfo> info = debugger.FindAddress(address);
  const DebugModule* module =
      info.has_value() ? debugger.GetModule(info->module) : nullptr;
  if (module != nullptr && IsPrintable(module->name)) {
    location.module = module->name;
    if (info->label != nullptr) {
      location.kind = DebugLocation::Kind::kLabel;
      location.label = info->label->name;
      location.offset = info->offset - info->label->offset;
    } else {
      location.kind = DebugLocation::Kind::kSegment;
      location.segment = info->segment;
      location.offset = info->offset;
    }
  }
  return FormatLocation(location);
}

}  // namespace oz3
