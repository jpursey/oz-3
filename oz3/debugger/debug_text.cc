// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/debugger/debug_text.h"

#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "absl/algorithm/container.h"
#include "absl/base/no_destructor.h"
#include "absl/log/check.h"
#include "absl/status/status.h"
#include "absl/strings/ascii.h"
#include "absl/strings/numbers.h"
#include "absl/strings/str_cat.h"
#include "absl/strings/str_format.h"
#include "absl/strings/str_join.h"
#include "absl/strings/str_replace.h"
#include "gb/file/path.h"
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

// A number starts with a digit, and a label doesn't. A hexadecimal number has
// no prefix, so one that starts with a letter ("BEEF") is a label to the lexer,
// and the grammar takes either where it wants a hexadecimal number. Numbers may
// have letters, so the reader reports a number with the wrong digits.
constexpr gb::TokenType kTokenNumber = gb::kTokenUser + 0;
constexpr gb::TokenType kTokenLabel = gb::kTokenUser + 1;

constexpr gb::Symbol kSymbols[] = {'[', ']', ':', '+'};

constexpr gb::LexerConfig::UserToken kUserTokens[] = {
    {.name = "number",
     .type = kTokenNumber,
     .regex = R"-(([0-9][0-9A-Za-z]*))-"},
    {.name = "label",
     .type = kTokenLabel,
     .regex = R"-(([A-Za-z_@][0-9A-Za-z_@#]*))-"},
};

// A string can hold any character, with "" for a '"', as program source does.
constexpr gb::LexerConfig kLexerConfig = {
    .flags = {gb::LexerFlag::kDoubleQuoteString,
              gb::LexerFlag::kQuoteQuoteEscape, gb::LexerFlag::kDecodeEscape},
    .symbols = kSymbols,
    .user_tokens = kUserTokens,
};

constexpr std::string_view kProgram = R"---(
  %number = 0;
  %label = 1;

  Location {
    [$module=%string] "[" $place=Place "]"
        %end:"Unexpected text after the location";
    $bank=Hex ":" $address=Hex:"Expected an address"
        %end:"Unexpected text after the address";
  }
  Place {
    $file=%string ":" $line=%number:"Expected a line number";
    $segment=Hex ":" $offset=Hex:"Expected an offset";
    $label=%label ["+" $offset=Hex:"Expected an offset"];
  }
  Hex { %number; %label; }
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
// Reading numbers
//==============================================================================

// Reads the numbers of a parsed location, reporting an error at the number at
// fault.
class NumberReader final {
 public:
  explicit NumberReader(const gb::Lexer* lexer) : lexer_(lexer) {}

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

 private:
  absl::Status Error(const gb::Token& token, std::string_view message) const {
    return absl::InvalidArgumentError(
        gb::ParseError(lexer_->GetTokenLocation(token), message)
            .FormatMessage());
  }

  const gb::Lexer* const lexer_;
};

// Returns the offset of `place`, or 0 if it has none.
absl::StatusOr<int> ReadOffset(const NumberReader& reader,
                               const gb::ParsedItem& place) {
  const gb::ParsedItem* offset = place.GetItem("offset");
  if (offset == nullptr) {
    return 0;
  }
  return reader.ReadHex(offset->GetToken(), kMemoryBankMaxSize - 1,
                        "An offset");
}

// Returns the relative location of `place`, in `module`.
absl::StatusOr<DebugLocation> ReadPlace(const NumberReader& reader,
                                        const gb::ParsedItem& place,
                                        std::optional<std::string> module) {
  if (const gb::ParsedItem* file = place.GetItem("file"); file != nullptr) {
    absl::StatusOr<int> line =
        reader.ReadDecimal(place.GetToken("line"), 1, 999'999'999, "A line");
    if (!line.ok()) {
      return line.status();
    }
    return DebugLine{.module = std::move(module),
                     .file = std::string(file->GetToken().GetString()),
                     .line = *line};
  }

  if (const gb::ParsedItem* segment = place.GetItem("segment");
      segment != nullptr) {
    absl::StatusOr<int> index = reader.ReadDecimal(
        segment->GetToken(), 0, kMemoryBankMaxSize - 1, "A segment");
    if (!index.ok()) {
      return index.status();
    }
    absl::StatusOr<int> offset = ReadOffset(reader, place);
    if (!offset.ok()) {
      return offset.status();
    }
    return DebugSegmentOffset{
        .module = std::move(module), .segment = *index, .offset = *offset};
  }
  absl::StatusOr<int> offset = ReadOffset(reader, place);
  if (!offset.ok()) {
    return offset.status();
  }
  return DebugLabel{.module = std::move(module),
                    .label = std::string(place.GetToken("label").GetString()),
                    .offset = *offset};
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

// Appends `module` to `text` as a string, if it names one.
void AppendModule(const std::optional<std::string>& module, std::string& text) {
  if (module.has_value()) {
    AppendString(*module, text);
  }
}

// Each appends a location of its kind to `text`.
void AppendLocation(const DebugAddress& location, std::string& text) {
  absl::StrAppendFormat(&text, "%X:%04X", location.bank, location.address);
}

void AppendLocation(const DebugLine& location, std::string& text) {
  AppendModule(location.module, text);
  text.push_back('[');
  AppendString(location.file, text);
  absl::StrAppend(&text, ":", location.line, "]");
}

void AppendLocation(const DebugLabel& location, std::string& text) {
  AppendModule(location.module, text);
  absl::StrAppend(&text, "[", location.label);
  if (location.offset != 0) {
    absl::StrAppendFormat(&text, "+%X", location.offset);
  }
  text.push_back(']');
}

void AppendLocation(const DebugSegmentOffset& location, std::string& text) {
  AppendModule(location.module, text);
  absl::StrAppendFormat(&text, "[%d:%X]", location.segment, location.offset);
}

// Where a core is, as FormatCoreState writes it.
enum class CorePhase {
  kIdle,
  kWaiting,
  kStartingInterrupt,
  kReturningFromInterrupt,
  kPartway,
  kBeforeInstruction,
};

// Returns where `core` is.
CorePhase GetCorePhase(const CpuCore& core) {
  switch (core.GetState()) {
    case CpuCore::State::kIdle:
      return CorePhase::kIdle;
    case CpuCore::State::kWaiting:
      return CorePhase::kWaiting;
    case CpuCore::State::kHandleInterrupt:
    case CpuCore::State::kPushInterruptState:
    case CpuCore::State::kStartInterrupt:
      return CorePhase::kStartingInterrupt;
    case CpuCore::State::kReturnFromInterrupt:
      return CorePhase::kReturningFromInterrupt;
    case CpuCore::State::kRunInstruction:
      return CorePhase::kPartway;
    case CpuCore::State::kStartInstruction:
      // A pending interrupt is handled before the next instruction.
      if (core.IsInterruptPending()) {
        return CorePhase::kStartingInterrupt;
      }
      break;
    case CpuCore::State::kPendingTrap:
    case CpuCore::State::kTrap:
    case CpuCore::State::kFetchInstruction:
      break;
  }
  return CorePhase::kBeforeInstruction;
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

  const NumberReader reader(&lexer);
  if (const gb::ParsedItem* place = result->GetItem("place");
      place != nullptr) {
    std::optional<std::string> module;
    if (const gb::ParsedItem* module_item = result->GetItem("module");
        module_item != nullptr) {
      module = std::string(module_item->GetToken().GetString());
    }
    return ReadPlace(reader, *place, std::move(module));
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
  return DebugAddress{*bank, static_cast<uint16_t>(*address)};
}

std::string FormatLocation(const DebugLocation& location) {
  // Each kind of location has its own overload, so a kind without one doesn't
  // compile.
  std::string text;
  std::visit([&text](const auto& typed) { AppendLocation(typed, text); },
             location);
  return text;
}

DebugLocation GetRelativeLocation(const Debugger& debugger,
                                  DebugAddress address) {
  const std::optional<DebugAddressInfo> info = debugger.FindAddress(address);
  const DebugModule* module =
      info.has_value() ? debugger.GetModule(info->module) : nullptr;
  if (module == nullptr || !IsPrintable(module->name)) {
    return address;
  }
  if (info->label != nullptr) {
    return DebugLabel{.module = module->name,
                      .label = info->label->name,
                      .offset = info->offset - info->label->offset};
  }
  return DebugSegmentOffset{
      .module = module->name, .segment = info->segment, .offset = info->offset};
}

std::string FormatAddress(const Debugger& debugger, DebugAddress address) {
  return FormatLocation(GetRelativeLocation(debugger, address));
}

std::string DescribeAddress(const Debugger& debugger, DebugAddress address) {
  std::string text = FormatAddress(debugger, address);
  const std::string absolute = FormatLocation(address);
  if (text != absolute) {
    absl::StrAppend(&text, " (", absolute, ")");
  }
  const std::optional<DebugAddressInfo> info = debugger.FindAddress(address);
  if (!info.has_value() || info->statement == nullptr) {
    return text;
  }
  const ProgramMap* const map = debugger.GetModule(info->module)->map.get();
  const ProgramMap::Location& location = info->statement->location;
  absl::StrAppend(&text, ", ", gb::RemoveFolder(map->GetFiles()[location.file]),
                  ":", location.line + 1);
  return text;
}

std::string FormatModuleName(std::string_view name) {
  std::string text;
  AppendString(name, text);
  return text;
}

std::string DescribeCores(uint8_t cores) {
  if (cores == kAllCores) {
    return "all cores";
  }
  if (cores == 0) {
    return "no cores";
  }
  std::vector<int> indexes;
  indexes.reserve(kMaxCores);
  for (int core = 0; core < kMaxCores; ++core) {
    if ((cores & (1 << core)) != 0) {
      indexes.push_back(core);
    }
  }
  if (indexes.size() == 1) {
    return absl::StrCat("core ", indexes.front());
  }
  return absl::StrCat("cores ", absl::StrJoin(indexes, ", "));
}

std::string DescribeSegment(const DebugSegment& segment) {
  return absl::StrFormat("%X:%04X-%04X", segment.bank, segment.address,
                         segment.address + segment.size - 1);
}

std::string DescribeBreakpoint(const DebugBreakpoint& breakpoint) {
  std::string text =
      absl::StrCat(breakpoint.id, ": ", FormatLocation(breakpoint.location));
  if (breakpoint.cores.has_value()) {
    absl::StrAppend(&text, ", ", DescribeCores(*breakpoint.cores));
  }
  if (breakpoint.addresses.empty()) {
    absl::StrAppend(&text, ", pending");
    if (!breakpoint.enabled) {
      absl::StrAppend(&text, ", disabled");
    }
    return text;
  }
  const std::string_view state = breakpoint.enabled ? "set" : "disabled";
  absl::StrAppend(&text, ", ", state, " at ",
                  absl::StrJoin(breakpoint.addresses, ", ",
                                [](std::string* out, DebugAddress address) {
                                  absl::StrAppend(out, FormatLocation(address));
                                }));
  return text;
}

std::string FormatStops(const DebugStops& stops) {
  return absl::StrJoin(
      stops, ", ", [](std::string* out, const DebugStop& stop) {
        absl::StrAppend(out, "core ", stop.core);
        switch (stop.reason) {
          case DebugStop::Reason::kBreak:
            absl::StrAppend(out, " at a break");
            return;
          case DebugStop::Reason::kBreakpoint:
            absl::StrAppend(out, " at breakpoint ", stop.breakpoint);
            return;
          case DebugStop::Reason::kStep:
            absl::StrAppend(out, " stepped");
            return;
        }
      });
}

std::string FormatCoreState(const Debugger& debugger, const CpuCore& core) {
  const DebugAddress address = {.bank = core.GetInstructionBank(),
                                .address = core.GetInstructionAddress()};
  switch (GetCorePhase(core)) {
    case CorePhase::kIdle:
      return "idle";
    case CorePhase::kWaiting:
      return "waiting";
    case CorePhase::kStartingInterrupt:
      return "starting an interrupt";
    case CorePhase::kReturningFromInterrupt:
      return "returning from an interrupt";
    case CorePhase::kPartway:
      return absl::StrCat("partway through the instruction at ",
                          DescribeAddress(debugger, address));
    case CorePhase::kBeforeInstruction:
      break;
  }
  return absl::StrCat("at ", DescribeAddress(debugger, address));
}

bool IsBetweenInstructions(const CpuCore& core) {
  const CorePhase phase = GetCorePhase(core);
  return phase == CorePhase::kIdle || phase == CorePhase::kWaiting ||
         phase == CorePhase::kBeforeInstruction;
}

std::optional<DebugAddress> GetRegisterAddress(const CpuCore& core, int reg) {
  CpuCore::Registers registers;
  core.GetRegisters(registers);
  const CpuCore::Banks banks = CpuCore::Banks::FromWord(registers[CpuCore::MB]);

  // The bank's index, and its base register.
  int bank = 0;
  int base = 0;
  switch (reg) {
    case CpuCore::R0:
    case CpuCore::R1:
    case CpuCore::R2:
    case CpuCore::R3:
    case CpuCore::BD:
      bank = banks.data;
      base = CpuCore::BD;
      break;
    case CpuCore::R4:
    case CpuCore::R5:
    case CpuCore::BE:
      bank = banks.extra;
      base = CpuCore::BE;
      break;
    case CpuCore::BC:
    case CpuCore::IP:
      bank = banks.code;
      base = CpuCore::BC;
      break;
    case CpuCore::R6:
    case CpuCore::R7:
    case CpuCore::BS:
    case CpuCore::SP:
    case CpuCore::FP:
      bank = banks.stack;
      base = CpuCore::BS;
      break;
    default:
      // MB, and anything that isn't a 16-bit register.
      return std::nullopt;
  }
  const uint16_t offset = reg == base ? 0 : registers[reg];
  return DebugAddress{
      .bank = bank, .address = static_cast<uint16_t>(registers[base] + offset)};
}

}  // namespace oz3
