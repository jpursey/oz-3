// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/debugger/debugger.h"

#include <algorithm>
#include <optional>
#include <string>
#include <utility>
#include <variant>

#include "absl/algorithm/container.h"
#include "absl/log/check.h"
#include "absl/strings/match.h"
#include "absl/strings/str_cat.h"
#include "gb/file/path.h"
#include "oz3/core/memory_bank.h"
#include "oz3/syntax/program_lexer.h"

namespace oz3 {

namespace {

// Returns whether `path` ends with `file`, in any case, where `file` starts a
// folder or file name in it.
bool PathEndsWith(std::string_view path, std::string_view file) {
  if (file.empty() || !absl::EndsWithIgnoreCase(path, file)) {
    return false;
  }
  if (path.size() == file.size()) {
    return true;
  }
  const char before = path[path.size() - file.size() - 1];
  return before == '/' || before == ':';
}

// Returns whether `module` is the one `name` names, in any case, or `name` is
// none, for every module.
bool IsNamed(const DebugModule& module,
             const std::optional<std::string>& name) {
  return !name.has_value() || absl::EqualsIgnoreCase(*name, module.name);
}

// Each returns an error if a location of its kind isn't valid, as
// Debugger::Resolve describes.
absl::Status ValidateLocation(const DebugAddress& address) {
  if (address.bank < 0 || address.bank >= kMaxMemoryBanks) {
    return absl::InvalidArgumentError(
        absl::StrCat("Bank ", address.bank, " isn't a memory bank"));
  }
  return absl::OkStatus();
}

absl::Status ValidateLocation(const DebugLine& line) {
  if (line.line < 1) {
    return absl::InvalidArgumentError(
        absl::StrCat("Line ", line.line, " isn't a line"));
  }
  return absl::OkStatus();
}

absl::Status ValidateLocation(const DebugLabel& label) {
  if (label.offset < 0) {
    return absl::InvalidArgumentError("An offset can't be negative");
  }
  return absl::OkStatus();
}

absl::Status ValidateLocation(const DebugSegmentOffset& offset) {
  if (offset.segment < 0 || offset.offset < 0) {
    return absl::InvalidArgumentError("A segment or offset can't be negative");
  }
  return absl::OkStatus();
}

// Appends to `addresses` the address `offset` words into `module`'s segment
// `segment`, if the segment has it.
void AddSegmentAddress(const DebugModule& module, int segment, int offset,
                       std::vector<DebugAddress>& addresses) {
  if (segment < 0 || segment >= static_cast<int>(module.segments.size())) {
    return;
  }
  const DebugSegment& placed = module.segments[segment];
  if (offset < placed.size) {
    addresses.push_back(
        {placed.bank, static_cast<uint16_t>(placed.address + offset)});
  }
}

// Each appends to `addresses` each place a location of its kind is in `module`,
// which is none for an absolute one.
void ResolveLocation(const DebugAddress& location, const DebugModule& module,
                     std::vector<DebugAddress>& addresses) {}

void ResolveLocation(const DebugLine& location, const DebugModule& module,
                     std::vector<DebugAddress>& addresses) {
  if (!IsNamed(module, location.module) || module.map == nullptr) {
    return;
  }
  const ProgramMap& map = *module.map;

  // A map's paths are normalized, as the assembler normalizes them.
  const std::string file = gb::NormalizePath(location.file);
  std::vector<bool> in_file;
  for (const std::string& path : map.GetFiles()) {
    in_file.push_back(PathEndsWith(path, file));
  }

  // The statements are in memory order, not by line, so the first line at or
  // after the one asked for in each file is found before its statements are.
  absl::Span<const ProgramMap::Statement> statements = map.GetStatements();
  const int wanted = location.line - 1;
  std::vector<int> found(in_file.size(), -1);
  for (const ProgramMap::Statement& statement : statements) {
    const int file_index = statement.location.file;
    const int line = statement.location.line;
    if (in_file[file_index] && line >= wanted &&
        (found[file_index] < 0 || line < found[file_index])) {
      found[file_index] = line;
    }
  }

  // A line can write several statements in a row (a macro's use, or a repeated
  // block), which are one place, at the first of them.
  const ProgramMap::Statement* last = nullptr;
  for (const ProgramMap::Statement& statement : statements) {
    const bool follows_last = last != nullptr &&
                              last->location == statement.location &&
                              last->segment == statement.segment &&
                              last->offset + last->size == statement.offset;
    if (statement.location.line == found[statement.location.file] &&
        !follows_last) {
      AddSegmentAddress(module, statement.segment, statement.offset, addresses);
    }
    last = &statement;
  }
}

void ResolveLocation(const DebugLabel& location, const DebugModule& module,
                     std::vector<DebugAddress>& addresses) {
  if (!IsNamed(module, location.module) || module.map == nullptr) {
    return;
  }
  for (const ProgramMap::Label& label : module.map->GetLabels()) {
    if (absl::EqualsIgnoreCase(label.name, location.label)) {
      AddSegmentAddress(module, label.segment, label.offset + location.offset,
                        addresses);
    }
  }
}

void ResolveLocation(const DebugSegmentOffset& location,
                     const DebugModule& module,
                     std::vector<DebugAddress>& addresses) {
  if (IsNamed(module, location.module)) {
    AddSegmentAddress(module, location.segment, location.offset, addresses);
  }
}

// Appends to `addresses` each place `location`, which is relative, is in
// `module`.
void ResolveInModule(const DebugLocation& location, const DebugModule& module,
                     std::vector<DebugAddress>& addresses) {
  std::visit(
      [&](const auto& typed) { ResolveLocation(typed, module, addresses); },
      location);
}

}  // namespace

DebugModule MakeDebugModule(std::string_view name, const Program& program,
                            const ProgramLoader::LoadedProgram& loaded,
                            std::shared_ptr<const ProgramMap> map,
                            uint8_t cores) {
  DebugModule module = {
      .name = std::string(name),
      .cores = cores,
      .map = std::move(map),
  };
  CHECK_EQ(program.segments.size(), loaded.segments.size());
  const int count = static_cast<int>(loaded.segments.size());
  module.segments.reserve(count);
  for (int i = 0; i < count; ++i) {
    module.segments.push_back({
        .bank = loaded.segments[i].bank,
        .address = loaded.segments[i].address,
        .size = program.segments[i].page_count * kMemoryBankPageSize,
    });
  }
  return module;
}

//==============================================================================
// Debugger
//==============================================================================

Debugger::Debugger() = default;

Debugger::~Debugger() { Detach(); }

void Debugger::Attach(Processor* processor,
                      absl::Span<const DebugSyntax> syntax) {
  CHECK(processor_ == nullptr) << "The debugger is already attached";
  CHECK(processor != nullptr);
  processor->SetTrapHandler(this);
  processor_ = processor;
  syntax_ = {};
  for (int core = 0; core < kMaxCores; ++core) {
    for (const DebugSyntax& core_syntax : syntax) {
      if ((core_syntax.cores & (1 << core)) != 0) {
        syntax_[core] = core_syntax.syntax;
        break;
      }
    }
  }
}

void Debugger::Detach() {
  if (processor_ == nullptr) {
    return;
  }
  processor_->SetTrapHandler(nullptr);
  ForgetProcessor();
}

void Debugger::OnProcessorDestroyed() { ForgetProcessor(); }

void Debugger::ForgetProcessor() {
  processor_ = nullptr;
  syntax_ = {};
  modules_.clear();
  segments_.clear();
}

bool Debugger::ShouldStop(int core, int bank, uint16_t address) { return true; }

//------------------------------------------------------------------------------
// Modules
//------------------------------------------------------------------------------

absl::Status Debugger::ValidateModule(const DebugModule& module) const {
  if (processor_ == nullptr) {
    return absl::FailedPreconditionError("The debugger isn't attached");
  }
  if (module.segments.empty()) {
    return absl::InvalidArgumentError(
        absl::StrCat("Module ", module.name, " has no segments"));
  }
  const int count = static_cast<int>(module.segments.size());
  for (int i = 0; i < count; ++i) {
    const DebugSegment& segment = module.segments[i];
    const std::string name = absl::StrCat("Segment ", i, " of ", module.name);
    if (segment.bank < 0 || segment.bank >= kMaxMemoryBanks) {
      return absl::InvalidArgumentError(absl::StrCat(
          name, " is in bank ", segment.bank, ", which isn't one"));
    }
    if (segment.size < 1 || segment.size > kMemoryBankMaxSize) {
      return absl::InvalidArgumentError(
          absl::StrCat(name, " has a size of ", segment.size,
                       " words, which isn't from 1 to 64 Kiw"));
    }
    if (segment.address + segment.size > kMemoryBankMaxSize) {
      return absl::InvalidArgumentError(
          absl::StrCat(name, " passes the end of its bank"));
    }
    for (int j = 0; j < i; ++j) {
      const DebugSegment& other = module.segments[j];
      if (other.bank == segment.bank &&
          other.address < segment.address + segment.size &&
          segment.address < other.address + other.size) {
        return absl::InvalidArgumentError(
            absl::StrCat(name, " overlaps segment ", j));
      }
    }
  }
  if (module.map != nullptr &&
      static_cast<int>(module.map->GetSegments().size()) != count) {
    return absl::InvalidArgumentError(absl::StrCat(
        "Module ", module.name, " has ", count, " segments, but its map has ",
        module.map->GetSegments().size()));
  }
  return absl::OkStatus();
}

absl::Status Debugger::AddModule(int id, DebugModule module) {
  if (absl::Status status = ValidateModule(module); !status.ok()) {
    return status;
  }
  modules_.erase(id);
  for (const DebugSegment& segment : module.segments) {
    const int end = segment.address + segment.size;
    for (const SegmentEntry& entry : segments_) {
      if (entry.bank == segment.bank && entry.begin < end &&
          segment.address < entry.end) {
        modules_.erase(entry.module);
      }
    }
  }
  modules_[id] = std::move(module);
  UpdateSegments();
  return absl::OkStatus();
}

void Debugger::RemoveModule(int id) {
  if (modules_.erase(id) > 0) {
    UpdateSegments();
  }
}

const DebugModule* Debugger::GetModule(int id) const {
  auto it = modules_.find(id);
  return it != modules_.end() ? &it->second : nullptr;
}

std::vector<int> Debugger::GetModuleIds() const {
  std::vector<int> ids;
  ids.reserve(modules_.size());
  for (const SegmentEntry& entry : segments_) {
    if (!absl::c_linear_search(ids, entry.module)) {
      ids.push_back(entry.module);
    }
  }
  return ids;
}

void Debugger::UpdateSegments() {
  segments_.clear();
  for (const auto& [id, module] : modules_) {
    const int count = static_cast<int>(module.segments.size());
    for (int i = 0; i < count; ++i) {
      const DebugSegment& segment = module.segments[i];
      segments_.push_back({
          .bank = segment.bank,
          .begin = segment.address,
          .end = segment.address + segment.size,
          .module = id,
          .segment = i,
      });
    }
  }
  absl::c_sort(segments_, [](const SegmentEntry& a, const SegmentEntry& b) {
    return std::pair(a.bank, a.begin) < std::pair(b.bank, b.begin);
  });
}

//------------------------------------------------------------------------------
// Locations
//------------------------------------------------------------------------------

std::optional<DebugAddressInfo> Debugger::FindAddress(
    DebugAddress address) const {
  // The segments don't overlap, so the only one that can hold the address is
  // the last that starts at or before it.
  auto it = absl::c_upper_bound(
      segments_, std::pair(address.bank, static_cast<int>(address.address)),
      [](const std::pair<int, int>& value, const SegmentEntry& entry) {
        return value < std::pair(entry.bank, entry.begin);
      });
  if (it == segments_.begin()) {
    return std::nullopt;
  }
  --it;
  if (it->bank != address.bank || address.address >= it->end) {
    return std::nullopt;
  }
  DebugAddressInfo info = {
      .module = it->module,
      .segment = it->segment,
      .offset = address.address - it->begin,
  };
  const ProgramMap* map = modules_.find(it->module)->second.map.get();
  if (map != nullptr) {
    info.statement = map->FindStatement(info.segment, info.offset);
    info.label = map->FindLabel(info.segment, info.offset);
  }
  return info;
}

absl::StatusOr<std::vector<DebugAddress>> Debugger::Resolve(
    const DebugLocation& location) const {
  // Each kind of location has its own overload, so a kind without one doesn't
  // compile.
  if (absl::Status status = std::visit(
          [](const auto& typed) { return ValidateLocation(typed); }, location);
      !status.ok()) {
    return status;
  }
  if (const DebugAddress* address = std::get_if<DebugAddress>(&location)) {
    return std::vector<DebugAddress>{*address};
  }
  std::vector<DebugAddress> addresses;
  for (const auto& [id, module] : modules_) {
    ResolveInModule(location, module, addresses);
  }
  absl::c_sort(addresses);
  addresses.erase(std::unique(addresses.begin(), addresses.end()),
                  addresses.end());
  return addresses;
}

//------------------------------------------------------------------------------
// Disassembly
//------------------------------------------------------------------------------

uint16_t Debugger::ReadWord(int bank, uint16_t address) const {
  absl::Span<const uint16_t> word =
      processor_->GetMemory(bank)->GetMem(address, 1);
  return word.empty() ? 0 : word[0];
}

std::vector<DebugInstruction> Debugger::Disassemble(int core,
                                                    DebugAddress address,
                                                    int count) const {
  CHECK(processor_ != nullptr) << "The debugger isn't attached";
  CHECK(core >= 0 && core < processor_->GetNumCores());
  CHECK(address.bank >= 0 && address.bank < kMaxMemoryBanks);
  const InstructionSetSyntax* syntax = syntax_[core];
  std::vector<DebugInstruction> instructions;
  instructions.reserve(std::max(count, 0));
  std::vector<uint16_t> words;
  for (int i = 0; i < count; ++i) {
    const uint16_t code_word = ReadWord(address.bank, address.address);
    const InstructionForm* form =
        syntax != nullptr ? syntax->FindForm(code_word) : nullptr;
    DebugInstruction& instruction = instructions.emplace_back();
    instruction.address = address;
    if (form == nullptr) {
      instruction.text = absl::StrCat(".DW ", FormatHexNumber(code_word, 4));
    } else {
      instruction.size = form->GetSize();
      words.clear();
      for (int word = 0; word < instruction.size; ++word) {
        words.push_back(ReadWord(
            address.bank, static_cast<uint16_t>(address.address + word)));
      }
      instruction.text = form->Disassemble(words, address.address);
    }
    address.address = static_cast<uint16_t>(address.address + instruction.size);
  }
  return instructions;
}

}  // namespace oz3
