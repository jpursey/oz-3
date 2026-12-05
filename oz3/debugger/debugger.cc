// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/debugger/debugger.h"

#include <algorithm>
#include <cstdint>
#include <optional>
#include <string>
#include <tuple>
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

// Returns how far `sp` is above `start`, as SP wraps: negative when it is
// below, within 32 Kiw.
int16_t StackOffset(uint16_t sp, uint16_t start) {
  return static_cast<int16_t>(sp - start);
}

// Returns whether `breakpoint` is numbered `number`.
bool HasNumber(const DebugBreakpoint& breakpoint, int number) {
  return breakpoint.number == number;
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
  UpdateBreakpoints();
}

void Debugger::Detach() {
  if (processor_ == nullptr) {
    return;
  }

  // With no handler, a trap stops the processor, so none is left set.
  processor_->SetTrap(kAllCores, false);
  processor_->SetTrapHandler(nullptr);
  ForgetProcessor();
}

void Debugger::OnProcessorDestroyed() { ForgetProcessor(); }

void Debugger::ForgetProcessor() {
  processor_ = nullptr;
  syntax_ = {};
  modules_.clear();
  segments_.clear();
  steps_ = {};
  break_cores_ = 0;
  next_break_cores_ = 0;
  stops_.clear();
  UpdateBreakpoints();
}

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
  UpdateBreakpoints();
  return absl::OkStatus();
}

void Debugger::RemoveModule(int id) {
  if (modules_.erase(id) > 0) {
    UpdateSegments();
    UpdateBreakpoints();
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

const Debugger::SegmentEntry* Debugger::FindSegment(
    DebugAddress address) const {
  // The segments don't overlap, so the only one that can hold the address is
  // the last that starts at or before it.
  auto it = absl::c_upper_bound(
      segments_, std::pair(address.bank, static_cast<int>(address.address)),
      [](const std::pair<int, int>& value, const SegmentEntry& entry) {
        return value < std::pair(entry.bank, entry.begin);
      });
  if (it == segments_.begin()) {
    return nullptr;
  }
  --it;
  if (it->bank != address.bank || address.address >= it->end) {
    return nullptr;
  }
  return &*it;
}

std::optional<DebugAddressInfo> Debugger::FindAddress(
    DebugAddress address) const {
  const SegmentEntry* entry = FindSegment(address);
  if (entry == nullptr) {
    return std::nullopt;
  }
  DebugAddressInfo info = {
      .module = entry->module,
      .segment = entry->segment,
      .offset = address.address - entry->begin,
  };
  const ProgramMap* map = modules_.find(entry->module)->second.map.get();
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
// Breakpoints
//------------------------------------------------------------------------------

absl::StatusOr<int> Debugger::AddBreakpoint(DebugLocation location,
                                            std::optional<uint8_t> cores) {
  if (absl::Status status = Resolve(location).status(); !status.ok()) {
    return status;
  }
  if (cores == 0) {
    return absl::InvalidArgumentError("A breakpoint must have a core");
  }
  const int number = next_breakpoint_++;
  breakpoints_.push_back(
      {.number = number, .location = std::move(location), .cores = cores});
  UpdateBreakpoints();
  return number;
}

bool Debugger::RemoveBreakpoint(int number) {
  DebugBreakpoint* breakpoint = FindBreakpoint(number);
  if (breakpoint == nullptr) {
    return false;
  }
  breakpoints_.erase(breakpoints_.begin() + (breakpoint - breakpoints_.data()));
  UpdateBreakpoints();
  return true;
}

bool Debugger::EnableBreakpoint(int number, bool enabled) {
  DebugBreakpoint* breakpoint = FindBreakpoint(number);
  if (breakpoint == nullptr) {
    return false;
  }
  if (breakpoint->enabled != enabled) {
    breakpoint->enabled = enabled;
    UpdateBreakpoints();
  }
  return true;
}

std::vector<DebugBreakpoint> Debugger::GetBreakpoints() const {
  return breakpoints_;
}

std::vector<int> Debugger::FindBreakpoints(DebugAddress address) const {
  std::vector<int> numbers;
  for (const DebugBreakpoint& breakpoint : breakpoints_) {
    if (absl::c_binary_search(breakpoint.addresses, address)) {
      numbers.push_back(breakpoint.number);
    }
  }
  return numbers;
}

DebugBreakpoint* Debugger::FindBreakpoint(int number) {
  auto it = absl::c_find_if(breakpoints_,
                            [number](const DebugBreakpoint& breakpoint) {
                              return HasNumber(breakpoint, number);
                            });
  return it != breakpoints_.end() ? &*it : nullptr;
}

void Debugger::UpdateBreakpoints() {
  for (std::vector<CoreBreakpoint>& list : core_breakpoints_) {
    list.clear();
  }
  for (DebugBreakpoint& breakpoint : breakpoints_) {
    // Each breakpoint's location was valid when it was added, so it resolves.
    breakpoint.addresses = *Resolve(breakpoint.location);
    if (!breakpoint.enabled) {
      continue;
    }
    const bool absolute =
        std::holds_alternative<DebugAddress>(breakpoint.location);
    for (const DebugAddress& address : breakpoint.addresses) {
      uint8_t cores = kAllCores;
      if (breakpoint.cores.has_value()) {
        cores = *breakpoint.cores;
      } else if (!absolute) {
        // A relative location resolves only to addresses in its modules.
        cores = modules_.find(FindSegment(address)->module)->second.cores;
      }
      for (int core = 0; core < kMaxCores; ++core) {
        if ((cores & (1 << core)) != 0) {
          core_breakpoints_[core].push_back({address, breakpoint.number});
        }
      }
    }
  }

  // The lowest number at each address sorts first, which is the one unique
  // keeps.
  for (std::vector<CoreBreakpoint>& list : core_breakpoints_) {
    absl::c_sort(list, [](const CoreBreakpoint& a, const CoreBreakpoint& b) {
      return std::tie(a.address, a.number) < std::tie(b.address, b.number);
    });
    list.erase(
        std::unique(list.begin(), list.end(),
                    [](const CoreBreakpoint& a, const CoreBreakpoint& b) {
                      return a.address == b.address;
                    }),
        list.end());
  }
  UpdateTraps();
}

void Debugger::UpdateTraps() {
  if (processor_ == nullptr) {
    return;
  }
  uint8_t cores = break_cores_ | next_break_cores_;
  for (int core = 0; core < kMaxCores; ++core) {
    if (!core_breakpoints_[core].empty() ||
        steps_[core].kind != CoreStep::Kind::kNone) {
      cores |= static_cast<uint8_t>(1 << core);
    }
  }
  processor_->SetTrap(cores, true);
  processor_->SetTrap(static_cast<uint8_t>(~cores), false);
}

//------------------------------------------------------------------------------
// Execution
//------------------------------------------------------------------------------

void Debugger::BreakAll() {
  CHECK(processor_ != nullptr) << "The debugger isn't attached";
  for (int core = 0; core < processor_->GetNumCores(); ++core) {
    Break(core);
  }
}

void Debugger::Break(int core) {
  CHECK(processor_ != nullptr) << "The debugger isn't attached";
  CHECK(core >= 0 && core < processor_->GetNumCores());
  const uint8_t bit = static_cast<uint8_t>(1 << core);
  if (stops_.empty()) {
    break_cores_ |= bit;
  } else {
    next_break_cores_ |= bit;
  }
  UpdateTraps();
}

void Debugger::Step(int core) { StartStep(core, CoreStep::Kind::kStep); }

void Debugger::StepOver(int core) { StartStep(core, CoreStep::Kind::kOver); }

void Debugger::StepOut(int core) { StartStep(core, CoreStep::Kind::kOut); }

void Debugger::Continue() { EndStop(); }

DebugStops Debugger::GetStops() const {
  if (processor_ == nullptr || processor_->GetStoppedCores() == 0) {
    return {};
  }
  return stops_;
}

void Debugger::EndStop() {
  if (stops_.empty()) {
    return;
  }
  stops_.clear();
  steps_ = {};
  break_cores_ = next_break_cores_;
  next_break_cores_ = 0;
  UpdateTraps();
}

void Debugger::StartStep(int core, CoreStep::Kind kind) {
  CHECK(processor_ != nullptr) << "The debugger isn't attached";
  CHECK(core >= 0 && core < processor_->GetNumCores());
  EndStop();
  steps_[core] = {.kind = kind};

  // A core at its fetch, stopped or waiting for its CODE lock, fetches without
  // trapping (again), so the step starts there now, at BC + IP.
  const CpuCore* const cpu_core = processor_->GetCore(core);
  const CpuCore::State state = cpu_core->GetState();
  if (state == CpuCore::State::kTrap ||
      state == CpuCore::State::kFetchInstruction) {
    CpuCore::Registers registers;
    cpu_core->GetRegisters(registers);
    RecordStepStart(core,
                    {CpuCore::Banks::FromWord(registers[CpuCore::MB]).code,
                     static_cast<uint16_t>(registers[CpuCore::BC] +
                                           registers[CpuCore::IP])});
  }
  UpdateTraps();
}

void Debugger::RecordStepStart(int core, DebugAddress address) {
  CoreStep& step = steps_[core];
  CpuCore::Registers registers;
  processor_->GetCore(core)->GetRegisters(registers);
  const int size = Disassemble(core, address, 1)[0].size;
  step.started = true;
  step.next = {address.bank, static_cast<uint16_t>(address.address + size)};
  step.sp = registers[CpuCore::SP];
}

bool Debugger::ShouldStop(int core, int bank, uint16_t address) {
  // The processor was run again since it stopped, without a call that ends the
  // stop, so the stop ends now, before anything armed before it can stop it.
  if (!stops_.empty() && processor_->GetStoppedCores() == 0) {
    EndStop();
  }
  std::optional<DebugStop> stop = FindStop(core, {bank, address});
  if (!stop.has_value()) {
    return false;
  }
  stop->core = core;
  stops_.push_back(*stop);
  return true;
}

std::optional<DebugStop> Debugger::FindStop(int core, DebugAddress address) {
  if ((break_cores_ & (1 << core)) != 0) {
    return DebugStop{.reason = DebugStop::Reason::kBreak};
  }
  const std::vector<CoreBreakpoint>& breakpoints = core_breakpoints_[core];
  auto it = absl::c_lower_bound(
      breakpoints, address,
      [](const CoreBreakpoint& breakpoint, const DebugAddress& value) {
        return breakpoint.address < value;
      });
  if (it != breakpoints.end() && it->address == address) {
    return DebugStop{.reason = DebugStop::Reason::kBreakpoint,
                     .breakpoint = it->number};
  }
  if (IsStepDone(core, address)) {
    return DebugStop{.reason = DebugStop::Reason::kStep};
  }
  return std::nullopt;
}

bool Debugger::IsStepDone(int core, DebugAddress address) {
  const CoreStep& step = steps_[core];
  if (step.kind == CoreStep::Kind::kNone) {
    return false;
  }
  if (!step.started) {
    RecordStepStart(core, address);
    return false;
  }
  if (step.kind == CoreStep::Kind::kStep) {
    return true;
  }
  CpuCore::Registers registers;
  processor_->GetCore(core)->GetRegisters(registers);
  const uint16_t sp = registers[CpuCore::SP];
  if (step.kind == CoreStep::Kind::kOver) {
    return address == step.next || StackOffset(sp, step.sp) >= 0;
  }
  if (StackOffset(sp, step.sp) <= 0) {
    return false;
  }
  const int stack_bank = CpuCore::Banks::FromWord(registers[CpuCore::MB]).stack;
  const uint16_t popped = ReadWord(
      stack_bank, static_cast<uint16_t>(registers[CpuCore::BS] + sp - 1));
  return popped == registers[CpuCore::IP];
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
