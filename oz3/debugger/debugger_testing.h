// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_DEBUGGER_DEBUGGER_TESTING_H_
#define OZ3_DEBUGGER_DEBUGGER_TESTING_H_

#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/log/check.h"
#include "gb/file/file_system.h"
#include "gb/file/memory_file_protocol.h"
#include "gtest/gtest.h"
#include "oz3/asm/program_assembler.h"
#include "oz3/core/processor.h"
#include "oz3/core/processor_config.h"
#include "oz3/debugger/debugger.h"
#include "oz3/instructions/default_instruction_set.h"
#include "oz3/program/program_loader.h"
#include "oz3/syntax/instruction_set_syntax.h"

namespace oz3 {

//==============================================================================
// DebuggerTestBase
//==============================================================================

// Fails the test for each of `errors`, and returns `program`, which must not be
// null.
inline std::unique_ptr<AsmProgram> CheckAssembled(
    std::unique_ptr<AsmProgram> program,
    const std::vector<gb::ParseError>& errors) {
  for (const gb::ParseError& error : errors) {
    ADD_FAILURE() << error.FormatMessage();
  }
  CHECK(program != nullptr);
  return program;
}

// The base of the debugger's tests: a debugger, and a processor with two banks
// and two cores running the default instruction set, with a loader for it, and
// a memory file system ("mem:/") to assemble programs from.
class DebuggerTestBase : public ::testing::Test {
 protected:
  DebuggerTestBase()
      : syntax_(InstructionSetSyntax::Create(
            GetDefaultInstructionSetDef(), GetDefaultInstructionSet().get())) {
    CHECK(syntax_ != nullptr);
    file_system_.Register(std::make_unique<gb::MemoryFileProtocol>());
    MakeProcessor();
  }

  // Replaces the processor, and its loader, with new ones.
  void MakeProcessor() {
    loader_ = nullptr;
    processor_ = std::make_unique<Processor>(
        ProcessorConfig::MultiBankMultiCore(2, 2, GetDefaultInstructionSet()));
    loader_ = std::make_unique<ProgramLoader>(processor_.get());
  }

  // Attaches the debugger, with the default instruction set's syntax on every
  // core.
  void Attach() {
    debugger_.Attach(processor_.get(),
                     {{DebugSyntax{.syntax = syntax_.get()}}});
  }

  // Assembles `text`, which must assemble.
  std::unique_ptr<AsmProgram> Assemble(std::string_view text) {
    std::vector<gb::ParseError> errors;
    return CheckAssembled(AssembleProgram(*syntax_, std::string(text), &errors),
                          errors);
  }

  // Assembles the program file at `path`, which must assemble.
  std::unique_ptr<AsmProgram> AssembleFile(std::string_view path) {
    std::vector<gb::ParseError> errors;
    return CheckAssembled(
        AssembleProgramFile(*syntax_, file_system_, path, &errors), errors);
  }

  // Loads `program`, which must load, and returns its handle.
  ProgramLoader::Handle LoadProgram(const AsmProgram& program) {
    const ProgramLoader::Handle handle = loader_->Load(program.GetProgram());
    CHECK(handle != ProgramLoader::kInvalidHandle);
    return handle;
  }

  // Returns `program`, loaded as `handle`, as a module named `name`, with its
  // map.
  DebugModule MakeModule(const AsmProgram& program,
                         ProgramLoader::Handle handle, std::string_view name,
                         uint8_t cores = kAllCores) {
    return MakeDebugModule(
        name, program.GetProgram(), *loader_->GetProgram(handle),
        std::make_shared<ProgramMap>(program.GetMap()), cores);
  }

  std::unique_ptr<InstructionSetSyntax> syntax_;
  gb::FileSystem file_system_;
  std::unique_ptr<Processor> processor_;
  std::unique_ptr<ProgramLoader> loader_;
  Debugger debugger_;
};

//==============================================================================
// Locations
//==============================================================================

inline DebugLabel Label(std::string_view label, int offset = 0,
                        std::optional<std::string> module = std::nullopt) {
  return DebugLabel{.module = std::move(module),
                    .label = std::string(label),
                    .offset = offset};
}

inline DebugLine Line(std::string_view file, int line,
                      std::optional<std::string> module = std::nullopt) {
  return DebugLine{
      .module = std::move(module), .file = std::string(file), .line = line};
}

inline DebugSegmentOffset Segment(
    int segment, int offset, std::optional<std::string> module = std::nullopt) {
  return DebugSegmentOffset{
      .module = std::move(module), .segment = segment, .offset = offset};
}

// Returns the address `offset` words into `segment`.
inline DebugAddress At(const DebugSegment& segment, int offset) {
  return {segment.bank, static_cast<uint16_t>(segment.address + offset)};
}

}  // namespace oz3

#endif  // OZ3_DEBUGGER_DEBUGGER_TESTING_H_
