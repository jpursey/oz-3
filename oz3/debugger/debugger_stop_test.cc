// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/debugger/debugger.h"

#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

#include "absl/log/check.h"
#include "gb/file/file_system.h"
#include "gb/file/memory_file_protocol.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/asm/program_assembler.h"
#include "oz3/core/cpu_core.h"
#include "oz3/core/processor.h"
#include "oz3/core/processor_config.h"
#include "oz3/instructions/default_instruction_set.h"
#include "oz3/program/program_loader.h"
#include "oz3/syntax/instruction_set_syntax.h"

namespace oz3 {
namespace {

using ::testing::ElementsAre;
using ::testing::IsEmpty;
using ::testing::Not;

constexpr DebugStop::Reason kBreakpoint = DebugStop::Reason::kBreakpoint;
constexpr DebugStop::Reason kStep = DebugStop::Reason::kStep;
constexpr DebugStop::Reason kBreak = DebugStop::Reason::kBreak;

// The most cycles a test runs the processor for to reach a stop.
constexpr Cycles kMaxCycles = 10000;

// A program that calls functions in several ways, each returning to a label
// after the call.
constexpr std::string_view kCallProgram =
    ".STACK 32\n"
    "MAIN: MVQ R0, 1\n"
    "CALL_PLAIN: CALL PLAIN\n"
    "AFTER_PLAIN: MVQ R1, 2\n"
    "CALL_FRAME: CALL FRAME\n"
    "AFTER_FRAME: NOP\n"
    "CALL_ARGS: CALL ARGS\n"
    "AFTER_ARGS: NOP\n"
    "CALL_COND: CALL COND\n"
    "AFTER_COND: NOP\n"
    "JUMP: JP TARGET\n"
    "  NOP\n"
    "TARGET: PUSH.W R0\n"
    "AFTER_PUSH: POP.W R1\n"
    "END: JP END\n"
    "PLAIN: MVQ R2, 3\n"
    "PLAIN_RET: RET\n"
    "FRAME: FBGN\n"
    "  PUSH.W R0\n"
    "FRAME_BODY: MVQ R3, 4\n"
    "FRAME_END: FEND\n"
    "  RET\n"
    "ARGS: PUSH.W R0\n"
    "  PUSH.W R1\n"
    "  RET.A 2\n"
    "COND: MVQ R4, 0\n"
    "  CMP.W R4, R4\n"
    "  RETC NZ\n"
    "  RETC Z\n";

// A program that loops, handling interrupt 1.
constexpr std::string_view kInterruptProgram =
    ".STACK 32\n"
    "MAIN: SETI 1, HANDLER\n"
    "  EI\n"
    "LOOP: NOP\n"
    "LOOP_JUMP: JP LOOP\n"
    "HANDLER: MVQ R5, 1\n"
    "  IRT\n";

// A program that counts in a loop.
constexpr std::string_view kLoopProgram =
    ".STACK 32\n"
    ".INSTANCES 2\n"
    ".SEGMENT code CODE\n"
    "MAIN: MVQ R0, 0\n"
    "LOOP: ADQ.W R0, 1\n"
    "  JP LOOP\n"
    ".SEGMENT stack STACK INSTANCE\n";

class DebuggerStopTest : public ::testing::Test {
 protected:
  DebuggerStopTest()
      : syntax_(InstructionSetSyntax::Create(
            GetDefaultInstructionSetDef(), GetDefaultInstructionSet().get())) {
    CHECK(syntax_ != nullptr);
    file_system_.Register(std::make_unique<gb::MemoryFileProtocol>());
    MakeProcessor();
  }

  // Replaces the processor with a new one, with two banks and two cores.
  void MakeProcessor() {
    loader_ = nullptr;
    processor_ = std::make_unique<Processor>(
        ProcessorConfig::MultiBankMultiCore(2, 2, GetDefaultInstructionSet()));
    loader_ = std::make_unique<ProgramLoader>(processor_.get());
  }

  void Attach() {
    debugger_.Attach(processor_.get(),
                     {{DebugSyntax{.syntax = syntax_.get()}}});
  }

  // Assembles `text`, which must assemble.
  std::unique_ptr<AsmProgram> Assemble(std::string_view text) {
    std::vector<gb::ParseError> errors;
    std::unique_ptr<AsmProgram> program =
        AssembleProgram(*syntax_, std::string(text), &errors);
    for (const gb::ParseError& error : errors) {
      ADD_FAILURE() << error.FormatMessage();
    }
    CHECK(program != nullptr);
    return program;
  }

  // Assembles the program file at `path`, which must assemble.
  std::unique_ptr<AsmProgram> AssembleFile(std::string_view path) {
    std::vector<gb::ParseError> errors;
    std::unique_ptr<AsmProgram> program =
        AssembleProgramFile(*syntax_, file_system_, path, &errors);
    for (const gb::ParseError& error : errors) {
      ADD_FAILURE() << error.FormatMessage();
    }
    CHECK(program != nullptr);
    return program;
  }

  // Loads `program`, which must load, and returns its handle.
  ProgramLoader::Handle Load(const AsmProgram& program) {
    const ProgramLoader::Handle handle = loader_->Load(program.GetProgram());
    CHECK(handle != ProgramLoader::kInvalidHandle);
    return handle;
  }

  // Adds `program`, loaded as `handle`, as the module `id`, named `name`.
  void AddModule(int id, const AsmProgram& program,
                 ProgramLoader::Handle handle, std::string_view name,
                 uint8_t cores = kAllCores) {
    ASSERT_TRUE(debugger_
                    .AddModule(id, MakeDebugModule(name, program.GetProgram(),
                                                   *loader_->GetProgram(handle),
                                                   std::make_shared<ProgramMap>(
                                                       program.GetMap()),
                                                   cores))
                    .ok());
  }

  // Loads `program`, adds it as the module `id`, named `name`, and returns its
  // handle.
  ProgramLoader::Handle LoadModule(int id, const AsmProgram& program,
                                   std::string_view name,
                                   uint8_t cores = kAllCores) {
    const ProgramLoader::Handle handle = Load(program);
    AddModule(id, program, handle, name, cores);
    return handle;
  }

  // Starts `core` running the program loaded as `handle`.
  void Start(int core, ProgramLoader::Handle handle, int instance = 0) {
    CpuCore* cpu_core = processor_->GetCore(core);
    std::unique_ptr<Lock> lock = cpu_core->RequestLock();
    CHECK(lock->IsLocked());
    cpu_core->Reset(*lock, loader_->GetResetParams(handle, instance));
  }

  // Runs the processor until it stops, for at most `cycles`, and returns why
  // it stopped.
  DebugStops Run(Cycles cycles = kMaxCycles) {
    processor_->Execute(cycles);
    return debugger_.GetStops();
  }

  // Returns the only address `label` resolves to.
  DebugAddress Address(std::string_view label, int offset = 0,
                       std::optional<std::string> module = std::nullopt) {
    absl::StatusOr<std::vector<DebugAddress>> addresses =
        debugger_.Resolve(DebugLabel{.module = std::move(module),
                                     .label = std::string(label),
                                     .offset = offset});
    CHECK(addresses.ok() && addresses->size() == 1) << label;
    return addresses->front();
  }

  // Returns where `core` is stopped, or bank -1 if it isn't.
  DebugAddress StoppedAt(int core) {
    const CpuCore* cpu_core = processor_->GetCore(core);
    if (cpu_core->GetState() != CpuCore::State::kTrap) {
      return {-1, 0};
    }
    return {cpu_core->GetTrapBank(), cpu_core->GetTrapAddress()};
  }

  // Returns register `reg` of `core`.
  uint16_t Register(int core, int reg) {
    CpuCore::Registers registers;
    processor_->GetCore(core)->GetRegisters(registers);
    return registers[reg];
  }

  // Adds a breakpoint, which must be added, and returns its number.
  int AddBreakpoint(DebugLocation location,
                    std::optional<uint8_t> cores = std::nullopt) {
    absl::StatusOr<int> number =
        debugger_.AddBreakpoint(std::move(location), cores);
    CHECK(number.ok()) << number.status();
    return *number;
  }

  // Runs the program `text` on core 0 as the module "A", and stops it at
  // `label`, which removes the breakpoint there.
  void RunTo(std::string_view text, std::string_view label) {
    program_ = Assemble(text);
    Start(0, LoadModule(1, *program_, "A"));
    const int breakpoint =
        AddBreakpoint(DebugLabel{.label = std::string(label)});
    ASSERT_THAT(Run(), ElementsAre(DebugStop{0, kBreakpoint, breakpoint}));
    ASSERT_EQ(StoppedAt(0), Address(label));
    ASSERT_TRUE(debugger_.RemoveBreakpoint(breakpoint));
  }

  std::unique_ptr<InstructionSetSyntax> syntax_;
  gb::FileSystem file_system_;
  std::unique_ptr<Processor> processor_;
  std::unique_ptr<ProgramLoader> loader_;
  std::unique_ptr<AsmProgram> program_;
  Debugger debugger_;
};

DebugLabel Label(std::string_view label, int offset = 0,
                 std::optional<std::string> module = std::nullopt) {
  return DebugLabel{.module = std::move(module),
                    .label = std::string(label),
                    .offset = offset};
}

DebugLine Line(std::string_view file, int line) {
  return DebugLine{.file = std::string(file), .line = line};
}

//==============================================================================
// Breakpoints
//==============================================================================

TEST_F(DebuggerStopTest, BreakpointsByEachKindOfLocation) {
  Attach();
  ASSERT_TRUE(file_system_.WriteFile("mem:/a.oza",
                                     ".STACK 32\n"         // 1
                                     "MAIN: NOP\n"         // 2
                                     "  MVQ R0, 1\n"       // 3
                                     "LABEL: MVQ R1, 2\n"  // 4
                                     "  NOP\n"             // 5
                                     "  NOP\n"             // 6
                                     "END: JP END\n"));    // 7
  std::unique_ptr<AsmProgram> program = AssembleFile("mem:/a.oza");
  Start(0, LoadModule(1, *program, "A"));
  const DebugAddress main = Address("MAIN");
  const DebugAddress at_main_1 = {main.bank,
                                  static_cast<uint16_t>(main.address + 1)};

  // Added out of the order they stop in. Each stops once.
  const int line = AddBreakpoint(Line("a.oza", 5));
  const int offset =
      AddBreakpoint(DebugSegmentOffset{.segment = 0, .offset = 1});
  const int address = AddBreakpoint(main);
  const int label = AddBreakpoint(Label("LABEL"));
  EXPECT_THAT(
      debugger_.GetBreakpoints(),
      ElementsAre(DebugBreakpoint{.number = line,
                                  .location = Line("a.oza", 5),
                                  .addresses = {Address("LABEL", 1)}},
                  DebugBreakpoint{
                      .number = offset,
                      .location = DebugSegmentOffset{.segment = 0, .offset = 1},
                      .addresses = {at_main_1}},
                  DebugBreakpoint{
                      .number = address, .location = main, .addresses = {main}},
                  DebugBreakpoint{.number = label,
                                  .location = Label("LABEL"),
                                  .addresses = {Address("LABEL")}}));
  EXPECT_THAT(debugger_.FindBreakpoints(main), ElementsAre(address));
  EXPECT_THAT(debugger_.FindBreakpoints(Address("END")), IsEmpty());

  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kBreakpoint, address}));
  EXPECT_EQ(StoppedAt(0), main);
  debugger_.Continue();
  EXPECT_THAT(debugger_.GetStops(), IsEmpty());
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kBreakpoint, offset}));
  EXPECT_EQ(StoppedAt(0), at_main_1);
  debugger_.Continue();
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kBreakpoint, label}));
  EXPECT_EQ(StoppedAt(0), Address("LABEL"));
  debugger_.Continue();
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kBreakpoint, line}));
  EXPECT_EQ(StoppedAt(0), Address("LABEL", 1));
  debugger_.Continue();
  EXPECT_THAT(Run(), IsEmpty());
  EXPECT_EQ(Register(0, CpuCore::R1), 2);
}

TEST_F(DebuggerStopTest, LowestNumberedBreakpointAtAnAddressStops) {
  Attach();
  RunTo(kLoopProgram, "MAIN");
  const int first = AddBreakpoint(Label("LOOP"));
  const int second = AddBreakpoint(Address("LOOP"));
  EXPECT_THAT(debugger_.FindBreakpoints(Address("LOOP")),
              ElementsAre(first, second));
  debugger_.Continue();
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kBreakpoint, first}));
  ASSERT_TRUE(debugger_.RemoveBreakpoint(first));
  debugger_.Continue();
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kBreakpoint, second}));
}

TEST_F(DebuggerStopTest, AddInvalidBreakpointFails) {
  Attach();
  EXPECT_FALSE(debugger_.AddBreakpoint(DebugAddress{.bank = -1}).ok());
  EXPECT_FALSE(debugger_.AddBreakpoint(Line("a.oza", 0)).ok());
  EXPECT_FALSE(debugger_.AddBreakpoint(DebugAddress{}, 0).ok());
  EXPECT_THAT(debugger_.GetBreakpoints(), IsEmpty());
  EXPECT_FALSE(debugger_.RemoveBreakpoint(1));
  EXPECT_FALSE(debugger_.EnableBreakpoint(1, false));

  // Numbers aren't reused.
  EXPECT_EQ(AddBreakpoint(DebugAddress{}), 1);
  EXPECT_TRUE(debugger_.RemoveBreakpoint(1));
  EXPECT_EQ(AddBreakpoint(DebugAddress{}), 2);
}

TEST_F(DebuggerStopTest, PendingBreakpointSetByModuleAddedLater) {
  Attach();
  std::unique_ptr<AsmProgram> program = Assemble(kLoopProgram);
  const ProgramLoader::Handle handle = Load(*program);
  Start(0, handle);
  const int breakpoint = AddBreakpoint(Label("LOOP", 0, "A"));
  EXPECT_THAT(debugger_.GetBreakpoints()[0].addresses, IsEmpty());
  EXPECT_THAT(Run(100), IsEmpty());

  AddModule(1, *program, handle, "a");
  EXPECT_THAT(debugger_.GetBreakpoints()[0].addresses,
              ElementsAre(Address("LOOP")));
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kBreakpoint, breakpoint}));

  // Removing the module leaves it pending again.
  debugger_.RemoveModule(1);
  EXPECT_THAT(debugger_.GetBreakpoints()[0].addresses, IsEmpty());
  debugger_.Continue();
  EXPECT_THAT(Run(100), IsEmpty());
}

TEST_F(DebuggerStopTest, RelativeBreakpointFollowsModuleReloadedElsewhere) {
  Attach();
  std::unique_ptr<AsmProgram> program = Assemble(kLoopProgram);
  LoadModule(1, *program, "A");
  const int breakpoint = AddBreakpoint(Label("LOOP"));
  const DebugAddress first = Address("LOOP");

  // The program loads again where it doesn't overlap the first, with a new id.
  const ProgramLoader::Handle handle = Load(*program);
  debugger_.RemoveModule(1);
  AddModule(2, *program, handle, "A");
  const DebugAddress second = Address("LOOP");
  ASSERT_NE(second, first);
  EXPECT_THAT(debugger_.GetBreakpoints()[0].addresses, ElementsAre(second));
  Start(0, handle);
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kBreakpoint, breakpoint}));
  EXPECT_EQ(StoppedAt(0), second);
}

TEST_F(DebuggerStopTest, BreakpointsFollowModuleReassembled) {
  Attach();
  ASSERT_TRUE(file_system_.WriteFile("mem:/a.oza",
                                     ".STACK 32\n"  // 1
                                     "MAIN: NOP\n"  // 2
                                     "LOOP: NOP\n"  // 3
                                     "  JP LOOP\n"  // 4
                                     "  NOP\n"));   // 5
  std::unique_ptr<AsmProgram> first = AssembleFile("mem:/a.oza");
  LoadModule(1, *first, "A");
  const int label = AddBreakpoint(Label("LOOP"));
  const int line = AddBreakpoint(Line("a.oza", 4));
  const int last_line = AddBreakpoint(Line("a.oza", 5));
  const DebugAddress loop = Address("LOOP");
  const std::vector<DebugBreakpoint> before = debugger_.GetBreakpoints();
  EXPECT_THAT(before[0].addresses, ElementsAre(loop));
  EXPECT_THAT(before[1].addresses, ElementsAre(Address("LOOP", 1)));
  EXPECT_THAT(before[2].addresses, ElementsAre(Address("LOOP", 3)));

  // Code added before them moves them, and the line with no statement after it
  // any more leaves its breakpoint pending.
  ASSERT_TRUE(file_system_.WriteFile("mem:/a.oza",
                                     ".STACK 32\n"     // 1
                                     "MAIN: NOP\n"     // 2
                                     "  NOP\n"         // 3
                                     "LOOP: NOP\n"     // 4
                                     "  JP LOOP\n"));  // 5
  std::unique_ptr<AsmProgram> second = AssembleFile("mem:/a.oza");
  const ProgramLoader::Handle handle = Load(*second);
  AddModule(1, *second, handle, "A");
  const std::vector<DebugBreakpoint> after = debugger_.GetBreakpoints();
  EXPECT_THAT(after[0].addresses, ElementsAre(Address("LOOP")));
  EXPECT_THAT(after[1].addresses, ElementsAre(Address("LOOP")));
  EXPECT_THAT(after[2].addresses, ElementsAre(Address("LOOP", 1)));
  EXPECT_NE(Address("LOOP"), loop);

  Start(0, handle);
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kBreakpoint, label}));
  ASSERT_TRUE(debugger_.EnableBreakpoint(label, false));
  ASSERT_TRUE(debugger_.EnableBreakpoint(line, false));
  debugger_.Continue();
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kBreakpoint, last_line}));
  EXPECT_EQ(StoppedAt(0), Address("LOOP", 1));
}

TEST_F(DebuggerStopTest, BreakpointStopsOnlyItsModulesCores) {
  Attach();
  std::unique_ptr<AsmProgram> program = Assemble(kLoopProgram);
  const ProgramLoader::Handle handle = LoadModule(1, *program, "A", 0b10);
  Start(0, handle, 0);
  Start(1, handle, 1);
  const int breakpoint = AddBreakpoint(Label("LOOP"));
  for (int i = 0; i < 3; ++i) {
    EXPECT_THAT(Run(), ElementsAre(DebugStop{1, kBreakpoint, breakpoint}));
    debugger_.Continue();
  }

  // Given cores, it stops those instead.
  ASSERT_TRUE(debugger_.RemoveBreakpoint(breakpoint));
  const int on_core_0 = AddBreakpoint(Label("LOOP"), 0b01);
  for (int i = 0; i < 3; ++i) {
    EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kBreakpoint, on_core_0}));
    debugger_.Continue();
  }

  // An absolute one stops every core.
  ASSERT_TRUE(debugger_.RemoveBreakpoint(on_core_0));
  const int absolute = AddBreakpoint(Address("LOOP"));
  bool stopped[2] = {};
  for (int i = 0; i < 4; ++i) {
    for (const DebugStop& stop : Run()) {
      EXPECT_EQ(stop.breakpoint, absolute);
      stopped[stop.core] = true;
    }
    debugger_.Continue();
  }
  EXPECT_TRUE(stopped[0]);
  EXPECT_TRUE(stopped[1]);
}

TEST_F(DebuggerStopTest, TwoCoresStopAtOnce) {
  Attach();

  // The first copy's stack fills most of a bank, so the second is in the other
  // bank, and the cores never wait for each other's code.
  std::unique_ptr<AsmProgram> program = Assemble(
      ".STACK 40000\n"
      "MAIN: NOP\n"
      "LOOP: JP LOOP\n");
  const ProgramLoader::Handle first = LoadModule(1, *program, "A");
  const ProgramLoader::Handle second = LoadModule(2, *program, "B");
  ASSERT_NE(Address("MAIN", 0, "A").bank, Address("MAIN", 0, "B").bank);
  Start(0, first);
  Start(1, second);
  const int breakpoint = AddBreakpoint(Label("MAIN"));
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kBreakpoint, breakpoint},
                                 DebugStop{1, kBreakpoint, breakpoint}));
  EXPECT_EQ(processor_->GetStoppedCores(), 0b11);
  EXPECT_EQ(processor_->GetCycles(), 1);
}

TEST_F(DebuggerStopTest, DisabledBreakpointStopsNothing) {
  Attach();
  RunTo(kLoopProgram, "MAIN");
  const int breakpoint = AddBreakpoint(Label("LOOP"));
  ASSERT_TRUE(debugger_.EnableBreakpoint(breakpoint, false));
  EXPECT_THAT(debugger_.GetBreakpoints(),
              ElementsAre(DebugBreakpoint{.number = breakpoint,
                                          .location = Label("LOOP"),
                                          .enabled = false,
                                          .addresses = {Address("LOOP")}}));
  EXPECT_THAT(debugger_.FindBreakpoints(Address("LOOP")),
              ElementsAre(breakpoint));
  debugger_.Continue();
  EXPECT_THAT(Run(1000), IsEmpty());
  const uint16_t count = Register(0, CpuCore::R0);
  EXPECT_GT(count, 10);

  ASSERT_TRUE(debugger_.EnableBreakpoint(breakpoint, true));
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kBreakpoint, breakpoint}));
}

TEST_F(DebuggerStopTest, BreakpointsStopProcessorAttachedLater) {
  Attach();
  const int label = AddBreakpoint(Label("LOOP"));
  const int address = AddBreakpoint(DebugAddress{1, 0x1234});
  debugger_.Detach();
  EXPECT_THAT(debugger_.GetBreakpoints()[0].addresses, IsEmpty());
  EXPECT_THAT(debugger_.GetBreakpoints()[1].addresses,
              ElementsAre(DebugAddress{1, 0x1234}));
  MakeProcessor();
  Attach();
  RunTo(kLoopProgram, "MAIN");
  debugger_.Continue();
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kBreakpoint, label}));
  EXPECT_THAT(debugger_.GetBreakpoints()[1].number, address);
}

TEST_F(DebuggerStopTest, DetachClearsTraps) {
  Attach();
  RunTo(kLoopProgram, "MAIN");
  AddBreakpoint(Label("LOOP"));
  debugger_.Step(1);
  debugger_.Detach();

  // With no handler, a trap left set would stop the processor.
  EXPECT_EQ(processor_->Execute(1000), 1000);
  EXPECT_EQ(processor_->GetStoppedCores(), 0);
}

TEST_F(DebuggerStopTest, RunsCycleForCycleAsWithoutBreakpoints) {
  std::unique_ptr<AsmProgram> program = Assemble(kLoopProgram);
  constexpr Cycles kRunCycles = 3000;

  // Both cores count in the program's loop, contending for its bank.
  std::vector<CpuCore::Registers> without(2);
  ProgramLoader::Handle handle = Load(*program);
  Start(0, handle, 0);
  Start(1, handle, 1);
  ASSERT_EQ(processor_->Execute(kRunCycles), kRunCycles);
  for (int core = 0; core < 2; ++core) {
    processor_->GetCore(core)->GetRegisters(without[core]);
  }
  EXPECT_GT(without[0][CpuCore::R0], 100);

  MakeProcessor();
  Attach();
  handle = LoadModule(1, *program, "A");
  Start(0, handle, 0);
  Start(1, handle, 1);
  const int breakpoint = AddBreakpoint(Label("LOOP"));

  // The breakpoint is removed before the end, so no core has just stopped
  // there, with its step of the cycle unfinished.
  int stops = 0;
  Cycles cycles = 0;
  while (cycles < kRunCycles - 100) {
    cycles += processor_->Execute(kRunCycles - 100 - cycles);
    if (!debugger_.GetStops().empty()) {
      ++stops;
    }
    debugger_.Continue();
  }
  EXPECT_GT(stops, 100);
  ASSERT_TRUE(debugger_.RemoveBreakpoint(breakpoint));
  ASSERT_EQ(processor_->Execute(100), 100);
  ASSERT_EQ(processor_->GetCycles(), kRunCycles);
  for (int core = 0; core < 2; ++core) {
    CpuCore::Registers with;
    processor_->GetCore(core)->GetRegisters(with);
    EXPECT_EQ(with, without[core]) << "Core " << core;
  }
}

//==============================================================================
// Breaks
//==============================================================================

TEST_F(DebuggerStopTest, BreakAllStopsAtTheNextInstructionAnyCoreRuns) {
  Attach();
  std::unique_ptr<AsmProgram> program = Assemble(kLoopProgram);
  const ProgramLoader::Handle handle = LoadModule(1, *program, "A");
  Start(0, handle, 0);
  Start(1, handle, 1);
  ASSERT_THAT(Run(100), IsEmpty());
  debugger_.BreakAll();
  const DebugStops stops = Run(100);
  ASSERT_THAT(stops, Not(IsEmpty()));
  for (const DebugStop& stop : stops) {
    EXPECT_EQ(stop.reason, kBreak);
    EXPECT_NE(StoppedAt(stop.core).bank, -1);
  }

  // The stop ends the break on every core.
  debugger_.Continue();
  EXPECT_THAT(Run(1000), IsEmpty());
}

TEST_F(DebuggerStopTest, BreakForOneCoreWhileEveryCoreWaits) {
  Attach();
  std::unique_ptr<AsmProgram> program = Assemble(
      ".STACK 32\n"
      ".INSTANCES 2\n"
      ".SEGMENT code CODE\n"
      "MAIN: MOV.LW R0, 500\n"
      "  WAIT R0\n"
      "AFTER: JP AFTER\n"
      ".SEGMENT stack STACK INSTANCE\n");
  const ProgramLoader::Handle handle = LoadModule(1, *program, "A");
  Start(0, handle, 0);
  Start(1, handle, 1);
  ASSERT_THAT(Run(100), IsEmpty());
  ASSERT_EQ(processor_->GetCore(0)->GetState(), CpuCore::State::kWaiting);
  ASSERT_EQ(processor_->GetCore(1)->GetState(), CpuCore::State::kWaiting);

  // A waiting core fetches nothing, so it stops once its wait ends.
  debugger_.Break(1);
  EXPECT_THAT(Run(300), IsEmpty());
  EXPECT_THAT(Run(), ElementsAre(DebugStop{1, kBreak}));
  EXPECT_EQ(StoppedAt(1), Address("AFTER"));
}

TEST_F(DebuggerStopTest, BreakWhileStoppedStopsAfterTheStop) {
  Attach();
  RunTo(kLoopProgram, "MAIN");
  debugger_.Break(0);
  EXPECT_THAT(debugger_.GetStops(), ElementsAre(DebugStop{0, kBreakpoint, 1}));
  debugger_.Continue();
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kBreak}));
  EXPECT_EQ(StoppedAt(0), Address("LOOP"));
}

TEST_F(DebuggerStopTest, RunningOnWithoutContinueEndsTheStop) {
  Attach();
  RunTo(kLoopProgram, "MAIN");
  debugger_.Step(0);
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kStep}));

  // The step ended with the stop, so running on doesn't stop again.
  EXPECT_THAT(Run(1000), IsEmpty());
  EXPECT_THAT(debugger_.GetStops(), IsEmpty());
}

//==============================================================================
// Steps
//==============================================================================

TEST_F(DebuggerStopTest, StepRunsOneInstruction) {
  Attach();
  RunTo(kCallProgram, "MAIN");
  debugger_.Step(0);
  EXPECT_THAT(debugger_.GetStops(), IsEmpty());
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kStep}));
  EXPECT_EQ(StoppedAt(0), Address("CALL_PLAIN"));
  debugger_.Step(0);
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kStep}));
  EXPECT_EQ(StoppedAt(0), Address("PLAIN"));
}

TEST_F(DebuggerStopTest, StepWaitingCore) {
  Attach();
  std::unique_ptr<AsmProgram> program = Assemble(
      ".STACK 32\n"
      "MAIN: MOV.LW R0, 100\n"
      "  WAIT R0\n"
      "AFTER: NOP\n"
      "END: JP END\n");
  Start(0, LoadModule(1, *program, "A"));
  ASSERT_THAT(Run(50), IsEmpty());
  ASSERT_EQ(processor_->GetCore(0)->GetState(), CpuCore::State::kWaiting);

  // The instruction it steps is the first it fetches once the wait ends.
  debugger_.Step(0);
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kStep}));
  EXPECT_EQ(StoppedAt(0), Address("END"));
}

TEST_F(DebuggerStopTest, StepIntoInterrupt) {
  Attach();
  RunTo(kInterruptProgram, "LOOP");
  processor_->RaiseInterrupt(1, 0b1);
  debugger_.Step(0);
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kStep}));
  EXPECT_EQ(StoppedAt(0), Address("HANDLER"));
}

TEST_F(DebuggerStopTest, StepOverCall) {
  Attach();
  RunTo(kCallProgram, "CALL_PLAIN");
  debugger_.StepOver(0);
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kStep}));
  EXPECT_EQ(StoppedAt(0), Address("AFTER_PLAIN"));
  EXPECT_EQ(Register(0, CpuCore::R2), 3);
}

TEST_F(DebuggerStopTest, StepOverStopsAtBreakpointInCall) {
  Attach();
  RunTo(kCallProgram, "CALL_PLAIN");
  const int breakpoint = AddBreakpoint(Label("PLAIN_RET"));
  debugger_.StepOver(0);
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kBreakpoint, breakpoint}));
  EXPECT_EQ(StoppedAt(0), Address("PLAIN_RET"));
}

TEST_F(DebuggerStopTest, StepOverInterrupt) {
  Attach();
  RunTo(kInterruptProgram, "LOOP");
  processor_->RaiseInterrupt(1, 0b1);
  debugger_.StepOver(0);
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kStep}));
  EXPECT_EQ(StoppedAt(0), Address("LOOP_JUMP"));
  EXPECT_EQ(Register(0, CpuCore::R5), 1);
}

TEST_F(DebuggerStopTest, StepOverJump) {
  Attach();
  RunTo(kCallProgram, "JUMP");
  debugger_.StepOver(0);
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kStep}));
  EXPECT_EQ(StoppedAt(0), Address("TARGET"));
}

TEST_F(DebuggerStopTest, StepOverReturn) {
  Attach();
  RunTo(kCallProgram, "PLAIN_RET");
  debugger_.StepOver(0);
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kStep}));
  EXPECT_EQ(StoppedAt(0), Address("AFTER_PLAIN"));
}

TEST_F(DebuggerStopTest, StepOverPush) {
  Attach();
  RunTo(kCallProgram, "TARGET");
  debugger_.StepOver(0);
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kStep}));
  EXPECT_EQ(StoppedAt(0), Address("AFTER_PUSH"));
}

TEST_F(DebuggerStopTest, StepOutOfCall) {
  Attach();
  RunTo(kCallProgram, "PLAIN");
  debugger_.StepOut(0);
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kStep}));
  EXPECT_EQ(StoppedAt(0), Address("AFTER_PLAIN"));
}

TEST_F(DebuggerStopTest, StepOutOfCallWithFrame) {
  Attach();

  // FEND pops FP, which leaves SP above where the step started, but isn't a
  // return.
  RunTo(kCallProgram, "FRAME_BODY");
  debugger_.StepOut(0);
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kStep}));
  EXPECT_EQ(StoppedAt(0), Address("AFTER_FRAME"));
  EXPECT_EQ(Register(0, CpuCore::R3), 4);
}

TEST_F(DebuggerStopTest, StepOutOfCallWithArgs) {
  Attach();
  RunTo(kCallProgram, "ARGS");
  debugger_.StepOut(0);
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kStep}));
  EXPECT_EQ(StoppedAt(0), Address("AFTER_ARGS"));
}

TEST_F(DebuggerStopTest, StepOutOfConditionalReturn) {
  Attach();
  RunTo(kCallProgram, "COND");
  debugger_.StepOut(0);
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kStep}));
  EXPECT_EQ(StoppedAt(0), Address("AFTER_COND"));
}

TEST_F(DebuggerStopTest, StepOutOfInterrupt) {
  Attach();
  RunTo(kInterruptProgram, "LOOP_JUMP");
  processor_->RaiseInterrupt(1, 0b1);
  const int breakpoint = AddBreakpoint(Label("HANDLER"));
  debugger_.Continue();
  ASSERT_THAT(Run(), ElementsAre(DebugStop{0, kBreakpoint, breakpoint}));
  ASSERT_TRUE(debugger_.RemoveBreakpoint(breakpoint));

  // The interrupt came after the jump, so it returns to LOOP.
  debugger_.StepOut(0);
  EXPECT_THAT(Run(), ElementsAre(DebugStop{0, kStep}));
  EXPECT_EQ(StoppedAt(0), Address("LOOP"));
}

TEST_F(DebuggerStopTest, StepOutIgnoresPopsThatArentReturns) {
  Attach();

  // FEND and POP each raise SP above where the step started, but neither pops
  // IP, so the step never stops.
  RunTo(
      ".STACK 32\n"
      "MAIN: MVQ R0, 7\n"
      "  PUSH.W R0\n"
      "  FBGN\n"
      "OUT_FEND: FEND\n"
      "  POP.W R1\n"
      "END: JP END\n",
      "OUT_FEND");
  debugger_.StepOut(0);
  EXPECT_THAT(Run(1000), IsEmpty());
  EXPECT_EQ(Register(0, CpuCore::SP), 0);
  EXPECT_EQ(Register(0, CpuCore::R1), 7);
}

TEST_F(DebuggerStopTest, StepEndedByAnotherCoresBreakpoint) {
  Attach();

  // Core 0 calls a long loop, which core 1's breakpoint stops partway through.
  std::unique_ptr<AsmProgram> program = Assemble(
      ".STACK 32\n"
      "MAIN: CALL COUNT\n"
      "AFTER: JP AFTER\n"
      "COUNT: MOV.LW R0, 200\n"
      "COUNT_LOOP: SBQ.W R0, 1\n"
      "  JC NZ, COUNT_LOOP\n"
      "  RET\n");
  std::unique_ptr<AsmProgram> spin = Assemble(
      ".STACK 32\n"
      "SPIN: NOP\n"
      "  JP SPIN\n");
  Start(0, LoadModule(1, *program, "A", 0b01));
  Start(1, LoadModule(2, *spin, "B", 0b10));
  const int main = AddBreakpoint(Label("MAIN"));
  ASSERT_THAT(Run(), ElementsAre(DebugStop{0, kBreakpoint, main}));
  ASSERT_TRUE(debugger_.RemoveBreakpoint(main));
  debugger_.StepOver(0);
  const int spin_breakpoint = AddBreakpoint(Label("SPIN"));
  EXPECT_THAT(Run(), ElementsAre(DebugStop{1, kBreakpoint, spin_breakpoint}));
  ASSERT_TRUE(debugger_.RemoveBreakpoint(spin_breakpoint));

  // Core 0's step ended with the stop, so it runs on past AFTER.
  debugger_.Continue();
  EXPECT_THAT(Run(), IsEmpty());
  EXPECT_EQ(Register(0, CpuCore::R0), 0);
}

}  // namespace
}  // namespace oz3
