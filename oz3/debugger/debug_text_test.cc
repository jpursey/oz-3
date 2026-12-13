// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/debugger/debug_text.h"

#include <memory>
#include <optional>
#include <string>
#include <string_view>

#include "absl/algorithm/container.h"
#include "absl/log/check.h"
#include "absl/strings/str_format.h"
#include "absl/types/span.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/core/core_types.h"
#include "oz3/core/cpu_core.h"
#include "oz3/core/memory_bank.h"
#include "oz3/core/processor.h"
#include "oz3/core/processor_config.h"
#include "oz3/debugger/debugger.h"
#include "oz3/debugger/debugger_testing.h"
#include "oz3/program/program_loader.h"
#include "oz3/program/program_map.h"

namespace oz3 {
namespace {

using ::testing::HasSubstr;

// Returns the location `text` parses to, or an address after a test failure if
// it doesn't parse.
DebugLocation Parse(std::string_view text) {
  absl::StatusOr<DebugLocation> location = ParseLocation(text);
  EXPECT_TRUE(location.ok()) << text << ": " << location.status();
  return location.value_or(DebugAddress{});
}

// Returns the message of the error parsing `text`, or "" after a test failure
// if it parses.
std::string ParseError(std::string_view text) {
  absl::StatusOr<DebugLocation> location = ParseLocation(text);
  EXPECT_FALSE(location.ok()) << text << " parsed";
  return location.ok() ? "" : std::string(location.status().message());
}

//==============================================================================
// ParseLocation and FormatLocation
//==============================================================================

TEST(DebugTextTest, Address) {
  EXPECT_EQ(Parse("0:1200"), DebugLocation(DebugAddress{0, 0x1200}));
  EXPECT_EQ(Parse(" f:ffFF "), DebugLocation(DebugAddress{15, 0xFFFF}));
  EXPECT_EQ(Parse("00:0"), DebugLocation(DebugAddress{0, 0}));
  EXPECT_EQ(FormatLocation(DebugAddress{0, 0x1200}), "0:1200");
  EXPECT_EQ(FormatLocation(DebugAddress{10, 0xA0}), "A:00A0");
  EXPECT_EQ(Parse("A:00A0"), DebugLocation(DebugAddress{10, 0xA0}));
  EXPECT_EQ(Parse("a:beef"), DebugLocation(DebugAddress{10, 0xBEEF}));

  EXPECT_THAT(ParseError("10:0"), HasSubstr("A bank must be"));
  EXPECT_THAT(ParseError("0:10000"), HasSubstr("An address must be"));
  EXPECT_THAT(ParseError("0:12G"), HasSubstr("An address must be"));
  EXPECT_THAT(ParseError("0:"), HasSubstr("Expected an address"));
  EXPECT_THAT(ParseError("0:12 3"), HasSubstr("Unexpected text"));
  EXPECT_FALSE(ParseLocation("").ok());
  EXPECT_FALSE(ParseLocation("1200").ok());
}

TEST(DebugTextTest, Line) {
  DebugLine line;
  line.file = "loader.oza";
  line.line = 42;
  EXPECT_EQ(Parse("[\"loader.oza\":42]"), DebugLocation(line));
  EXPECT_EQ(FormatLocation(line), "[\"loader.oza\":42]");

  line.module = "<LOADER>";
  line.file = "os/main file.oza";
  line.line = 1;
  EXPECT_EQ(Parse("\"<LOADER>\" [ \"os/main file.oza\" : 1 ]"),
            DebugLocation(line));
  EXPECT_EQ(FormatLocation(line), "\"<LOADER>\"[\"os/main file.oza\":1]");

  EXPECT_THAT(ParseError("[\"a.oza\":0]"), HasSubstr("A line must be"));
  EXPECT_THAT(ParseError("[\"a.oza\":1A]"), HasSubstr("A line must be"));
  EXPECT_THAT(ParseError("[\"a.oza\"]"), HasSubstr("':'"));
  EXPECT_THAT(ParseError("[\"a.oza\":]"), HasSubstr("Expected a line"));
}

TEST(DebugTextTest, Label) {
  DebugLabel label;
  label.label = "MAIN@LOOP";
  EXPECT_EQ(Parse("[MAIN@LOOP]"), DebugLocation(label));
  EXPECT_EQ(FormatLocation(label), "[MAIN@LOOP]");

  label.offset = 0x2A;
  label.module = "OZOS.SYS";
  EXPECT_EQ(Parse("\"OZOS.SYS\"[MAIN@LOOP+2a]"), DebugLocation(label));
  EXPECT_EQ(FormatLocation(label), "\"OZOS.SYS\"[MAIN@LOOP+2A]");

  label = DebugLabel{};
  label.label = "@loop";
  EXPECT_EQ(Parse("[@loop]"), DebugLocation(label));
  label.label = "WAITIN#2@WAIT";
  label.offset = 1;
  EXPECT_EQ(Parse("[WAITIN#2@WAIT+1]"), DebugLocation(label));
  label.offset = 0xBEEF;
  EXPECT_EQ(Parse("[WAITIN#2@WAIT+BEEF]"), DebugLocation(label));
  label.offset = 1;
  EXPECT_EQ(FormatLocation(label), "[WAITIN#2@WAIT+1]");
  label.label = "_A1";
  label.offset = 0;
  EXPECT_EQ(Parse("[_A1]"), DebugLocation(label));

  // A label never starts with a digit, so this is a segment missing its offset.
  EXPECT_THAT(ParseError("[1A]"), HasSubstr("Expected ':'"));
  EXPECT_THAT(ParseError("[MAIN+]"), HasSubstr("Expected an offset"));
  EXPECT_THAT(ParseError("[MAIN+10000]"), HasSubstr("An offset must be"));
  EXPECT_FALSE(ParseLocation("[MAIN").ok());
  EXPECT_FALSE(ParseLocation("MAIN").ok());
  EXPECT_FALSE(ParseLocation("[MAIN] x").ok());
  EXPECT_FALSE(ParseLocation("[MAIN.W]").ok());
}

TEST(DebugTextTest, LabelThatIsAModulesName) {
  // A module's name is a string, so a label is never read as one.
  DebugLabel label;
  label.label = "MAIN";
  EXPECT_EQ(Parse("[MAIN]"), DebugLocation(label));
  label.module = "MAIN";
  EXPECT_EQ(Parse("\"MAIN\"[MAIN]"), DebugLocation(label));
  EXPECT_FALSE(ParseLocation("MAIN[MAIN]").ok());
}

TEST(DebugTextTest, SegmentOffset) {
  DebugSegmentOffset segment{.module = std::string("OZOS.SYS")};
  segment.offset = 0x1A0;
  EXPECT_EQ(Parse("\"OZOS.SYS\"[0:1A0]"), DebugLocation(segment));
  EXPECT_EQ(FormatLocation(segment), "\"OZOS.SYS\"[0:1A0]");

  segment.module = std::nullopt;
  segment.segment = 12;
  segment.offset = 0;
  EXPECT_EQ(Parse("[12:0]"), DebugLocation(segment));
  EXPECT_EQ(FormatLocation(segment), "[12:0]");

  // A file is a string, so a segment is never read as a line.
  DebugLine line;
  line.file = "12";
  EXPECT_EQ(Parse("[\"12\":1]"), DebugLocation(line));

  EXPECT_THAT(ParseError("[A:0]"), HasSubstr("A segment must be"));
  EXPECT_THAT(ParseError("[1A:X]"), HasSubstr("A segment must be"));
  EXPECT_THAT(ParseError("[1A:0]"), HasSubstr("A segment must be"));
  EXPECT_THAT(ParseError("[0:]"), HasSubstr("Expected an offset"));
  EXPECT_THAT(ParseError("[0:X]"), HasSubstr("An offset must be"));
}

TEST(DebugTextTest, ModuleNameWithAnyPrintableCharacter) {
  std::string name;
  for (char c = ' '; c <= '~'; ++c) {
    name.push_back(c);
  }
  DebugSegmentOffset location{.module = name};
  const std::string text = FormatLocation(location);
  EXPECT_EQ(Parse(text), DebugLocation(location));
}

TEST(DebugTextTest, QuoteInString) {
  // A '"' in a string is written "", in a module's name or a file.
  DebugLabel label{.module = "A\"B"};
  label.label = "MAIN";
  EXPECT_EQ(Parse(R"("A""B"[MAIN])"), DebugLocation(label));
  EXPECT_EQ(FormatLocation(label), R"("A""B"[MAIN])");

  DebugLine line{.module = "\""};
  line.file = "say \"hi\".oza";
  line.line = 3;
  EXPECT_EQ(Parse(R"(""""["say ""hi"".oza":3])"), DebugLocation(line));
  EXPECT_EQ(FormatLocation(line), R"(""""["say ""hi"".oza":3])");

  EXPECT_FALSE(ParseLocation(R"("A"B"[MAIN])").ok());
}

//==============================================================================
// FormatAddress
//==============================================================================

TEST(DebugTextTest, FormatAddress) {
  Processor processor(ProcessorConfig::MultiBank(2));
  Debugger debugger;
  debugger.Attach(&processor, {});
  absl::StatusOr<ProgramMap> map =
      ProgramMap::Create({"main.oza"}, {"code", "data"}, {},
                         {{.name = "MAIN", .segment = 0, .offset = 0x10},
                          {.name = "MAIN@LOOP", .segment = 0, .offset = 0x14}},
                         {});
  ASSERT_TRUE(map.ok()) << map.status();
  ASSERT_TRUE(
      debugger
          .AddModule(
              1, {.name = "OZOS.SYS",
                  .segments = {{.bank = 0, .address = 0x1000, .size = 0x100},
                               {.bank = 1, .address = 0, .size = 0x100}},
                  .map = std::make_shared<ProgramMap>(*std::move(map))})
          .ok());
  ASSERT_TRUE(
      debugger
          .AddModule(
              2, {.name = "A\"B",
                  .segments = {{.bank = 0, .address = 0x2000, .size = 0x10}}})
          .ok());
  ASSERT_TRUE(
      debugger
          .AddModule(
              3, {.name = "<LOADER>",
                  .segments = {{.bank = 0, .address = 0x3000, .size = 0x10}}})
          .ok());

  EXPECT_EQ(FormatAddress(debugger, {0, 0x1000}), "\"OZOS.SYS\"[0:0]");
  EXPECT_EQ(FormatAddress(debugger, {0, 0x1010}), "\"OZOS.SYS\"[MAIN]");
  EXPECT_EQ(FormatAddress(debugger, {0, 0x1013}), "\"OZOS.SYS\"[MAIN+3]");
  EXPECT_EQ(FormatAddress(debugger, {0, 0x10FF}), "\"OZOS.SYS\"[MAIN@LOOP+EB]");
  EXPECT_EQ(FormatAddress(debugger, {1, 0x1A}), "\"OZOS.SYS\"[1:1A]");
  EXPECT_EQ(FormatAddress(debugger, {0, 0x3002}), "\"<LOADER>\"[0:2]");
  EXPECT_EQ(FormatAddress(debugger, {0, 0x2000}), R"("A""B"[0:0])");
  ASSERT_TRUE(
      debugger
          .AddModule(4,
                     {.name = "A\nB",
                      .segments = {{.bank = 0, .address = 0x4000, .size = 1}}})
          .ok());
  EXPECT_EQ(FormatAddress(debugger, {0, 0x4000}), "0:4000");
  EXPECT_EQ(FormatAddress(debugger, {0, 0x1100}), "0:1100");
  EXPECT_EQ(FormatAddress(debugger, {1, 0xFFFF}), "1:FFFF");
}

TEST(DebugTextTest, GetRelativeLocation) {
  Processor processor(ProcessorConfig::MultiBank(1));
  Debugger debugger;
  debugger.Attach(&processor, {});
  absl::StatusOr<ProgramMap> map =
      ProgramMap::Create({"main.oza"}, {"code"}, {},
                         {{.name = "MAIN", .segment = 0, .offset = 0x10}}, {});
  ASSERT_TRUE(map.ok()) << map.status();
  ASSERT_TRUE(
      debugger
          .AddModule(
              1, {.name = "OZOS.SYS",
                  .segments = {{.bank = 0, .address = 0x1000, .size = 0x20}},
                  .map = std::make_shared<ProgramMap>(*std::move(map))})
          .ok());
  ASSERT_TRUE(
      debugger
          .AddModule(2,
                     {.name = "A\nB",
                      .segments = {{.bank = 0, .address = 0x2000, .size = 1}}})
          .ok());

  // A label and an offset, or a segment and offset before every label; and the
  // address in no module, or in one whose name isn't printable.
  EXPECT_EQ(GetRelativeLocation(debugger, {0, 0x1012}),
            DebugLocation(DebugLabel{
                .module = "OZOS.SYS", .label = "MAIN", .offset = 2}));
  EXPECT_EQ(GetRelativeLocation(debugger, {0, 0x1002}),
            DebugLocation(DebugSegmentOffset{
                .module = "OZOS.SYS", .segment = 0, .offset = 2}));
  EXPECT_EQ(GetRelativeLocation(debugger, {0, 0x3000}),
            DebugLocation(DebugAddress{0, 0x3000}));
  EXPECT_EQ(GetRelativeLocation(debugger, {0, 0x2000}),
            DebugLocation(DebugAddress{0, 0x2000}));
}

TEST(DebugTextTest, DescribeAddress) {
  Processor processor(ProcessorConfig::MultiBank(1));
  Debugger debugger;
  debugger.Attach(&processor, {});
  absl::StatusOr<ProgramMap> map = ProgramMap::Create(
      {"os/main.oza"}, {"code"},
      {{.segment = 0, .offset = 0x10, .size = 2, .location = {0, 11}}},
      {{.name = "MAIN", .segment = 0, .offset = 0x10}}, {});
  ASSERT_TRUE(map.ok()) << map.status();
  ASSERT_TRUE(
      debugger
          .AddModule(
              1, {.name = "OZOS.SYS",
                  .segments = {{.bank = 0, .address = 0x1000, .size = 0x100}},
                  .map = std::make_shared<ProgramMap>(*std::move(map))})
          .ok());

  EXPECT_EQ(DescribeAddress(debugger, {0, 0x1011}),
            "\"OZOS.SYS\"[MAIN+1] (0:1011), main.oza:12");
  EXPECT_EQ(DescribeAddress(debugger, {0, 0x1020}),
            "\"OZOS.SYS\"[MAIN+10] (0:1020)");
  EXPECT_EQ(DescribeAddress(debugger, {0, 0x2000}), "0:2000");
}

TEST(DebugTextTest, FormatModuleName) {
  EXPECT_EQ(FormatModuleName("OZOS.SYS"), "\"OZOS.SYS\"");
  EXPECT_EQ(FormatModuleName("A\"B"), R"("A""B")");
  EXPECT_EQ(FormatModuleName(""), "\"\"");
}

//==============================================================================
// DescribeCores, DescribeSegment, and DescribeBreakpoint
//==============================================================================

TEST(DebugTextTest, DescribeCores) {
  EXPECT_EQ(DescribeCores(kAllCores), "all cores");
  EXPECT_EQ(DescribeCores(0), "no cores");
  EXPECT_EQ(DescribeCores(0b0100), "core 2");
  EXPECT_EQ(DescribeCores(0b0101), "cores 0, 2");
}

TEST(DebugTextTest, DescribeSegment) {
  EXPECT_EQ(DescribeSegment({.bank = 2, .address = 0x1000, .size = 0x20}),
            "2:1000-101F");
  EXPECT_EQ(DescribeSegment({.bank = 10, .address = 0xA0, .size = 1}),
            "A:00A0-00A0");
}

TEST(DebugTextTest, DescribeBreakpoint) {
  const DebugLine line = {.file = "main.oza", .line = 12};
  EXPECT_EQ(DescribeBreakpoint({.id = 3,
                                .location = line,
                                .cores = 0b10,
                                .addresses = {{2, 0x1012}}}),
            R"(3: ["main.oza":12], core 1, set at 2:1012)");
  EXPECT_EQ(DescribeBreakpoint({.id = 4,
                                .location = line,
                                .enabled = false,
                                .addresses = {{0, 0x10}, {1, 0x10}}}),
            R"(4: ["main.oza":12], disabled at 0:0010, 1:0010)");
  EXPECT_EQ(DescribeBreakpoint({.id = 5, .location = line}),
            R"(5: ["main.oza":12], pending)");
  EXPECT_EQ(DescribeBreakpoint(
                {.id = 6, .location = line, .cores = 0, .enabled = false}),
            R"(6: ["main.oza":12], no cores, pending, disabled)");
}

//==============================================================================
// FormatStops
//==============================================================================

TEST(DebugTextTest, FormatStops) {
  EXPECT_EQ(FormatStops({}), "");
  EXPECT_EQ(FormatStops({{.core = 1, .reason = DebugStop::Reason::kStep}}),
            "core 1 stepped");
  EXPECT_EQ(FormatStops({{.core = 0,
                          .reason = DebugStop::Reason::kBreakpoint,
                          .breakpoint = 2},
                         {.core = 2, .reason = DebugStop::Reason::kStep},
                         {.core = 3, .reason = DebugStop::Reason::kBreak}}),
            "core 0 at breakpoint 2, core 2 stepped, core 3 at a break");
}

//==============================================================================
// FormatCoreState and IsBetweenInstructions
//==============================================================================

class FormatCoreStateTest : public DebuggerTestBase {
 protected:
  // Copies the words of the program loaded as `handle` to the same address in
  // bank 1, and starts `core` running them there, so it never waits for a
  // core stopped in bank 0.
  void StartInBank1(int core, ProgramLoader::Handle handle) {
    CpuCore::ResetParams params = loader_->GetResetParams(handle);
    const absl::Span<const uint16_t> code =
        processor_->GetMemory(0)->GetMem(params.bc, kCopiedWords);
    absl::c_copy(
        code,
        processor_->GetMemory(1)->GetMem(params.bc, kCopiedWords).begin());
    params.mb = CpuCore::Banks::FromWord(params.mb).SetCode(1).ToWord();
    Start(core, params);
  }

  // Starts `core` with `params`.
  void Start(int core, const CpuCore::ResetParams& params) {
    CpuCore* const cpu_core = processor_->GetCore(core);
    std::unique_ptr<Lock> lock = cpu_core->RequestLock();
    CHECK(lock->IsLocked());
    cpu_core->Reset(*lock, params);
  }

  // The words StartInBank1 copies, more than any test's program.
  static constexpr int kCopiedWords = 64;
};

TEST_F(FormatCoreStateTest, IdleAtAnAddressAndPartway) {
  Attach();
  std::unique_ptr<AsmProgram> program = Assemble(
      ".STACK 32\n"
      "LOOP: ADQ.W R0, 1\n"
      "  JP LOOP\n");
  const ProgramLoader::Handle handle = LoadProgram(*program);
  ASSERT_TRUE(debugger_
                  .AddModule(1, MakeModule(*program, handle, "A",
                                           /*cores=*/0b01))
                  .ok());
  EXPECT_EQ(FormatCoreState(debugger_, *processor_->GetCore(1)), "idle");
  EXPECT_TRUE(IsBetweenInstructions(*processor_->GetCore(1)));

  // Core 0 stops at its breakpoint, while core 1 runs on in bank 1, partway
  // through an instruction, as it runs ahead of the processor.
  Start(0, loader_->GetResetParams(handle));
  StartInBank1(1, handle);
  ASSERT_TRUE(debugger_.AddBreakpoint(DebugLabel{.label = "LOOP"}).ok());
  processor_->Execute(10000);
  ASSERT_FALSE(debugger_.GetStops().empty());
  CpuCore::Registers registers;
  processor_->GetCore(0)->GetRegisters(registers);
  EXPECT_EQ(FormatCoreState(debugger_, *processor_->GetCore(0)),
            absl::StrFormat("at \"A\"[LOOP] (0:%04X), program:2",
                            registers[CpuCore::BC] + registers[CpuCore::IP]));
  EXPECT_TRUE(IsBetweenInstructions(*processor_->GetCore(0)));
  const CpuCore* const core_1 = processor_->GetCore(1);
  ASSERT_EQ(core_1->GetState(), CpuCore::State::kRunInstruction);
  EXPECT_EQ(FormatCoreState(debugger_, *core_1),
            absl::StrFormat("partway through the instruction at 1:%04X",
                            core_1->GetInstructionAddress()));
  EXPECT_FALSE(IsBetweenInstructions(*core_1));
}

TEST_F(FormatCoreStateTest, Waiting) {
  Attach();
  std::unique_ptr<AsmProgram> program = Assemble(
      ".STACK 32\n"
      "  NOP\n"
      "  NOP\n"
      "  NOP\n"
      "  NOP\n"
      "  NOP\n"
      "  NOP\n"
      "STOP: JP STOP\n");
  std::unique_ptr<AsmProgram> wait = Assemble(
      ".STACK 32\n"
      "  MOV.LW R1, 60000\n"
      "  WAIT R1\n"
      "  HALT\n");
  const ProgramLoader::Handle handle = LoadProgram(*program);
  ASSERT_TRUE(debugger_
                  .AddModule(1, MakeModule(*program, handle, "A",
                                           /*cores=*/0b01))
                  .ok());
  Start(0, loader_->GetResetParams(handle));
  Start(1, loader_->GetResetParams(LoadProgram(*wait)));
  ASSERT_TRUE(debugger_.AddBreakpoint(DebugLabel{.label = "STOP"}).ok());
  processor_->Execute(10000);
  ASSERT_FALSE(debugger_.GetStops().empty());
  EXPECT_EQ(FormatCoreState(debugger_, *processor_->GetCore(1)), "waiting");
  EXPECT_TRUE(IsBetweenInstructions(*processor_->GetCore(1)));
}

//==============================================================================
// GetRegisterAddress
//==============================================================================

TEST_F(FormatCoreStateTest, GetRegisterAddress) {
  // CODE and EXTRA are bank 0, and STACK and DATA bank 1, each from its own
  // base, and each register's value is different.
  const CpuCore::Banks banks = {.code = 0, .stack = 1, .data = 1, .extra = 0};
  Start(0, {.mb = banks.ToWord(),
            .bc = 0x1000,
            .bs = 0x2000,
            .bd = 0x3000,
            .be = 0x4000});
  CpuCore* const core = processor_->GetCore(0);
  {
    const std::unique_ptr<Lock> lock = core->RequestLock();
    ASSERT_TRUE(lock->IsLocked());
    for (int reg = CpuCore::R0; reg <= CpuCore::R7; ++reg) {
      core->SetWordRegister(*lock, reg, static_cast<uint16_t>(0x10 + reg));
    }
    core->SetWordRegister(*lock, CpuCore::IP, 0x20);
    core->SetWordRegister(*lock, CpuCore::FP, 0x30);
    core->SetWordRegister(*lock, CpuCore::SP, 0x40);
  }
  ASSERT_TRUE(IsBetweenInstructions(*core));

  struct Expected {
    int reg;
    DebugAddress address;
  };
  for (const Expected& expected : {
           Expected{CpuCore::R0, {.bank = 1, .address = 0x3010}},
           Expected{CpuCore::R1, {.bank = 1, .address = 0x3011}},
           Expected{CpuCore::R2, {.bank = 1, .address = 0x3012}},
           Expected{CpuCore::R3, {.bank = 1, .address = 0x3013}},
           Expected{CpuCore::R4, {.bank = 0, .address = 0x4014}},
           Expected{CpuCore::R5, {.bank = 0, .address = 0x4015}},
           Expected{CpuCore::R6, {.bank = 1, .address = 0x2016}},
           Expected{CpuCore::R7, {.bank = 1, .address = 0x2017}},
           Expected{CpuCore::IP, {.bank = 0, .address = 0x1020}},
           Expected{CpuCore::FP, {.bank = 1, .address = 0x2030}},
           Expected{CpuCore::SP, {.bank = 1, .address = 0x2040}},
           Expected{CpuCore::BC, {.bank = 0, .address = 0x1000}},
           Expected{CpuCore::BS, {.bank = 1, .address = 0x2000}},
           Expected{CpuCore::BD, {.bank = 1, .address = 0x3000}},
           Expected{CpuCore::BE, {.bank = 0, .address = 0x4000}},
       }) {
    EXPECT_EQ(GetRegisterAddress(*core, expected.reg), expected.address)
        << CpuCore::GetWordRegName(expected.reg);
  }

  // MB points nowhere, and nothing that isn't a 16-bit register does.
  EXPECT_EQ(GetRegisterAddress(*core, CpuCore::MB), std::nullopt);
  EXPECT_EQ(GetRegisterAddress(*core, CpuCore::ST), std::nullopt);
  EXPECT_EQ(GetRegisterAddress(*core, CpuCore::kInvalidReg), std::nullopt);
}

TEST_F(FormatCoreStateTest, GetRegisterAddressWrapsInTheBank) {
  Start(0, {.bs = 0xFFF0, .bd = 0xFFFF});
  CpuCore* const core = processor_->GetCore(0);
  {
    const std::unique_ptr<Lock> lock = core->RequestLock();
    ASSERT_TRUE(lock->IsLocked());
    core->SetWordRegister(*lock, CpuCore::R0, 2);
    core->SetWordRegister(*lock, CpuCore::SP, 0x13);
  }
  EXPECT_EQ(GetRegisterAddress(*core, CpuCore::R0),
            (DebugAddress{.bank = 0, .address = 0x0001}));
  EXPECT_EQ(GetRegisterAddress(*core, CpuCore::SP),
            (DebugAddress{.bank = 0, .address = 0x0003}));
}

}  // namespace
}  // namespace oz3
