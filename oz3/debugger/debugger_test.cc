// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/debugger/debugger.h"

#include <limits>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

#include "absl/log/check.h"
#include "absl/strings/str_cat.h"
#include "gb/file/file_system.h"
#include "gb/file/memory_file_protocol.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/asm/program_assembler.h"
#include "oz3/core/memory_bank.h"
#include "oz3/core/memory_bank_config.h"
#include "oz3/core/processor.h"
#include "oz3/core/processor_config.h"
#include "oz3/instructions/default_instruction_set.h"
#include "oz3/program/program_loader.h"
#include "oz3/syntax/instruction_set_syntax.h"
#include "oz3/syntax/program_lexer.h"

namespace oz3 {
namespace {

using ::testing::ElementsAre;
using ::testing::IsEmpty;

// A trap handler that only stands in for another.
class OtherTrapHandler final : public TrapHandler {
 public:
  bool ShouldStop(int core, int bank, uint16_t address) override {
    return true;
  }
};

class DebuggerTest : public ::testing::Test {
 protected:
  DebuggerTest()
      : syntax_(InstructionSetSyntax::Create(GetDefaultInstructionSetDef(),
                                             GetDefaultInstructionSet().get())),
        processor_(
            std::make_unique<Processor>(ProcessorConfig::MultiBankMultiCore(
                2, 2, GetDefaultInstructionSet()))),
        loader_(std::make_unique<ProgramLoader>(processor_.get())) {
    CHECK(syntax_ != nullptr);
    file_system_.Register(std::make_unique<gb::MemoryFileProtocol>());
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
    return program;
  }

  // Loads `program`, which must load, and returns it as a module named `name`,
  // with its map.
  DebugModule Load(const AsmProgram& program, std::string_view name) {
    const ProgramLoader::Handle handle = loader_->Load(program.GetProgram());
    CHECK(handle != ProgramLoader::kInvalidHandle);
    return MakeDebugModule(name, program.GetProgram(),
                           *loader_->GetProgram(handle),
                           std::make_shared<ProgramMap>(program.GetMap()));
  }

  // Returns a module without a map, with one segment.
  static DebugModule Module(std::string_view name, int bank, uint16_t address,
                            int size) {
    return {.name = std::string(name),
            .segments = {{.bank = bank, .address = address, .size = size}}};
  }

  // Returns the addresses `location` resolves to, which must resolve.
  std::vector<DebugAddress> Resolve(const DebugLocation& location) {
    absl::StatusOr<std::vector<DebugAddress>> addresses =
        debugger_.Resolve(location);
    EXPECT_TRUE(addresses.ok()) << addresses.status();
    return addresses.value_or(std::vector<DebugAddress>{});
  }

  std::unique_ptr<InstructionSetSyntax> syntax_;
  gb::FileSystem file_system_;
  std::unique_ptr<Processor> processor_;
  std::unique_ptr<ProgramLoader> loader_;
  Debugger debugger_;
};

// Returns the address `offset` words into `segment`.
DebugAddress At(const DebugSegment& segment, int offset) {
  return {segment.bank, static_cast<uint16_t>(segment.address + offset)};
}

DebugLabel Label(std::string_view label, int offset = 0,
                 std::optional<std::string> module = std::nullopt) {
  return DebugLabel{.module = std::move(module),
                    .label = std::string(label),
                    .offset = offset};
}

DebugLine Line(std::string_view file, int line,
               std::optional<std::string> module = std::nullopt) {
  return DebugLine{
      .module = std::move(module), .file = std::string(file), .line = line};
}

DebugSegmentOffset Segment(int segment, int offset,
                           std::optional<std::string> module = std::nullopt) {
  return DebugSegmentOffset{
      .module = std::move(module), .segment = segment, .offset = offset};
}

//==============================================================================
// Attaching
//==============================================================================

TEST_F(DebuggerTest, AttachAndDetach) {
  EXPECT_FALSE(debugger_.IsAttached());
  Attach();
  EXPECT_TRUE(debugger_.IsAttached());
  debugger_.Detach();
  EXPECT_FALSE(debugger_.IsAttached());
  debugger_.Detach();

  // Detaching cleared the processor's handler, so it can have another.
  OtherTrapHandler other;
  processor_->SetTrapHandler(&other);
  processor_->SetTrapHandler(nullptr);
}

TEST_F(DebuggerTest, AttachToProcessorWithHandlerDies) {
  OtherTrapHandler other;
  processor_->SetTrapHandler(&other);
  EXPECT_DEATH(Attach(), "");
  processor_->SetTrapHandler(nullptr);
}

TEST_F(DebuggerTest, AttachTwiceDies) {
  Attach();
  Processor other(ProcessorConfig::OneCore(GetDefaultInstructionSet()));
  EXPECT_DEATH(debugger_.Attach(&other, {}), "already attached");
}

TEST_F(DebuggerTest, DetachRemovesModules) {
  Attach();
  ASSERT_TRUE(debugger_.AddModule(1, Module("A", 0, 0x1000, 0x100)).ok());
  debugger_.Detach();
  EXPECT_THAT(debugger_.GetModuleIds(), IsEmpty());
  EXPECT_EQ(debugger_.GetModule(1), nullptr);
  EXPECT_EQ(debugger_.FindAddress({0, 0x1000}), std::nullopt);

  // It can attach again, and starts with no modules.
  Attach();
  EXPECT_THAT(debugger_.GetModuleIds(), IsEmpty());
}

TEST_F(DebuggerTest, ProcessorDestroyedFirst) {
  Attach();
  ASSERT_TRUE(debugger_.AddModule(1, Module("A", 0, 0x1000, 0x100)).ok());
  loader_.reset();
  processor_.reset();
  EXPECT_FALSE(debugger_.IsAttached());
  EXPECT_THAT(debugger_.GetModuleIds(), IsEmpty());

  // It can attach to another processor.
  processor_ = std::make_unique<Processor>(
      ProcessorConfig::OneCore(GetDefaultInstructionSet()));
  Attach();
  EXPECT_TRUE(debugger_.IsAttached());
}

TEST_F(DebuggerTest, DebuggerDestroyedFirst) {
  auto debugger = std::make_unique<Debugger>();
  debugger->Attach(processor_.get(), {});
  debugger.reset();

  // The processor no longer has the debugger as its handler.
  OtherTrapHandler other;
  processor_->SetTrapHandler(&other);
  processor_->SetTrapHandler(nullptr);
}

//==============================================================================
// Modules
//==============================================================================

TEST_F(DebuggerTest, AddModuleWhileDetachedFails) {
  EXPECT_EQ(debugger_.AddModule(1, Module("A", 0, 0, 1)).code(),
            absl::StatusCode::kFailedPrecondition);
}

TEST_F(DebuggerTest, AddInvalidModuleFails) {
  Attach();
  EXPECT_FALSE(debugger_.AddModule(1, {.name = "A"}).ok());
  EXPECT_FALSE(debugger_.AddModule(1, Module("A", -1, 0, 1)).ok());
  EXPECT_FALSE(debugger_.AddModule(1, Module("A", kMaxMemoryBanks, 0, 1)).ok());
  EXPECT_FALSE(debugger_.AddModule(1, Module("A", 0, 0, 0)).ok());
  EXPECT_FALSE(
      debugger_.AddModule(1, Module("A", 0, 0, kMemoryBankMaxSize + 1)).ok());
  EXPECT_FALSE(debugger_.AddModule(1, Module("A", 0, 0xFFFF, 2)).ok());
  EXPECT_FALSE(
      debugger_
          .AddModule(1, {.name = "A",
                         .segments = {{.bank = 1, .address = 0, .size = 0x100},
                                      {.bank = 1, .address = 0xFF, .size = 1}}})
          .ok());
  DebugModule two_segments = {
      .name = "A",
      .segments = {{.bank = 0, .address = 0, .size = 0x100},
                   {.bank = 1, .address = 0, .size = 0x100}},
      .map =
          std::make_shared<ProgramMap>(Assemble(".STACK 1\nNOP\n")->GetMap()),
  };
  EXPECT_FALSE(debugger_.AddModule(1, two_segments).ok());
  EXPECT_THAT(debugger_.GetModuleIds(), IsEmpty());

  // Segments in different banks at the same addresses don't overlap, and a
  // segment can reach the end of its bank.
  EXPECT_TRUE(
      debugger_
          .AddModule(
              1, {.name = "A",
                  .segments = {{.bank = 0, .address = 0xFF00, .size = 0x100},
                               {.bank = 1, .address = 0xFF00, .size = 0x100}}})
          .ok());
  EXPECT_TRUE(
      debugger_.AddModule(1, Module("A", 0, 0, kMemoryBankMaxSize)).ok());
}

TEST_F(DebuggerTest, ModulesInMemoryOrder) {
  Attach();
  ASSERT_TRUE(debugger_.AddModule(3, Module("C", 1, 0, 0x100)).ok());
  ASSERT_TRUE(debugger_.AddModule(1, Module("A", 0, 0x2000, 0x100)).ok());
  ASSERT_TRUE(debugger_.AddModule(2, Module("B", 0, 0x1000, 0x100)).ok());
  EXPECT_THAT(debugger_.GetModuleIds(), ElementsAre(2, 1, 3));
  ASSERT_NE(debugger_.GetModule(3), nullptr);
  EXPECT_EQ(debugger_.GetModule(3)->name, "C");
  EXPECT_EQ(debugger_.GetModule(4), nullptr);

  debugger_.RemoveModule(1);
  debugger_.RemoveModule(4);
  EXPECT_THAT(debugger_.GetModuleIds(), ElementsAre(2, 3));
}

TEST_F(DebuggerTest, AddModuleReplacesAndRemovesOverlapped) {
  Attach();
  ASSERT_TRUE(debugger_.AddModule(1, Module("A", 0, 0x1000, 0x100)).ok());
  ASSERT_TRUE(debugger_.AddModule(2, Module("B", 0, 0x1100, 0x100)).ok());
  ASSERT_TRUE(debugger_.AddModule(3, Module("C", 0, 0x1200, 0x100)).ok());

  // Replacing by id moves it, and touching but not overlapping keeps the
  // others.
  ASSERT_TRUE(debugger_.AddModule(2, Module("B2", 1, 0x1100, 0x100)).ok());
  EXPECT_THAT(debugger_.GetModuleIds(), ElementsAre(1, 3, 2));
  EXPECT_EQ(debugger_.GetModule(2)->name, "B2");
  EXPECT_EQ(debugger_.FindAddress({0, 0x1100}), std::nullopt);

  // A module that overlaps two removes both.
  ASSERT_TRUE(debugger_.AddModule(4, Module("D", 0, 0x10FF, 0x102)).ok());
  EXPECT_THAT(debugger_.GetModuleIds(), ElementsAre(4, 2));
}

TEST_F(DebuggerTest, FindAddressWithoutMap) {
  Attach();
  ASSERT_TRUE(
      debugger_
          .AddModule(
              5, {.name = "A",
                  .segments = {{.bank = 1, .address = 0x1000, .size = 0x100},
                               {.bank = 0, .address = 0x8000, .size = 0x10}}})
          .ok());
  std::optional<DebugAddressInfo> info = debugger_.FindAddress({1, 0x1000});
  ASSERT_TRUE(info.has_value());
  EXPECT_EQ(info->module, 5);
  EXPECT_EQ(info->segment, 0);
  EXPECT_EQ(info->offset, 0);
  EXPECT_EQ(info->statement, nullptr);
  EXPECT_EQ(info->label, nullptr);

  info = debugger_.FindAddress({1, 0x10FF});
  ASSERT_TRUE(info.has_value());
  EXPECT_EQ(info->offset, 0xFF);
  info = debugger_.FindAddress({0, 0x800F});
  ASSERT_TRUE(info.has_value());
  EXPECT_EQ(info->segment, 1);
  EXPECT_EQ(info->offset, 0xF);

  EXPECT_EQ(debugger_.FindAddress({1, 0x0FFF}), std::nullopt);
  EXPECT_EQ(debugger_.FindAddress({1, 0x1100}), std::nullopt);
  EXPECT_EQ(debugger_.FindAddress({0, 0x1000}), std::nullopt);
  EXPECT_EQ(debugger_.FindAddress({0, 0x8010}), std::nullopt);
  EXPECT_EQ(debugger_.FindAddress({2, 0x1000}), std::nullopt);
}

TEST_F(DebuggerTest, FindAddressWithMap) {
  Attach();
  std::unique_ptr<AsmProgram> program = Assemble(
      ".STACK 1\n"
      "MAIN: NOP\n"
      "  ADD.W R3, R5\n"
      "@LOOP: .DW 1, 2\n"
      "  .DS 4\n");
  ASSERT_NE(program, nullptr);
  DebugModule module = Load(*program, "A");
  const DebugSegment segment = module.segments[0];
  ASSERT_TRUE(debugger_.AddModule(1, std::move(module)).ok());

  std::optional<DebugAddressInfo> info =
      debugger_.FindAddress({segment.bank, segment.address});
  ASSERT_TRUE(info.has_value());
  ASSERT_NE(info->statement, nullptr);
  EXPECT_EQ(info->statement->offset, 0);
  EXPECT_EQ(info->statement->location.line, 1);
  ASSERT_NE(info->label, nullptr);
  EXPECT_EQ(info->label->name, "MAIN");

  // Partway through a statement.
  info = debugger_.FindAddress(
      {segment.bank, static_cast<uint16_t>(segment.address + 3)});
  ASSERT_TRUE(info.has_value());
  ASSERT_NE(info->statement, nullptr);
  EXPECT_EQ(info->statement->offset, 2);
  EXPECT_EQ(info->statement->location.line, 3);
  ASSERT_NE(info->label, nullptr);
  EXPECT_EQ(info->label->name, "MAIN@LOOP");

  // Words .DS reserved.
  info = debugger_.FindAddress(
      {segment.bank, static_cast<uint16_t>(segment.address + 5)});
  ASSERT_TRUE(info.has_value());
  EXPECT_EQ(info->statement, nullptr);
  ASSERT_NE(info->label, nullptr);
  EXPECT_EQ(info->label->name, "MAIN@LOOP");
}

TEST_F(DebuggerTest, MakeDebugModule) {
  Program program = {
      .banks = {{}, {}},
      .segments = {{.bank = 0, .page_start = 2, .page_count = 1},
                   {.bank = 1, .page_count = 2}},
      .code_segment = 0,
      .stack_segment = 1,
      .instances = {{}},
  };
  const ProgramLoader::Handle handle = loader_->Load(program);
  ASSERT_NE(handle, ProgramLoader::kInvalidHandle);
  const ProgramLoader::LoadedProgram* loaded = loader_->GetProgram(handle);
  DebugModule module = MakeDebugModule("P", program, *loaded, nullptr, 0x2);
  EXPECT_EQ(module.name, "P");
  EXPECT_EQ(module.cores, 0x2);
  EXPECT_EQ(module.map, nullptr);
  ASSERT_EQ(module.segments.size(), 2);
  EXPECT_EQ(module.segments[0], (DebugSegment{.bank = loaded->segments[0].bank,
                                              .address = 0x2000,
                                              .size = kMemoryBankPageSize}));
  EXPECT_EQ(module.segments[1],
            (DebugSegment{.bank = loaded->segments[1].bank,
                          .address = loaded->segments[1].address,
                          .size = 2 * kMemoryBankPageSize}));
}

//==============================================================================
// Locations
//==============================================================================

TEST_F(DebuggerTest, ResolveAbsolute) {
  Attach();
  EXPECT_THAT(Resolve(DebugAddress{3, 0x1234}),
              ElementsAre(DebugAddress{3, 0x1234}));
  EXPECT_FALSE(debugger_.Resolve(DebugAddress{kMaxMemoryBanks, 0}).ok());
  EXPECT_FALSE(debugger_.Resolve(DebugAddress{-1, 0}).ok());
}

TEST_F(DebuggerTest, ResolveInvalidRelative) {
  Attach();
  EXPECT_FALSE(debugger_.Resolve(Line("a.oza", 0)).ok());
  EXPECT_FALSE(debugger_.Resolve(Label("MAIN", -1)).ok());
  EXPECT_FALSE(debugger_.Resolve(Segment(-1, 0)).ok());
  EXPECT_FALSE(debugger_.Resolve(Segment(0, -1)).ok());

  // An offset must be in a bank, so one from a label can't overflow.
  EXPECT_TRUE(debugger_.Resolve(Label("MAIN", kMemoryBankMaxSize - 1)).ok());
  EXPECT_FALSE(debugger_.Resolve(Label("MAIN", kMemoryBankMaxSize)).ok());
  EXPECT_FALSE(
      debugger_.Resolve(Label("MAIN", std::numeric_limits<int>::max())).ok());
  EXPECT_TRUE(debugger_.Resolve(Segment(0, kMemoryBankMaxSize - 1)).ok());
  EXPECT_FALSE(debugger_.Resolve(Segment(0, kMemoryBankMaxSize)).ok());
}

TEST_F(DebuggerTest, ResolveLabelInSeveralModules) {
  Attach();
  std::unique_ptr<AsmProgram> program = Assemble(
      ".STACK 1\n"
      "MAIN: NOP\n"
      "@LOOP: NOP\n"
      "END:\n");
  ASSERT_NE(program, nullptr);
  DebugModule a = Load(*program, "A");
  DebugModule b = Load(*program, "B");
  const DebugSegment a_segment = a.segments[0];
  const DebugSegment b_segment = b.segments[0];
  ASSERT_TRUE(debugger_.AddModule(1, std::move(a)).ok());
  ASSERT_TRUE(debugger_.AddModule(2, std::move(b)).ok());
  ASSERT_LT(a_segment.bank, b_segment.bank);

  EXPECT_THAT(Resolve(Label("MAIN@LOOP")),
              ElementsAre(At(a_segment, 1), At(b_segment, 1)));
  EXPECT_THAT(Resolve(Label("main@loop", 3, "b")),
              ElementsAre(At(b_segment, 4)));
  EXPECT_THAT(Resolve(Label("MAIN", 0, "A")), ElementsAre(At(a_segment, 0)));
  EXPECT_THAT(Resolve(Label("MAIN", 0, "C")), IsEmpty());
  EXPECT_THAT(Resolve(Label("OTHER")), IsEmpty());

  // A label at the end of its segment is in it, but an offset past the end
  // isn't.
  EXPECT_THAT(Resolve(Label("END", 0, "A")), ElementsAre(At(a_segment, 2)));
  EXPECT_THAT(Resolve(Label("END", a_segment.size - 2, "A")), IsEmpty());

  // A module without a map has no labels.
  ASSERT_TRUE(debugger_.AddModule(1, Module("A", 0, 0, 0x10)).ok());
  EXPECT_THAT(Resolve(Label("MAIN")), ElementsAre(At(b_segment, 0)));
}

TEST_F(DebuggerTest, ResolveSegmentOffset) {
  Attach();
  ASSERT_TRUE(
      debugger_
          .AddModule(
              1, {.name = "A",
                  .segments = {{.bank = 0, .address = 0x1000, .size = 0x100},
                               {.bank = 1, .address = 0x2000, .size = 0x10}}})
          .ok());
  ASSERT_TRUE(debugger_.AddModule(2, Module("B", 0, 0x4000, 0x100)).ok());
  EXPECT_THAT(Resolve(Segment(0, 0x20)),
              ElementsAre(DebugAddress{0, 0x1020}, DebugAddress{0, 0x4020}));
  EXPECT_THAT(Resolve(Segment(1, 0xF, "a")),
              ElementsAre(DebugAddress{1, 0x200F}));
  EXPECT_THAT(Resolve(Segment(1, 0x10, "A")), IsEmpty());
  EXPECT_THAT(Resolve(Segment(2, 0, "A")), IsEmpty());
}

TEST_F(DebuggerTest, ResolveLine) {
  ASSERT_TRUE(
      file_system_.CreateFolder("mem:/src/lib", gb::FolderMode::kRecursive));
  ASSERT_TRUE(file_system_.WriteFile("mem:/src/main.oza",
                                     ".STACK 1\n"                  // 1
                                     "MAIN: NOP\n"                 // 2
                                     "  ; Comment\n"               // 3
                                     "\n"                          // 4
                                     "  ADD.W R3, R5\n"            // 5
                                     ".INCLUDE \"lib/lib.oza\"\n"  // 6
                                     "  NOP\n"));                  // 7
  ASSERT_TRUE(file_system_.WriteFile("mem:/src/lib/lib.oza",
                                     "LIB: NOP\n"  // 1
                                     "  NOP\n"));  // 2
  std::unique_ptr<AsmProgram> program = AssembleFile("mem:/src/main.oza");
  ASSERT_NE(program, nullptr);
  Attach();
  DebugModule module = Load(*program, "A");
  const DebugSegment segment = module.segments[0];
  ASSERT_TRUE(debugger_.AddModule(1, std::move(module)).ok());

  EXPECT_THAT(Resolve(Line("main.oza", 2)), ElementsAre(At(segment, 0)));
  EXPECT_THAT(Resolve(Line("SRC/MAIN.OZA", 2, "a")),
              ElementsAre(At(segment, 0)));
  EXPECT_THAT(Resolve(Line("mem:/src/main.oza", 2)),
              ElementsAre(At(segment, 0)));

  // A line that wrote nothing is the next that did, in that file.
  EXPECT_THAT(Resolve(Line("main.oza", 1)), ElementsAre(At(segment, 0)));
  EXPECT_THAT(Resolve(Line("main.oza", 3)), ElementsAre(At(segment, 1)));
  EXPECT_THAT(Resolve(Line("main.oza", 6)), ElementsAre(At(segment, 4)));
  EXPECT_THAT(Resolve(Line("main.oza", 8)), IsEmpty());
  EXPECT_THAT(Resolve(Line("lib.oza", 2)), ElementsAre(At(segment, 3)));
  EXPECT_THAT(Resolve(Line("lib/lib.oza", 1)), ElementsAre(At(segment, 2)));
  EXPECT_THAT(Resolve(Line("lib\\lib.oza", 1)), ElementsAre(At(segment, 2)));
  EXPECT_THAT(Resolve(Line("src/./lib/lib.oza", 1)),
              ElementsAre(At(segment, 2)));

  // A file is matched only at a folder's boundary.
  EXPECT_THAT(Resolve(Line("ain.oza", 2)), IsEmpty());
  EXPECT_THAT(Resolve(Line("other.oza", 2)), IsEmpty());
  EXPECT_THAT(Resolve(Line("main.oza", 2, "B")), IsEmpty());
}

TEST_F(DebuggerTest, ResolveLineInFilesOfOneName) {
  ASSERT_TRUE(file_system_.CreateFolder("mem:/a"));
  ASSERT_TRUE(file_system_.CreateFolder("mem:/b"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/main.oza",
                                     ".STACK 1\n"
                                     ".INCLUDE \"a/util.oza\"\n"
                                     ".INCLUDE \"b/util.oza\"\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/a/util.oza", "NOP\nNOP\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/b/util.oza", "\n\n\nNOP\n"));
  std::unique_ptr<AsmProgram> program = AssembleFile("mem:/main.oza");
  ASSERT_NE(program, nullptr);
  Attach();
  DebugModule module = Load(*program, "A");
  const DebugSegment segment = module.segments[0];
  ASSERT_TRUE(debugger_.AddModule(1, std::move(module)).ok());

  // Each file the location matches has its own next line that wrote words.
  EXPECT_THAT(Resolve(Line("util.oza", 2)),
              ElementsAre(At(segment, 1), At(segment, 2)));
  EXPECT_THAT(Resolve(Line("b/util.oza", 2)), ElementsAre(At(segment, 2)));
}

TEST_F(DebuggerTest, ResolveLineInMacroOrIncludedTwice) {
  ASSERT_TRUE(file_system_.WriteFile("mem:/main.oza",
                                     ".STACK 1\n"                   // 1
                                     ".MACRO TWO\n"                 // 2
                                     "  NOP\n"                      // 3
                                     "  ADD.W R3, R5\n"             // 4
                                     ".ENDM\n"                      // 5
                                     "MAIN: TWO\n"                  // 6
                                     "  .INCLUDE \"lib.oza\"\n"     // 7
                                     "  TWO\n"                      // 8
                                     "  .INCLUDE \"lib.oza\"\n"));  // 9
  ASSERT_TRUE(file_system_.WriteFile("mem:/lib.oza", "  NOP\n"));
  std::unique_ptr<AsmProgram> program = AssembleFile("mem:/main.oza");
  ASSERT_NE(program, nullptr);
  Attach();
  DebugModule module = Load(*program, "A");
  const DebugSegment segment = module.segments[0];
  ASSERT_TRUE(debugger_.AddModule(1, std::move(module)).ok());

  // Everything a macro's use writes is at the line that uses it, so a line that
  // uses one is at its first word, and a line in its definition is at the next
  // use.
  EXPECT_THAT(Resolve(Line("main.oza", 6)), ElementsAre(At(segment, 0)));
  EXPECT_THAT(Resolve(Line("main.oza", 8)), ElementsAre(At(segment, 3)));
  EXPECT_THAT(Resolve(Line("main.oza", 3)), ElementsAre(At(segment, 0)));

  // A file included twice has each of its lines in both places.
  EXPECT_THAT(Resolve(Line("lib.oza", 1)),
              ElementsAre(At(segment, 2), At(segment, 5)));
}

TEST_F(DebuggerTest, ResolveLineInFileIncludedTwiceInARow) {
  ASSERT_TRUE(file_system_.WriteFile("mem:/main.oza",
                                     ".STACK 1\n"
                                     ".INCLUDE \"lib.oza\"\n"
                                     ".INCLUDE \"lib.oza\"\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/lib.oza", "  .DW 1\n"));
  std::unique_ptr<AsmProgram> program = AssembleFile("mem:/main.oza");
  ASSERT_NE(program, nullptr);
  Attach();
  DebugModule module = Load(*program, "A");
  const DebugSegment segment = module.segments[0];
  ASSERT_TRUE(debugger_.AddModule(1, std::move(module)).ok());

  // The two inclusions' words are next to each other, at the same line, but
  // are still two places.
  EXPECT_THAT(Resolve(Line("lib.oza", 1)),
              ElementsAre(At(segment, 0), At(segment, 1)));
}

//==============================================================================
// Disassembly
//==============================================================================

TEST_F(DebuggerTest, Disassemble) {
  Attach();
  std::unique_ptr<AsmProgram> program = Assemble(
      ".STACK 1\n"
      "MAIN: NOP\n"
      "  ADD.W R3, R5\n"
      "  MOV.LW R1, R2\n"
      "  PUSH.W 1234h\n");
  ASSERT_NE(program, nullptr);
  const DebugSegment segment = Load(*program, "A").segments[0];
  const DebugAddress start = At(segment, 0);
  EXPECT_THAT(debugger_.Disassemble(0, start, 4),
              ElementsAre(DebugInstruction{At(segment, 0), 1, "NOP"},
                          DebugInstruction{At(segment, 1), 1, "ADD.W R3, R5"},
                          DebugInstruction{At(segment, 2), 1, "MOV.LW R1, R2"},
                          DebugInstruction{At(segment, 3), 2, "PUSH.W 1234h"}));
  EXPECT_THAT(debugger_.Disassemble(0, At(segment, 3), 1),
              ElementsAre(DebugInstruction{At(segment, 3), 2, "PUSH.W 1234h"}));
  EXPECT_THAT(debugger_.Disassemble(0, start, 0), IsEmpty());
}

TEST_F(DebuggerTest, DisassembleWordsThatAreNoInstruction) {
  // A core without a syntax disassembles words.
  debugger_.Attach(processor_.get(),
                   {{DebugSyntax{.cores = 0x1, .syntax = syntax_.get()}}});
  uint16_t no_form = 0;
  while (syntax_->FindForm(no_form) != nullptr) {
    ++no_form;
  }
  MemoryBank* memory = processor_->GetMemory(1);
  memory->GetMem(0xFFFF, 1)[0] = no_form;
  memory->GetMem(0, 1)[0] = 0;  // NOP
  EXPECT_THAT(
      debugger_.Disassemble(0, {1, 0xFFFF}, 2),
      ElementsAre(
          DebugInstruction{{1, 0xFFFF},
                           1,
                           absl::StrCat(".DW ", FormatHexNumber(no_form, 4))},
          DebugInstruction{{1, 0}, 1, "NOP"}));
  EXPECT_THAT(debugger_.Disassemble(1, {1, 0}, 1),
              ElementsAre(DebugInstruction{{1, 0}, 1, ".DW 0000h"}));
}

TEST_F(DebuggerTest, DisassembleWrapsAndReadsMissingMemoryAsZero) {
  loader_ = nullptr;
  processor_ = std::make_unique<Processor>(
      ProcessorConfig::OneCore(GetDefaultInstructionSet())
          .SetMemoryBank(1, MemoryBankConfig::Empty()));
  Attach();

  // PUSH.W at the end of the bank takes its value from the start.
  MemoryBank* memory = processor_->GetMemory(0);
  std::unique_ptr<AsmProgram> program = Assemble(".STACK 1\nPUSH.W 1234h\n");
  ASSERT_NE(program, nullptr);
  const std::vector<uint16_t>& words =
      program->GetProgram().segments[0].data[0].data;
  memory->GetMem(0xFFFF, 1)[0] = words[0];
  memory->GetMem(0, 1)[0] = words[1];
  EXPECT_THAT(debugger_.Disassemble(0, {0, 0xFFFF}, 1),
              ElementsAre(DebugInstruction{{0, 0xFFFF}, 2, "PUSH.W 1234h"}));
  EXPECT_THAT(debugger_.Disassemble(0, {1, 0x1000}, 1),
              ElementsAre(DebugInstruction{{1, 0x1000}, 1, "NOP"}));
}

}  // namespace
}  // namespace oz3
