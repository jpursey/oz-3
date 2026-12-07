// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/asm/program_assembler.h"

#include <cstdint>
#include <iterator>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <tuple>
#include <utility>
#include <vector>

#include "absl/algorithm/container.h"
#include "absl/log/check.h"
#include "absl/status/statusor.h"
#include "absl/strings/match.h"
#include "absl/strings/str_cat.h"
#include "absl/types/span.h"
#include "gb/file/file_system.h"
#include "gb/file/memory_file_protocol.h"
#include "gb/parse/parse_error.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/core/core_types.h"
#include "oz3/core/cpu_core.h"
#include "oz3/core/instruction_compiler.h"
#include "oz3/core/memory_bank.h"
#include "oz3/core/processor.h"
#include "oz3/core/processor_config.h"
#include "oz3/microasm/instruction_assembler.h"
#include "oz3/program/bare_program.h"
#include "oz3/program/program.h"
#include "oz3/program/program_loader.h"
#include "oz3/program/program_map.h"
#include "oz3/syntax/instruction_set_syntax.h"

namespace oz3 {
namespace {

using ::testing::AllOf;
using ::testing::ElementsAre;
using ::testing::ElementsAreArray;
using ::testing::HasSubstr;
using ::testing::IsEmpty;
using ::testing::Not;
using ::testing::SizeIs;

using MapConstant = ProgramMap::Constant;
using MapLabel = ProgramMap::Label;
using MapStatement = ProgramMap::Statement;

constexpr std::string_view kInstructionSet = R"---(
  values(bits:3) Condition { NZ = 0, Z = 4 }

  macro GetWord:r {
    code:m "$r" { UL; }
    code:C2 "$v" { LD(C2); UL; }
  }

  instruction(opcode:0) NOP { UL; }
  instruction(opcode:1) ADD.W "$r, $m" { $GetWord; ADD(a,r); }
  instruction(opcode:2) PUSH.W "$v" { LD(C0); UL; }
  instruction(opcode:3) PUSH.D "$V" { LD(C0); LD(C1); UL; }
  instruction(opcode:4) MVQ "$r, $#3" { UL; }
  instruction(opcode:5) JC "$Condition, $v" { LD(C0); UL; }
  instruction(opcode:6) JPR "$v:relative" { LD(C0); UL; }
  instruction(opcode:7) RST "SELF, $#2" { UL; }
  instruction(opcode:8) RST.C "$#3, $#2" { UL; }
  instruction(opcode:9, distinct, exclude_a:R7, exclude_b:R7)
      MVIR "($r), ($r)" { UL; }
  instruction(opcode:10, exclude_b:R7) CPIR "$r, ($r)" { UL; }

  macro Address:r {
    code:C2 "S($v:stack)" { LD(C2); UL; }
    code:C2 "D($v:data)" { LD(C2); UL; }
    code:C2 "E($v:extra)" { LD(C2); UL; }
  }
  instruction(opcode:11) LDA "$r, $m" { $Address; MOV(a,r); }
  instruction(opcode:12) STS "S($v:stack), $r" { LD(C0); UL; }
  instruction(opcode:13) JP "$m:code" { $GetWord; }
)---";

// Matches a gb::ParseError at a line and column (from 0), whose message has
// `message` in it.
MATCHER_P3(IsErrorAt, line, column, message, "") {
  const gb::LexerLocation& location = arg.GetLocation();
  if (location.line != line || location.column != column ||
      !absl::StrContains(arg.GetMessage(), message)) {
    *result_listener << arg.FormatMessage();
    return false;
  }
  return true;
}

class ProgramAssemblerTest : public ::testing::Test {
 protected:
  ProgramAssemblerTest() {
    gb::ParseError error;
    asm_set_ = AssembleInstructionSet(std::string(kInstructionSet), &error);
    CHECK(asm_set_ != nullptr) << error.FormatMessage();
    InstructionError syntax_error;
    syntax_ = InstructionSetSyntax::Create(asm_set_->GetInstructionSetDef(),
                                           asm_set_->GetInstructionSet().get(),
                                           &syntax_error);
    CHECK(syntax_ != nullptr) << syntax_error.message;
    file_system_.Register(std::make_unique<gb::MemoryFileProtocol>());
  }

  // Assembles `text`, which must assemble, and returns it, or null if it
  // doesn't.
  std::unique_ptr<AsmProgram> AssembleAsmProgram(std::string_view text) {
    std::vector<gb::ParseError> errors;
    std::unique_ptr<AsmProgram> program =
        AssembleProgram(*syntax_, std::string(text), constants_, &errors);
    for (const gb::ParseError& error : errors) {
      ADD_FAILURE() << error.FormatMessage();
    }
    if (program == nullptr) {
      ADD_FAILURE() << "No program for: " << text;
      return nullptr;
    }
    EXPECT_TRUE(ValidateProgram(program->GetProgram()).ok());
    return program;
  }

  // Assembles `text`, which must assemble, and returns its program, or its
  // map.
  Program Assemble(std::string_view text) {
    std::unique_ptr<AsmProgram> program = AssembleAsmProgram(text);
    return program != nullptr ? program->GetProgram() : Program{};
  }
  ProgramMap AssembleMap(std::string_view text) {
    std::unique_ptr<AsmProgram> program = AssembleAsmProgram(text);
    return program != nullptr ? program->GetMap() : ProgramMap{};
  }

  // Assembles `text`, which must not assemble, and returns its errors.
  std::vector<gb::ParseError> AssembleErrors(std::string_view text) {
    std::vector<gb::ParseError> errors;
    EXPECT_EQ(AssembleProgram(*syntax_, std::string(text), constants_, &errors),
              nullptr)
        << text;
    EXPECT_THAT(errors, Not(IsEmpty())) << text;
    return errors;
  }

  // Returns the words of the program assembled from `text`, which has one
  // segment (see GetWords).
  std::vector<uint16_t> AssembleWords(std::string_view text) {
    Program program = Assemble(text);
    if (program.segments.size() != 1) {
      ADD_FAILURE() << "Expected one segment";
      return {};
    }
    return GetWords(program.segments[0]);
  }

  // Returns the value of each LDA in the first segment of the program
  // assembled from `text`, whose first segment has only LDAs.
  std::vector<uint16_t> AssembleAddresses(std::string_view text) {
    Program program = Assemble(text);
    if (program.segments.empty()) {
      ADD_FAILURE() << "Expected a segment";
      return {};
    }
    const std::vector<uint16_t> words = GetWords(program.segments[0]);
    std::vector<uint16_t> addresses;
    for (int i = 1; i < static_cast<int>(words.size()); i += 2) {
      addresses.push_back(words[i]);
    }
    return addresses;
  }

  // Returns a segment's words, from 0 to the end of its last data block, with
  // words that aren't written as 0.
  static std::vector<uint16_t> GetWords(const Program::Segment& segment) {
    std::vector<uint16_t> words;
    for (const Program::Segment::Data& data : segment.data) {
      words.resize(data.offset);
      words.insert(words.end(), data.data.begin(), data.data.end());
    }
    return words;
  }

  // Returns the instruction at `offset` in `words` as the syntax disassembles
  // it.
  std::string Disassemble(absl::Span<const uint16_t> words, int offset) {
    const InstructionForm* form = syntax_->FindForm(words[offset]);
    if (form == nullptr) {
      return "?";
    }
    return form->Disassemble(words.subspan(offset, form->GetSize()),
                             static_cast<uint16_t>(offset));
  }

  std::unique_ptr<AsmInstructionSet> asm_set_;
  std::unique_ptr<InstructionSetSyntax> syntax_;
  gb::FileSystem file_system_;
  std::vector<AsmConstant> constants_;  // The host's, for each Assemble.
};

TEST_F(ProgramAssemblerTest, DefaultProgram) {
  Program program = Assemble(".STACK 16\nNOP\n");
  ASSERT_THAT(program.banks, SizeIs(1));
  EXPECT_EQ(program.banks[0].assign_mask, 0xFFFF);
  ASSERT_THAT(program.segments, SizeIs(1));
  const Program::Segment& segment = program.segments[0];
  EXPECT_EQ(segment.bank, 0);
  EXPECT_EQ(segment.access, Program::Segment::Access::kReadWrite);
  EXPECT_EQ(segment.page_start, 0xFFFF);
  EXPECT_EQ(segment.page_count, 1);
  EXPECT_THAT(segment.data, ElementsAre(Program::Segment::Data{
                                .offset = 0, .data = {0x0000, 0}}));
  EXPECT_EQ(program.code_segment, 0);
  EXPECT_EQ(program.stack_segment, 0);
  EXPECT_EQ(program.data_segment, 0);
  EXPECT_EQ(program.extra_segment, 0);
  EXPECT_THAT(program.instances, ElementsAre(Program::Instance{}));
}

TEST_F(ProgramAssemblerTest, ErrorsAreReplaced) {
  std::vector<gb::ParseError> errors = {gb::ParseError("Old")};
  EXPECT_EQ(AssembleProgram(*syntax_, ".STACK 1\nFOO\n", &errors), nullptr);
  EXPECT_THAT(errors, ElementsAre(IsErrorAt(1, 0, "Unknown instruction FOO")));
  EXPECT_NE(AssembleProgram(*syntax_, ".STACK 1\n", &errors), nullptr);
  EXPECT_THAT(errors, IsEmpty());
}

TEST_F(ProgramAssemblerTest, TextErrorsAreInItsFile) {
  // Text given no path is the file "program", and text given one is that file,
  // with or without constants.
  std::vector<gb::ParseError> errors;
  EXPECT_EQ(AssembleProgram(*syntax_, ".STACK 1\nFOO\n", &errors), nullptr);
  ASSERT_THAT(errors, SizeIs(1));
  EXPECT_EQ(errors[0].GetLocation().filename, "program");
  EXPECT_EQ(AssembleProgram(*syntax_, "<main.oza>", ".STACK 1\nFOO\n", &errors),
            nullptr);
  ASSERT_THAT(errors, SizeIs(1));
  EXPECT_EQ(errors[0].GetLocation().filename, "<main.oza>");
  const AsmConstant constants[] = {{.name = "N", .value = 1}};
  EXPECT_EQ(AssembleProgram(*syntax_, "<main.oza>", ".STACK 1\nFOO N\n",
                            constants, &errors),
            nullptr);
  ASSERT_THAT(errors, SizeIs(1));
  EXPECT_EQ(errors[0].GetLocation().filename, "<main.oza>");
}

TEST_F(ProgramAssemblerTest, DefaultProgramSize) {
  // The contents and the stack, rounded up to whole pages.
  EXPECT_EQ(Assemble(".STACK 1").segments[0].page_count, 1);
  EXPECT_EQ(Assemble(".STACK 4096").segments[0].page_count, 1);
  EXPECT_EQ(Assemble(".STACK 4097").segments[0].page_count, 2);
  EXPECT_EQ(Assemble(".STACK 96\n.DS 4000").segments[0].page_count, 1);
  EXPECT_EQ(Assemble(".STACK 97\n.DS 4000").segments[0].page_count, 2);
  EXPECT_EQ(Assemble(".DS 4000\n.STACK 97").segments[0].page_count, 2);
  EXPECT_EQ(Assemble(".STACK 536\n.DS 65000").segments[0].page_count, 16);
}

TEST_F(ProgramAssemblerTest, ProgramTooBig) {
  EXPECT_THAT(AssembleErrors(".STACK 537\n.DS 65000"),
              ElementsAre(IsErrorAt(0, 0,
                                    "The stack passes the end of the "
                                    "segment, at 65536 words")));
  EXPECT_THAT(AssembleErrors(".STACK 1\n.DS 65535\n.DW 1, 2\n.DW 3\n"),
              ElementsAre(IsErrorAt(
                  2, 0, "This passes the end of the segment, at 65536 words")));
}

TEST_F(ProgramAssemblerTest, StackIsNeeded) {
  EXPECT_THAT(AssembleErrors(""),
              ElementsAre(IsErrorAt(0, 0, "needs its size, with .STACK")));
  EXPECT_THAT(AssembleErrors("NOP\n.DW 1\n"),
              ElementsAre(IsErrorAt(0, 0, "needs its size, with .STACK")));
  EXPECT_THAT(
      AssembleErrors(".STACK 1\n.STACK 2"),
      ElementsAre(IsErrorAt(1, 0, "The program's .STACK is already given")));
}

TEST_F(ProgramAssemblerTest, StackIsFirstPass) {
  EXPECT_THAT(AssembleErrors(".STACK SIZE\n.CONST SIZE = 5"),
              ElementsAre(IsErrorAt(0, 7, "SIZE is not defined")));
}

TEST_F(ProgramAssemblerTest, Instructions) {
  std::vector<uint16_t> words = AssembleWords(R"---(.STACK 1
    nop
    add r1, r2
    ADD R3, 1234h
    push.w 5
    PUSH.D 12345678h
    MVQ R7, 6
    JC Z, 0ABCDh
    RST SELF, 2
    RST.C 5, 3
  )---");
  int offset = 0;
  auto next = [&]() {
    const std::string text = Disassemble(words, offset);
    offset += syntax_->FindForm(words[offset])->GetSize();
    return text;
  };
  EXPECT_EQ(next(), "NOP");
  EXPECT_EQ(next(), "ADD.W R1, R2");
  EXPECT_EQ(next(), "ADD.W R3, 1234h");
  EXPECT_EQ(next(), "PUSH.W 0005h");
  EXPECT_EQ(next(), "PUSH.D 12345678h");
  EXPECT_EQ(next(), "MVQ R7, 6");
  EXPECT_EQ(next(), "JC Z, 0ABCDh");
  EXPECT_EQ(next(), "RST SELF, 2");
  EXPECT_EQ(next(), "RST.C 5, 3");
  EXPECT_EQ(offset, 14);
}

TEST_F(ProgramAssemblerTest, RelativeInstructions) {
  std::vector<uint16_t> words = AssembleWords(R"---(.STACK 1
    start:
      JPR start
      JPR end
      NOP
    end:
  )---");
  ASSERT_THAT(words, SizeIs(6));
  EXPECT_EQ(words[1], 0xFFFE);  // 0 - 2
  EXPECT_EQ(words[3], 0x0001);  // 5 - 4
  EXPECT_EQ(Disassemble(words, 0), "JPR 0000h");
  EXPECT_EQ(Disassemble(words, 2), "JPR 0005h");
}

TEST_F(ProgramAssemblerTest, Labels) {
  // A label's value is its offset, used above or below it.
  EXPECT_THAT(AssembleWords(R"---(.STACK 1
    .DW after, before
    before: .DW before
    LABEL:
    other:
      .DW label, OTHER, after
    after:
  )---"),
              ElementsAre(6, 2, 2, 3, 3, 6));
}

TEST_F(ProgramAssemblerTest, LocalLabels) {
  // Local labels are scoped from one label to the next, from the start of the
  // program.
  EXPECT_THAT(AssembleWords(R"---(.STACK 1
    @a: .DW @a
    first: .DW @A
    @a: .DW @a
    second:
    @a: .DW @a, first
  )---"),
              ElementsAre(0, 2, 2, 3, 1, 0));
}

TEST_F(ProgramAssemblerTest, LocalLabelErrors) {
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             "first: .DW 0\n"
                             "@x: .DW 0\n"
                             "second: .DW @x\n"),
              ElementsAre(IsErrorAt(3, 12, "@X is not defined")));
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             "@x: .DW 0\n"
                             "@X: .DW 0\n"),
              ElementsAre(IsErrorAt(2, 0, "@X is already defined")));
}

TEST_F(ProgramAssemblerTest, SymbolErrors) {
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             "loop: NOP\n"
                             "LOOP: NOP\n"
                             ".CONST loop = 1\n"),
              ElementsAre(IsErrorAt(2, 0, "LOOP is already defined"),
                          IsErrorAt(3, 7, "LOOP is already defined")));
  EXPECT_THAT(AssembleErrors(".STACK 1\n.DW nowhere\n"),
              ElementsAre(IsErrorAt(1, 4, "NOWHERE is not defined")));
}

TEST_F(ProgramAssemblerTest, Constants) {
  // A constant is evaluated where it is used, in that width.
  EXPECT_THAT(
      AssembleWords(R"---(.STACK 1
    .CONST MASK = ~1
    .CONST TWICE = MASK * 2
    .DW MASK, TWICE
    .DD MASK, TWICE
    .DW LATER
    .CONST LATER = 5
  )---"),
      ElementsAre(0xFFFE, 0xFFFC, 0xFFFE, 0xFFFF, 0xFFFC, 0xFFFF, 5, 0));
}

TEST_F(ProgramAssemblerTest, LowAndHighWords) {
  // A dword's low and high words can be written where a word is used.
  EXPECT_THAT(AssembleWords(R"---(.STACK 1
    .CONST BIG = 12345678h
    .DW LOW(BIG), HIGH(BIG), HIGH(LATER)
    .DD LOW(BIG)
    .CONST LATER = 70000
  )---"),
              ElementsAre(0x5678, 0x1234, 1, 0x5678, 0, 0));
  std::vector<uint16_t> words = AssembleWords(R"---(.STACK 1
    .CONST BIG = 30005h
    MVQ R1, HIGH(BIG)
    PUSH.W LOW(BIG)
    PUSH.D HIGH(BIG)
  )---");
  EXPECT_EQ(Disassemble(words, 0), "MVQ R1, 3");
  EXPECT_EQ(Disassemble(words, 1), "PUSH.W 0005h");
  EXPECT_EQ(Disassemble(words, 3), "PUSH.D 00000003h");
}

TEST_F(ProgramAssemblerTest, Comparisons) {
  // A comparison is 1 or 0, in any expression.
  EXPECT_THAT(AssembleWords(R"---(.STACK 1
    .CONST CORES = 2
    .DW CORES == 2, CORES != 2, CORES < 2, CORES <= 2, CORES > 1, CORES >= 3
    .DD -1 == 0FFFFh, -1 == 0FFFFFFFFh
  )---"),
              ElementsAre(1, 0, 0, 1, 1, 0, 0, 0, 1, 0));
  std::vector<uint16_t> words = AssembleWords(R"---(.STACK 1
    .CONST CORES = 2
    MVQ R1, CORES >= 2
    PUSH.W (CORES == 1) + 5
  )---");
  EXPECT_EQ(Disassemble(words, 0), "MVQ R1, 1");
  EXPECT_EQ(Disassemble(words, 1), "PUSH.W 0005h");
}

TEST_F(ProgramAssemblerTest, OffsetInConstant) {
  // $ is the offset of the statement, and in a constant, where it is defined.
  EXPECT_THAT(AssembleWords(R"---(.STACK 1
    .DW $, $
    table:
      .DW 1, 2, 3
    .CONST TABLE_SIZE = $ - table
    .DW TABLE_SIZE, $
  )---"),
              ElementsAre(0, 0, 1, 2, 3, 3, 5, 0));
}

TEST_F(ProgramAssemblerTest, LocalLabelInConstant) {
  // A constant's local labels are those of the scope it is defined in.
  EXPECT_THAT(AssembleWords(R"---(.STACK 1
    first:
      .CONST HERE = @here
    @here:
      .DW HERE
    second:
    @here:
      .DW HERE, @here
  )---"),
              ElementsAre(0, 0, 1, 0));
}

TEST_F(ProgramAssemblerTest, RecursiveConstants) {
  EXPECT_THAT(AssembleErrors(".STACK 1\n.CONST A = A + 1\n"),
              ElementsAre(IsErrorAt(1, 7, "The value of A depends on itself")));
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             ".CONST A = B\n"
                             ".CONST B = A\n"
                             ".DW A, B\n"),
              ElementsAre(IsErrorAt(1, 7, "The value of A depends on itself")));
}

TEST_F(ProgramAssemblerTest, ConstantErrors) {
  // An error in a constant is reported once, where it is.
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             ".CONST A = 1 / 0\n"
                             ".DW A\n"
                             ".DD A\n"),
              ElementsAre(IsErrorAt(1, 13, "Division by zero")));

  // A constant's value as a symbol is its dword value, so it must have one,
  // even if it isn't used.
  EXPECT_THAT(AssembleErrors(".STACK 1\n.CONST BIG = 100000000h\n"),
              ElementsAre(IsErrorAt(
                  1, 13, "Value 4294967296 does not fit in a dword")));
  EXPECT_THAT(AssembleErrors(".STACK 1\n.CONST A = NOWHERE\n"),
              ElementsAre(IsErrorAt(1, 11, "NOWHERE is not defined")));
}

TEST_F(ProgramAssemblerTest, ConstantUsedAsAWord) {
  // A constant with a value that can't be evaluated as a word is an error
  // where it is used as one.
  EXPECT_THAT(
      AssembleErrors(".STACK 1\n"
                     ".CONST BIG = 70000\n"
                     ".CONST LESS = BIG - 10000\n"
                     ".DD BIG, LESS\n"
                     ".DW BIG\n"
                     ".DW 1, LESS + 1\n"
                     ".DW BIG\n"),
      ElementsAre(
          IsErrorAt(4, 4,
                    "BIG can't be evaluated as a word: Value 70000 does not "
                    "fit in a word"),
          IsErrorAt(5, 7,
                    "LESS can't be evaluated as a word: BIG can't be "
                    "evaluated as a word: Value 70000 does not fit in a word"),
          IsErrorAt(6, 4, "BIG can't be evaluated as a word")));
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             ".CONST BIG = 70000\n"
                             ".DS BIG\n"),
              ElementsAre(IsErrorAt(2, 4, "BIG can't be evaluated as a word")));
}

TEST_F(ProgramAssemblerTest, FirstPassValues) {
  // Code word values, literal numbers, and .DS counts must be defined above.
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".CONST N = 2\n"
                            "start: .DS N\n"
                            "MVQ R1, N + start\n"),
              ElementsAre(0, 0, 0x0411, 0));
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             ".DS N\n"
                             "MVQ R1, N\n"
                             "JC LATER, 0\n"
                             ".CONST N = 2\n"
                             ".CONST LATER = 4\n"),
              ElementsAre(IsErrorAt(1, 4, "N is not defined"),
                          IsErrorAt(2, 8, "N is not defined"),
                          IsErrorAt(3, 3, "LATER is not defined")));

  // A constant that uses a label below it is defined, but it can't be
  // evaluated until the label is.
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             ".CONST N = later\n"
                             ".DS N\n"
                             "later:\n"),
              ElementsAre(IsErrorAt(1, 11, "LATER is not defined")));
}

TEST_F(ProgramAssemblerTest, ValueSetNames) {
  // A value set's names are ahead of a symbol of the same name.
  std::vector<uint16_t> words = AssembleWords(R"---(.STACK 1
    .CONST Z = 1
    JC Z, Z
    JC nz, Z + 1
  )---");
  EXPECT_EQ(Disassemble(words, 0), "JC Z, 0001h");
  EXPECT_EQ(Disassemble(words, 2), "JC NZ, 0002h");
}

TEST_F(ProgramAssemblerTest, CodeValueTooBig) {
  EXPECT_THAT(AssembleErrors(".STACK 1\nMVQ R1, 4 + 4\n"),
              ElementsAre(IsErrorAt(1, 8, "Value 8 does not fit in 3 bits")));
}

TEST_F(ProgramAssemblerTest, RegisterRules) {
  EXPECT_THAT(
      AssembleErrors(".STACK 1\n"
                     "MVIR (R1), (R1)\n"
                     "MVIR (R7), (R1)\n"
                     "MVIR (R1), (R7)\n"
                     "CPIR R7, (R7)\n"),
      ElementsAre(IsErrorAt(1, 12, "MVIR can't use R1 for both registers"),
                  IsErrorAt(2, 6, "MVIR can't use R7 for this argument"),
                  IsErrorAt(3, 12, "MVIR can't use R7 for this argument"),
                  IsErrorAt(4, 10, "CPIR can't use R7 for this argument")));
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            "MVIR (R1), (R2)\n"
                            "CPIR R7, (R6)\n"),
              ElementsAre(0x0911, 0x0A37));
}

TEST_F(ProgramAssemblerTest, Data) {
  EXPECT_THAT(
      AssembleWords(".STACK 1\n"
                    ".DW 1, -1, 'A' + 1, \"AB\"\n"
                    ".DD 12345678h, -1\n"),
      ElementsAre(1, 0xFFFF, 0x42, 0x4241, 0x5678, 0x1234, 0xFFFF, 0xFFFF));
  EXPECT_THAT(
      AssembleErrors(".STACK 1\n.DW 10000h, 20000h\n.DD 100000000h\n"),
      ElementsAre(IsErrorAt(1, 4, "Value 65536 does not fit in a word"),
                  IsErrorAt(1, 12, "Value 131072 does not fit in a word"),
                  IsErrorAt(2, 4, "Value 4294967296 does not fit in a dword")));
}

TEST_F(ProgramAssemblerTest, Strings) {
  // A string on its own in .DW is its words, and in an expression, a word.
  EXPECT_THAT(
      AssembleWords(".STACK 1\n"
                    ".DW 'Hi', \"Hi!\", '', 0, ('A'), 'It''s'\n"),
      ElementsAre('H', 'i', 0x6948, 0x0021, 0, 'A', 'I', 't', '\'', 's'));
  EXPECT_THAT(AssembleErrors(".STACK 1\n.DW \"\xE2\x82\xAC\"\n"),
              ElementsAre(IsErrorAt(1, 4, "")));
  EXPECT_THAT(
      AssembleErrors(".STACK 1\n.DW ('AB')\n.DD 'AB'\n"),
      ElementsAre(
          IsErrorAt(1, 5, "A string in an expression must be one word"),
          IsErrorAt(2, 4, "A string in an expression must be one word")));
}

// Returns the words of `text`, one character per word, as STR writes it.
std::vector<uint16_t> CharWords(std::string_view text) {
  return std::vector<uint16_t>(text.begin(), text.end());
}

// Returns `words` as a segment's words, with the 0 a program writes after an
// odd count of them.
std::vector<uint16_t> SegmentWords(std::vector<uint16_t> words) {
  if (words.size() % 2 != 0) {
    words.push_back(0);
  }
  return words;
}

TEST_F(ProgramAssemblerTest, SourceText) {
  // STR is the text of its tokens as written, with one space where the source
  // has any between them, one character per word, and PSTR is the same text
  // packed.
  std::vector<uint16_t> expected;
  for (std::string_view text : {"screen", "a + 1", "'It''s' x", "d(x), [r1]"}) {
    absl::c_copy(CharWords(text), std::back_inserter(expected));
  }
  expected.insert(expected.end(), {0x6261, 0x0063, 0x6261});
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".DW STR(screen), STR(  a  +\t1 )\n"
                            ".DW STR('It''s' x), STR(d(x), [r1]), STR()\n"
                            ".DW PSTR(abc), PSTR(ab), PSTR()\n"),
              ElementsAreArray(SegmentWords(expected)));

  // Its words are in a SIZE's field, as a string's are.
  EXPECT_THAT(AssembleWords(".STACK 1\n.DW SIZE(4) STR(ab), SIZE(1) PSTR(a)\n"),
              ElementsAre('a', 'b', 0, 0, 'a', 0));
  EXPECT_THAT(AssembleErrors(".STACK 1\n.DW SIZE(1) STR(ab)\n"),
              ElementsAre(IsErrorAt(
                  1, 12, "passes the end of its field, at its SIZE of 1")));

  // STR and PSTR can still be symbols.
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".CONST STR = 5\n"
                            ".CONST PSTR = 6\n"
                            ".DW STR, PSTR + 1\n"),
              ElementsAre(5, 7));
}

TEST_F(ProgramAssemblerTest, SourceTextErrors) {
  // U+20AC is "\xE2\x82\xAC" in UTF-8.
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             ".DD STR(a)\n"
                             ".DW PSTR('\xE2\x82\xAC')\n"
                             ".DW STR('\xE2\x82\xAC')\n"
                             ".DW 1, STR(a\n"),
              ElementsAre(IsErrorAt(1, 4, "STR and PSTR are only in .DW"),
                          IsErrorAt(2, 4, "U+20AC does not fit in a byte"),
                          IsErrorAt(4, 12, "Expected ')'")));
}

TEST_F(ProgramAssemblerTest, ErrorDirective) {
  // .ERROR's message joins its items: strings' text, numbers in unsigned
  // decimal, or signed with SIGNED, or in hex with HEX, WORD, or DWORD, and
  // STR's text.
  EXPECT_THAT(
      AssembleErrors(
          ".STACK 1\n"
          ".CONST TABLE = 0F00h\n"
          ".ERROR 'At ', HEX(TABLE), \" by \", 3 + 4, ' words'\n"
          "  .ERROR 70000, ' ', HEX(70000), ' ', HEX(0A0h)\n"
          ".ERROR STR(a  +  b), ' is', '', ' ''x'''\n"
          ".ERROR 0 - 2, ' ', SIGNED(0 - 2), ' ', SIGNED(5)\n"
          ".ERROR WORD(0A0h), ' ', WORD(12345678h), ' ', DWORD(0A0h)\n"),
      ElementsAre(IsErrorAt(2, 0, "At 0F00h by 7 words"),
                  IsErrorAt(3, 2, "70000 00011170h 00A0h"),
                  IsErrorAt(4, 0, "a + b is 'x'"),
                  IsErrorAt(5, 0, "4294967294 -2 5"),
                  IsErrorAt(6, 0, "00A0h 5678h 000000A0h")));

  // SIGNED, HEX, WORD, and DWORD can still be symbols.
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             ".CONST SIGNED = 1\n"
                             ".CONST HEX = 2\n"
                             ".CONST WORD = 3\n"
                             ".CONST DWORD = 4\n"
                             ".ERROR SIGNED + HEX + WORD + DWORD\n"),
              ElementsAre(IsErrorAt(5, 0, "10")));
}

TEST_F(ProgramAssemblerTest, ErrorDirectiveInIf) {
  // An .ERROR that isn't assembled is never read.
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".DW 1\n"
                            ".IF $ > 1\n"
                            "  .ERROR 'Too big: ', $, \" \", LATER\n"
                            ".ENDIF\n"
                            ".CONST LATER = 1\n"),
              ElementsAre(1, 0));
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             ".DW 1, 2\n"
                             ".IF $ > 1\n"
                             "  .ERROR 'Too big: ', $\n"
                             ".ENDIF\n"),
              ElementsAre(IsErrorAt(3, 2, "Too big: 2")));
}

TEST_F(ProgramAssemblerTest, ErrorDirectiveItemErrors) {
  // An item with an error is reported in place of the message, and each item
  // must be known as the .ERROR is read.
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             ".ERROR 'A', LATER, 'B'\n"
                             ".ERROR HEX(1 / 0)\n"
                             ".ERROR 'AB' + 1\n"
                             ".CONST LATER = 1\n"),
              ElementsAre(IsErrorAt(1, 12, "LATER is not defined"),
                          IsErrorAt(2, 13, "Division by zero"),
                          IsErrorAt(3, 7, "must be one word")));
}

TEST_F(ProgramAssemblerTest, FixedSizeData) {
  // SIZE pads .DW's items with zeros, and items that fill it exactly have
  // none.
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".CONST NAME_SIZE = 4\n"
                            ".DW SIZE(NAME_SIZE) \"A.TXT\"\n"
                            ".DW SIZE(4) 1, 'AB'\n"
                            ".DW SIZE(2) \"ABCD\"\n"
                            "end: .DW SIZE(0) ''\n"
                            ".DW SIZE(2) end\n"),
              ElementsAre(0x2E41, 0x5854, 0x0054, 0, 1, 'A', 'B', 0, 0x4241,
                          0x4443, 10, 0));

  // Any item can have a SIZE, which starts a field of its own up to the next
  // SIZE, and items before the first SIZE are only their own words.
  EXPECT_THAT(
      AssembleWords(".STACK 1\n"
                    ".DW SIZE(6) \"HELLO\", SIZE(2) \"TXT\"\n"
                    ".DW 7, 'A', SIZE(2) 1, 2, SIZE(3) '', SIZE(1) 3\n"),
      ElementsAre(0x4548, 0x4C4C, 0x004F, 0, 0, 0, 0x5854, 0x0054, 7, 'A', 1, 2,
                  0, 0, 0, 3));

  // SIZE can still be a symbol.
  EXPECT_THAT(AssembleWords(".STACK 1\n.CONST SIZE = 7\n.DW SIZE, SIZE + 1\n"),
              ElementsAre(7, 8));

  // Only the item that passes the end is an error.
  EXPECT_THAT(
      AssembleErrors(".STACK 1\n"
                     ".DW SIZE(2) 1, 'AB', 3\n"
                     ".DW SIZE(2) \"ABCDE\"\n"
                     ".DW SIZE(LATER) 1\n"
                     ".CONST LATER = 1\n"),
      ElementsAre(
          IsErrorAt(1, 15, "passes the end of its field, at its SIZE of 2"),
          IsErrorAt(2, 12, "passes the end of its field, at its SIZE of 2"),
          IsErrorAt(3, 9, "LATER is not defined")));

  // Each field is checked on its own, and the items after a SIZE with an
  // error aren't checked, up to the next SIZE.
  EXPECT_THAT(
      AssembleErrors(".STACK 1\n"
                     ".DW SIZE(1) 1, SIZE(1) 2, 3, SIZE(1) 4\n"
                     ".DW SIZE(1) 1, SIZE(LATER) 2, 3, SIZE(1) 4, 5\n"
                     ".CONST LATER = 1\n"),
      ElementsAre(
          IsErrorAt(1, 26, "passes the end of its field, at its SIZE of 1"),
          IsErrorAt(2, 20, "LATER is not defined"),
          IsErrorAt(2, 44, "passes the end of its field, at its SIZE of 1")));

  // A string with an error is only that error, and its field is the items
  // after it. U+0100 is "\xC4\x80" in UTF-8.
  EXPECT_THAT(AssembleErrors(".STACK 1\n.DW SIZE(2) \"\xC4\x80\", 1, 2\n"),
              ElementsAre(IsErrorAt(1, 12, "U+0100 does not fit in a byte")));

  // In .DD, SIZE is in dwords.
  EXPECT_THAT(AssembleWords(".STACK 1\n.DD SIZE(2) 12345678h\n"),
              ElementsAre(0x5678, 0x1234, 0, 0));
  EXPECT_THAT(AssembleWords(".STACK 1\n.DD 1, SIZE(2) 2, SIZE(1) 3\n"),
              ElementsAre(1, 0, 2, 0, 0, 0, 3, 0));
  EXPECT_THAT(AssembleErrors(".STACK 1\n.DD SIZE(1) 1, 2\n"),
              ElementsAre(IsErrorAt(
                  1, 15, "passes the end of its field, at its SIZE of 1")));
}

TEST_F(ProgramAssemblerTest, DataBlocks) {
  // Each run of written words is a block, widened to aligned pairs, so
  // reserved words are left out.
  Program program = Assemble(R"---(.STACK 1
    .DW 1
    .DS 3
    .DW 2, 3
    .DS 4
    .DW 4
    .DS 1
    .DW 5, 6, 7
  )---");
  using Data = Program::Segment::Data;
  EXPECT_THAT(program.segments[0].data,
              ElementsAre(Data{.offset = 0, .data = {1, 0}},
                          Data{.offset = 4, .data = {2, 3}},
                          Data{.offset = 10, .data = {4, 0, 5, 6, 7, 0}}));
  EXPECT_THAT(Assemble(".STACK 1\n.DS 5").segments[0].data, IsEmpty());
}

TEST_F(ProgramAssemblerTest, BareProgram) {
  // The default program's data blocks, with its contents before its stack,
  // reserved words included, rounded up to whole units.
  std::unique_ptr<AsmProgram> program = AssembleAsmProgram(R"---(.STACK 64
    .DW 1
    .DS 3
    .DW 2, 3
    .DS 3
  )---");
  ASSERT_NE(program, nullptr);
  const absl::StatusOr<BareProgram>& bare_program = program->GetBareProgram();
  ASSERT_TRUE(bare_program.ok()) << bare_program.status();
  EXPECT_EQ(bare_program->contents_words, 10);
  EXPECT_EQ(bare_program->stack_words, 64);
  EXPECT_EQ(bare_program->data, program->GetProgram().segments[0].data);
}

TEST_F(ProgramAssemblerTest, BareProgramOfOnlyAStack) {
  std::unique_ptr<AsmProgram> program = AssembleAsmProgram(".STACK 16");
  ASSERT_NE(program, nullptr);
  const absl::StatusOr<BareProgram>& bare_program = program->GetBareProgram();
  ASSERT_TRUE(bare_program.ok()) << bare_program.status();
  EXPECT_EQ(*bare_program, (BareProgram{.stack_words = 16}));
}

TEST_F(ProgramAssemblerTest, BareProgramNeedsDefaultProgram) {
  std::unique_ptr<AsmProgram> program = AssembleAsmProgram(
      ".STACK 4\n.SEGMENT main CODE STACK DATA EXTRA\nNOP\n");
  ASSERT_NE(program, nullptr);
  EXPECT_THAT(program->GetBareProgram().status().message(),
              HasSubstr("declares segments"));
}

TEST_F(ProgramAssemblerTest, BareProgramAddresses) {
  // A bare program starts BC and BD at its start, as loading a program file
  // does, so labels in addresses from them work in both.
  std::unique_ptr<AsmProgram> program = AssembleAsmProgram(
      ".STACK 4\nLDA R1, D(value)\nLDA R1, D(5)\nLDA R1, S(5)\n"
      "LDA R1, E(5)\nvalue: .DS 1\n");
  ASSERT_NE(program, nullptr);
  EXPECT_TRUE(program->GetBareProgram().ok())
      << program->GetBareProgram().status();

  // But not BS or BE, so a label in an address from either can't be in one,
  // though it is still in the program.
  program = AssembleAsmProgram(
      ".STACK 4\nLDA R1, D(value)\nLDA R1, S(value + 1)\n"
      "LDA R1, E(value)\nvalue: .DS 2\n");
  ASSERT_NE(program, nullptr);
  EXPECT_THAT(program->GetBareProgram().status().message(),
              AllOf(HasSubstr("(3:11) is in an address from BS, which a bare "
                              "program starts at the end of its stack words"),
                    HasSubstr("so it can't be a bare program")));
  program = AssembleAsmProgram(
      ".STACK 4\nLDA R1, D(value)\nLDA R1, E(value)\nvalue: .DS 1\n");
  ASSERT_NE(program, nullptr);
  EXPECT_THAT(program->GetBareProgram().status().message(),
              HasSubstr("(3:11) is in an address from BE, which a bare "
                        "program leaves as it is"));
}

TEST_F(ProgramAssemblerTest, BareProgramPastBank) {
  // The contents round up to a word more than the program's, which with its
  // stack passes the end of a bank.
  std::unique_ptr<AsmProgram> program =
      AssembleAsmProgram(".STACK 3\n.DS 65533");
  ASSERT_NE(program, nullptr);
  EXPECT_THAT(program->GetBareProgram().status().message(),
              HasSubstr("pass the end of a bank"));

  // Or the contents are more than a word can hold.
  program = AssembleAsmProgram(".STACK 1\n.DS 65535");
  ASSERT_NE(program, nullptr);
  EXPECT_THAT(program->GetBareProgram().status().message(),
              HasSubstr("contents are 65536 words"));
}

TEST_F(ProgramAssemblerTest, NoFormMatches) {
  EXPECT_THAT(AssembleErrors(".STACK 1\n  add 5, r1\n"),
              ElementsAre(IsErrorAt(1, 2,
                                    "No form of add matches. Its forms are:\n"
                                    "  ADD.W $r, $r\n"
                                    "  ADD.W $r, $v")));
}

TEST_F(ProgramAssemblerTest, MoreThanOneFormMatches) {
  EXPECT_THAT(AssembleErrors(".STACK 1\n  PUSH 5\n"),
              ElementsAre(IsErrorAt(1, 2,
                                    "More than one form of PUSH matches:\n"
                                    "  PUSH.W $v\n"
                                    "  PUSH.D $V")));

  // SELF is only ambiguous where it is a symbol.
  EXPECT_THAT(AssembleWords(".STACK 1\nRST SELF, 1\n"), SizeIs(2));
  EXPECT_THAT(AssembleErrors(".STACK 1\n.CONST SELF = 1\nRST SELF, 1\n"),
              ElementsAre(IsErrorAt(2, 0,
                                    "More than one form of RST matches:\n"
                                    "  RST SELF, $#2\n"
                                    "  RST.C $#3, $#2")));
}

TEST_F(ProgramAssemblerTest, LineErrors) {
  EXPECT_THAT(AssembleErrors(".STACK 1\nFOO R1\n"),
              ElementsAre(IsErrorAt(1, 0, "Unknown instruction FOO")));
  EXPECT_THAT(AssembleErrors(".STACK 1\nADD . W R1, R2\n"),
              ElementsAre(IsErrorAt(1, 0, "No form of ADD matches")));
  EXPECT_THAT(AssembleErrors(".STACK 1\n. DW 1\n"),
              ElementsAre(IsErrorAt(1, 2, "with no space after the '.'")));
  EXPECT_THAT(AssembleErrors(".STACK 1\n.FOO 1\n"),
              ElementsAre(IsErrorAt(1, 1, "Unknown directive")));
  EXPECT_THAT(AssembleErrors(".STACK 1\n.CONST X 5\n"),
              ElementsAre(IsErrorAt(1, 9, "")));
  EXPECT_THAT(AssembleErrors(".STACK 1\nR1: NOP\n"),
              ElementsAre(IsErrorAt(1, 0, "")));
}

TEST_F(ProgramAssemblerTest, Segments) {
  // Statements assemble into the current segment, which .SEGMENT switches,
  // and a label is an offset in its segment.
  Program program = Assemble(R"---(.STACK 4
    .SEGMENT main CODE
    start:
      NOP
      .DW value
    .SEGMENT vars DATA
      .DW 1
    value:
      .DW 2
    .SEGMENT Main
      .DW start, $
    .SEGMENT stack STACK
  )---");
  ASSERT_THAT(program.segments, SizeIs(3));
  EXPECT_THAT(GetWords(program.segments[0]), ElementsAre(0, 1, 0, 2));
  EXPECT_THAT(GetWords(program.segments[1]), ElementsAre(1, 2));
  EXPECT_THAT(program.segments[2].data, IsEmpty());
  for (const Program::Segment& segment : program.segments) {
    EXPECT_EQ(segment.bank, 0);
    EXPECT_EQ(segment.access, Program::Segment::Access::kReadWrite);
    EXPECT_EQ(segment.page_start, 0xFFFF);
    EXPECT_EQ(segment.page_count, 1);
  }
  EXPECT_THAT(program.banks, ElementsAre(Program::Bank{}));
  EXPECT_EQ(program.code_segment, 0);
  EXPECT_EQ(program.stack_segment, 2);
  EXPECT_EQ(program.data_segment, 1);
  EXPECT_EQ(program.extra_segment, 0xFFFF);
  EXPECT_THAT(program.instances, ElementsAre(Program::Instance{}));
}

TEST_F(ProgramAssemblerTest, SegmentRoles) {
  // A segment can have several roles, or none, and a role can have no
  // segment, as a data only program has no code.
  Program program = Assemble(
      ".STACK 1\n"
      ".SEGMENT empty\n"
      ".SEGMENT all EXTRA CODE STACK DATA\n");
  EXPECT_THAT(program.segments, SizeIs(2));
  EXPECT_EQ(program.code_segment, 1);
  EXPECT_EQ(program.stack_segment, 1);
  EXPECT_EQ(program.data_segment, 1);
  EXPECT_EQ(program.extra_segment, 1);
  program = Assemble(".SEGMENT vars DATA\n.DW 5\n");
  EXPECT_EQ(program.code_segment, 0xFFFF);
  EXPECT_EQ(program.stack_segment, 0xFFFF);
  EXPECT_EQ(program.data_segment, 0);
  EXPECT_EQ(program.extra_segment, 0xFFFF);

  EXPECT_THAT(AssembleErrors(".SEGMENT a CODE\n.SEGMENT b DATA CODE\n"),
              ElementsAre(IsErrorAt(
                  1, 16, "The CODE role is already the segment A's")));
  EXPECT_THAT(AssembleErrors(".SEGMENT a DATA data\n"),
              ElementsAre(IsErrorAt(0, 16, "DATA is already given")));
}

TEST_F(ProgramAssemblerTest, SegmentAttributesOnlyWhereDeclared) {
  EXPECT_THAT(AssembleErrors(".SEGMENT a DATA\n.SEGMENT a DATA\n"),
              ElementsAre(IsErrorAt(1, 11,
                                    "A segment's attributes are only given "
                                    "where it is first declared, and A is "
                                    "already declared")));
}

TEST_F(ProgramAssemblerTest, BeforeTheFirstSegment) {
  // Constants and .STACK can be before the first .SEGMENT, but nothing in a
  // segment can.
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".CONST N = 5\n"
                            ".SEGMENT main CODE STACK\n"
                            ".DW N\n"),
              ElementsAre(5, 0));
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             "NOP\n"
                             ".DW 1\n"
                             ".SEGMENT main CODE STACK\n"),
              ElementsAre(IsErrorAt(1, 0,
                                    "The program declares segments, so this "
                                    "must be in one, after a .SEGMENT")));
  EXPECT_THAT(AssembleErrors("start:\n.SEGMENT main CODE\n"),
              ElementsAre(IsErrorAt(0, 0, "The program declares segments")));
  EXPECT_THAT(AssembleErrors(".DS 0\n.SEGMENT main CODE\n"),
              ElementsAre(IsErrorAt(0, 0, "The program declares segments")));
}

TEST_F(ProgramAssemblerTest, SegmentStack) {
  EXPECT_THAT(AssembleErrors(".SEGMENT main CODE\n.SEGMENT stack STACK\n"),
              ElementsAre(IsErrorAt(1, 9, "needs its size, with .STACK")));
  EXPECT_THAT(AssembleErrors(".STACK 4\n.SEGMENT main CODE DATA\n"),
              ElementsAre(IsErrorAt(0, 0,
                                    "No segment has the STACK role, so the "
                                    "program can't have .STACK")));
}

TEST_F(ProgramAssemblerTest, SegmentSizes) {
  // Each segment is its contents, and the stack segment its stack too, in
  // whole pages.
  Program program = Assemble(
      ".STACK 100\n"
      ".SEGMENT main CODE\n"
      ".DS 4097\n"
      ".SEGMENT stack STACK\n"
      ".DS 3996\n"
      ".SEGMENT vars DATA\n"
      ".DS 3996\n");
  ASSERT_THAT(program.segments, SizeIs(3));
  EXPECT_EQ(program.segments[0].page_count, 2);
  EXPECT_EQ(program.segments[1].page_count, 1);
  EXPECT_EQ(program.segments[2].page_count, 1);
  program = Assemble(".STACK 100\n.SEGMENT stack STACK\n.DS 3997\n");
  EXPECT_EQ(program.segments[0].page_count, 2);

  EXPECT_THAT(AssembleErrors(".SEGMENT main CODE\n"
                             ".DS 65535\n"
                             ".SEGMENT vars DATA\n"
                             ".DS 65535\n"
                             ".SEGMENT main\n"
                             ".DW 1, 2\n"),
              ElementsAre(IsErrorAt(
                  5, 0, "This passes the end of the segment, at 65536 words")));
  EXPECT_THAT(AssembleErrors(".STACK 2\n"
                             ".SEGMENT stack STACK\n"
                             ".DS 65535\n"),
              ElementsAre(IsErrorAt(0, 0,
                                    "The stack passes the end of the "
                                    "segment, at 65536 words")));
}

TEST_F(ProgramAssemblerTest, SegmentsLoad) {
  Program program = Assemble(R"---(.STACK 4
    .SEGMENT stack STACK
    .SEGMENT main CODE
      .DW 1, 2, 3
    .SEGMENT vars DATA PAGE(10)
      .DS 4096
      .DW 4, 5
  )---");
  Processor processor(ProcessorConfig::MultiBank(1));
  ProgramLoader loader(&processor);
  const ProgramLoader::Handle handle = loader.Load(program);
  ASSERT_NE(handle, ProgramLoader::kInvalidHandle);
  const CpuCore::ResetParams params = loader.GetResetParams(handle);
  MemoryBank& memory = *processor.GetMemory(0);
  EXPECT_THAT(memory.GetMem(params.bc, 3), ElementsAre(1, 2, 3));
  EXPECT_EQ(params.bd, 10 * kMemoryBankPageSize);
  EXPECT_THAT(memory.GetMem(params.bd + 4096, 2), ElementsAre(4, 5));

  // The stack is a page of its own, and its top is the end of the page.
  EXPECT_EQ(params.bs % kMemoryBankPageSize, 0);
  const int stack_page = params.bs / kMemoryBankPageSize - 1;
  EXPECT_NE(stack_page, params.bc / kMemoryBankPageSize);
  EXPECT_NE(stack_page, params.bd / kMemoryBankPageSize);
  EXPECT_NE(stack_page, params.bd / kMemoryBankPageSize + 1);
}

TEST_F(ProgramAssemblerTest, SegmentAttributes) {
  Program program = Assemble(
      ".CONST BASE = 4\n"
      ".SEGMENT fixed ROM PAGE(2) PAGES(3)\n"
      ".SEGMENT expressions PAGES(BASE / 2) "
      "PAGE(BASE + 1)\n");
  ASSERT_THAT(program.segments, SizeIs(2));
  EXPECT_EQ(program.segments[0].access, Program::Segment::Access::kReadOnly);
  EXPECT_EQ(program.segments[0].page_start, 2);
  EXPECT_EQ(program.segments[0].page_count, 3);
  EXPECT_EQ(program.segments[1].access, Program::Segment::Access::kReadWrite);
  EXPECT_EQ(program.segments[1].page_start, 5);
  EXPECT_EQ(program.segments[1].page_count, 2);
}

TEST_F(ProgramAssemblerTest, SegmentAttributeErrors) {
  EXPECT_THAT(AssembleErrors(".SEGMENT a PAGE(N)\n.CONST N = 1\n"),
              ElementsAre(IsErrorAt(0, 16, "N is not defined")));
  EXPECT_THAT(
      AssembleErrors(".SEGMENT a PAGE(16)\n"
                     ".SEGMENT b PAGES(0)\n"
                     ".SEGMENT c PAGES(17)\n"),
      ElementsAre(
          IsErrorAt(0, 16, "A segment's page must be from 0 to 15"),
          IsErrorAt(1, 17, "A segment's size in pages must be from 1 to 16"),
          IsErrorAt(2, 17, "A segment's size in pages must be from 1 to 16")));
  EXPECT_THAT(AssembleErrors(".SEGMENT a ROM rom PAGE(1) PAGE(2) PAGES(1) "
                             "PAGES(1)\n"),
              ElementsAre(IsErrorAt(0, 15, "ROM is already given"),
                          IsErrorAt(0, 27, "PAGE is already given"),
                          IsErrorAt(0, 44, "PAGES is already given")));
}

TEST_F(ProgramAssemblerTest, SegmentPages) {
  // PAGES gives a segment more pages than its contents need, at the end, so
  // the stack gets them.
  Program program = Assemble(
      ".STACK 10\n"
      ".SEGMENT stack STACK PAGES(3)\n"
      ".DW 1\n");
  ASSERT_THAT(program.segments, SizeIs(1));
  EXPECT_EQ(program.segments[0].page_count, 3);
  EXPECT_THAT(GetWords(program.segments[0]), ElementsAre(1, 0));

  EXPECT_THAT(AssembleErrors(".SEGMENT main PAGES(1)\n.DS 4097\n"),
              ElementsAre(IsErrorAt(0, 14,
                                    "MAIN needs 2 pages (4097 words), but "
                                    "PAGES gives it 1")));
  EXPECT_THAT(AssembleErrors(".STACK 2\n"
                             ".SEGMENT stack STACK PAGES(1)\n"
                             ".DS 4095\n"),
              ElementsAre(IsErrorAt(1, 21,
                                    "STACK needs 2 pages (4097 words), but "
                                    "PAGES gives it 1")));
}

TEST_F(ProgramAssemblerTest, SegmentPastTheEndOfTheBank) {
  EXPECT_THAT(AssembleErrors(".SEGMENT a PAGE(15) PAGES(2)\n"),
              ElementsAre(IsErrorAt(0, 11,
                                    "A's 2 pages from page 15 pass the end of "
                                    "the bank, at page 16")));
  EXPECT_THAT(AssembleErrors(".SEGMENT a PAGE(15)\n.DS 4097\n"),
              ElementsAre(IsErrorAt(0, 11,
                                    "A's 2 pages from page 15 pass the end of "
                                    "the bank, at page 16")));

  // A segment too big for any bank is reported once.
  EXPECT_THAT(
      AssembleErrors(".SEGMENT a PAGE(0) PAGES(1)\n"
                     ".DS 65535\n"
                     ".DW 1, 2\n"),
      ElementsAre(IsErrorAt(2, 0, "This passes the end of the segment")));

  // Segments with more pages than a bank between them are left to
  // ValidateProgram.
  EXPECT_THAT(AssembleErrors(".SEGMENT a PAGES(9)\n.SEGMENT b PAGES(8)\n"),
              ElementsAre(IsErrorAt(0, 0, "The program isn't valid: ")));
}

TEST_F(ProgramAssemblerTest, ExampleProgram) {
  // The design doc's example, for this instruction set.
  Program program = Assemble(R"---(
    ; Pushes a message, a word at a time.
    .CONST COUNT = 2
    .STACK 64

    .SEGMENT main CODE
    start:
        PUSH.W message
        PUSH.W message + 1
        JPR start

    .SEGMENT strings DATA ROM
    message:
        .DW 'Hi', COUNT

    .SEGMENT stack STACK
  )---");
  ASSERT_THAT(program.segments, SizeIs(3));
  std::vector<uint16_t> code = GetWords(program.segments[0]);
  ASSERT_THAT(code, SizeIs(6));
  EXPECT_EQ(Disassemble(code, 0), "PUSH.W 0000h");
  EXPECT_EQ(Disassemble(code, 2), "PUSH.W 0001h");
  EXPECT_EQ(Disassemble(code, 4), "JPR 0000h");
  EXPECT_EQ(program.segments[1].access, Program::Segment::Access::kReadOnly);
  EXPECT_THAT(GetWords(program.segments[1]), ElementsAre('H', 'i', 2, 0));
  EXPECT_THAT(program.segments[2].data, IsEmpty());
  EXPECT_EQ(program.segments[2].page_count, 1);
  EXPECT_EQ(program.code_segment, 0);
  EXPECT_EQ(program.stack_segment, 2);
  EXPECT_EQ(program.data_segment, 1);
  EXPECT_EQ(program.extra_segment, 0xFFFF);
}

TEST_F(ProgramAssemblerTest, AddressesInTheirSegments) {
  // A label in D() or E() is its offset in the DATA or EXTRA segment, which
  // their base registers are at the start of. Numbers, and distances between
  // labels, are just numbers, which are never checked.
  EXPECT_THAT(AssembleAddresses(R"---(.STACK 4
    .SEGMENT main CODE
      LDA R1, D(table)
      LDA R1, D(table + 1)
      LDA R1, E(vars)
      LDA R1, E(NEXT_VAR)
      LDA R1, D(5)
      LDA R1, D(table_end - table)
    .SEGMENT data DATA
      .DW 0
    table:
      .DW 1, 2
    table_end:
    .SEGMENT extra EXTRA
      .DS 2
    vars:
      .DS 1
    .CONST NEXT_VAR = $
    .SEGMENT stack STACK
  )---"),
              ElementsAre(1, 2, 2, 3, 5, 2));
}

TEST_F(ProgramAssemblerTest, ConstantsBeforeTheFirstSegmentAreNotOffsets) {
  // "$" before the first .SEGMENT is 0, in no segment, even if it was used
  // there.
  EXPECT_THAT(AssembleAddresses(R"---(.CONST HERE = $
    .STACK HERE + 4
    .SEGMENT main CODE
      LDA R1, D(HERE)
      LDA R1, S(HERE)
    .SEGMENT data DATA
    .SEGMENT stack STACK
  )---"),
              ElementsAre(0, 0));
}

TEST_F(ProgramAssemblerTest, StackAddresses) {
  // BS is at the end of the stack segment, so a label in S() is its offset
  // from there, which wraps.
  EXPECT_THAT(AssembleAddresses(R"---(.STACK 4
    .SEGMENT main CODE
      LDA R1, S(top)
      LDA R1, S(var)
      LDA R1, S(var + 1)
      LDA R1, S(1)
    .SEGMENT stack STACK
    top:
      .DS 2
    var:
      .DS 1
  )---"),
              ElementsAre(0xF000, 0xF002, 0xF003, 1));

  // PAGES makes the segment bigger, and the stack gets the extra space.
  EXPECT_THAT(AssembleAddresses(R"---(.STACK 4
    .SEGMENT main CODE
      LDA R1, S(var)
    .SEGMENT stack STACK PAGES(2)
      .DS 1
    var:
      .DS 1
  )---"),
              ElementsAre(0x10000 - 8192 + 1));

  // A per instance stack is at the end of each instance's words: here, its 2
  // words and 4 words of stack.
  EXPECT_THAT(AssembleAddresses(R"---(.INSTANCES 2
    .STACK 4
    .SEGMENT main CODE
      LDA R1, S(var)
    .SEGMENT stack STACK INSTANCE
      .DS 1
    var:
      .DS 1
  )---"),
              ElementsAre(0x10000 - 6 + 1));

  // A stack segment of 16 pages, a whole bank, ends where it starts.
  EXPECT_THAT(AssembleAddresses(R"---(.STACK 4
    .BANK main
    .BANK stack
    .SEGMENT main CODE BANK(main)
      LDA R1, S(var)
    .SEGMENT stack STACK BANK(stack) PAGES(16)
      .DS 1
    var:
      .DS 1
  )---"),
              ElementsAre(1));
}

TEST_F(ProgramAssemblerTest, InstructionAddresses) {
  // An instruction's own address is checked and encoded as a code's is.
  Program program = Assemble(R"---(.STACK 4
    .SEGMENT main CODE
      STS S(var), R1
      STS S(1), R2
    .SEGMENT stack STACK
      .DS 2
    var:
      .DS 1
  )---");
  ASSERT_FALSE(program.segments.empty());
  EXPECT_THAT(GetWords(program.segments[0]),
              ElementsAre(0x0C01, 0xF002, 0x0C02, 1));

  EXPECT_THAT(AssembleErrors(".STACK 4\n"
                             ".SEGMENT main CODE\n"
                             "STS S(here), R1\n"
                             "here:\n"
                             ".SEGMENT stack STACK\n"),
              ElementsAre(IsErrorAt(2, 6,
                                    "The address is in MAIN, but must be in "
                                    "STACK, the segment with the STACK role")));
}

TEST_F(ProgramAssemblerTest, AddressesInTheDefaultProgram) {
  // The default program's one segment has every role.
  EXPECT_THAT(AssembleAddresses(".STACK 4\n"
                                "LDA R1, D(value)\n"
                                "LDA R1, E(value)\n"
                                "LDA R1, S(value)\n"
                                "value: .DS 1\n"),
              ElementsAre(6, 6, 0xF006));
}

TEST_F(ProgramAssemblerTest, AddressesInTheWrongSegment) {
  EXPECT_THAT(
      AssembleErrors(R"---(.STACK 4
        .SEGMENT main CODE
          LDA R1, D(var)
          LDA R1, E(table + 1)
          LDA R1, S(VAR_END)
          LDA R1, E($)
          LDA R1, D(@local)
        @local:
        .SEGMENT data DATA
        table:
          .DW 1
        .SEGMENT extra EXTRA
        var:
          .DS 1
        .CONST VAR_END = $
        .SEGMENT stack STACK
      )---"),
      ElementsAre(
          IsErrorAt(2, 20,
                    "The address is in EXTRA, but must be in DATA, the "
                    "segment with the DATA role"),
          IsErrorAt(3, 20,
                    "The address is in DATA, but must be in EXTRA, the "
                    "segment with the EXTRA role"),
          IsErrorAt(4, 20,
                    "The address is in EXTRA, but must be in STACK, the "
                    "segment with the STACK role"),
          IsErrorAt(5, 20,
                    "The address is in MAIN, but must be in EXTRA, the "
                    "segment with the EXTRA role"),
          IsErrorAt(6, 20,
                    "The address is in MAIN, but must be in DATA, the "
                    "segment with the DATA role")));
  EXPECT_THAT(AssembleErrors(".SEGMENT main CODE\n"
                             "LDA R1, D(value)\n"
                             "value: .DW 1\n"),
              ElementsAre(IsErrorAt(1, 10,
                                    "The address is in MAIN, but must be in "
                                    "the segment with the DATA role, and no "
                                    "segment has it")));
}

TEST_F(ProgramAssemblerTest, LowAndHighWordsOfLabelsAreNotChecked) {
  // LOW and HIGH of a label are just numbers, which no address checks.
  EXPECT_THAT(AssembleAddresses(R"---(.STACK 4
    .SEGMENT main CODE
      LDA R1, D(LOW(var))
      LDA R1, D(HIGH(var))
    .SEGMENT extra EXTRA
      .DS 3
    var:
      .DS 1
    .SEGMENT stack STACK
  )---"),
              ElementsAre(3, 0));
}

TEST_F(ProgramAssemblerTest, LabelsInDifferentSegments) {
  // Combining labels or "$" in different segments is an error wherever it is,
  // not just in an address. A label as a value, and a distance between labels
  // in the same segment, are fine.
  constexpr std::string_view kCombined =
      "Labels or $ in different segments can't be combined";
  EXPECT_THAT(
      AssembleErrors(R"---(.STACK 4
        .SEGMENT main CODE
          PUSH.W table
          PUSH.W table + 1 - start
          PUSH.W table_end - table
          PUSH.W table - start
          .DW table, $ - table
          .DW vars + table
        start:
        .CONST SIZE = table_end - vars
        .SEGMENT data DATA
        table:
          .DW 1, 2, SIZE
        table_end:
        .SEGMENT extra EXTRA
        vars:
          .DS 1
        .SEGMENT stack STACK
      )---"),
      ElementsAre(IsErrorAt(3, 27, kCombined), IsErrorAt(5, 23, kCombined),
                  IsErrorAt(6, 23, kCombined), IsErrorAt(7, 19, kCombined),
                  IsErrorAt(9, 32, kCombined)));
}

TEST_F(ProgramAssemblerTest, JumpTargetsInCode) {
  // A CODE value, or a relative one, is a target in the CODE segment, but a
  // register or plain number isn't checked.
  EXPECT_THAT(AssembleErrors(R"---(.STACK 4
        .SEGMENT main CODE
        start:
          JP start
          JPR start
          JP R1
          JP 1234h
          JP table
          JPR table
        .SEGMENT data DATA
        table:
          .DW 1
        .SEGMENT stack STACK
      )---"),
              ElementsAre(IsErrorAt(7, 13,
                                    "The address is in DATA, but must be in "
                                    "MAIN, the segment with the CODE role"),
                          IsErrorAt(8, 14,
                                    "The address is in DATA, but must be in "
                                    "MAIN, the segment with the CODE role")));
}

TEST_F(ProgramAssemblerTest, Banks) {
  // Banks are in the order they are declared, and a segment's bank can be
  // declared after it.
  Program program = Assemble(
      ".CONST VRAM0 = 4\n"
      ".CONST VRAM1 = 8\n"
      ".BANK video, VRAM0 | VRAM1\n"
      ".BANK main\n"
      ".SEGMENT code CODE BANK(main)\n"
      ".SEGMENT screen DATA BANK(Video)\n"
      ".SEGMENT late EXTRA BANK(later)\n"
      ".BANK later, 1\n");
  EXPECT_THAT(program.banks, ElementsAre(Program::Bank{.assign_mask = 0x000C},
                                         Program::Bank{.assign_mask = 0xFFFF},
                                         Program::Bank{.assign_mask = 0x0001}));
  ASSERT_THAT(program.segments, SizeIs(3));
  EXPECT_EQ(program.segments[0].bank, 1);
  EXPECT_EQ(program.segments[1].bank, 0);
  EXPECT_EQ(program.segments[2].bank, 2);
}

TEST_F(ProgramAssemblerTest, BankErrors) {
  EXPECT_THAT(AssembleErrors(".BANK a\n.BANK A\n.SEGMENT s BANK(a)\n"),
              ElementsAre(IsErrorAt(1, 6, "The bank A is already declared")));
  EXPECT_THAT(AssembleErrors(".SEGMENT s BANK(a)\n"),
              ElementsAre(IsErrorAt(0, 16, "No bank A is declared")));
  EXPECT_THAT(AssembleErrors(".BANK a\n.SEGMENT s BANK(b)\n"),
              ElementsAre(IsErrorAt(1, 16, "No bank B is declared")));
  EXPECT_THAT(AssembleErrors(".BANK a\n.SEGMENT s BANK(a)\n.SEGMENT t\n"),
              ElementsAre(IsErrorAt(
                  2, 9, "The program declares banks, so T needs a BANK")));
  EXPECT_THAT(AssembleErrors(".STACK 1\n.BANK a\n"),
              ElementsAre(IsErrorAt(1, 6,
                                    "The program declares banks, so it needs "
                                    "segments, each with a BANK")));

  // A mask is used in the first pass, and a bank with an error in its mask is
  // still declared.
  EXPECT_THAT(AssembleErrors(".BANK a, M\n"
                             ".CONST M = 1\n"
                             ".SEGMENT s BANK(a)\n"),
              ElementsAre(IsErrorAt(0, 9, "M is not defined")));

  // A mask must allow at least one physical bank.
  EXPECT_THAT(AssembleErrors(".BANK a, 1 - 1\n.SEGMENT s BANK(a)\n"),
              ElementsAre(IsErrorAt(0, 9,
                                    "A bank's mask needs a bit for at least "
                                    "one physical bank")));
}

TEST_F(ProgramAssemblerTest, BanksLoad) {
  // Segments with more pages than a bank between them load into two banks.
  Program program = Assemble(
      ".BANK first, 1\n"
      ".BANK second, 2\n"
      ".SEGMENT a CODE BANK(first) PAGES(9)\n"
      ".SEGMENT b DATA BANK(second) PAGES(9)\n");
  Processor processor(ProcessorConfig::MultiBank(2));
  ProgramLoader loader(&processor);
  const ProgramLoader::Handle handle = loader.Load(program);
  ASSERT_NE(handle, ProgramLoader::kInvalidHandle);
  const ProgramLoader::LoadedProgram* loaded = loader.GetProgram(handle);
  ASSERT_NE(loaded, nullptr);
  ASSERT_THAT(loaded->pages, SizeIs(2));
  EXPECT_EQ(loaded->pages[0].bank, 0);
  EXPECT_EQ(loaded->pages[1].bank, 1);
}

// A program with three instances, each with its own data and stack, sharing
// code and extra.
constexpr std::string_view kInstancesProgram = R"---(
  .INSTANCES 3
  .STACK 100
  .SEGMENT main CODE
    NOP
  .SEGMENT vars DATA INSTANCE
    .DS 10
  .SEGMENT shared EXTRA
    .DW 1
  .SEGMENT stack STACK INSTANCE
    .DS 20
)---";

TEST_F(ProgramAssemblerTest, Instances) {
  // A per instance segment has each instance's words in turn, and its stack
  // is at the end of each instance's words.
  Program program = Assemble(kInstancesProgram);
  ASSERT_THAT(program.segments, SizeIs(4));
  EXPECT_EQ(program.segments[1].page_count, 1);
  EXPECT_THAT(program.segments[1].data, IsEmpty());
  EXPECT_EQ(program.segments[3].page_count, 1);
  EXPECT_THAT(program.instances,
              ElementsAre(Program::Instance{.stack = 4096 - 120, .data = 0},
                          Program::Instance{.stack = 4096 - 240, .data = 10},
                          Program::Instance{.stack = 4096 - 360, .data = 20}));

  // With one instance, a per instance segment is the same as a shared one,
  // and a shared stack is fine.
  program = Assemble(".STACK 10\n.SEGMENT stack STACK INSTANCE\n");
  EXPECT_THAT(program.instances, ElementsAre(Program::Instance{.stack = 4086}));
  program = Assemble(".INSTANCES 1\n.STACK 10\n.SEGMENT stack STACK\n");
  EXPECT_THAT(program.instances, ElementsAre(Program::Instance{}));
}

TEST_F(ProgramAssemblerTest, InstanceSizes) {
  // A per instance segment's size is its words for every instance, and PAGES
  // gives the extra space at the end.
  Program program = Assemble(
      ".INSTANCES 2\n"
      ".SEGMENT vars DATA INSTANCE\n"
      ".DS 3000\n");
  EXPECT_EQ(program.segments[0].page_count, 2);
  EXPECT_THAT(program.instances, ElementsAre(Program::Instance{.data = 0},
                                             Program::Instance{.data = 3000}));
  program = Assemble(
      ".INSTANCES 2\n"
      ".STACK 10\n"
      ".SEGMENT stack STACK INSTANCE PAGES(2)\n");
  EXPECT_THAT(program.instances,
              ElementsAre(Program::Instance{.stack = 8192 - 10},
                          Program::Instance{.stack = 8192 - 20}));

  EXPECT_THAT(AssembleErrors(".INSTANCES 2\n"
                             ".SEGMENT vars DATA INSTANCE PAGES(1)\n"
                             ".DS 3000\n"),
              ElementsAre(IsErrorAt(1, 28,
                                    "VARS needs 2 pages (6000 words), but "
                                    "PAGES gives it 1")));
  EXPECT_THAT(AssembleErrors(".INSTANCES 2\n"
                             ".SEGMENT vars DATA INSTANCE\n"
                             ".DS 40000\n"),
              ElementsAre(IsErrorAt(1, 19,
                                    "VARS's 2 instances of 40000 words pass "
                                    "the end of the segment, at 65536 words")));
}

TEST_F(ProgramAssemblerTest, PerInstanceSegmentErrors) {
  // A per instance segment can only reserve words, and is never code.
  EXPECT_THAT(AssembleErrors(".SEGMENT vars DATA INSTANCE\n"
                             ".DW 1\n"
                             "NOP\n"
                             ".DS 1\n"),
              ElementsAre(IsErrorAt(1, 0,
                                    "This writes words, but VARS is per "
                                    "instance, so it can only reserve them, "
                                    "with .DS"),
                          IsErrorAt(2, 0, "This writes words")));
  EXPECT_THAT(AssembleErrors(".SEGMENT main CODE INSTANCE\n"
                             ".SEGMENT other INSTANCE CODE\n"),
              ElementsAre(IsErrorAt(0, 19,
                                    "Code is shared by every instance, so MAIN "
                                    "can't have both CODE and INSTANCE"),
                          IsErrorAt(1, 24, "The CODE role is already")));
  EXPECT_THAT(AssembleErrors(".SEGMENT main INSTANCE CODE\n"),
              ElementsAre(IsErrorAt(0, 14,
                                    "Code is shared by every instance, so MAIN "
                                    "can't have both CODE and INSTANCE")));
}

TEST_F(ProgramAssemblerTest, SharedStackWithInstances) {
  EXPECT_THAT(AssembleErrors(".INSTANCES 2\n"
                             ".STACK 1\n"
                             ".SEGMENT stack STACK\n"),
              ElementsAre(IsErrorAt(2, 9,
                                    "The program has 2 instances, so its stack "
                                    "segment, STACK, needs INSTANCE")));
  EXPECT_THAT(AssembleErrors(".INSTANCES 2\n.STACK 1\nNOP\n"),
              ElementsAre(IsErrorAt(0, 0,
                                    "The program has 2 instances, so it needs "
                                    "segments, with a per instance stack "
                                    "segment")));
}

TEST_F(ProgramAssemblerTest, InstanceCount) {
  EXPECT_THAT(AssembleErrors(".INSTANCES 0\n.STACK 1\n"),
              ElementsAre(IsErrorAt(
                  0, 11, "The number of instances must be from 1 to 8")));
  EXPECT_THAT(AssembleErrors(".INSTANCES 9\n.STACK 1\n"),
              ElementsAre(IsErrorAt(
                  0, 11, "The number of instances must be from 1 to 8")));
  EXPECT_THAT(AssembleErrors(".INSTANCES N\n.STACK 1\n.CONST N = 2\n"),
              ElementsAre(IsErrorAt(0, 11, "N is not defined")));
  EXPECT_THAT(AssembleErrors(".INSTANCES 1\n.INSTANCES 1\n.STACK 1\n"),
              ElementsAre(IsErrorAt(
                  1, 0, "The program's .INSTANCES is already given")));
}

TEST_F(ProgramAssemblerTest, InstancesLoad) {
  Program program = Assemble(kInstancesProgram);
  Processor processor(ProcessorConfig::MultiBank(1));
  ProgramLoader loader(&processor);
  const ProgramLoader::Handle handle = loader.Load(program);
  ASSERT_NE(handle, ProgramLoader::kInvalidHandle);
  // The instances share code and extra, and each one's data and stack are its
  // own words in turn.
  const CpuCore::ResetParams first = loader.GetResetParams(handle, 0);
  for (int i = 1; i < 3; ++i) {
    const CpuCore::ResetParams params = loader.GetResetParams(handle, i);
    EXPECT_EQ(params.bc, first.bc) << "Instance " << i;
    EXPECT_EQ(params.be, first.be) << "Instance " << i;
    EXPECT_EQ(params.bd, first.bd + i * 10) << "Instance " << i;
    EXPECT_EQ(params.bs, first.bs + i * 120) << "Instance " << i;
  }
}

TEST_F(ProgramAssemblerTest, EveryErrorInAPass) {
  // A line with an error doesn't stop the lines after it, even one that
  // doesn't parse.
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             "5\n"
                             "NOP\n"
                             "FOO\n"
                             "6\n"
                             "7\n"
                             ".DW X\n"),
              ElementsAre(IsErrorAt(1, 0, ""),
                          IsErrorAt(3, 0, "Unknown instruction FOO"),
                          IsErrorAt(4, 0, ""), IsErrorAt(5, 0, "")));

  // A pass with errors is the last, so the second pass's undefined X above
  // isn't reported. The second pass reports each of its own.
  EXPECT_THAT(AssembleErrors(".STACK 1\n.DW X\n.DW Y\n"),
              ElementsAre(IsErrorAt(1, 4, "X is not defined"),
                          IsErrorAt(2, 4, "Y is not defined")));
}

TEST_F(ProgramAssemblerTest, ErrorLimit) {
  std::string text = ".STACK 1\n";
  for (int i = 0; i < kMaxProgramErrors + 10; ++i) {
    absl::StrAppend(&text, "FOO\n");
  }
  std::vector<gb::ParseError> errors = AssembleErrors(text);
  ASSERT_THAT(errors, SizeIs(kMaxProgramErrors + 1));
  EXPECT_THAT(errors[kMaxProgramErrors - 1],
              IsErrorAt(kMaxProgramErrors, 0, "Unknown instruction FOO"));
  EXPECT_THAT(errors.back(),
              IsErrorAt(kMaxProgramErrors, 0, "Stopped after 100 errors"));
}

TEST_F(ProgramAssemblerTest, Includes) {
  // An included path is relative to the file that includes it, and its local
  // labels are in the scope of the label before the include.
  ASSERT_TRUE(file_system_.WriteFile("mem:/main.oza",
                                     ".STACK 1\n"
                                     "start: .INCLUDE \"lib/a.oza\"\n"
                                     ".DW @a, B\n"));
  ASSERT_TRUE(file_system_.CreateFolder("mem:/lib"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/lib/a.oza",
                                     "NOP\n"
                                     "@a: .DW @a\n"
                                     ".INCLUDE \"../lib/b.oza\"\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/lib/b.oza", ".CONST B = 7\n"));
  std::vector<gb::ParseError> errors;
  std::unique_ptr<AsmProgram> program =
      AssembleProgramFile(*syntax_, file_system_, "mem:/main.oza", &errors);
  EXPECT_THAT(errors, IsEmpty());
  ASSERT_NE(program, nullptr);
  EXPECT_THAT(
      program->GetProgram().segments[0].data,
      ElementsAre(Program::Segment::Data{.offset = 0, .data = {0, 1, 1, 7}}));
}

TEST_F(ProgramAssemblerTest, IncludedTwice) {
  // A file can be included more than once, as long as it doesn't define
  // symbols.
  ASSERT_TRUE(file_system_.WriteFile("mem:/main.oza",
                                     ".STACK 1\n"
                                     ".INCLUDE \"nop.oza\"\n"
                                     ".INCLUDE \"nop.oza\"\n"
                                     ".INCLUDE \"label.oza\"\n"
                                     ".INCLUDE \"label.oza\"\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/nop.oza", "NOP\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/label.oza", "NOP\nlabel: NOP\n"));
  std::vector<gb::ParseError> errors;
  EXPECT_EQ(
      AssembleProgramFile(*syntax_, file_system_, "mem:/main.oza", &errors),
      nullptr);
  ASSERT_THAT(errors, ElementsAre(IsErrorAt(1, 0, "LABEL is already defined")));
  EXPECT_EQ(errors[0].GetLocation().filename, "mem:/label.oza");

  ASSERT_TRUE(file_system_.WriteFile("mem:/main.oza",
                                     ".STACK 1\n"
                                     ".INCLUDE \"nop.oza\"\n"
                                     ".INCLUDE \"nop.oza\"\n"));
  std::unique_ptr<AsmProgram> program =
      AssembleProgramFile(*syntax_, file_system_, "mem:/main.oza", &errors);
  EXPECT_THAT(errors, IsEmpty());
  ASSERT_NE(program, nullptr);
  EXPECT_THAT(program->GetProgram().segments[0].data,
              ElementsAre(Program::Segment::Data{.offset = 0, .data = {0, 0}}));
}

TEST_F(ProgramAssemblerTest, IncludeErrors) {
  ASSERT_TRUE(file_system_.WriteFile("mem:/main.oza",
                                     ".STACK 1\n"
                                     ".INCLUDE \"a.oza\"\n"
                                     ".INCLUDE \"missing.oza\"\n"
                                     "FOO\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/a.oza",
                                     "NOP\n"
                                     ".INCLUDE \"mem:/main.oza\"\n"
                                     ".INCLUDE \"a.oza\"\n"));
  std::vector<gb::ParseError> errors;
  EXPECT_EQ(
      AssembleProgramFile(*syntax_, file_system_, "mem:/main.oza", &errors),
      nullptr);
  EXPECT_THAT(errors, ElementsAre(IsErrorAt(1, 9,
                                            "mem:/main.oza is already being "
                                            "included"),
                                  IsErrorAt(2, 9,
                                            "mem:/a.oza is already being "
                                            "included"),
                                  IsErrorAt(2, 9,
                                            "Could not read file: "
                                            "mem:/missing.oza"),
                                  IsErrorAt(3, 0, "Unknown instruction FOO")));
  EXPECT_EQ(errors[0].GetLocation().filename, "mem:/a.oza");
  EXPECT_EQ(errors[2].GetLocation().filename, "mem:/main.oza");
}

TEST_F(ProgramAssemblerTest, MainFileMissing) {
  std::vector<gb::ParseError> errors;
  EXPECT_EQ(
      AssembleProgramFile(*syntax_, file_system_, "mem:/main.oza", &errors),
      nullptr);
  EXPECT_THAT(errors, ElementsAre(IsErrorAt(-1, -1,
                                            "Could not read file: "
                                            "mem:/main.oza")));
}

TEST_F(ProgramAssemblerTest, IncludeFromText) {
  EXPECT_THAT(AssembleErrors(".STACK 1\n.INCLUDE \"a.oza\"\n"),
              ElementsAre(IsErrorAt(
                  1, 9, "A program assembled from text can't include files")));
}

//==============================================================================
// Conditional assembly
//==============================================================================

TEST_F(ProgramAssemblerTest, ConditionalBlocks) {
  // At most one block is assembled: the first whose condition is nonzero, or
  // the .ELSE.
  for (auto [n, word] : {std::pair{1, 1}, {2, 2}, {3, 3}, {0, 4}}) {
    EXPECT_THAT(AssembleWords(absl::StrCat(".STACK 1\n"
                                           ".CONST N = ",
                                           n,
                                           "\n"
                                           ".IF N == 1\n"
                                           "  .DW 1\n"
                                           ".ELSEIF N == 2\n"
                                           "  .DW 2\n"
                                           ".ELSEIF N >= 2\n"
                                           "  .DW 3\n"
                                           ".ELSE\n"
                                           "  .DW 4\n"
                                           ".ENDIF\n"
                                           ".DW 5\n")),
                ElementsAre(word, 5))
        << n;
  }

  // .ELSEIF and .ELSE are optional, and any nonzero value is true.
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".IF 0\n"
                            "  .DW 1\n"
                            ".ENDIF\n"
                            ".IF 2 - 1\n"
                            "  .DW 2\n"
                            ".ENDIF\n"
                            ".if -1\n"
                            "  .DW 3\n"
                            ".else\n"
                            "  .DW 4\n"
                            ".endif\n"),
              ElementsAre(2, 3));
}

TEST_F(ProgramAssemblerTest, NestedConditionals) {
  // Data is in whole units of two words, so each ends with a 0.
  for (auto [a, b, words] :
       {std::tuple{0, 0, std::vector<uint16_t>{6, 4, 9, 0}},
        {0, 1, {5, 4, 9, 0}},
        {1, 0, {1, 3, 9, 0}},
        {1, 1, {1, 2, 9, 0}}}) {
    EXPECT_EQ(AssembleWords(absl::StrCat(".STACK 1\n"
                                         ".CONST A = ",
                                         a,
                                         "\n"
                                         ".CONST B = ",
                                         b,
                                         "\n"
                                         ".IF A\n"
                                         "  .DW 1\n"
                                         "  .IF B\n"
                                         "    .DW 2\n"
                                         "  .ELSE\n"
                                         "    .DW 3\n"
                                         "  .ENDIF\n"
                                         ".ELSE\n"
                                         "  .IF B\n"
                                         "    .IF 1\n"
                                         "      .DW 5\n"
                                         "    .ENDIF\n"
                                         "  .ELSEIF 1\n"
                                         "    .DW 6\n"
                                         "  .ELSE\n"
                                         "    .DW 7\n"
                                         "  .ENDIF\n"
                                         "  .DW 4\n"
                                         ".ENDIF\n"
                                         ".DW 9\n")),
              words)
        << a << b;
  }
}

TEST_F(ProgramAssemblerTest, SkippedLinesAreNotRead) {
  // Lines that aren't assembled can hold anything, and an .ELSEIF after a
  // block that is assembled isn't evaluated. A '.' with a space after it
  // isn't a directive.
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".IF 1\n"
                            "  .DW 1\n"
                            ".ELSEIF NOWHERE\n"
                            "  Anything ( at \"all\n"
                            "  .UNKNOWN 'x\n"
                            "  NOP 1, 2, 3\n"
                            "  label: label:\n"
                            "  . ENDIF\n"
                            "  ADD.W R1, R2 .ENDIF\n"
                            ".ELSE\n"
                            "  .IF ) more ( nonsense\n"
                            "  .ELSEIF ]\n"
                            "  .ELSE\n"
                            "  .ENDIF\n"
                            "  .DW 2\n"
                            ".ENDIF\n"
                            ".DW 3\n"),
              ElementsAre(1, 3));

  // A skipped block can end the content.
  EXPECT_THAT(AssembleErrors(".STACK 1\n.IF 0\nNOP"),
              ElementsAre(IsErrorAt(1, 0, ".IF has no .ENDIF")));
}

TEST_F(ProgramAssemblerTest, IfdefAndIfndef) {
  // Whether a label or constant is defined above.
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".CONST A = 0\n"
                            "start:\n"
                            ".IFDEF A\n"
                            "  .DW 1\n"
                            ".ENDIF\n"
                            ".IFDEF start\n"
                            "  .DW 2\n"
                            ".ENDIF\n"
                            ".IFDEF LATER\n"
                            "  .DW 3\n"
                            ".ELSEIF 1\n"
                            "  .DW 4\n"
                            ".ENDIF\n"
                            ".IFNDEF LATER\n"
                            "  .DW 5\n"
                            ".ENDIF\n"
                            ".IFNDEF A\n"
                            "  .DW 6\n"
                            ".ELSE\n"
                            "  .DW 7\n"
                            ".ENDIF\n"
                            ".CONST LATER = 1\n"),
              ElementsAre(1, 2, 4, 5, 7, 0));
}

TEST_F(ProgramAssemblerTest, ConditionErrors) {
  // A condition must be known as the .IF is read, as a word. One with an error
  // assembles none of its blocks.
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             ".CONST BIG = 70000\n"
                             ".IF LATER\n"
                             "  .DW 1\n"
                             ".ELSE\n"
                             "  .DW 2\n"
                             "  FOO\n"
                             ".ENDIF\n"
                             ".IF 0\n"
                             ".ELSEIF BIG\n"
                             "  FOO\n"
                             ".ELSE\n"
                             "  FOO\n"
                             ".ENDIF\n"
                             ".IF 1 / 0\n"
                             ".ENDIF\n"
                             ".CONST LATER = 1\n"),
              ElementsAre(IsErrorAt(2, 4, "LATER is not defined"),
                          IsErrorAt(9, 8, "BIG can't be evaluated as a word"),
                          IsErrorAt(14, 6, "Division by zero")));

  // The .IF's later directives are then read as in a skipped block: their
  // conditions aren't read, but their order is checked.
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             ".IF LATER\n"
                             ".ELSEIF ]\n"
                             ".ELSE\n"
                             "  FOO\n"
                             ".ELSE\n"
                             ".ENDIF\n"
                             ".CONST LATER = 1\n"),
              ElementsAre(IsErrorAt(1, 4, "LATER is not defined"),
                          IsErrorAt(5, 0, ".ELSE can't come after .ELSE")));

  // A dword constant is tested through its halves.
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".CONST BIG = 70000\n"
                            ".IF HIGH(BIG) != 0\n"
                            "  .DW LOW(BIG)\n"
                            ".ENDIF\n"),
              ElementsAre(70000 - 65536, 0));
}

TEST_F(ProgramAssemblerTest, UnmatchedConditionals) {
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             ".ELSEIF 1\n"
                             ".ELSE\n"
                             ".ENDIF\n"
                             ".IF 0\n"
                             ".ELSE\n"
                             ".ELSE\n"
                             ".ELSEIF 1\n"
                             "  NOP\n"
                             ".ENDIF\n"
                             ".IF 0\n"
                             "  .IF 1\n"
                             "  .ELSE\n"
                             "  .ELSE\n"
                             "  .ELSEIF 1\n"
                             "  .ENDIF\n"
                             ".ENDIF\n"
                             ".IF 1\n"
                             ".IFDEF X\n"
                             ".IF 0\n"
                             ".IFNDEF X\n"),
              ElementsAre(IsErrorAt(1, 0, ".ELSEIF has no .IF"),
                          IsErrorAt(2, 0, ".ELSE has no .IF"),
                          IsErrorAt(3, 0, ".ENDIF has no .IF"),
                          IsErrorAt(6, 0, ".ELSE can't come after .ELSE"),
                          IsErrorAt(7, 0, ".ELSEIF can't come after .ELSE"),
                          IsErrorAt(13, 2, ".ELSE can't come after .ELSE"),
                          IsErrorAt(14, 2, ".ELSEIF can't come after .ELSE"),
                          IsErrorAt(20, 0, ".IFNDEF has no .ENDIF"),
                          IsErrorAt(19, 0, ".IF has no .ENDIF"),
                          IsErrorAt(18, 0, ".IFDEF has no .ENDIF"),
                          IsErrorAt(17, 0, ".IF has no .ENDIF")));
}

TEST_F(ProgramAssemblerTest, InvalidConditionals) {
  // A conditional directive whose line is invalid still starts, carries on,
  // or ends its .IF, as one whose condition has an error, so the lines after
  // it are read as they would be.
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             ".IF 0\n"
                             ".ELSEIF 1 +\n"
                             "  FOO\n"
                             ".ELSE\n"
                             "  FOO\n"
                             ".ENDIF\n"
                             ".IF 1\n"
                             "  .IF 1 +\n"
                             "    FOO\n"
                             "  .ELSE\n"
                             "    FOO\n"
                             "  .ENDIF\n"
                             ".ENDIF X\n"
                             ".IFDEF 5\n"
                             "  FOO\n"
                             ".ENDIF\n"),
              ElementsAre(IsErrorAt(2, 11, ""), IsErrorAt(8, 9, ""),
                          IsErrorAt(13, 7, ""), IsErrorAt(14, 7, "")));

  // An invalid .ELSE is still the .IF's .ELSE.
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             ".IF 0\n"
                             ".ELSE X\n"
                             ".ELSE\n"
                             ".ENDIF\n"),
              ElementsAre(IsErrorAt(2, 6, ""),
                          IsErrorAt(3, 0, ".ELSE can't come after .ELSE")));
}

TEST_F(ProgramAssemblerTest, ConditionalsEndInTheirFile) {
  // An .IF ends in the file it starts in, so an included file can't end one,
  // or leave one open.
  ASSERT_TRUE(file_system_.WriteFile("mem:/main.oza",
                                     ".STACK 1\n"
                                     ".IF 1\n"
                                     ".INCLUDE \"a.oza\"\n"
                                     ".ENDIF\n"
                                     ".DW 2\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/a.oza",
                                     ".ENDIF\n"
                                     ".DW 1\n"
                                     ".IF 0\n"));
  std::vector<gb::ParseError> errors;
  EXPECT_EQ(
      AssembleProgramFile(*syntax_, file_system_, "mem:/main.oza", &errors),
      nullptr);
  EXPECT_THAT(errors, ElementsAre(IsErrorAt(0, 0, ".ENDIF has no .IF"),
                                  IsErrorAt(2, 0, ".IF has no .ENDIF")));
  EXPECT_EQ(errors[0].GetLocation().filename, "mem:/a.oza");
  EXPECT_EQ(errors[1].GetLocation().filename, "mem:/a.oza");
}

TEST_F(ProgramAssemblerTest, LabelsOnConditionals) {
  // No conditional directive can have a label, in a block that is assembled
  // or not, and the label isn't defined.
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             "a: .IF 1\n"
                             "b: .IF 0\n"
                             "c: .IFDEF X\n"
                             "@d: .IFNDEF X\n"
                             "e: .ELSEIF 1\n"
                             "f: .ELSE\n"
                             "g: .ENDIF\n"
                             "h: .ENDIF\n"
                             "i: .ELSEIF 1\n"
                             "j: .ELSE\n"
                             "k: .ENDIF\n"
                             ".ENDIF\n"
                             ".IFDEF A\n"
                             "  FOO\n"
                             ".ENDIF\n"
                             ".IFDEF C\n"
                             "  FOO\n"
                             ".ENDIF\n"),
              ElementsAre(IsErrorAt(1, 0, ".IF can't have a label"),
                          IsErrorAt(2, 0, ".IF can't have a label"),
                          IsErrorAt(3, 0, ".IFDEF can't have a label"),
                          IsErrorAt(4, 0, ".IFNDEF can't have a label"),
                          IsErrorAt(5, 0, ".ELSEIF can't have a label"),
                          IsErrorAt(6, 0, ".ELSE can't have a label"),
                          IsErrorAt(7, 0, ".ENDIF can't have a label"),
                          IsErrorAt(8, 0, ".ENDIF can't have a label"),
                          IsErrorAt(9, 0, ".ELSEIF can't have a label"),
                          IsErrorAt(10, 0, ".ELSE can't have a label"),
                          IsErrorAt(11, 0, ".ENDIF can't have a label")));
}

TEST_F(ProgramAssemblerTest, MapOfConditionals) {
  // Lines that aren't assembled have no statements or labels.
  const ProgramMap map = AssembleMap(
      ".STACK 1\n"
      ".IF 0\n"
      "skipped: NOP\n"
      ".ELSE\n"
      "taken: NOP\n"
      ".ENDIF\n");
  EXPECT_THAT(map.GetStatements(),
              ElementsAre(MapStatement{.segment = 0,
                                       .offset = 0,
                                       .size = 1,
                                       .location = {.file = 0, .line = 4}}));
  ASSERT_THAT(map.GetLabels(), SizeIs(1));
  EXPECT_EQ(map.GetLabels()[0].name, "TAKEN");
}

//==============================================================================
// Macros
//==============================================================================

TEST_F(ProgramAssemblerTest, MacroWithoutParameters) {
  // A macro's body is assembled where it is used, and not where it is
  // defined.
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".MACRO TWO\n"
                            "  .DW 1  ; One.\n"
                            "\n"
                            "  .DW 2\n"
                            ".ENDM\n"
                            "TWO\n"
                            ".DW 3\n"
                            "two  ; Again.\n"),
              ElementsAre(1, 2, 3, 1, 2, 0));
}

TEST_F(ProgramAssemblerTest, MacroWithParameters) {
  // Each parameter is replaced by its argument's text, in expressions and in
  // instruction names and extensions, but not in strings or local labels.
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".MACRO PAIR a, b\n"
                            "  .DW a, b + 1, 'a'\n"
                            ".ENDM\n"
                            "PAIR 1, 2\n"
                            "pair 3 * 2, 'A'\n"),
              ElementsAre(1, 3, 'a', 6, 'A' + 1, 'a'));
  EXPECT_EQ(AssembleWords(".STACK 1\n"
                          ".MACRO PUSHN op, size, value\n"
                          "  op.size value\n"
                          ".ENDM\n"
                          "PUSHN PUSH, W, 5\n"
                          "PUSHN PUSH, D, 10000h\n"),
            AssembleWords(".STACK 1\n"
                          "PUSH.W 5\n"
                          "PUSH.D 10000h\n"));
}

TEST_F(ProgramAssemblerTest, MacroArguments) {
  // An argument is the text between commas, and a comma in brackets or a
  // string is part of it.
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".MACRO ONE x\n"
                            "  .DW x\n"
                            ".ENDM\n"
                            "ONE 'a,b'\n"
                            "ONE (1 + 2) * 3\n"
                            ".MACRO IGNORE x\n"
                            "  .IFDEF NOTHING\n"
                            "    .DW x\n"
                            "  .ENDIF\n"
                            ".ENDM\n"
                            "IGNORE (1, 2)\n"
                            "IGNORE [1, (2, 3)]\n"
                            "IGNORE {1, 2}\n"
                            ".DW 4\n"),
              ElementsAre('a', ',', 'b', 9, 4, 0));
}

TEST_F(ProgramAssemblerTest, MacroSourceText) {
  // STR of a parameter is its argument's text, with spaces collapsed, and of
  // anything else, its own.
  std::vector<uint16_t> expected = {'o', 'n', 'e', 1};
  absl::c_copy(CharWords("(1 + 2) * 3"), std::back_inserter(expected));
  absl::c_copy(CharWords("x"), std::back_inserter(expected));
  expected.push_back(9);
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".CONST ONE = 1\n"
                            ".MACRO ENTRY name\n"
                            "  .DW SIZE(4) STR(name), name\n"
                            ".ENDM\n"
                            ".MACRO TEXT value\n"
                            "  .DW STR(value), STR(x), value\n"
                            ".ENDM\n"
                            "ENTRY one\n"
                            "TEXT (1  +  2)  *  3\n"),
              ElementsAreArray(SegmentWords(expected)));
}

TEST_F(ProgramAssemblerTest, MacroErrorDirective) {
  // A macro can reject an argument, naming it, and its error is followed by
  // the invocation's.
  EXPECT_THAT(
      AssembleErrors(".STACK 1\n"
                     ".MACRO LIMIT count\n"
                     "  .IF count > 8\n"
                     "    .ERROR STR(count), ' must be at most 8, not ', "
                     "count\n"
                     "  .ENDIF\n"
                     "  .DW count\n"
                     ".ENDM\n"
                     "LIMIT 4\n"
                     "LIMIT 2  *  5\n"),
      ElementsAre(IsErrorAt(3, 4, "2 * 5 must be at most 8, not 10"),
                  IsErrorAt(8, 0, "In LIMIT")));
}

TEST_F(ProgramAssemblerTest, MacroArgumentErrors) {
  EXPECT_THAT(
      AssembleErrors(".STACK 1\n"
                     ".MACRO TWO a, b\n"
                     "  .DW a, b\n"
                     ".ENDM\n"
                     ".MACRO NONE\n"
                     ".ENDM\n"
                     "TWO 1\n"
                     "TWO 1, 2, 3\n"
                     "NONE 1\n"
                     "TWO 1,\n"
                     "TWO , 2\n"
                     "TWO 1,,2\n"),
      ElementsAre(IsErrorAt(6, 0, "Macro TWO takes 2 arguments, not 1"),
                  IsErrorAt(7, 0, "Macro TWO takes 2 arguments, not 3"),
                  IsErrorAt(8, 0, "Macro NONE takes 0 arguments, not 1"),
                  IsErrorAt(9, 6, "Macro argument is empty"),
                  IsErrorAt(10, 4, "Macro argument is empty"),
                  IsErrorAt(11, 6, "Macro argument is empty")));
}

TEST_F(ProgramAssemblerTest, MacroIf) {
  // A body can test its parameters, and an .IF it leaves open is an error.
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".MACRO PICK n\n"
                            "  .IF n == 1\n"
                            "    .DW 10\n"
                            "  .ELSE\n"
                            "    .DW 20\n"
                            "  .ENDIF\n"
                            ".ENDM\n"
                            "PICK 1\n"
                            "PICK 2\n"),
              ElementsAre(10, 20));
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             ".MACRO OPEN\n"
                             "  .IF 1\n"
                             ".ENDM\n"
                             ".IF 1\n"
                             "OPEN\n"
                             ".ENDIF\n"),
              ElementsAre(IsErrorAt(2, 2, ".IF has no .ENDIF"),
                          IsErrorAt(5, 0, "In OPEN")));
}

TEST_F(ProgramAssemblerTest, MacroLocalLabels) {
  // Each invocation has its own local labels, which don't end the caller's
  // scope.
  const std::string_view text =
      ".STACK 1\n"
      ".MACRO HERE\n"
      "  @here: .DW @here\n"
      ".ENDM\n"
      "start:\n"
      "HERE\n"
      "@here: .DW @here\n"
      "HERE\n"
      ".DW @here\n";
  const ProgramMap map = AssembleMap(text);
  EXPECT_THAT(map.GetLabels(),
              ElementsAre(MapLabel{.name = "HERE#1@HERE",
                                   .segment = 0,
                                   .offset = 0,
                                   .location = {.file = 0, .line = 5}},
                          MapLabel{.name = "START",
                                   .segment = 0,
                                   .offset = 0,
                                   .location = {.file = 0, .line = 4}},
                          MapLabel{.name = "START@HERE",
                                   .segment = 0,
                                   .offset = 1,
                                   .location = {.file = 0, .line = 6}},
                          MapLabel{.name = "HERE#2@HERE",
                                   .segment = 0,
                                   .offset = 2,
                                   .location = {.file = 0, .line = 7}}));
  EXPECT_THAT(AssembleWords(text), ElementsAre(0, 1, 2, 1));
}

TEST_F(ProgramAssemblerTest, MacroCallerLocalLabel) {
  // A local label in an argument is the caller's, even where the macro has
  // one of the same name.
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".MACRO JUMP target\n"
                            "  @done: .DW target, @done\n"
                            ".ENDM\n"
                            "start:\n"
                            "JUMP @done\n"
                            "@done: .DW @done\n"),
              ElementsAre(2, 0, 2, 0));
}

TEST_F(ProgramAssemblerTest, MacroLabelFromParameter) {
  // A label from a parameter is the caller's, and starts a scope, which the
  // rest of the invocation's arguments are in too.
  const std::string_view text =
      ".STACK 1\n"
      ".MACRO ENTRY name, value\n"
      "  name: .DW value\n"
      ".ENDM\n"
      "ENTRY FIRST, 1\n"
      "@a: .DW @a\n"
      "ENTRY SECOND, @a\n"
      "@a: .DW 3\n";
  EXPECT_THAT(AssembleWords(text), ElementsAre(1, 1, 3, 3));
  EXPECT_THAT(AssembleMap(text).GetLabels(),
              ElementsAre(MapLabel{.name = "FIRST",
                                   .segment = 0,
                                   .offset = 0,
                                   .location = {.file = 0, .line = 4}},
                          MapLabel{.name = "FIRST@A",
                                   .segment = 0,
                                   .offset = 1,
                                   .location = {.file = 0, .line = 5}},
                          MapLabel{.name = "SECOND",
                                   .segment = 0,
                                   .offset = 2,
                                   .location = {.file = 0, .line = 6}},
                          MapLabel{.name = "SECOND@A",
                                   .segment = 0,
                                   .offset = 3,
                                   .location = {.file = 0, .line = 7}}));

  // A second invocation defining it again is an error in the argument.
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             ".MACRO ENTRY name\n"
                             "  name: NOP\n"
                             ".ENDM\n"
                             "ENTRY FIRST\n"
                             "ENTRY FIRST\n"),
              ElementsAre(IsErrorAt(5, 6, "FIRST is already defined"),
                          IsErrorAt(5, 0, "In ENTRY")));
}

TEST_F(ProgramAssemblerTest, MacroLabelOnInvocation) {
  // A label on an invocation labels the macro's first statement.
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".MACRO TWO\n"
                            "  .DW 1\n"
                            "  .DW 2\n"
                            ".ENDM\n"
                            "NOP\n"
                            "here: TWO\n"
                            ".DW here\n"),
              ElementsAre(0, 1, 2, 1));
}

TEST_F(ProgramAssemblerTest, MacroConstants) {
  // A body can define a constant named by a parameter, but not one of its
  // own.
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".MACRO DEFINE name, value\n"
                            "  .CONST name = value\n"
                            ".ENDM\n"
                            "DEFINE A, 5\n"
                            ".DW A\n"),
              ElementsAre(5, 0));
  EXPECT_THAT(
      AssembleErrors(".STACK 1\n"
                     ".MACRO LIMIT\n"
                     "  .CONST MAX = 5\n"
                     ".ENDM\n"
                     "LIMIT\n"),
      ElementsAre(IsErrorAt(2, 9,
                            "Macro LIMIT can't define constant MAX, only its "
                            "parameters")));
}

TEST_F(ProgramAssemblerTest, MacroInvokingMacros) {
  // A macro can invoke another, but not itself, directly or through another.
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".MACRO INNER x\n"
                            "  .DW x\n"
                            ".ENDM\n"
                            ".MACRO OUTER x\n"
                            "  INNER x\n"
                            "  INNER x + 1\n"
                            ".ENDM\n"
                            "OUTER 5\n"),
              ElementsAre(5, 6));
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             ".MACRO SELF\n"
                             "  SELF\n"
                             ".ENDM\n"
                             "SELF\n"
                             ".MACRO A\n"
                             "  B\n"
                             ".ENDM\n"
                             ".MACRO B\n"
                             "  A\n"
                             ".ENDM\n"
                             "A\n"),
              ElementsAre(IsErrorAt(2, 2, "Macro SELF can't invoke itself"),
                          IsErrorAt(4, 0, "In SELF"),
                          IsErrorAt(9, 2, "Macro A can't invoke itself"),
                          IsErrorAt(6, 2, "In B"), IsErrorAt(11, 0, "In A")));
}

TEST_F(ProgramAssemblerTest, MacroDefinitionErrors) {
  // A macro that can't be defined still has its body read to its .ENDM, so
  // the body isn't assembled.
  EXPECT_THAT(
      AssembleErrors(".STACK 1\n"
                     ".MACRO M a, b, a\n"
                     ".ENDM\n"
                     ".MACRO PUSH\n"
                     "  FOO\n"
                     ".ENDM\n"
                     ".MACRO nop\n"
                     ".ENDM\n"
                     ".MACRO M\n"
                     "  FOO\n"
                     ".ENDM\n"
                     "LATER\n"
                     ".MACRO LATER\n"
                     ".ENDM\n"
                     "PUSH.W 1\n"
                     "NOP\n"
                     "LATER\n"),
      ElementsAre(
          IsErrorAt(1, 15, "Macro M already has the parameter A"),
          IsErrorAt(3, 7, "Macro PUSH can't have an instruction's name"),
          IsErrorAt(6, 7, "Macro NOP can't have an instruction's name"),
          IsErrorAt(8, 7, "Macro M is already defined"),
          IsErrorAt(11, 0, "Unknown instruction LATER")));
}

TEST_F(ProgramAssemblerTest, MacroErrorLimit) {
  // An error's invocations don't count toward the limit.
  std::string text = ".STACK 1\n.MACRO M\nFOO\n.ENDM\n";
  for (int i = 0; i < kMaxProgramErrors + 10; ++i) {
    absl::StrAppend(&text, "M\n");
  }
  std::vector<gb::ParseError> errors = AssembleErrors(text);
  ASSERT_THAT(errors, SizeIs(kMaxProgramErrors * 2 + 1));
  EXPECT_THAT(errors[kMaxProgramErrors * 2 - 1],
              IsErrorAt(kMaxProgramErrors + 3, 0, "In M"));
  EXPECT_THAT(errors.back(),
              IsErrorAt(kMaxProgramErrors + 3, 0, "Stopped after 100 errors"));
}

TEST_F(ProgramAssemblerTest, MacroLineErrors) {
  // A .MACRO whose line is an error still defines its name, so its invocations
  // aren't errors too, and a label on a stray .ENDM is still defined.
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             ".MACRO M a, 5\n"
                             "  FOO\n"
                             ".ENDM\n"
                             "M 1, 2\n"
                             "M\n"
                             "a: .ENDM\n"
                             ".DW a\n"),
              ElementsAre(IsErrorAt(1, 12, ""),
                          IsErrorAt(6, 3, ".ENDM has no .MACRO")));
}

TEST_F(ProgramAssemblerTest, MacroBodyErrors) {
  // An error in a body is reported where it is defined, and its invocations
  // expand to nothing.
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             ".MACRO M\n"
                             "  loop: NOP\n"
                             "  NOP\n"
                             ".ENDM\n"
                             "M\n"
                             "M\n"),
              ElementsAre(IsErrorAt(
                  2, 2,
                  "Macro M can't define label loop, only local labels and its "
                  "parameters")));
}

TEST_F(ProgramAssemblerTest, MacroDirectiveErrors) {
  EXPECT_THAT(
      AssembleErrors(".STACK 1\n"
                     ".ENDM\n"
                     "a: .ENDM\n"
                     "b: .MACRO A\n"
                     "  .MACRO B\n"
                     "    .DW 1\n"
                     "  .ENDM\n"
                     "  .DW 2\n"
                     ".ENDM 5\n"
                     ".MACRO C\n"
                     "c: .ENDM\n"
                     ".MACRO 5\n"
                     "  FOO\n"
                     ".ENDM\n"
                     "A\n"
                     "B\n"
                     ".MACRO D\n"
                     "  NOP\n"),
      ElementsAre(IsErrorAt(1, 0, ".ENDM has no .MACRO"),
                  IsErrorAt(2, 3, ".ENDM has no .MACRO"),
                  IsErrorAt(3, 0, ".MACRO can't have a label"),
                  IsErrorAt(4, 2, ".MACRO can't be in a macro's body"),
                  IsErrorAt(8, 0, ".ENDM must be on a line of its own"),
                  IsErrorAt(10, 0, ".ENDM must be on a line of its own"),
                  IsErrorAt(11, 7, ""),
                  IsErrorAt(15, 0, "Unknown instruction B"),
                  IsErrorAt(16, 0, ".MACRO has no .ENDM")));
}

TEST_F(ProgramAssemblerTest, MacroArgDirectives) {
  // An argument can't have a directive, so the invocation assembles nothing,
  // but can have an instruction's extension, or a '.' in a string.
  EXPECT_THAT(
      AssembleErrors(".STACK 1\n"
                     ".MACRO M x\n"
                     "  x\n"
                     ".ENDM\n"
                     ".MACRO IGNORE x, y\n"
                     "  NOP\n"
                     ".ENDM\n"
                     "M .MACRO FOO\n"
                     "M .ENDM\n"
                     "M a: .CONST N = 1\n"
                     "IGNORE 1,.DW 2\n"
                     "IGNORE ADD.W R1, 'a.b'\n"
                     "IGNORE ADD.size, 2\n"),
      ElementsAre(
          IsErrorAt(7, 2, "A macro's argument can't have a directive"),
          IsErrorAt(8, 2, "A macro's argument can't have a directive"),
          IsErrorAt(9, 5, "A macro's argument can't have a directive"),
          IsErrorAt(10, 9, "A macro's argument can't have a directive")));
}

TEST_F(ProgramAssemblerTest, MacroBodyDirectives) {
  // A directive the body can't have is an error where it is defined, so its
  // invocations assemble nothing. A parameter the body writes an extension
  // after needs an argument that ends in a name, so the '.' can't start a
  // directive.
  EXPECT_THAT(
      AssembleErrors(".STACK 1\n"
                     ".MACRO D x\n"
                     "  .x FOO\n"
                     ".ENDM\n"
                     ".MACRO INC\n"
                     "  .INCLUDE \"a.oza\"\n"
                     ".ENDM\n"
                     ".MACRO OPW op\n"
                     "  op.W 5\n"
                     ".ENDM\n"
                     "D MACRO\n"
                     "INC\n"
                     "OPW PUSH\n"
                     "OPW a:\n"
                     "OPW (R1)\n"),
      ElementsAre(
          IsErrorAt(2, 3,
                    "Macro D can't name a directive with its parameter X"),
          IsErrorAt(5, 2, "A macro's body can't include a file"),
          IsErrorAt(13, 5,
                    "Macro OPW writes an extension after OP, so its argument "
                    "must end in a name"),
          IsErrorAt(14, 7,
                    "Macro OPW writes an extension after OP, so its argument "
                    "must end in a name")));
}

TEST_F(ProgramAssemblerTest, MacroLabelsInSource) {
  // Only an expansion writes a macro label, so one in a file or a body is an
  // error, unless a token before it can't be read, which is the error.
  EXPECT_THAT(
      AssembleErrors(".STACK 1\n"
                     ".DW A#1@B\n"
                     "A#1@B: NOP\n"
                     ".MACRO ONE x\n"
                     "  .DW x\n"
                     ".ENDM\n"
                     "ONE C#2@D\n"
                     ".MACRO BAD\n"
                     "  .DW E#3@F\n"
                     ".ENDM\n"
                     ".IF 1\n"
                     "  .DW G#4@H\n"
                     ".ENDIF\n"
                     ".MACRO WORSE\n"
                     "  .DW 0FFFFFFFFFFFFFFFFFh, I#5@J\n"
                     ".ENDM\n"),
      ElementsAre(
          IsErrorAt(1, 4,
                    "Macro label A#1@B can only be written by a macro's "
                    "expansion"),
          IsErrorAt(2, 0,
                    "Macro label A#1@B can only be written by a macro's "
                    "expansion"),
          IsErrorAt(6, 4,
                    "Macro label C#2@D can only be written by a macro's "
                    "expansion"),
          IsErrorAt(8, 6,
                    "Macro label E#3@F can only be written by a macro's "
                    "expansion"),
          IsErrorAt(11, 6,
                    "Macro label G#4@H can only be written by a macro's "
                    "expansion"),
          IsErrorAt(14, 6, "Invalid integer")));
}

TEST_F(ProgramAssemblerTest, MacroBareProgramAddress) {
  // A label in an address that keeps a program from being bare is reported
  // where the macro's body wrote it.
  std::unique_ptr<AsmProgram> program = AssembleAsmProgram(
      ".STACK 4\n"
      ".MACRO LOAD\n"
      "LDA R1, S(value)\n"
      ".ENDM\n"
      "LOAD\n"
      "value: .DS 1\n");
  ASSERT_NE(program, nullptr);
  EXPECT_THAT(program->GetBareProgram().status().message(),
              HasSubstr("(3:11) is in an address from BS"));
}

TEST_F(ProgramAssemblerTest, MacroErrorsInInvocations) {
  // An error in an invocation is where its text was written, in a body or an
  // argument, and is followed by each invocation it is in, from the innermost
  // out.
  ASSERT_TRUE(file_system_.WriteFile("mem:/macros.oza",
                                     ".MACRO WAITIN port, reg\n"
                                     "  .DW reg\n"
                                     "  .DW PORTT\n"
                                     "  FOO port\n"
                                     ".ENDM\n"
                                     ".MACRO WAITALL reg\n"
                                     "  NOP\n"
                                     "  WAITIN 1, reg\n"
                                     ".ENDM\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/main.oza",
                                     ".STACK 1\n"
                                     ".INCLUDE \"macros.oza\"\n"
                                     "WAITALL UNDEFINED\n"));
  std::vector<gb::ParseError> errors;
  EXPECT_EQ(
      AssembleProgramFile(*syntax_, file_system_, "mem:/main.oza", &errors),
      nullptr);
  ASSERT_THAT(errors, ElementsAre(IsErrorAt(3, 2, "Unknown instruction FOO"),
                                  IsErrorAt(7, 2, "In WAITIN"),
                                  IsErrorAt(2, 0, "In WAITALL")));
  EXPECT_EQ(errors[0].GetLocation().filename, "mem:/macros.oza");
  EXPECT_EQ(errors[1].GetLocation().filename, "mem:/macros.oza");
  EXPECT_EQ(errors[2].GetLocation().filename, "mem:/main.oza");

  // The second pass's errors are followed by their invocations too.
  ASSERT_TRUE(file_system_.WriteFile("mem:/macros.oza",
                                     ".MACRO WAITIN port, reg\n"
                                     "  .DW reg\n"
                                     "  .DW PORTT\n"
                                     ".ENDM\n"
                                     ".MACRO WAITALL reg\n"
                                     "  NOP\n"
                                     "  WAITIN 1, reg\n"
                                     ".ENDM\n"));
  EXPECT_EQ(
      AssembleProgramFile(*syntax_, file_system_, "mem:/main.oza", &errors),
      nullptr);
  ASSERT_THAT(
      errors,
      ElementsAre(IsErrorAt(2, 8, "UNDEFINED is not defined"),
                  IsErrorAt(6, 2, "In WAITIN"), IsErrorAt(2, 0, "In WAITALL"),
                  IsErrorAt(2, 6, "PORTT is not defined"),
                  IsErrorAt(6, 2, "In WAITIN"), IsErrorAt(2, 0, "In WAITALL")));
  EXPECT_EQ(errors[0].GetLocation().filename, "mem:/main.oza");
  EXPECT_EQ(errors[1].GetLocation().filename, "mem:/macros.oza");
  EXPECT_EQ(errors[3].GetLocation().filename, "mem:/macros.oza");
}

TEST_F(ProgramAssemblerTest, MacroErrorsAreReportedForEachInvocation) {
  // The same error in two invocations is reported for each.
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             ".MACRO M\n"
                             "  FOO\n"
                             ".ENDM\n"
                             "M\n"
                             "M\n"),
              ElementsAre(IsErrorAt(2, 2, "Unknown instruction FOO"),
                          IsErrorAt(4, 0, "In M"),
                          IsErrorAt(2, 2, "Unknown instruction FOO"),
                          IsErrorAt(5, 0, "In M")));
}

TEST_F(ProgramAssemblerTest, MacroLineTooLong) {
  // An expansion's line can be longer than any line written, which the lexer
  // can't read.
  const std::string arg(1000, 'X');
  EXPECT_THAT(
      AssembleErrors(absl::StrCat(".STACK 1\n"
                                  ".MACRO LONG x\n"
                                  "  .DW x, x, x, x, x\n"
                                  ".ENDM\n"
                                  "LONG ",
                                  arg, "\n")),
      ElementsAre(IsErrorAt(
          4, 0,
          "This invocation of LONG has too many lines, or a line too long")));
}

TEST_F(ProgramAssemblerTest, Repeat) {
  // A block is assembled its count of times where it is written, with its
  // index replaced by each repetition's number from 0. A label on the .REPT
  // labels its first statement.
  EXPECT_THAT(
      AssembleWords(".STACK 1\n"
                    ".CONST N = 3\n"
                    ".REPT N  ; Three times.\n"
                    "  .DW 1\n"
                    "\n"
                    "  .DW 2\n"
                    ".ENDR\n"
                    "squares: .rept 4, i\n"
                    "  .DW i * i, 'i'\n"
                    ".endr\n"
                    ".REPT 0\n"
                    "  .DW 5\n"
                    ".ENDR\n"
                    ".REPT 2\n"
                    ".ENDR\n"
                    ".DW squares\n"),
      ElementsAre(1, 2, 1, 2, 1, 2, 0, 'i', 1, 'i', 4, 'i', 9, 'i', 6, 0));
}

TEST_F(ProgramAssemblerTest, RepeatSourceText) {
  // STR of the index is the repetition's number.
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".REPT 11, i\n"
                            "  .IF i == 0 | i == 10\n"
                            "    .DW STR(i), STR(i + 1)\n"
                            "  .ENDIF\n"
                            ".ENDR\n"),
              ElementsAre('0', '0', ' ', '+', ' ', '1', '1', '0', '1', '0', ' ',
                          '+', ' ', '1'));
}

TEST_F(ProgramAssemblerTest, RepeatNested) {
  // A .REPT in a body is repeated in each repetition, and its .ENDR doesn't
  // end the body it is in.
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".REPT 2, y\n"
                            "  .REPT 3, x\n"
                            "    .DW y * 10 + x\n"
                            "  .ENDR\n"
                            "  .DW 99\n"
                            ".ENDR\n"),
              ElementsAre(0, 1, 2, 99, 10, 11, 12, 99));
}

TEST_F(ProgramAssemblerTest, RepeatIf) {
  // A body can test its index, and an .IF it leaves open is an error.
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".REPT 4, i\n"
                            "  .IF i & 1\n"
                            "    .DW i\n"
                            "  .ENDIF\n"
                            ".ENDR\n"),
              ElementsAre(1, 3));
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             ".REPT 2\n"
                             "  .IF 1\n"
                             ".ENDR\n"),
              ElementsAre(IsErrorAt(2, 2, ".IF has no .ENDIF"),
                          IsErrorAt(1, 0, "In .REPT")));
}

TEST_F(ProgramAssemblerTest, RepeatLabels) {
  // Each repetition has its own local labels that the body defines, and a
  // .REPT in it its own in each of its repetitions. The body uses the other
  // labels where it is, and a macro invoked in it has its own local labels in
  // each repetition.
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".REPT 2, i\n"
                            "  .DW @after\n"
                            "  @after: .DW @after, @done, i\n"
                            ".ENDR\n"
                            "@done: .DW @done\n"),
              ElementsAre(1, 1, 8, 0, 5, 5, 8, 1, 8, 0));
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".REPT 2\n"
                            "  @outer: .DW @outer\n"
                            "  .REPT 2\n"
                            "    @inner: .DW @inner, @outer\n"
                            "  .ENDR\n"
                            ".ENDR\n"),
              ElementsAre(0, 1, 0, 3, 0, 5, 6, 5, 8, 5));
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".MACRO HERE\n"
                            "  @here: .DW @here\n"
                            ".ENDM\n"
                            "start:\n"
                            ".REPT 2\n"
                            "  .DW @done, start\n"
                            "  HERE\n"
                            ".ENDR\n"
                            "@done: .DW @done\n"),
              ElementsAre(6, 0, 2, 6, 0, 5, 6, 0));
  EXPECT_THAT(
      AssembleErrors(".STACK 1\n"
                     ".REPT 2\n"
                     "  loop: NOP\n"
                     "  NOP\n"
                     ".ENDR\n"
                     ".REPT 1\n"
                     "  JPR M#1@LOOP\n"
                     ".ENDR\n"
                     ".MACRO rept\n"
                     ".ENDM\n"),
      ElementsAre(
          IsErrorAt(2, 2, ".REPT can't define label loop, only local labels"),
          IsErrorAt(6, 6,
                    "Macro label M#1@LOOP can only be written by a macro's "
                    "expansion"),
          IsErrorAt(8, 7, "REPT is not a valid macro name")));
}

TEST_F(ProgramAssemblerTest, RepeatInMacro) {
  // A body in a macro's body has the macro's parameters and local labels, and
  // its own local labels, which are each repetition's. A local label in an
  // argument is still the caller's, even with the name of the body's own,
  // unless the body defines it with a parameter.
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".MACRO FILL n, value\n"
                            "  @top: .REPT n, i\n"
                            "    .DW value + i, @top\n"
                            "  .ENDR\n"
                            ".ENDM\n"
                            "FILL 2, 10\n"
                            "FILL 1, 20\n"),
              ElementsAre(10, 0, 11, 0, 20, 4));
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".MACRO M\n"
                            "  @top: .REPT 2\n"
                            "    @x: .DW @x, @top\n"
                            "  .ENDR\n"
                            ".ENDM\n"
                            "M\n"
                            "M\n"),
              ElementsAre(0, 0, 2, 0, 4, 4, 6, 4));
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            "@done: .DW 7, 8\n"
                            ".MACRO M target\n"
                            "  .REPT 2\n"
                            "    @done: .DW @done, target\n"
                            "  .ENDR\n"
                            ".ENDM\n"
                            "M @done\n"),
              ElementsAre(7, 8, 2, 0, 4, 0));
  EXPECT_THAT(AssembleWords(".STACK 1\n"
                            ".MACRO M name\n"
                            "  .REPT 2\n"
                            "    name: .DW name\n"
                            "  .ENDR\n"
                            ".ENDM\n"
                            "M @x\n"),
              ElementsAre(0, 1));
}

TEST_F(ProgramAssemblerTest, RepeatErrors) {
  // An error in a body is reported once, followed by the .REPT, and a body
  // with an error where it is written, or a .REPT whose count or line is an
  // error, assembles nothing.
  EXPECT_THAT(
      AssembleErrors(".STACK 1\n"
                     ".REPT 3\n"
                     "  FOO\n"
                     ".ENDR\n"
                     ".REPT LATER\n"
                     "  FOO\n"
                     ".ENDR\n"
                     ".REPT\n"
                     "  FOO\n"
                     ".ENDR\n"
                     ".REPT 2\n"
                     "  .MACRO M\n"
                     "    .ENDR\n"
                     "  .ENDM\n"
                     "  FOO\n"
                     ".ENDR\n"
                     ".REPT 2\n"
                     "  .ENDM\n"
                     ".ENDR 1\n"
                     "x: .ENDR\n"
                     ".CONST LATER = 1\n"),
      ElementsAre(IsErrorAt(2, 2, "Unknown instruction FOO"),
                  IsErrorAt(1, 0, "In .REPT"),
                  IsErrorAt(4, 6, "LATER is not defined"), IsErrorAt(7, 5, ""),
                  IsErrorAt(11, 2, ".MACRO can't be in a .REPT's body"),
                  IsErrorAt(17, 2, ".ENDM can't be in a .REPT's body"),
                  IsErrorAt(18, 0, ".ENDR must be on a line of its own"),
                  IsErrorAt(19, 3, ".ENDR has no .REPT")));
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             ".REPT 2\n"
                             "  NOP\n"),
              ElementsAre(IsErrorAt(1, 0, ".REPT has no .ENDR")));
}

TEST_F(ProgramAssemblerTest, RepeatLineTooLong) {
  // A repetition's line can be longer than its body's, with its index's
  // number in place of its name, which the lexer can't read. The repetitions
  // before it are still assembled.
  std::string text = ".STACK 1\n.REPT 11, i\n.DW i";
  for (int i = 1; i < 1400; ++i) {
    absl::StrAppend(&text, ",i");
  }
  absl::StrAppend(&text, "\n.ENDR\n");
  EXPECT_THAT(AssembleErrors(text),
              ElementsAre(IsErrorAt(
                  1, 0, "This .REPT has too many lines, or a line too long")));
}

TEST_F(ProgramAssemblerTest, MapOfMacros) {
  // Everything an invocation defines and writes is at the line that invokes it,
  // and each statement it writes after the first continues the one before.
  const ProgramMap map = AssembleMap(
      ".STACK 1\n"
      ".MACRO INNER name\n"
      "  NOP\n"
      "  name: .DW 1\n"
      ".ENDM\n"
      ".MACRO OUTER c\n"
      "  .CONST c = 2\n"
      "  INNER LABEL\n"
      "  @x: .DW 3\n"
      ".ENDM\n"
      "NOP\n"
      "OUTER C\n");
  EXPECT_THAT(map.GetStatements(),
              ElementsAre(MapStatement{.segment = 0,
                                       .offset = 0,
                                       .size = 1,
                                       .location = {.file = 0, .line = 10}},
                          MapStatement{.segment = 0,
                                       .offset = 1,
                                       .size = 1,
                                       .location = {.file = 0, .line = 11}},
                          MapStatement{.segment = 0,
                                       .offset = 2,
                                       .size = 1,
                                       .location = {.file = 0, .line = 11},
                                       .continues = true},
                          MapStatement{.segment = 0,
                                       .offset = 3,
                                       .size = 1,
                                       .location = {.file = 0, .line = 11},
                                       .continues = true}));
  EXPECT_THAT(map.GetLabels(),
              ElementsAre(MapLabel{.name = "LABEL",
                                   .segment = 0,
                                   .offset = 2,
                                   .location = {.file = 0, .line = 11}},
                          MapLabel{.name = "OUTER#1@X",
                                   .segment = 0,
                                   .offset = 3,
                                   .location = {.file = 0, .line = 11}}));
  EXPECT_THAT(map.GetConstants(),
              ElementsAre(MapConstant{.name = "C",
                                      .word_value = 2,
                                      .dword_value = 2,
                                      .location = {.file = 0, .line = 11}}));
}

TEST_F(ProgramAssemblerTest, MapOfRepeats) {
  // A repetition's local labels are named for it, counting the repetitions of
  // every .REPT, and are at the .REPT's line.
  const ProgramMap map = AssembleMap(
      ".STACK 1\n"
      ".REPT 2\n"
      "  @x: .DW 1\n"
      ".ENDR\n"
      ".REPT 1\n"
      "  @x: .DW 2\n"
      ".ENDR\n");
  EXPECT_THAT(map.GetLabels(),
              ElementsAre(MapLabel{.name = "REPT#1@X",
                                   .segment = 0,
                                   .offset = 0,
                                   .location = {.file = 0, .line = 1}},
                          MapLabel{.name = "REPT#2@X",
                                   .segment = 0,
                                   .offset = 1,
                                   .location = {.file = 0, .line = 1}},
                          MapLabel{.name = "REPT#3@X",
                                   .segment = 0,
                                   .offset = 2,
                                   .location = {.file = 0, .line = 4}}));

  // Each repetition after the first continues the one before, but the next
  // .REPT starts again.
  EXPECT_THAT(map.GetStatements(),
              ElementsAre(MapStatement{.segment = 0,
                                       .offset = 0,
                                       .size = 1,
                                       .location = {.file = 0, .line = 1}},
                          MapStatement{.segment = 0,
                                       .offset = 1,
                                       .size = 1,
                                       .location = {.file = 0, .line = 1},
                                       .continues = true},
                          MapStatement{.segment = 0,
                                       .offset = 2,
                                       .size = 1,
                                       .location = {.file = 0, .line = 4}}));
}

TEST_F(ProgramAssemblerTest, MapOfTextProgram) {
  // A program from text has one file, and the default program's one segment,
  // which has no name.
  const ProgramMap map = AssembleMap(".STACK 1\nNOP\n");
  EXPECT_THAT(map.GetFiles(), ElementsAre("program"));
  EXPECT_THAT(map.GetSegments(), ElementsAre(""));
  EXPECT_THAT(map.GetStatements(),
              ElementsAre(MapStatement{.segment = 0,
                                       .offset = 0,
                                       .size = 1,
                                       .location = {.file = 0, .line = 1}}));
  EXPECT_THAT(map.GetLabels(), IsEmpty());
  EXPECT_THAT(map.GetConstants(), IsEmpty());
}

TEST_F(ProgramAssemblerTest, MapOfNamedTextProgram) {
  // Text given a path is that file in the map, as it is given.
  std::unique_ptr<AsmProgram> program =
      AssembleProgram(*syntax_, "<os/Main.oza>", ".STACK 1\nNOP\n");
  ASSERT_NE(program, nullptr);
  const ProgramMap& map = program->GetMap();
  EXPECT_THAT(map.GetFiles(), ElementsAre("<os/Main.oza>"));
  EXPECT_THAT(map.GetStatements(),
              ElementsAre(MapStatement{.segment = 0,
                                       .offset = 0,
                                       .size = 1,
                                       .location = {.file = 0, .line = 1}}));
}

TEST_F(ProgramAssemblerTest, MapStatements) {
  // Each statement that writes words is in the map with its size, but words
  // that are only reserved aren't, by .DS or the stack.
  const ProgramMap map = AssembleMap(R"---(.STACK 4
    NOP
    PUSH.W 1
    PUSH.D 1
    .DW 1, "AB", 'Hi'
    .DS 2
    .DD 1, 2
    .CONST C = 1
    .DW ''
  )---");
  EXPECT_THAT(map.GetStatements(),
              ElementsAre(MapStatement{.segment = 0,
                                       .offset = 0,
                                       .size = 1,
                                       .location = {.file = 0, .line = 1}},
                          MapStatement{.segment = 0,
                                       .offset = 1,
                                       .size = 2,
                                       .location = {.file = 0, .line = 2}},
                          MapStatement{.segment = 0,
                                       .offset = 3,
                                       .size = 3,
                                       .location = {.file = 0, .line = 3}},
                          MapStatement{.segment = 0,
                                       .offset = 6,
                                       .size = 4,
                                       .location = {.file = 0, .line = 4}},
                          MapStatement{.segment = 0,
                                       .offset = 12,
                                       .size = 4,
                                       .location = {.file = 0, .line = 6}}));
  EXPECT_EQ(map.FindStatement(0, 10), nullptr);
  EXPECT_EQ(map.FindStatement(0, 11), nullptr);
  EXPECT_EQ(map.FindStatement(0, 16), nullptr);
  EXPECT_EQ(map.FindStatement(0, 19), nullptr);
}

TEST_F(ProgramAssemblerTest, MapSegments) {
  // Statements and labels are in their segments, which are in the program's
  // order.
  const ProgramMap map = AssembleMap(R"---(.STACK 4
    .SEGMENT main CODE
    start:
      NOP
    .SEGMENT vars DATA
    value:
      .DW 1
    .SEGMENT main
    next:
      .DW start
    .SEGMENT stack STACK
  )---");
  EXPECT_THAT(map.GetSegments(), ElementsAre("MAIN", "VARS", "STACK"));
  EXPECT_THAT(map.GetStatements(),
              ElementsAre(MapStatement{.segment = 0,
                                       .offset = 0,
                                       .size = 1,
                                       .location = {.file = 0, .line = 3}},
                          MapStatement{.segment = 0,
                                       .offset = 1,
                                       .size = 1,
                                       .location = {.file = 0, .line = 9}},
                          MapStatement{.segment = 1,
                                       .offset = 0,
                                       .size = 1,
                                       .location = {.file = 0, .line = 6}}));
  EXPECT_THAT(map.GetLabels(),
              ElementsAre(MapLabel{.name = "START",
                                   .segment = 0,
                                   .offset = 0,
                                   .location = {.file = 0, .line = 2}},
                          MapLabel{.name = "NEXT",
                                   .segment = 0,
                                   .offset = 1,
                                   .location = {.file = 0, .line = 8}},
                          MapLabel{.name = "VALUE",
                                   .segment = 1,
                                   .offset = 0,
                                   .location = {.file = 0, .line = 5}}));
}

TEST_F(ProgramAssemblerTest, MapLabels) {
  // A local label's name is its scope's label and then its own, or just its
  // own before the first label.
  const ProgramMap map = AssembleMap(R"---(.STACK 1
    @start: NOP
    first:
    @loop: NOP
      NOP
    second: .DW 1
    @loop:
  )---");
  EXPECT_THAT(map.GetLabels(),
              ElementsAre(MapLabel{.name = "@START",
                                   .segment = 0,
                                   .offset = 0,
                                   .location = {.file = 0, .line = 1}},
                          MapLabel{.name = "FIRST",
                                   .segment = 0,
                                   .offset = 1,
                                   .location = {.file = 0, .line = 2}},
                          MapLabel{.name = "FIRST@LOOP",
                                   .segment = 0,
                                   .offset = 1,
                                   .location = {.file = 0, .line = 3}},
                          MapLabel{.name = "SECOND",
                                   .segment = 0,
                                   .offset = 3,
                                   .location = {.file = 0, .line = 5}},
                          MapLabel{.name = "SECOND@LOOP",
                                   .segment = 0,
                                   .offset = 4,
                                   .location = {.file = 0, .line = 6}}));
}

TEST_F(ProgramAssemblerTest, MapConstants) {
  // A constant has a value in each width, and the word value isn't always the
  // dword value's low word. A constant that can't be a word has only a dword
  // value. $ and local labels are where the constant is defined.
  const ProgramMap map = AssembleMap(R"---(.STACK 1
    NOP
    .CONST MASK = ~1
    .CONST HALF = (0FFFFh + 1) / 2
    .CONST BIG = 10000h
    .CONST HERE = $
    first:
    @a: NOP
    .CONST LOCAL = @a
    second:
    @a: NOP
  )---");
  EXPECT_THAT(map.GetConstants(),
              ElementsAre(MapConstant{.name = "BIG",
                                      .word_value = std::nullopt,
                                      .dword_value = 0x10000,
                                      .location = {.file = 0, .line = 4}},
                          MapConstant{.name = "HALF",
                                      .word_value = 0,
                                      .dword_value = 0x8000,
                                      .location = {.file = 0, .line = 3}},
                          MapConstant{.name = "HERE",
                                      .word_value = 1,
                                      .dword_value = 1,
                                      .location = {.file = 0, .line = 5}},
                          MapConstant{.name = "LOCAL",
                                      .word_value = 1,
                                      .dword_value = 1,
                                      .location = {.file = 0, .line = 8}},
                          MapConstant{.name = "MASK",
                                      .word_value = 0xFFFE,
                                      .dword_value = 0xFFFFFFFE,
                                      .location = {.file = 0, .line = 2}}));
}

TEST_F(ProgramAssemblerTest, MapIncludes) {
  // Each file is in the map once, by the path it was read from, in the order
  // first read. A statement in a file included twice is in the map twice, at
  // the same line, and the second doesn't continue the first, even right after
  // it.
  ASSERT_TRUE(file_system_.WriteFile("mem:/main.oza",
                                     ".STACK 1\n"
                                     ".INCLUDE \"lib/a.oza\"\n"
                                     "start: .INCLUDE \"nop.oza\"\n"
                                     ".INCLUDE \"nop.oza\"\n"
                                     ".DW A\n"));
  ASSERT_TRUE(file_system_.CreateFolder("mem:/lib"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/lib/a.oza", "NOP\n.CONST A = 5\n"));
  ASSERT_TRUE(file_system_.WriteFile("mem:/nop.oza", "\nNOP\n"));
  std::vector<gb::ParseError> errors;
  std::unique_ptr<AsmProgram> program =
      AssembleProgramFile(*syntax_, file_system_, "mem:/main.oza", &errors);
  EXPECT_THAT(errors, IsEmpty());
  ASSERT_NE(program, nullptr);
  const ProgramMap& map = program->GetMap();
  EXPECT_THAT(map.GetFiles(),
              ElementsAre("mem:/main.oza", "mem:/lib/a.oza", "mem:/nop.oza"));
  EXPECT_THAT(map.GetStatements(),
              ElementsAre(MapStatement{.segment = 0,
                                       .offset = 0,
                                       .size = 1,
                                       .location = {.file = 1, .line = 0}},
                          MapStatement{.segment = 0,
                                       .offset = 1,
                                       .size = 1,
                                       .location = {.file = 2, .line = 1}},
                          MapStatement{.segment = 0,
                                       .offset = 2,
                                       .size = 1,
                                       .location = {.file = 2, .line = 1}},
                          MapStatement{.segment = 0,
                                       .offset = 3,
                                       .size = 1,
                                       .location = {.file = 0, .line = 4}}));
  EXPECT_THAT(map.GetLabels(),
              ElementsAre(MapLabel{.name = "START",
                                   .segment = 0,
                                   .offset = 1,
                                   .location = {.file = 0, .line = 2}}));
  EXPECT_THAT(map.GetConstants(),
              ElementsAre(MapConstant{.name = "A",
                                      .word_value = 5,
                                      .dword_value = 5,
                                      .location = {.file = 1, .line = 1}}));
}

//==============================================================================
// Constants from the host
//==============================================================================

TEST_F(ProgramAssemblerTest, HostConstants) {
  // The host's constants are defined above the program's first line, with
  // names read as the source reads them, so .IF and .IFDEF can test them.
  // They aren't in the map, as no line defines them.
  constants_ = {{.name = "debug", .value = 1},
                {.name = "SIZE", .value = 3},
                {.name = "BIG", .value = 0x12345}};
  constexpr std::string_view kText =
      ".STACK 1\n"
      ".IFDEF DEBUG\n"
      "  .DW 1\n"
      ".ENDIF\n"
      ".IFNDEF RELEASE\n"
      "  .DW 2\n"
      ".ENDIF\n"
      ".IF SIZE > 2\n"
      "  .DW size\n"
      ".ENDIF\n"
      ".DD BIG\n"
      ".DW LOW(BIG), HIGH(BIG)\n";
  EXPECT_THAT(AssembleWords(kText),
              ElementsAre(1, 2, 3, 0x2345, 1, 0x2345, 1, 0));
  EXPECT_THAT(AssembleMap(kText).GetConstants(), IsEmpty());

  // A program file is given them too.
  ASSERT_TRUE(file_system_.WriteFile("mem:/main.oza", kText));
  std::vector<gb::ParseError> errors;
  std::unique_ptr<AsmProgram> program = AssembleProgramFile(
      *syntax_, file_system_, "mem:/main.oza", constants_, &errors);
  EXPECT_THAT(errors, IsEmpty());
  ASSERT_NE(program, nullptr);
  EXPECT_THAT(program->GetProgram().segments[0].data,
              ElementsAre(Program::Segment::Data{
                  .offset = 0, .data = {1, 2, 3, 0x2345, 1, 0x2345, 1, 0}}));
}

TEST_F(ProgramAssemblerTest, HostConstantAsWord) {
  // A host's constant that doesn't fit a word is an error where it is used as
  // one, in the first pass or the second.
  constants_ = {{.name = "BIG", .value = 0x10000}};
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             ".DD BIG\n"
                             ".DW BIG\n"),
              ElementsAre(IsErrorAt(2, 4,
                                    "BIG can't be evaluated as a word: Value "
                                    "65536 does not fit in a word")));
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             ".IF BIG\n"
                             ".ENDIF\n"),
              ElementsAre(IsErrorAt(1, 4,
                                    "BIG can't be evaluated as a word: Value "
                                    "65536 does not fit in a word")));
}

TEST_F(ProgramAssemblerTest, HostConstantDefinedAgain) {
  // A label or constant with a host's constant's name is an error where the
  // program defines it.
  constants_ = {{.name = "A", .value = 1}, {.name = "B", .value = 2}};
  EXPECT_THAT(AssembleErrors(".STACK 1\n"
                             ".CONST a = 2\n"
                             "B: NOP\n"),
              ElementsAre(IsErrorAt(1, 7, "A is already defined by the host"),
                          IsErrorAt(2, 0, "B is already defined by the host")));
}

TEST_F(ProgramAssemblerTest, InvalidHostConstants) {
  // A host's constant must be a name, not a reserved one, given once, or the
  // program isn't assembled. The errors have no location.
  constants_ = {{.name = "1X"}, {.name = "r1"}, {.name = "A B"},
                {.name = ""},   {.name = "@a"}, {.name = "A;"},
                {.name = "x"},  {.name = "X"},  {.name = "D0"}};
  EXPECT_THAT(
      AssembleErrors(".STACK 1\n"),
      ElementsAre(IsErrorAt(-1, -1, "The host's constant \"1X\" isn't a name"),
                  IsErrorAt(-1, -1, "The host's constant R1 is reserved"),
                  IsErrorAt(-1, -1, "The host's constant \"A B\" isn't a name"),
                  IsErrorAt(-1, -1, "The host's constant \"\" isn't a name"),
                  IsErrorAt(-1, -1, "The host's constant \"@a\" isn't a name"),
                  IsErrorAt(-1, -1, "The host's constant \"A;\" isn't a name"),
                  IsErrorAt(-1, -1, "The host's constant X is given twice"),
                  IsErrorAt(-1, -1, "The host's constant D0 is reserved")));
}

TEST_F(ProgramAssemblerTest, ParseAsmConstant) {
  // A name alone is 1, and a value is a number as the source writes one.
  struct Parsed {
    std::string_view text;
    std::string_view name;
    uint32_t value;
  };
  for (const Parsed& parsed :
       {Parsed{"DEBUG", "DEBUG", 1}, Parsed{"cores=2", "cores", 2},
        Parsed{"M=0Fh", "M", 15}, Parsed{"B=1111b", "B", 15},
        Parsed{"X=0", "X", 0}, Parsed{"BIG=0FFFFFFFFh", "BIG", 0xFFFFFFFF}}) {
    absl::StatusOr<AsmConstant> constant = ParseAsmConstant(parsed.text);
    ASSERT_TRUE(constant.ok()) << parsed.text << ": " << constant.status();
    EXPECT_EQ(constant->name, parsed.name) << parsed.text;
    EXPECT_EQ(constant->value, parsed.value) << parsed.text;
  }

  // The name must be a name, as the source reads one, which isn't reserved.
  struct Invalid {
    std::string_view text;
    std::string_view message;
  };
  for (const Invalid& invalid :
       {Invalid{"1A", "The constant \"1A\" isn't a name"},
        Invalid{"=5", "The constant \"\" isn't a name"},
        Invalid{"A;=5", "The constant \"A;\" isn't a name"},
        Invalid{"A B", "The constant \"A B\" isn't a name"},
        Invalid{"r1", "The constant R1 is reserved"},
        Invalid{"D0=2", "The constant D0 is reserved"}}) {
    absl::StatusOr<AsmConstant> constant = ParseAsmConstant(invalid.text);
    ASSERT_FALSE(constant.ok()) << invalid.text;
    EXPECT_EQ(constant.status().message(), invalid.message) << invalid.text;
  }

  // The value must be a number that fits a dword.
  for (std::string_view text :
       {"A=", "A=x", "A=1 2", "A= 1", "A='a'", "A=1=2", "A=-1"}) {
    absl::StatusOr<AsmConstant> constant = ParseAsmConstant(text);
    ASSERT_FALSE(constant.ok()) << text;
    EXPECT_THAT(constant.status().message(), HasSubstr("isn't a number"))
        << text;
  }
  absl::StatusOr<AsmConstant> constant = ParseAsmConstant("A=100000000h");
  ASSERT_FALSE(constant.ok());
  EXPECT_EQ(constant.status().message(), "The value of A doesn't fit a dword");
}

}  // namespace
}  // namespace oz3
