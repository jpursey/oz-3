// Copyright (c) 2024 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/core/cpu_core.h"

#include <cstdint>
#include <memory>
#include <optional>
#include <utility>
#include <vector>

#include "absl/functional/function_ref.h"
#include "absl/log/check.h"
#include "absl/strings/str_cat.h"
#include "gmock/gmock.h"
#include "gtest/gtest-spi.h"
#include "gtest/gtest.h"
#include "oz3/core/base_core_test.h"
#include "oz3/core/core_types.h"
#include "oz3/core/device_config.h"
#include "oz3/core/device_factory.h"
#include "oz3/core/fake_device.h"
#include "oz3/core/fake_trap_handler.h"
#include "oz3/core/instruction_compiler.h"
#include "oz3/core/memory_bank.h"
#include "oz3/core/memory_bank_config.h"
#include "oz3/core/port.h"
#include "oz3/core/processor.h"
#include "oz3/core/processor_config.h"

namespace oz3 {
namespace {

using ::testing::ElementsAre;
using ::testing::IsEmpty;

enum MicroTestOp : uint8_t {
  kTestOp_NOP,
  kTestOp_ZSCO,
  kTestOp_SETF,
  kTestOp_CLRF,
  kTestOp_XORF,
  kTestOp_MOVF,
  kTestOp_EI,
  kTestOp_DI,
  kTestOp_WAIT,
  kTestOp_HALT,
  kTestOp_LWORD,
  kTestOp_LDWORD,
  kTestOp_LCODE,
  kTestOp_LSTACK,
  kTestOp_LDATA,
  kTestOp_LEXTRA,
  kTestOp_SCODE,
  kTestOp_SSTACK,
  kTestOp_SDATA,
  kTestOp_SEXTRA,
  kTestOp_PCODE,
  kTestOp_PSTACK,
  kTestOp_PDATA,
  kTestOp_PEXTRA,
  kTestOp_SREG,
  kTestOp_MOV_ST,
  kTestOp_MOVI,
  kTestOp_MOV,
  kTestOp_MVBI,
  kTestOp_MVB,
  kTestOp_MVNI,
  kTestOp_MVN,
  kTestOp_LV,
  kTestOp_MSSC,
  kTestOp_MSX,
  kTestOp_MSI,
  kTestOp_MSR1,
  kTestOp_MSR2,
  kTestOp_ADDI,
  kTestOp_SUBI,
  kTestOp_ADD,
  kTestOp_SUB,
  kTestOp_ADC,
  kTestOp_SBC,
  kTestOp_NEG,
  kTestOp_TST,
  kTestOp_CMPI,
  kTestOp_CMP,
  kTestOp_MSKI,
  kTestOp_MSKI2,
  kTestOp_MSK,
  kTestOp_NOT,
  kTestOp_AND,
  kTestOp_OR,
  kTestOp_XOR,
  kTestOp_SL,
  kTestOp_SR,
  kTestOp_SRA,
  kTestOp_RL,
  kTestOp_RR,
  kTestOp_RLC,
  kTestOp_RRC,
  kTestOp_MATHI,
  kTestOp_JC,
  kTestOp_JCR,
  kTestOp_JD,
  kTestOp_JMP,
  kTestOp_INT,
  kTestOp_ILD,
  kTestOp_IST,
  kTestOp_IRET,
  kTestOp_PLD,
  kTestOp_PST,
  kTestOp_PLDS,
  kTestOp_PSTS,
  kTestOp_CBK,
  kTestOp_CBKS,
  kTestOp_CLD,
  kTestOp_CST,
  kTestOp_CSTST,
  kTestOp_CRUN,
  kTestOp_CRUNS,
  kTestOp_CINT,
  kTestOp_CSELF,
  kTestOp_ROREG,
  kTestOp_JMPUL,
};

const InstructionDef kMicroTestInstructions[] = {
    {.op = kTestOp_NOP, .op_name = "NOP", .code = "UL;"},
    {.op = kTestOp_ZSCO,
     .op_name = "ZSCO",
     .arg1 = {ArgType::kImmediate, 4},
     .code = "UL;"
             "MSM(ZSCO,C0);"
             "MSR(ZSCO,ZSCO);"},
    {.op = kTestOp_SETF,
     .op_name = "SETF",
     .arg1 = {ArgType::kImmediate, 5},
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "MSS(a);"
             "MSR(_,a);"
             "MOV(b,ST);"},
    {.op = kTestOp_CLRF,
     .op_name = "CLRF",
     .arg1 = {ArgType::kImmediate, 5},
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "MSC(a);"
             "MSR(a,_);"
             "MOV(b,ST);"},
    {.op = kTestOp_XORF,
     .op_name = "XORF",
     .arg1 = {ArgType::kImmediate, 5},
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "MSX(a);"
             "MSR(a,a);"
             "MOV(b,ST);"},
    {.op = kTestOp_MOVF,
     .op_name = "MOVF",
     .arg1 = {ArgType::kImmediate, 5},
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "MSM(a,FP);"
             "MSR(a,a);"
             "MOV(b,ST);"},
    {.op = kTestOp_EI,
     .op_name = "EI",
     .code = "UL;"
             "MSS(I);"
             "MSR(I,I);"},
    {.op = kTestOp_DI,
     .op_name = "DI",
     .code = "UL;"
             "MSC(I);"
             "MSR(I,I);"},
    {.op = kTestOp_WAIT,
     .op_name = "WAIT",
     .arg1 = ArgType::kWordReg,
     .code = "UL;"
             "WAIT(a);"},
    {.op = kTestOp_HALT,
     .op_name = "HALT",
     .code = "UL;"
             "HALT;"},
    {.op = kTestOp_LWORD,
     .op_name = "LWORD",
     .arg1 = ArgType::kWordReg,
     .code = "LD(a);"
             "UL;"},
    {.op = kTestOp_LDWORD,
     .op_name = "LDWORD",
     .arg1 = ArgType::kDwordReg,
     .code = "LD(a0);"
             "LD(a1);"
             "UL;"},
    {.op = kTestOp_LCODE,
     .op_name = "LCODE",
     .arg1 = ArgType::kWordReg,
     .arg2 = {ArgType::kImmediate, 5},
     .code = "ADR(C1);"
             "LD(a);"
             "UL;"},
    {.op = kTestOp_LSTACK,
     .op_name = "LSTACK",
     .arg1 = ArgType::kWordReg,
     .arg2 = {ArgType::kImmediate, 5},
     .code = "UL;"
             "LK(STACK);"
             "ADR(C1);"
             "LD(a);"
             "UL;"},
    {.op = kTestOp_LDATA,
     .op_name = "LDATA",
     .arg1 = ArgType::kWordReg,
     .arg2 = {ArgType::kImmediate, 5},
     .code = "UL;"
             "LK(DATA);"
             "ADR(C1);"
             "LD(a);"
             "UL;"},
    {.op = kTestOp_LEXTRA,
     .op_name = "LEXTRA",
     .arg1 = ArgType::kWordReg,
     .arg2 = {ArgType::kImmediate, 5},
     .code = "UL;"
             "LK(EXTRA);"
             "ADR(C1);"
             "LD(a);"
             "UL;"},
    {.op = kTestOp_SCODE,
     .op_name = "SCODE",
     .arg1 = {ArgType::kImmediate, 5},
     .arg2 = ArgType::kWordReg,
     .code = "ADR(C0);"
             "ST(b);"
             "UL;"},
    {.op = kTestOp_SSTACK,
     .op_name = "SSTACK",
     .arg1 = {ArgType::kImmediate, 5},
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "LK(STACK);"
             "ADR(C0);"
             "ST(b);"
             "UL;"},
    {.op = kTestOp_SDATA,
     .op_name = "SDATA",
     .arg1 = {ArgType::kImmediate, 5},
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "LK(DATA);"
             "ADR(C0);"
             "ST(b);"
             "UL;"},
    {.op = kTestOp_SEXTRA,
     .op_name = "SEXTRA",
     .arg1 = {ArgType::kImmediate, 5},
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "LK(EXTRA);"
             "ADR(C0);"
             "ST(b);"
             "UL;"},
    {.op = kTestOp_PCODE,
     .op_name = "PCODE",
     .arg1 = {ArgType::kImmediate, 5},
     .arg2 = ArgType::kWordReg,
     .code = "ADR(C0);"
             "STP(b);"
             "UL;"},
    {.op = kTestOp_PSTACK,
     .op_name = "PSTACK",
     .arg1 = {ArgType::kImmediate, 5},
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "LK(STACK);"
             "ADR(C0);"
             "STP(b);"
             "UL;"},
    {.op = kTestOp_PDATA,
     .op_name = "PDATA",
     .arg1 = {ArgType::kImmediate, 5},
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "LK(DATA);"
             "ADR(C0);"
             "STP(b);"
             "UL;"},
    {.op = kTestOp_PEXTRA,
     .op_name = "PEXTRA",
     .arg1 = {ArgType::kImmediate, 5},
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "LK(EXTRA);"
             "ADR(C0);"
             "STP(b);"
             "UL;"},
    {.op = kTestOp_SREG,
     .op_name = "SREG",
     .arg1 = ArgType::kWordReg,
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "LKR(a);"
             "ADR(b);"
             "ST(b);"
             "UL;"
             "ADDI(b,1);"},
    {.op = kTestOp_MOV_ST,
     .op_name = "MOV_ST",
     .arg1 = {ArgType::kImmediate, 5},
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "MOV(C1,b);"
             "LK(DATA);"
             "ADR(C0);"
             "ST(C1);"
             "UL;"},
    {.op = kTestOp_MOVI,
     .op_name = "MOVI",
     .arg1 = ArgType::kWordReg,
     .code = "UL;"
             "MOVI(a,42);"},
    {.op = kTestOp_MOV,
     .op_name = "MOV",
     .arg1 = {ArgType::kWordReg, 4},
     .arg2 = {ArgType::kWordReg, 4},
     .code = "UL;"
             "MOV(a,b);"},
    {.op = kTestOp_MVBI,
     .op_name = "MVBI",
     .arg1 = ArgType::kWordReg,
     .arg2 = ArgType::kWordReg,
     .code = "LD(C2);UL;"
             "CMP(C2,C0);JC(Z,@low);"
             "@high:MVBI(a:h,142);MVBI(b:h,142);MVBI(SP:h,142);END;"
             "@low:MVBI(a:l,142);MVBI(b:l,142);MVBI(SP:l,142);"},
    {.op = kTestOp_MVB,
     .op_name = "MVB",
     .arg1 = {ArgType::kWordReg, 4},
     .arg2 = {ArgType::kWordReg, 4},
     .code = "LD(C2);UL;"
             "CMP(C2,C0);"
             "JC(Z,@low);"
             "@high:MVB(a:h,b:l);MVB(SP:h,FP:l);END;"
             "@low:MVB(a:l,b:h);MVB(SP:l,FP:h);"},
    {.op = kTestOp_MVNI,
     .op_name = "MVNI",
     .arg1 = ArgType::kWordReg,
     .arg2 = ArgType::kWordReg,
     .code = "LD(C2);UL;"
             "CMP(C2,C0);JC(Z,@nib0);"
             "MOVI(C0,1);CMP(C2,C0);JC(Z,@nib1);"
             "MOVI(C0,2);CMP(C2,C0);JC(Z,@nib2);"
             "@nib3:MVNI(a:3,9);MVNI(b:3,9);MVNI(SP:3,9);END;"
             "@nib2:MVNI(a:2,9);MVNI(b:2,9);MVNI(SP:2,9);END;"
             "@nib1:MVNI(a:1,9);MVNI(b:1,9);MVNI(SP:1,9);END;"
             "@nib0:MVNI(a:0,9);MVNI(b:0,9);MVNI(SP:0,9);"},
    {.op = kTestOp_MVN,
     .op_name = "MVN",
     .arg1 = {ArgType::kWordReg, 4},
     .arg2 = {ArgType::kWordReg, 4},
     .code = "LD(C2);UL;"
             "CMP(C2,C0);JC(Z,@nib0);"
             "MOVI(C0,1);CMP(C2,C0);JC(Z,@nib1);"
             "MOVI(C0,2);CMP(C2,C0);JC(Z,@nib2);"
             "@nib3:MVN(a:3,b:0);MVN(SP:3,FP:0);END;"
             "@nib2:MVN(a:2,b:1);MVN(SP:2,FP:1);END;"
             "@nib1:MVN(a:1,b:2);MVN(SP:1,FP:2);END;"
             "@nib0:MVN(a:0,b:3);MVN(SP:0,FP:3);"},
    {.op = kTestOp_LV,
     .op_name = "LV",
     .arg1 = ArgType::kWordReg,
     .code = "LD(C0);"
             "UL;"
             "MOV(a,C0);"},
    {.op = kTestOp_MSSC,
     .op_name = "MSSC",
     .code = "UL;"
             "MSS(Z);MSR(ZSCO,ZSCO);MOV(R0,ST);"
             "MSS(S);MSR(ZSCO,ZSCO);MOV(R1,ST);"
             "MSS(C);MSR(ZSCO,ZSCO);MOV(R2,ST);"
             "MSS(O);MSR(ZSCO,ZSCO);MOV(R3,ST);"
             "MSC(Z);MSR(ZSCO,ZSCO);MOV(R4,ST);"
             "MSC(S);MSR(ZSCO,ZSCO);MOV(R5,ST);"
             "MSC(C);MSR(ZSCO,ZSCO);MOV(R6,ST);"
             "MSC(O);MSR(ZSCO,ZSCO);MOV(R7,ST);"},
    {.op = kTestOp_MSX,
     .op_name = "MSX",
     .code = "UL;"
             "MSX(Z);MSR(ZSCO,ZSCO);MOV(R0,ST);"
             "MSX(S);MSR(ZSCO,ZSCO);MOV(R1,ST);"
             "MSX(C);MSR(ZSCO,ZSCO);MOV(R2,ST);"
             "MSX(O);MSR(ZSCO,ZSCO);MOV(R3,ST);"
             "MSX(Z);MSR(ZSCO,ZSCO);MOV(R4,ST);"
             "MSX(S);MSR(ZSCO,ZSCO);MOV(R5,ST);"
             "MSX(C);MSR(ZSCO,ZSCO);MOV(R6,ST);"
             "MSX(O);MSR(ZSCO,ZSCO);MOV(R7,ST);"},
    {.op = kTestOp_MSI,
     .op_name = "MSI",
     .code = "UL;"
             "MSS(I);MSR(I,I);MOV(R0,ST);"
             "MSC(I);MSR(I,I);MOV(R1,ST);"
             "MSX(I);MSR(I,I);MOV(R2,ST);"
             "MSX(I);MSR(I,I);MOV(R3,ST);"},
    {.op = kTestOp_MSR1,
     .op_name = "MSR1",
     .code = "UL;"
             "MSS(I);MSR(ZSCOI,ZSCOI);MSS(ZSCOI);"
             "MSR(_,Z);MOV(R0,ST);"
             "MSR(_,S);MOV(R1,ST);"
             "MSR(_,C);MOV(R2,ST);"
             "MSR(_,O);MOV(R3,ST);"
             "MSC(ZSCO);"
             "MSR(Z,_);MOV(R4,ST);"
             "MSR(S,_);MOV(R5,ST);"
             "MSR(C,_);MOV(R6,ST);"
             "MSR(O,_);MOV(R7,ST);"},
    {.op = kTestOp_MSR2,
     .op_name = "MSR2",
     .code = "UL;"
             "MSC(ZSCOI);MSR(ZSCOI,_);"
             "MSR(_,Z);MOV(R0,ST);"
             "MSR(_,S);MOV(R1,ST);"
             "MSR(_,C);MOV(R2,ST);"
             "MSR(_,O);MOV(R3,ST);"
             "MSS(ZSCO);MSR(_,ZSCO);"
             "MSR(Z,_);MOV(R4,ST);"
             "MSR(S,_);MOV(R5,ST);"
             "MSR(C,_);MOV(R6,ST);"
             "MSR(O,_);MOV(R7,ST);"},
    {.op = kTestOp_ADDI,
     .op_name = "ADDI",
     .arg1 = ArgType::kWordReg,
     .code = "UL;"
             "ADDI(a,1);"
             "MSR(ZSCO,ZSCO);"},
    {.op = kTestOp_SUBI,
     .op_name = "SUBI",
     .arg1 = ArgType::kWordReg,
     .code = "UL;"
             "ADDI(a,-1);"
             "MSR(ZSCO,ZSCO);"},
    {.op = kTestOp_ADD,
     .op_name = "ADD",
     .arg1 = ArgType::kWordReg,
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "ADD(a,b);"
             "MSR(ZSCO,ZSCO);"},
    {.op = kTestOp_SUB,
     .op_name = "SUB",
     .arg1 = ArgType::kWordReg,
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "SUB(a,b);"
             "MSR(ZSCO,ZSCO);"},
    {.op = kTestOp_ADC,
     .op_name = "ADC",
     .arg1 = ArgType::kWordReg,
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "MSR(ZSCO,_);"
             "ADC(a,b);"
             "MSR(ZSCO,ZSCO);"},
    {.op = kTestOp_SBC,
     .op_name = "SBC",
     .arg1 = ArgType::kWordReg,
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "MSR(ZSCO,_);"
             "SBC(a,b);"
             "MSR(ZSCO,ZSCO);"},
    {.op = kTestOp_NEG,
     .op_name = "NEG",
     .arg1 = ArgType::kWordReg,
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "NEG(a,b);"
             "MSR(ZSCO,ZSCO);"},
    {.op = kTestOp_TST,
     .op_name = "TST",
     .arg1 = ArgType::kWordReg,
     .code = "UL;"
             "TST(a);"
             "MSR(ZSCO,ZSCO);"},
    {.op = kTestOp_CMPI,
     .op_name = "CMPI",
     .arg1 = ArgType::kWordReg,
     .code = "UL;"
             "CMPI(a,16);"
             "MSR(ZSCO,ZSCO);"},
    {.op = kTestOp_CMP,
     .op_name = "CMP",
     .arg1 = ArgType::kWordReg,
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "CMP(a,b);"
             "MSR(ZSCO,ZSCO);"},
    {.op = kTestOp_MSKI,
     .op_name = "MSKI",
     .arg1 = ArgType::kWordReg,
     .code = "UL;"
             "MSKI(a,12);"
             "MSR(ZSCO,ZSCO);"},
    {.op = kTestOp_MSKI2,
     .op_name = "MSKI2",
     .arg1 = ArgType::kWordReg,
     .code = "UL;"
             "MSKI(a,-128);"
             "MSR(ZSCO,ZSCO);"},
    {.op = kTestOp_MSK,
     .op_name = "MSK",
     .arg1 = ArgType::kWordReg,
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "MSK(a,b);"
             "MSR(ZSCO,ZSCO);"},
    {.op = kTestOp_NOT,
     .op_name = "NOT",
     .arg1 = ArgType::kWordReg,
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "NOT(a,b);"
             "MSR(ZSCO,ZSCO);"},
    {.op = kTestOp_AND,
     .op_name = "AND",
     .arg1 = ArgType::kWordReg,
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "AND(a,b);"
             "MSR(ZSCO,ZSCO);"},
    {.op = kTestOp_OR,
     .op_name = "OR",
     .arg1 = ArgType::kWordReg,
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "OR(a,b);"
             "MSR(ZSCO,ZSCO);"},
    {.op = kTestOp_XOR,
     .op_name = "XOR",
     .arg1 = ArgType::kWordReg,
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "XOR(a,b);"
             "MSR(ZSCO,ZSCO);"},
    {.op = kTestOp_SL,
     .op_name = "SL",
     .arg1 = ArgType::kWordReg,
     .code = "UL;"
             "SL(a);"
             "MSR(ZSCO,ZSCO);"},
    {.op = kTestOp_SR,
     .op_name = "SR",
     .arg1 = ArgType::kWordReg,
     .code = "UL;"
             "SR(a);"
             "MSR(ZSCO,ZSCO);"},
    {.op = kTestOp_SRA,
     .op_name = "SRA",
     .arg1 = ArgType::kWordReg,
     .code = "UL;"
             "SRA(a);"
             "MSR(ZSCO,ZSCO);"},
    {.op = kTestOp_RL,
     .op_name = "RL",
     .arg1 = ArgType::kWordReg,
     .code = "UL;"
             "MSS(ZSCO);"
             "MSR(_,ZSCO);"
             "RL(a);"
             "MSR(ZSCO,ZSCO);"},
    {.op = kTestOp_RR,
     .op_name = "RR",
     .arg1 = ArgType::kWordReg,
     .code = "UL;"
             "MSS(ZSCO);"
             "MSR(_,ZSCO);"
             "RR(a);"
             "MSR(ZSCO,ZSCO);"},
    {.op = kTestOp_RLC,
     .op_name = "RLC",
     .arg1 = ArgType::kWordReg,
     .arg2 = {ArgType::kImmediate, 3},
     .code = "UL;"
             "RLC(a);"
             "MSR(ZSCO,ZSCO);"},
    {.op = kTestOp_RRC,
     .op_name = "RRC",
     .arg1 = ArgType::kWordReg,
     .arg2 = {ArgType::kImmediate, 3},
     .code = "UL;"
             "RRC(a);"
             "MSR(ZSCO,ZSCO);"},
    {.op = kTestOp_MATHI,
     .op_name = "MATHI",
     .code = "UL;"
             "ADDI(C0,1);"
             "ADD(C0,C1);"
             "ADC(C0,C1);"
             "SUB(C0,C1);"
             "SBC(C0,C1);"
             "NEG(C0,C1);"
             "CMP(C0,C1);"
             "NOT(C0,C1);"
             "AND(C0,C1);"
             "OR(C0,C1);"
             "XOR(C0,C1);"
             "SL(C0);"
             "SR(C0);"
             "SRA(C0);"
             "RL(C0);"
             "RR(C0);"
             "RLC(C0);"
             "RRC(C0);"},
    {.op = kTestOp_JC,
     .op_name = "JC",
     .arg1 = {ArgType::kImmediate, 7},
     .code = "UL;"
             "JC(Z,@Z);"
             "@1:JC(NZ,@NZ);"
             "@2:JC(S,@S);"
             "@3:JC(NS,@NS);"
             "@4:JC(C,@C);"
             "@5:JC(NC,@NC);"
             "@6:JC(O,@O);"
             "@7:JC(NO,@NO);"
             "END;"
             "@Z:MOV(R0,C0);JP(@1);"
             "@NZ:MOV(R1,C0);JP(@2);"
             "@S:MOV(R2,C0);JP(@3);"
             "@NS:MOV(R3,C0);JP(@4);"
             "@C:MOV(R4,C0);JP(@5);"
             "@NC:MOV(R5,C0);JP(@6);"
             "@O:MOV(R6,C0);JP(@7);"
             "@NO:MOV(R7,C0);"},
    {.op = kTestOp_JCR,
     .op_name = "JCR",
     .arg1 = {ArgType::kImmediate, 3},
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "JC(a,@TRUE);"
             "MOVI(b,1);"
             "END;"
             "@TRUE:MOVI(b,2);"},
    {.op = kTestOp_JD,
     .op_name = "JD",
     .arg1 = {ArgType::kImmediate, 8},
     .code = "UL;"
             "MOVI(R7,0);"
             "@LOOP:ADDI(R7,1);"
             "JD(C0,@LOOP);"},
    {.op = kTestOp_JMP,
     .op_name = "JMP",
     .code = "LD(C0);"
             "UL;"
             "ADD(IP,C0);"},
    {.op = kTestOp_INT,
     .op_name = "INT",
     .arg1 = {ArgType::kImmediate, 5},
     .code = "UL;"
             "INT(C0);"},
    {.op = kTestOp_ILD,
     .op_name = "ILD",
     .arg1 = ArgType::kWordReg,
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "ILD(a,b);"},
    {.op = kTestOp_IST,
     .op_name = "IST",
     .arg1 = ArgType::kWordReg,
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "IST(a,b);"},
    {.op = kTestOp_IRET,
     .op_name = "IRET",
     .code = "UL;"
             "IRT;"},
    {.op = kTestOp_PLD,
     .op_name = "PLD",
     .arg1 = {ArgType::kImmediate, 3},
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "PLK(R7);"
             "MOVI(C1,1);AND(C1,C0);JC(NZ,@TXX);"
             "MOVI(C1,2);AND(C1,C0);JC(NZ,@_SX);"
             "MOVI(C1,4);AND(C1,C0);JC(NZ,@__A);"
             "@___:PLD(___,b);JP(@END);"  // ___
             "@TXX:"                      // TXX
             "MOVI(C1,2);AND(C1,C0);JC(NZ,@TSX);"
             "MOVI(C1,4);AND(C1,C0);JC(NZ,@T_A);"
             "@T__:PLD(T__,b);JP(@END);"  // T__
             "@TSX:"                      // TSX
             "MOVI(C1,4);AND(C1,C0);JC(NZ,@TSA);"
             "@TS_:PLD(TS_,b);JP(@END);"  // TS_
             "@T_A:PLD(T_A,b);JP(@END);"  // T_A
             "@_SX:"                      // _SX
             "MOVI(C1,4);AND(C1,C0);JC(NZ,@_SA);"
             "@_S_:PLD(_S_,b);JP(@END);"  // _S_
             "@_SA:PLD(_SA,b);JP(@END);"  // _SA
             "@__A:PLD(__A,b);JP(@END);"  // __A
             "@TSA:PLD(TSA,b);"           // TSA
             "@END:MSR(S,S);PUL;"},
    {.op = kTestOp_PST,
     .op_name = "PST",
     .arg1 = {ArgType::kImmediate, 3},
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "PLK(R7);"
             "MOVI(C1,1);AND(C1,C0);JC(NZ,@TXX);"
             "MOVI(C1,2);AND(C1,C0);JC(NZ,@_SX);"
             "MOVI(C1,4);AND(C1,C0);JC(NZ,@__A);"
             "@___:PST(___,b);JP(@END);"  // ___
             "@TXX:"                      // TXX
             "MOVI(C1,2);AND(C1,C0);JC(NZ,@TSX);"
             "MOVI(C1,4);AND(C1,C0);JC(NZ,@T_A);"
             "@T__:PST(T__,b);JP(@END);"  // T__
             "@TSX:"                      // TSX
             "MOVI(C1,4);AND(C1,C0);JC(NZ,@TSA);"
             "@TS_:PST(TS_,b);JP(@END);"  // TS_
             "@T_A:PST(T_A,b);JP(@END);"  // T_A
             "@_SX:"                      // _SX
             "MOVI(C1,4);AND(C1,C0);JC(NZ,@_SA);"
             "@_S_:PST(_S_,b);JP(@END);"  // _S_
             "@_SA:PST(_SA,b);JP(@END);"  // _SA
             "@__A:PST(__A,b);JP(@END);"  // __A
             "@TSA:PST(TSA,b);"           // TSA
             "@END:MSR(S,S);PUL;"},
    {.op = kTestOp_PLDS,
     .op_name = "PLDS",
     .arg1 = {ArgType::kImmediate, 5},
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "MOV(C1,C1);"  // Forces an early return in CpuCore from PLK
             "PLK(C0);"
             "PLD(SA,b);"
             "MSR(IZSCO,IZSCO);"
             "PUL;"},
    {.op = kTestOp_PSTS,
     .op_name = "PSTS",
     .arg1 = {ArgType::kImmediate, 5},
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "MOV(C1,C1);"  // Forces an early return in CpuCore from PLK
             "PLK(C0);"
             "PST(SA,b);"
             "MSR(IZSCO,IZSCO);"
             "PUL;"},
    {.op = kTestOp_CBK,
     .op_name = "CBK",
     .arg1 = {ArgType::kImmediate, 2},
     .arg2 = {ArgType::kImmediate, 6},
     .code = "UL;"
             "CLK(R6);"
             "MOVI(R7,0);CMP(C0,R7);JC(Z,@code);"
             "MOVI(R7,1);CMP(C0,R7);JC(Z,@stack);"
             "MOVI(R7,2);CMP(C0,R7);JC(Z,@data);"
             "@extra:CBK(EXTRA,C1);JP(@end);"
             "@code:CBK(CODE,C1);JP(@end);"
             "@stack:CBK(STACK,C1);JP(@end);"
             "@data:CBK(DATA,C1);"
             "@end:CUL;"},
    {.op = kTestOp_CBKS,
     .op_name = "CBKS",
     .arg1 = {ArgType::kImmediate, 4},
     .code = "UL;"
             "CLK(C1);"
             "@code:CBK(CODE,C0);"
             "CUL;"},
    {.op = kTestOp_CLD,
     .op_name = "CLD",
     .arg1 = ArgType::kWordReg,
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "CLK(R6);"
             "CLD(a,b);"
             "CUL;"},
    {.op = kTestOp_CST,
     .op_name = "CST",
     .arg1 = ArgType::kWordReg,
     .arg2 = ArgType::kWordReg,
     .code = "UL;"
             "CLK(R6);"
             "CST(a,b);"
             "CUL;"},
    {.op = kTestOp_CSTST,
     .op_name = "CSTST",
     .arg1 = ArgType::kWordReg,
     .code = "UL;"
             "CLK(R6);"
             "CST(ST,a);"
             "CUL;"},
    {.op = kTestOp_CRUN,
     .op_name = "CRUN",
     .code = "UL;"
             "CLK(R6);"
             "CRUN;"
             "CUL;"},
    {.op = kTestOp_CRUNS,
     .op_name = "CRUNS",
     .code = "UL;"
             "CRUN;"},
    {.op = kTestOp_CINT,
     .op_name = "CINT",
     .arg1 = ArgType::kWordReg,
     .arg2 = ArgType::kWordReg,
     .code = "LD(C0);"
             "LD(C1);"
             "UL;"
             "CLK(C0);"
             "IST(C1,a);"
             "ILD(C1,b);"
             "INT(C1);"
             "CUL;"},
    {.op = kTestOp_CSELF,
     .op_name = "CSELF",
     .code = "UL;"
             "MOVI(C0,1);"
             "CBK(DATA,C0);"
             "CLD(R0,R4);"
             "CST(R1,R5);"
             "CLK(C0);"
             "CBK(STACK,C0);"
             "CLD(R1,R0);"
             "CST(R1,R2);"
             "CUL;"
             "MOVI(C0,2);"
             "CBK(EXTRA,C0);"
             "CLD(R2,R6);"
             "CST(R3,R7);"},
    {.op = kTestOp_ROREG,
     .op_name = "ROREG",
     .arg1 = ArgType::kWordReg,
     .code = "UL;"
             "MOV(ST,a);"
             "MOV(MB,a);"},
    {.op = kTestOp_JMPUL,
     .op_name = "JMPUL",
     .code = "LD(C0);"
             "ADD(IP,C0);"
             "UL;"},
};

std::shared_ptr<const InstructionSet> GetMicroTestInstructionSet() {
  static std::shared_ptr<const InstructionSet> instruction_set =
      CompileInstructionSet({kMicroTestInstructions});
  return instruction_set;
}

class CpuCoreTest : public BaseCoreTest {
 protected:
  CpuCoreTest()
      : BaseCoreTest({kMicroTestInstructions}, GetMicroTestInstructionSet()) {}
};

TEST(CpuCoreBankTest, BankNames) {
  for (int bank :
       {CpuCore::CODE, CpuCore::STACK, CpuCore::DATA, CpuCore::EXTRA}) {
    EXPECT_EQ(CpuCore::GetBankFromName(CpuCore::GetBankName(bank)), bank);
  }
  EXPECT_EQ(CpuCore::GetBankName(CpuCore::STACK), "STACK");
  EXPECT_EQ(CpuCore::GetBankName(-1), "invalid");
  EXPECT_EQ(CpuCore::GetBankName(4), "invalid");
  EXPECT_EQ(CpuCore::GetBankFromName("stack"), -1);
  EXPECT_EQ(CpuCore::GetBankFromName(""), -1);
}

TEST_F(CpuCoreTest, CpuCoreInitialState) {
  CpuCore core(CpuCoreConfig{GetMicroTestInstructionSet()}, 0);

  EXPECT_EQ(core.GetState(), CpuCore::State::kIdle);

  CoreState state(core);
  for (int i = 0; i < CpuCore::kRegisterCount; ++i) {
    EXPECT_EQ(state.r[i], 0) << "r[" << i << "]";
  }
  EXPECT_EQ(state.code.GetBank(), nullptr);
  EXPECT_EQ(state.stack.GetBank(), nullptr);
  EXPECT_EQ(state.data.GetBank(), nullptr);
  EXPECT_EQ(state.extra.GetBank(), nullptr);
}

TEST_F(CpuCoreTest, BanksSetAfterAttachProcessor) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  EXPECT_EQ(state.code.GetBank(), GetMemory(0).GetBank());
  EXPECT_EQ(state.stack.GetBank(), GetMemory(0).GetBank());
  EXPECT_EQ(state.data.GetBank(), GetMemory(0).GetBank());
  EXPECT_EQ(state.extra.GetBank(), GetMemory(0).GetBank());
}

TEST_F(CpuCoreTest, ResetStartsCoreRunning) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kIdle);
  state.ResetCore();
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kStartInstruction);

  state.Update();
  for (int i = 0; i < CpuCore::kRegisterCount; ++i) {
    EXPECT_EQ(state.r[i], 0) << "r[" << i << "]";
  }
}

TEST_F(CpuCoreTest, ResetWithSetRegisters) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.SetRegisters(
      {{CpuCore::IP, 100}, {CpuCore::FP, 200}, {CpuCore::SP, 300}});
  CpuCore::Banks banks = {.code = 1, .stack = 2, .data = 3, .extra = 4};
  state.ResetCore(CpuCore::ResetParams{.mask = CpuCore::ResetParams::ALL,
                                       .mb = banks.ToWord(),
                                       .bc = 5,
                                       .bs = 6,
                                       .bd = 7,
                                       .be = 8});
  state.Update();
  EXPECT_EQ(state.mb, banks.ToWord());
  EXPECT_EQ(state.bc, 5);
  EXPECT_EQ(state.ip, 0);
  EXPECT_EQ(state.bs, 6);
  EXPECT_EQ(state.fp, 0);
  EXPECT_EQ(state.sp, 0);
  EXPECT_EQ(state.bd, 7);
  EXPECT_EQ(state.be, 8);
  EXPECT_EQ(state.code.GetBank(), GetMemory(1).GetBank());
  EXPECT_EQ(state.stack.GetBank(), GetMemory(2).GetBank());
  EXPECT_EQ(state.data.GetBank(), GetMemory(3).GetBank());
  EXPECT_EQ(state.extra.GetBank(), GetMemory(4).GetBank());

  state.SetRegisters(
      {{CpuCore::IP, 100}, {CpuCore::FP, 200}, {CpuCore::SP, 300}});

  // Change only the code bank and reset again.
  state.ResetCore(CpuCore::ResetParams{
      .mask = CpuCore::ResetParams::MC,
      .mb = CpuCore::Banks::Default().SetCode(15).ToWord()});
  state.Update();
  EXPECT_EQ(state.mb, banks.SetCode(15).ToWord());
  EXPECT_EQ(state.bc, 5);
  EXPECT_EQ(state.ip, 100);
  EXPECT_EQ(state.bs, 6);
  EXPECT_EQ(state.fp, 200);
  EXPECT_EQ(state.sp, 300);
  EXPECT_EQ(state.bd, 7);
  EXPECT_EQ(state.be, 8);
  EXPECT_EQ(state.code.GetBank(), GetMemory(15).GetBank());
  EXPECT_EQ(state.stack.GetBank(), GetMemory(2).GetBank());
  EXPECT_EQ(state.data.GetBank(), GetMemory(3).GetBank());
  EXPECT_EQ(state.extra.GetBank(), GetMemory(4).GetBank());

  state.SetRegisters(
      {{CpuCore::IP, 100}, {CpuCore::FP, 200}, {CpuCore::SP, 300}});

  // Change only the stack bank and reset again.
  state.ResetCore(CpuCore::ResetParams{
      .mask = CpuCore::ResetParams::MS,
      .mb = CpuCore::Banks::Default().SetStack(14).ToWord()});
  state.Update();
  EXPECT_EQ(state.mb, banks.SetStack(14).ToWord());
  EXPECT_EQ(state.bc, 5);
  EXPECT_EQ(state.ip, 100);
  EXPECT_EQ(state.bs, 6);
  EXPECT_EQ(state.fp, 200);
  EXPECT_EQ(state.sp, 300);
  EXPECT_EQ(state.bd, 7);
  EXPECT_EQ(state.be, 8);
  EXPECT_EQ(state.code.GetBank(), GetMemory(15).GetBank());
  EXPECT_EQ(state.stack.GetBank(), GetMemory(14).GetBank());
  EXPECT_EQ(state.data.GetBank(), GetMemory(3).GetBank());
  EXPECT_EQ(state.extra.GetBank(), GetMemory(4).GetBank());

  state.SetRegisters(
      {{CpuCore::IP, 100}, {CpuCore::FP, 200}, {CpuCore::SP, 300}});

  // Change only the data bank and reset again.
  state.ResetCore(CpuCore::ResetParams{
      .mask = CpuCore::ResetParams::MD,
      .mb = CpuCore::Banks::Default().SetData(13).ToWord()});
  state.Update();
  EXPECT_EQ(state.mb, banks.SetData(13).ToWord());
  EXPECT_EQ(state.bc, 5);
  EXPECT_EQ(state.ip, 100);
  EXPECT_EQ(state.bs, 6);
  EXPECT_EQ(state.fp, 200);
  EXPECT_EQ(state.sp, 300);
  EXPECT_EQ(state.bd, 7);
  EXPECT_EQ(state.be, 8);
  EXPECT_EQ(state.code.GetBank(), GetMemory(15).GetBank());
  EXPECT_EQ(state.stack.GetBank(), GetMemory(14).GetBank());
  EXPECT_EQ(state.data.GetBank(), GetMemory(13).GetBank());
  EXPECT_EQ(state.extra.GetBank(), GetMemory(4).GetBank());

  state.SetRegisters(
      {{CpuCore::IP, 100}, {CpuCore::FP, 200}, {CpuCore::SP, 300}});

  // Change only the extra bank and reset again.
  state.ResetCore(CpuCore::ResetParams{
      .mask = CpuCore::ResetParams::ME,
      .mb = CpuCore::Banks::Default().SetExtra(12).ToWord()});
  state.Update();
  EXPECT_EQ(state.mb, banks.SetExtra(12).ToWord());
  EXPECT_EQ(state.bc, 5);
  EXPECT_EQ(state.ip, 100);
  EXPECT_EQ(state.bs, 6);
  EXPECT_EQ(state.fp, 200);
  EXPECT_EQ(state.sp, 300);
  EXPECT_EQ(state.bd, 7);
  EXPECT_EQ(state.be, 8);
  EXPECT_EQ(state.code.GetBank(), GetMemory(15).GetBank());
  EXPECT_EQ(state.stack.GetBank(), GetMemory(14).GetBank());
  EXPECT_EQ(state.data.GetBank(), GetMemory(13).GetBank());
  EXPECT_EQ(state.extra.GetBank(), GetMemory(12).GetBank());

  state.SetRegisters(
      {{CpuCore::IP, 100}, {CpuCore::FP, 200}, {CpuCore::SP, 300}});

  // Change only the base code offset and reset again.
  state.ResetCore(
      CpuCore::ResetParams{.mask = CpuCore::ResetParams::RBC, .bc = 10});
  state.Update();
  EXPECT_EQ(state.mb, banks.ToWord());
  EXPECT_EQ(state.bc, 10);
  EXPECT_EQ(state.ip, 0);
  EXPECT_EQ(state.bs, 6);
  EXPECT_EQ(state.fp, 200);
  EXPECT_EQ(state.sp, 300);
  EXPECT_EQ(state.bd, 7);
  EXPECT_EQ(state.be, 8);
  EXPECT_EQ(state.code.GetBank(), GetMemory(15).GetBank());
  EXPECT_EQ(state.stack.GetBank(), GetMemory(14).GetBank());
  EXPECT_EQ(state.data.GetBank(), GetMemory(13).GetBank());
  EXPECT_EQ(state.extra.GetBank(), GetMemory(12).GetBank());

  state.SetRegisters(
      {{CpuCore::IP, 100}, {CpuCore::FP, 200}, {CpuCore::SP, 300}});

  // Change only the stack pointer and reset again.
  state.ResetCore(
      CpuCore::ResetParams{.mask = CpuCore::ResetParams::RBS, .bs = 9});
  state.Update();
  EXPECT_EQ(state.mb, banks.ToWord());
  EXPECT_EQ(state.bc, 10);
  EXPECT_EQ(state.ip, 100);
  EXPECT_EQ(state.bs, 9);
  EXPECT_EQ(state.fp, 0);
  EXPECT_EQ(state.sp, 0);
  EXPECT_EQ(state.bd, 7);
  EXPECT_EQ(state.be, 8);
  EXPECT_EQ(state.code.GetBank(), GetMemory(15).GetBank());
  EXPECT_EQ(state.stack.GetBank(), GetMemory(14).GetBank());
  EXPECT_EQ(state.data.GetBank(), GetMemory(13).GetBank());
  EXPECT_EQ(state.extra.GetBank(), GetMemory(12).GetBank());

  state.SetRegisters(
      {{CpuCore::IP, 100}, {CpuCore::FP, 200}, {CpuCore::SP, 300}});

  // Change only the data pointer and reset again.
  state.ResetCore(
      CpuCore::ResetParams{.mask = CpuCore::ResetParams::RBD, .bd = 8});
  state.Update();
  EXPECT_EQ(state.mb, banks.ToWord());
  EXPECT_EQ(state.bc, 10);
  EXPECT_EQ(state.ip, 100);
  EXPECT_EQ(state.bs, 9);
  EXPECT_EQ(state.fp, 200);
  EXPECT_EQ(state.sp, 300);
  EXPECT_EQ(state.bd, 8);
  EXPECT_EQ(state.be, 8);
  EXPECT_EQ(state.code.GetBank(), GetMemory(15).GetBank());
  EXPECT_EQ(state.stack.GetBank(), GetMemory(14).GetBank());
  EXPECT_EQ(state.data.GetBank(), GetMemory(13).GetBank());
  EXPECT_EQ(state.extra.GetBank(), GetMemory(12).GetBank());

  // Change only the extra pointer and reset again.
  state.ResetCore(
      CpuCore::ResetParams{.mask = CpuCore::ResetParams::RBE, .be = 7});
  state.Update();
  EXPECT_EQ(state.mb, banks.ToWord());
  EXPECT_EQ(state.bc, 10);
  EXPECT_EQ(state.ip, 100);
  EXPECT_EQ(state.bs, 9);
  EXPECT_EQ(state.fp, 200);
  EXPECT_EQ(state.sp, 300);
  EXPECT_EQ(state.bd, 8);
  EXPECT_EQ(state.be, 7);
  EXPECT_EQ(state.code.GetBank(), GetMemory(15).GetBank());
  EXPECT_EQ(state.stack.GetBank(), GetMemory(14).GetBank());
  EXPECT_EQ(state.data.GetBank(), GetMemory(13).GetBank());
  EXPECT_EQ(state.extra.GetBank(), GetMemory(12).GetBank());
}

TEST_F(CpuCoreTest, ResetOfCodeClearsInterruptState) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();
  state.SetRegisters({{CpuCore::R0, 0},
                      {CpuCore::R1, 100},
                      {CpuCore::R2, CpuCore::kInterruptCount - 1},
                      {CpuCore::R3, 200}});
  state.code.AddValue(Encode(kTestOp_IST, CpuCore::R0, CpuCore::R1));
  state.code.AddValue(Encode(kTestOp_IST, CpuCore::R2, CpuCore::R3));
  state.code.AddValue(Encode(kTestOp_HALT));
  ExecuteUntilHalt();
  ASSERT_EQ(state.core.GetInterruptAddress(0), 100);
  ASSERT_EQ(state.core.GetInterruptAddress(CpuCore::kInterruptCount - 1), 200);

  // The core doesn't run again, so its interrupt stays pending.
  const uint16_t st = CpuCore::Z | CpuCore::C | CpuCore::I;
  state.SetRegisters({{CpuCore::ST, st}});
  state.core.RaiseInterrupt(3);

  // Resetting other registers keeps the interrupt state.
  state.ResetCore(
      {.mask = CpuCore::ResetParams::MS | CpuCore::ResetParams::RBS});
  state.Update();
  EXPECT_EQ(state.st, st);
  EXPECT_EQ(state.core.GetInterruptAddress(0), 100);
  EXPECT_EQ(state.core.GetInterruptAddress(CpuCore::kInterruptCount - 1), 200);

  // Resetting BC clears the handlers and status flags, but keeps the pending
  // interrupt.
  state.ResetCore({.mask = CpuCore::ResetParams::RBC});
  state.Update();
  EXPECT_EQ(state.st, 0);
  for (int i = 0; i < CpuCore::kInterruptCount; ++i) {
    EXPECT_EQ(state.core.GetInterruptAddress(i), 0) << "Interrupt " << i;
  }
  EXPECT_EQ(state.core.GetInterrupts(), 1 << 3);
}

TEST_F(CpuCoreTest, RunsAfterReset) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  MemoryBank& memory_bank = *GetMemory(0).GetBank();
  state.ResetCore();

  // This runs the CPU to start executing the first instruction (NOP) until it
  // hits its first synchronization point which is UL.
  Execute(1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kRunInstruction);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles);
  EXPECT_TRUE(memory_bank.IsLocked());
  EXPECT_EQ(state.ip, 1);

  // The processor has only advanced one cycle
  EXPECT_EQ(GetCycles(), 1);

  // Executing one cycle at a time, will not hit the processor (no cycles
  // increase) until the processor reaches the CpuCore's cycles.
  while (state.core.GetCycles() > GetCycles()) {
    Execute(1);
    EXPECT_EQ(state.core.GetState(), CpuCore::State::kRunInstruction)
        << "Cycles: " << GetCycles();
    EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles)
        << "Cycles: " << GetCycles();
    EXPECT_TRUE(memory_bank.IsLocked()) << "Cycles: " << GetCycles();
  }

  // Executing one more cycle will trigger the next instruction (another NOP).
  // This will result in a back to back unlock and lock, which succeed trivially
  // as there is only one core.
  Execute(1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kRunInstruction);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 2);
  EXPECT_TRUE(memory_bank.IsLocked());
  EXPECT_EQ(state.ip, 2);
}

TEST_F(CpuCoreTest, InstructionAddressIsWhereItWasFetched) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore({.bc = 0x100});

  // Before its first instruction, it is the one the core fetches next.
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kStartInstruction);
  EXPECT_EQ(state.core.GetInstructionBank(), 0);
  EXPECT_EQ(state.core.GetInstructionAddress(), 0x100);

  // The first NOP is partway through, with IP already past it.
  Execute(1);
  ASSERT_EQ(state.core.GetState(), CpuCore::State::kRunInstruction);
  EXPECT_EQ(state.core.GetInstructionBank(), 0);
  EXPECT_EQ(state.core.GetInstructionAddress(), 0x100);
  EXPECT_EQ(state.ip, 1);

  while (state.core.GetCycles() > GetCycles()) {
    Execute(1);
  }
  Execute(1);
  ASSERT_EQ(state.core.GetState(), CpuCore::State::kRunInstruction);
  EXPECT_EQ(state.core.GetInstructionAddress(), 0x101);
  EXPECT_EQ(state.ip, 2);
}

TEST_F(CpuCoreTest, InstructionAddressIsKeptThroughAJump) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();
  state.code.AddValue(Encode(kTestOp_JMPUL)).AddValue(10);

  // The jump's microcode moves IP, then waits to unlock the bank, so the
  // instruction is partway through with IP at its target.
  while (state.ip != 12) {
    ASSERT_LT(GetCycles(), 100);
    Execute(1);
  }
  ASSERT_EQ(state.core.GetState(), CpuCore::State::kRunInstruction);
  EXPECT_EQ(state.core.GetInstructionAddress(), 0);

  // The next instruction is the jump's target.
  while (state.core.GetInstructionAddress() == 0) {
    ASSERT_LT(GetCycles(), 100);
    Execute(1);
  }
  EXPECT_EQ(state.core.GetInstructionAddress(), 12);
}

TEST_F(CpuCoreTest, CoreLockPreventsExecution) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  MemoryBank& memory_bank = *GetMemory().GetBank();
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kIdle);

  auto lock = state.core.RequestLock();
  EXPECT_TRUE(lock->IsLocked());
  state.core.Reset(*lock, CpuCore::ResetParams{});

  EXPECT_EQ(state.core.GetState(), CpuCore::State::kStartInstruction);

  Execute(1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kStartInstruction);
  EXPECT_EQ(state.core.GetCycles(), 1);
  EXPECT_FALSE(memory_bank.IsLocked());

  lock.reset();

  Execute(1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kRunInstruction);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles + 1);
  EXPECT_TRUE(memory_bank.IsLocked());
}

TEST_F(CpuCoreTest, CoreLockDeferredUntilEndOfInstruction) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  MemoryBank& memory_bank = *GetMemory().GetBank();
  state.ResetCore();

  Execute(1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kRunInstruction);

  // We are now running an instruction, so the core cannot be locked until it
  // completes.
  auto lock = state.core.RequestLock();
  EXPECT_FALSE(lock->IsLocked());

  // Run enough cycles to start the next instruction.
  Execute(kCpuCoreFetchAndDecodeCycles);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kStartInstruction);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles + 1);
  EXPECT_EQ(state.ip, 1);
  EXPECT_TRUE(lock->IsLocked());
}

TEST_F(CpuCoreTest, MemoryLockBlocksFetch) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  MemoryBank& memory_bank = *GetMemory().GetBank();
  state.ResetCore();

  // Lock the memory bank, which will prevent the core from fetching the next
  // instruction.
  auto memory_lock = memory_bank.RequestLock();
  EXPECT_TRUE(memory_lock->IsLocked());

  Execute(1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kFetchInstruction);
  EXPECT_EQ(state.core.GetCycles(), 1);

  // Unlock the memory bank, which will allow the core to run
  memory_lock.reset();
  Execute(1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kRunInstruction);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles + 1);
  EXPECT_TRUE(memory_bank.IsLocked());
}

TEST_F(CpuCoreTest, MultiCoreRoundRobinsExecution) {
  ASSERT_TRUE(Init({.num_cores = 3}));
  MemoryBank& memory_bank = *GetMemory().GetBank();
  CoreState& state0 = GetState(0);
  state0.ResetCore();
  state0.SetRegisters({{CpuCore::IP, 10}});
  CoreState& state1 = GetState(1);
  state1.ResetCore();
  state1.SetRegisters({{CpuCore::IP, 20}});
  CoreState& state2 = GetState(2);
  state2.ResetCore();
  state2.SetRegisters({{CpuCore::IP, 30}});

  // Run the processor for one fetch and decode cycle. This will result in the
  // first core locking memory and decoding the first NOP. The other cores
  // should be blocked waiting on the first core to release its lock on the CODE
  // memory bank.
  Execute(kCpuCoreFetchAndDecodeCycles);
  EXPECT_EQ(state0.ip, 11);
  EXPECT_EQ(state0.core.GetCycles(), kCpuCoreFetchAndDecodeCycles);
  EXPECT_EQ(state0.core.GetState(), CpuCore::State::kRunInstruction);
  EXPECT_EQ(state1.ip, 20);
  EXPECT_EQ(state1.core.GetCycles(), kCpuCoreFetchAndDecodeCycles);
  EXPECT_EQ(state1.core.GetState(), CpuCore::State::kFetchInstruction);
  EXPECT_EQ(state2.ip, 30);
  EXPECT_EQ(state2.core.GetCycles(), kCpuCoreFetchAndDecodeCycles);
  EXPECT_EQ(state2.core.GetState(), CpuCore::State::kFetchInstruction);

  // Run the processor for one more cycle. This will allow the first core to
  // finish executing the NOP, and the second core to lock memory and decode the
  // first NOP. This blocks the first core from fetching the next instruction.
  Execute(1);
  EXPECT_EQ(state0.ip, 11);
  EXPECT_EQ(state0.core.GetCycles(), kCpuCoreFetchAndDecodeCycles + 1);
  EXPECT_EQ(state0.core.GetState(), CpuCore::State::kFetchInstruction);
  EXPECT_EQ(state1.ip, 21);
  EXPECT_EQ(state1.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 2);
  EXPECT_EQ(state1.core.GetState(), CpuCore::State::kRunInstruction);
  EXPECT_EQ(state2.ip, 30);
  EXPECT_EQ(state2.core.GetCycles(), kCpuCoreFetchAndDecodeCycles + 1);
  EXPECT_EQ(state2.core.GetState(), CpuCore::State::kFetchInstruction);

  // Run the processor for a fetch and decode cycle. This will allow the second
  // core to finish executing the NOP, and the third core to lock memory and
  // decode the first NOP. This blocks the second core from fetching the next
  // instruction.
  Execute(kCpuCoreFetchAndDecodeCycles);
  EXPECT_EQ(state0.ip, 11);
  EXPECT_EQ(state0.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 2 + 1);
  EXPECT_EQ(state0.core.GetState(), CpuCore::State::kFetchInstruction);
  EXPECT_EQ(state1.ip, 21);
  EXPECT_EQ(state1.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 2 + 1);
  EXPECT_EQ(state1.core.GetState(), CpuCore::State::kFetchInstruction);
  EXPECT_EQ(state2.ip, 31);
  EXPECT_EQ(state2.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 3);
  EXPECT_EQ(state2.core.GetState(), CpuCore::State::kRunInstruction);

  // One more round will cycle back to the first core. However, as the first
  // core executed first, it needs to wait another cycle to gain the lock.
  Execute(kCpuCoreFetchAndDecodeCycles);
  EXPECT_EQ(state0.ip, 11);
  EXPECT_EQ(state0.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 3 + 1);
  EXPECT_EQ(state0.core.GetState(), CpuCore::State::kFetchInstruction);
  EXPECT_EQ(state1.ip, 21);
  EXPECT_EQ(state1.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 3 + 1);
  EXPECT_EQ(state1.core.GetState(), CpuCore::State::kFetchInstruction);
  EXPECT_EQ(state2.ip, 31);
  EXPECT_EQ(state2.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 3 + 1);
  EXPECT_EQ(state2.core.GetState(), CpuCore::State::kFetchInstruction);

  // One more cycle gives the first core the lock, and it can execute the next
  // instruction.
  Execute(1);
  EXPECT_EQ(state0.ip, 12);
  EXPECT_EQ(state0.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 4 + 1);
  EXPECT_EQ(state0.core.GetState(), CpuCore::State::kRunInstruction);
  EXPECT_EQ(state1.ip, 21);
  EXPECT_EQ(state1.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 3 + 2);
  EXPECT_EQ(state1.core.GetState(), CpuCore::State::kFetchInstruction);
  EXPECT_EQ(state2.ip, 31);
  EXPECT_EQ(state2.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 3 + 2);
  EXPECT_EQ(state2.core.GetState(), CpuCore::State::kFetchInstruction);

  // Finish fetch and decode for the first core, to catch all cores up to the
  // first core.
  Execute(kCpuCoreFetchAndDecodeCycles - 1);
  EXPECT_EQ(state0.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 4 + 1);
  EXPECT_EQ(state0.core.GetState(), CpuCore::State::kRunInstruction);
  EXPECT_EQ(state1.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 4 + 1);
  EXPECT_EQ(state1.core.GetState(), CpuCore::State::kFetchInstruction);
  EXPECT_EQ(state1.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 4 + 1);
  EXPECT_EQ(state2.core.GetState(), CpuCore::State::kFetchInstruction);

  // Every kCpuCoreFetchAndDecodeCycles * 3 + 1 cycles will result in a full
  // round. Run for 5 more rounds to verify.
  const int start_cycles = kCpuCoreFetchAndDecodeCycles * 4 + 1;
  const int round_cycles = kCpuCoreFetchAndDecodeCycles * 3 + 1;
  Execute(round_cycles * 5);
  EXPECT_EQ(state0.ip, 17);
  EXPECT_EQ(state0.core.GetCycles(), start_cycles + round_cycles * 5);
  EXPECT_EQ(state0.core.GetState(), CpuCore::State::kRunInstruction);
  EXPECT_EQ(state1.ip, 26);
  EXPECT_EQ(state1.core.GetCycles(), start_cycles + round_cycles * 5);
  EXPECT_EQ(state1.core.GetState(), CpuCore::State::kFetchInstruction);
  EXPECT_EQ(state2.ip, 36);
  EXPECT_EQ(state2.core.GetCycles(), start_cycles + round_cycles * 5);
  EXPECT_EQ(state2.core.GetState(), CpuCore::State::kFetchInstruction);
}

TEST_F(CpuCoreTest, LdOpInFetchExtendsCodeSize) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.code.AddValue(Encode(kTestOp_LWORD, CpuCore::R0));
  state.code.AddValue(42);
  state.code.AddValue(Encode(kTestOp_LDWORD, CpuCore::D0));
  state.code.AddValue(0);
  state.code.AddValue(1);
  state.code.AddValue(Encode(kTestOp_HALT));

  // Run the processor for one fetch and decode cycle. Since the LWORD OP does
  // an LD microcode before unlocking the CODE memory bank, it will execute as
  // well.
  Execute(1);
  EXPECT_EQ(state.ip, 2);  // Advances 2 due to LD
  EXPECT_EQ(state.r0, 42);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles + 1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kRunInstruction);

  // Run the processor for one fetch and decode cycle. Since the LWORD OP does
  // an LD microcode before unlocking the CODE memory bank, it will execute as
  // well.
  Execute(kCpuCoreFetchAndDecodeCycles + 1);
  EXPECT_EQ(state.ip, 5);  // Advances 3 due to two LDs
  EXPECT_EQ(state.d0(), 0x10000);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 2 + 3);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kRunInstruction);

  // Complete this instruction and run the HALT instruction.
  Execute(kCpuCoreFetchAndDecodeCycles * 2 + 3);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kIdle);
}

TEST_F(CpuCoreTest, HaltOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  MemoryBank& memory_bank = *GetMemory().GetBank();
  state.ResetCore();

  state.code.AddValue(Encode(kTestOp_HALT));

  Execute(kCpuCoreFetchAndDecodeCycles + 1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kIdle);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles + 1);
  EXPECT_EQ(state.ip, 1);

  // The core should not execute any more instructions. It found it had nothing
  // to do in the cycle it halted in, so it sleeps.
  Execute(100);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kIdle);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles + 1);
  EXPECT_EQ(state.ip, 1);
}

TEST_F(CpuCoreTest, ExecuteUntilHaltReturnsWhetherTheCoreHalted) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();
  state.code.AddValue(Encode(kTestOp_HALT));
  EXPECT_TRUE(ExecuteUntilHalt());
}

TEST_F(CpuCoreTest, ExecuteUntilGivesUpOnARunawayCore) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  // Jumps back to itself, so it never halts, and its IP never passes 1000.
  state.code.AddValue(Encode(kTestOp_JMP)).AddValue(static_cast<uint16_t>(-2));

  bool halted = true;
  EXPECT_NONFATAL_FAILURE(halted = ExecuteUntilHalt(),
                          "without meeting its condition");
  EXPECT_FALSE(halted);
  EXPECT_EQ(GetCycles(), kMaxExecuteUntilCycles);
}

TEST_F(CpuCoreTest, WaitOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  MemoryBank& memory_bank = *GetMemory().GetBank();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, 0},
                      {CpuCore::R1, 1},
                      {CpuCore::R2, kCpuCoreFetchAndDecodeCycles},
                      {CpuCore::R3, kCpuCoreFetchAndDecodeCycles + 1},
                      {CpuCore::R4, kCpuCoreFetchAndDecodeCycles + 2}});
  state.code.AddValue(Encode(kTestOp_WAIT, CpuCore::R0));
  state.code.AddValue(Encode(kTestOp_WAIT, CpuCore::R1));
  state.code.AddValue(Encode(kTestOp_WAIT, CpuCore::R2));
  state.code.AddValue(Encode(kTestOp_WAIT, CpuCore::R3));
  state.code.AddValue(Encode(kTestOp_WAIT, CpuCore::R4));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute through the first three WAITs which shouldn't actually put the CPU
  // into a wait state, as the wait times are too small.
  Execute(kCpuCoreFetchAndDecodeCycles * 4);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kRunInstruction);
  EXPECT_EQ(state.ip, 4);
  EXPECT_EQ(state.r0, 3);  // Ran 3 cycles longer than requested
  EXPECT_EQ(state.r1, 2);  // Ran 2 cycles longer than requested
  EXPECT_EQ(state.r2, 0);  // Ran exactly the requested number of cycles
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 4);

  // The next wait (which is already fetched and decoded) should take exactly
  // one cycle, and then return the CPU to the kStartInstruction state.
  Execute(1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kStartInstruction);
  EXPECT_EQ(state.ip, 4);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 4 + 1);
  EXPECT_EQ(state.r3, 0);

  // The final wait takes two cycles, so we wait 1 extra cycle to get through
  // the fetch+decode and the first cycle of waiting.
  Execute(kCpuCoreFetchAndDecodeCycles + 1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kWaiting);
  EXPECT_EQ(state.ip, 5);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 5 + 2);

  // The final cycle of waiting will return the CPU to the kStartInstruction
  // state.
  Execute(1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kStartInstruction);
  EXPECT_EQ(state.ip, 5);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 5 + 3);
  EXPECT_EQ(state.r4, 0);

  // Execute the HALT instruction.
  Execute(kCpuCoreFetchAndDecodeCycles + 1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kIdle);
  EXPECT_EQ(state.ip, 6);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 6 + 4);
}

TEST_F(CpuCoreTest, AdrLdStOps) {
  ASSERT_TRUE(Init({.num_memory_banks = 4}));
  CpuCore::Banks banks = {.code = 0, .stack = 1, .data = 2, .extra = 3};
  CoreState& state = GetState();
  state.ResetCore({.mb = banks.ToWord()});

  state.code.AddValue(Encode(kTestOp_LCODE, CpuCore::R0, 15));
  state.code.AddValue(Encode(kTestOp_LSTACK, CpuCore::R1, 15));
  state.code.AddValue(Encode(kTestOp_LDATA, CpuCore::R2, 15));
  state.code.AddValue(Encode(kTestOp_LEXTRA, CpuCore::R3, 15));
  state.code.AddValue(Encode(kTestOp_SCODE, 20, CpuCore::R1));
  state.code.AddValue(Encode(kTestOp_SSTACK, 20, CpuCore::R2));
  state.code.AddValue(Encode(kTestOp_SDATA, 20, CpuCore::R3));
  state.code.AddValue(Encode(kTestOp_SEXTRA, 20, CpuCore::R0));
  state.code.AddValue(Encode(kTestOp_PCODE, 25, CpuCore::R1));
  state.code.AddValue(Encode(kTestOp_PSTACK, 25, CpuCore::R2));
  state.code.AddValue(Encode(kTestOp_PDATA, 25, CpuCore::R3));
  state.code.AddValue(Encode(kTestOp_PEXTRA, 25, CpuCore::R0));
  state.code.AddValue(Encode(kTestOp_HALT));

  state.code.SetAddress(15).AddValue(0x1234);
  state.stack.SetAddress(15).AddValue(0x5678);
  state.data.SetAddress(15).AddValue(0x9abc);
  state.extra.SetAddress(15).AddValue(0xdef0);

  // Execute the LCODE instruction.
  Execute(kCpuCoreFetchAndDecodeCycles + 2);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles + 2);
  EXPECT_EQ(state.ip, 1);
  EXPECT_EQ(state.r0, 0x1234);

  // Execute the LSTACK instruction.
  Execute(kCpuCoreFetchAndDecodeCycles + 2);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 2 + 4);
  EXPECT_EQ(state.ip, 2);
  EXPECT_EQ(state.r1, 0x5678);

  // Execute the LDATA instruction.
  Execute(kCpuCoreFetchAndDecodeCycles + 2);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 3 + 6);
  EXPECT_EQ(state.ip, 3);
  EXPECT_EQ(state.r2, 0x9abc);

  // Execute the LEXTRA instruction.
  Execute(kCpuCoreFetchAndDecodeCycles + 2);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 4 + 8);
  EXPECT_EQ(state.ip, 4);
  EXPECT_EQ(state.r3, 0xdef0);

  // Execute the SCODE instruction.
  Execute(kCpuCoreFetchAndDecodeCycles + 2);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 5 + 10);
  EXPECT_EQ(state.ip, 5);
  EXPECT_EQ(state.code.SetAddress(20).GetValue(), 0x5678);

  // Execute the SSTACK instruction.
  Execute(kCpuCoreFetchAndDecodeCycles + 2);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 6 + 12);
  EXPECT_EQ(state.ip, 6);
  EXPECT_EQ(state.stack.SetAddress(20).GetValue(), 0x9abc);

  // Execute the SDATA instruction.
  Execute(kCpuCoreFetchAndDecodeCycles + 2);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 7 + 14);
  EXPECT_EQ(state.ip, 7);
  EXPECT_EQ(state.data.SetAddress(20).GetValue(), 0xdef0);

  // Execute the SEXTRA instruction.
  Execute(kCpuCoreFetchAndDecodeCycles + 2);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 8 + 16);
  EXPECT_EQ(state.ip, 8);
  EXPECT_EQ(state.extra.SetAddress(20).GetValue(), 0x1234);

  // Execute the PCODE instruction.
  Execute(kCpuCoreFetchAndDecodeCycles + 2);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 9 + 18);
  EXPECT_EQ(state.ip, 9);
  EXPECT_EQ(state.code.SetAddress(24).GetValue(), 0x5678);

  // Execute the PSTACK instruction.
  Execute(kCpuCoreFetchAndDecodeCycles + 2);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 10 + 20);
  EXPECT_EQ(state.ip, 10);
  EXPECT_EQ(state.stack.SetAddress(24).GetValue(), 0x9abc);

  // Execute the PDATA instruction.
  Execute(kCpuCoreFetchAndDecodeCycles + 2);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 11 + 22);
  EXPECT_EQ(state.ip, 11);
  EXPECT_EQ(state.data.SetAddress(24).GetValue(), 0xdef0);

  // Execute the PEXTRA instruction.
  Execute(kCpuCoreFetchAndDecodeCycles + 2);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 12 + 24);
  EXPECT_EQ(state.ip, 12);
  EXPECT_EQ(state.extra.SetAddress(24).GetValue(), 0x1234);

  // Execute the HALT instruction.
  Execute(kCpuCoreFetchAndDecodeCycles + 1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kIdle);
}

TEST_F(CpuCoreTest, RegisterMemoryStore) {
  ASSERT_TRUE(Init({.num_memory_banks = 4}));
  CoreState& state = GetState();
  CpuCore::Banks banks = {.code = 0, .stack = 1, .data = 2, .extra = 3};
  state.ResetCore({.mb = banks.ToWord()});

  state.SetRegisters({{CpuCore::R0, 1000}});

  state.code.AddValue(Encode(kTestOp_SREG, CpuCore::R0, CpuCore::R0));
  state.code.AddValue(Encode(kTestOp_SREG, CpuCore::R1, CpuCore::R0));
  state.code.AddValue(Encode(kTestOp_SREG, CpuCore::R2, CpuCore::R0));
  state.code.AddValue(Encode(kTestOp_SREG, CpuCore::R3, CpuCore::R0));
  state.code.AddValue(Encode(kTestOp_SREG, CpuCore::R4, CpuCore::R0));
  state.code.AddValue(Encode(kTestOp_SREG, CpuCore::R5, CpuCore::R0));
  state.code.AddValue(Encode(kTestOp_SREG, CpuCore::R6, CpuCore::R0));
  state.code.AddValue(Encode(kTestOp_SREG, CpuCore::R7, CpuCore::R0));
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip = state.code.GetAddress();

  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, end_ip);
  EXPECT_EQ(state.data.SetAddress(1000).GetValue(), 1000);
  EXPECT_EQ(state.data.SetAddress(1001).GetValue(), 1001);
  EXPECT_EQ(state.data.SetAddress(1002).GetValue(), 1002);
  EXPECT_EQ(state.data.SetAddress(1003).GetValue(), 1003);
  EXPECT_EQ(state.extra.SetAddress(1004).GetValue(), 1004);
  EXPECT_EQ(state.extra.SetAddress(1005).GetValue(), 1005);
  EXPECT_EQ(state.stack.SetAddress(1006).GetValue(), 1006);
  EXPECT_EQ(state.stack.SetAddress(1007).GetValue(), 1007);
}

TEST_F(CpuCoreTest, LkWhenLocked) {
  ASSERT_TRUE(Init({.num_memory_banks = 2}));
  CoreState& state = GetState();
  CpuCore::Banks banks = {.code = 0, .data = 1};
  state.ResetCore({.mb = banks.ToWord()});

  state.code.AddValue(Encode(kTestOp_LDATA, CpuCore::R0, 10));
  state.code.AddValue(Encode(kTestOp_HALT));

  state.data.SetAddress(10).AddValue(0x1234);

  // Lock the memory bank, which will prevent the core from fetching the next
  // instruction.
  auto data_lock = state.data.GetBank()->RequestLock();
  EXPECT_TRUE(data_lock->IsLocked());

  Execute(kCpuCoreFetchAndDecodeCycles + 10);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kRunInstruction);
  EXPECT_EQ(state.ip, 1);
  EXPECT_EQ(state.r0, 0);

  // Unlock the memory bank, which will allow the core to run
  data_lock.reset();
  Execute(2);  // ADR, LD, UL
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kRunInstruction);
  EXPECT_EQ(state.ip, 1);
  EXPECT_EQ(state.r0, 0x1234);

  // Execute the HALT instruction.
  Execute(kCpuCoreFetchAndDecodeCycles + 1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kIdle);
}

TEST_F(CpuCoreTest, MovStOp) {
  ASSERT_TRUE(Init({.num_memory_banks = 2}));
  CoreState& state = GetState();
  CpuCore::Banks banks = {.code = 0, .data = 1};
  state.ResetCore({.mb = banks.ToWord()});

  state.SetRegisters({{CpuCore::R0, 42}});

  state.code.AddValue(Encode(kTestOp_MOV_ST, 10, CpuCore::R0));
  state.code.AddValue(Encode(kTestOp_HALT));

  state.data.SetAddress(10).AddValue(0x1234);

  // Execute through the MOV instruction. This should not execute the LK.
  Execute(kCpuCoreFetchAndDecodeCycles + 1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kRunInstruction);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles + 1);
  EXPECT_EQ(state.ip, 1);
  EXPECT_FALSE(state.data.GetBank()->IsLocked());

  // Execute the LK instruction, and everything up to the UL.
  Execute(1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kRunInstruction);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles + 3);
  EXPECT_TRUE(state.data.GetBank()->IsLocked());
  EXPECT_EQ(state.data.SetAddress(10).GetValue(), 42);

  // Process the UL instruction, and fetch the HALT instruction
  Execute(2);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kRunInstruction);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles * 2 + 3);
  EXPECT_FALSE(state.data.GetBank()->IsLocked());

  // Execute the HALT instruction.
  Execute(kCpuCoreFetchAndDecodeCycles + 1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kIdle);
}

TEST_F(CpuCoreTest, MoviOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.code.AddValue(Encode(kTestOp_MOVI, CpuCore::R3));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute the MOVI instruction.
  Execute(kCpuCoreFetchAndDecodeCycles + 1);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles + 1);
  EXPECT_EQ(state.ip, 1);
  EXPECT_EQ(state.r3, 42);

  // Execute the HALT instruction.
  Execute(kCpuCoreFetchAndDecodeCycles + 1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kIdle);
}

TEST_F(CpuCoreTest, MvbiOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R1, 0x1111},
                      {CpuCore::R2, 0x2222},
                      {CpuCore::R3, 0x3333},
                      {CpuCore::R4, 0x4444},
                      {CpuCore::SP, 0xAAAA}});

  state.code.AddValue(Encode(kTestOp_MVBI, CpuCore::R1, CpuCore::R2))
      .AddValue(0);
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_MVBI, CpuCore::R3, CpuCore::R4))
      .AddValue(1);
  state.code.AddValue(Encode(kTestOp_HALT));

  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r1, 0x118E);
  EXPECT_EQ(state.r2, 0x228E);
  EXPECT_EQ(state.sp, 0xAA8E);

  ExecuteUntilHalt();
  EXPECT_EQ(state.r3, 0x8E33);
  EXPECT_EQ(state.r4, 0x8E44);
  EXPECT_EQ(state.sp, 0x8E8E);
}

TEST_F(CpuCoreTest, MvbOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R1, 0x1122},
                      {CpuCore::R2, 0x3344},
                      {CpuCore::R3, 0x5566},
                      {CpuCore::R4, 0x7788},
                      {CpuCore::FP, 0xAABB},
                      {CpuCore::SP, 0xEEEE}});

  state.code.AddValue(Encode(kTestOp_MVB, CpuCore::R1, CpuCore::R2))
      .AddValue(0);
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_MVB, CpuCore::R3, CpuCore::R4))
      .AddValue(1);
  state.code.AddValue(Encode(kTestOp_HALT));

  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r1, 0x1133);
  EXPECT_EQ(state.sp, 0xEEAA);

  ExecuteUntilHalt();
  EXPECT_EQ(state.r3, 0x8866);
  EXPECT_EQ(state.sp, 0xBBAA);
}

TEST_F(CpuCoreTest, MvniOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, 0x1111},
                      {CpuCore::R1, 0x2222},
                      {CpuCore::R2, 0x3333},
                      {CpuCore::R3, 0x4444},
                      {CpuCore::R4, 0x5555},
                      {CpuCore::R5, 0x6666},
                      {CpuCore::R6, 0x7777},
                      {CpuCore::R7, 0x8888},
                      {CpuCore::SP, 0xAAAA}});

  state.code.AddValue(Encode(kTestOp_MVNI, CpuCore::R0, CpuCore::R1))
      .AddValue(0);
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_MVNI, CpuCore::R2, CpuCore::R3))
      .AddValue(1);
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_MVNI, CpuCore::R4, CpuCore::R5))
      .AddValue(2);
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_MVNI, CpuCore::R6, CpuCore::R7))
      .AddValue(3);
  state.code.AddValue(Encode(kTestOp_HALT));

  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r0, 0x1119);
  EXPECT_EQ(state.r1, 0x2229);
  EXPECT_EQ(state.sp, 0xAAA9);

  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r2, 0x3393);
  EXPECT_EQ(state.r3, 0x4494);
  EXPECT_EQ(state.sp, 0xAA99);

  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.r4, 0x5955);
  EXPECT_EQ(state.r5, 0x6966);
  EXPECT_EQ(state.sp, 0xA999);

  ExecuteUntilHalt();
  EXPECT_EQ(state.r6, 0x9777);
  EXPECT_EQ(state.r7, 0x9888);
  EXPECT_EQ(state.sp, 0x9999);
}

TEST_F(CpuCoreTest, MvnOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, 0x1234},
                      {CpuCore::R1, 0x5678},
                      {CpuCore::R2, 0x9ABC},
                      {CpuCore::R3, 0xDEF0},
                      {CpuCore::R4, 0x1234},
                      {CpuCore::R5, 0x5678},
                      {CpuCore::R6, 0x9ABC},
                      {CpuCore::R7, 0xDEF0},
                      {CpuCore::FP, 0xABCD},
                      {CpuCore::SP, 0xEEEE}});

  state.code.AddValue(Encode(kTestOp_MVN, CpuCore::R0, CpuCore::R1))
      .AddValue(0);
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_MVN, CpuCore::R2, CpuCore::R3))
      .AddValue(1);
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_MVN, CpuCore::R4, CpuCore::R5))
      .AddValue(2);
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_MVN, CpuCore::R6, CpuCore::R7))
      .AddValue(3);
  state.code.AddValue(Encode(kTestOp_HALT));

  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r0, 0x1235);
  EXPECT_EQ(state.sp, 0xEEEA);

  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r2, 0x9AEC);
  EXPECT_EQ(state.sp, 0xEEBA);

  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.r4, 0x1734);
  EXPECT_EQ(state.sp, 0xECBA);

  ExecuteUntilHalt();
  EXPECT_EQ(state.r6, 0x0ABC);
  EXPECT_EQ(state.sp, 0xDCBA);
}

TEST_F(CpuCoreTest, MstsMstcOps) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.code.AddValue(Encode(kTestOp_MSSC));
  state.code.AddValue(Encode(kTestOp_HALT));

  ExecuteUntilHalt();
  EXPECT_EQ(state.r0, CpuCore::Z);
  EXPECT_EQ(state.r1, CpuCore::Z | CpuCore::S);
  EXPECT_EQ(state.r2, CpuCore::Z | CpuCore::S | CpuCore::C);
  EXPECT_EQ(state.r3, CpuCore::Z | CpuCore::S | CpuCore::C | CpuCore::O);
  EXPECT_EQ(state.r4, CpuCore::S | CpuCore::C | CpuCore::O);
  EXPECT_EQ(state.r5, CpuCore::C | CpuCore::O);
  EXPECT_EQ(state.r6, CpuCore::O);
  EXPECT_EQ(state.r7, 0);
}

TEST_F(CpuCoreTest, MstxOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.code.AddValue(Encode(kTestOp_MSX));
  state.code.AddValue(Encode(kTestOp_HALT));

  ExecuteUntilHalt();
  EXPECT_EQ(state.r0, CpuCore::Z);
  EXPECT_EQ(state.r1, CpuCore::Z | CpuCore::S);
  EXPECT_EQ(state.r2, CpuCore::Z | CpuCore::S | CpuCore::C);
  EXPECT_EQ(state.r3, CpuCore::Z | CpuCore::S | CpuCore::C | CpuCore::O);
  EXPECT_EQ(state.r4, CpuCore::S | CpuCore::C | CpuCore::O);
  EXPECT_EQ(state.r5, CpuCore::C | CpuCore::O);
  EXPECT_EQ(state.r6, CpuCore::O);
  EXPECT_EQ(state.r7, 0);
}

TEST_F(CpuCoreTest, MstiOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.code.AddValue(Encode(kTestOp_MSI));
  state.code.AddValue(Encode(kTestOp_HALT));

  ExecuteUntilHalt();
  EXPECT_EQ(state.r0, CpuCore::I);
  EXPECT_EQ(state.r1, 0);
  EXPECT_EQ(state.r2, CpuCore::I);
  EXPECT_EQ(state.r3, 0);
}

TEST_F(CpuCoreTest, SetClrFOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.code.AddValue(
      Encode(kTestOp_SETF, CpuCore::Z | CpuCore::C, CpuCore::R0));
  state.code.AddValue(
      Encode(kTestOp_SETF, CpuCore::S | CpuCore::O, CpuCore::R1));
  state.code.AddValue(Encode(kTestOp_SETF, CpuCore::I, CpuCore::R2));
  state.code.AddValue(Encode(kTestOp_CLRF, CpuCore::I, CpuCore::R3));
  state.code.AddValue(
      Encode(kTestOp_CLRF, CpuCore::Z | CpuCore::O, CpuCore::R4));
  state.code.AddValue(
      Encode(kTestOp_CLRF, CpuCore::S | CpuCore::C, CpuCore::R5));
  state.code.AddValue(Encode(kTestOp_HALT));

  ExecuteUntilHalt();
  EXPECT_EQ(state.r0, CpuCore::Z | CpuCore::C);
  EXPECT_EQ(state.r1, CpuCore::ZSCO);
  EXPECT_EQ(state.r2, CpuCore::ZSCOI);
  EXPECT_EQ(state.r3, CpuCore::ZSCO);
  EXPECT_EQ(state.r4, CpuCore::S | CpuCore::C);
  EXPECT_EQ(state.r5, 0);
  EXPECT_EQ(state.r6, 0);
  EXPECT_EQ(state.r7, 0);
}

TEST_F(CpuCoreTest, XorFOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.code.AddValue(
      Encode(kTestOp_XORF, CpuCore::Z | CpuCore::C, CpuCore::R0));
  state.code.AddValue(
      Encode(kTestOp_XORF, CpuCore::S | CpuCore::O, CpuCore::R1));
  state.code.AddValue(Encode(kTestOp_XORF, CpuCore::I, CpuCore::R2));
  state.code.AddValue(Encode(kTestOp_XORF, CpuCore::I, CpuCore::R3));
  state.code.AddValue(
      Encode(kTestOp_XORF, CpuCore::Z | CpuCore::O, CpuCore::R4));
  state.code.AddValue(
      Encode(kTestOp_XORF, CpuCore::S | CpuCore::C, CpuCore::R5));
  state.code.AddValue(Encode(kTestOp_HALT));

  ExecuteUntilHalt();
  EXPECT_EQ(state.r0, CpuCore::Z | CpuCore::C);
  EXPECT_EQ(state.r1, CpuCore::ZSCO);
  EXPECT_EQ(state.r2, CpuCore::ZSCOI);
  EXPECT_EQ(state.r3, CpuCore::ZSCO);
  EXPECT_EQ(state.r4, CpuCore::S | CpuCore::C);
  EXPECT_EQ(state.r5, 0);
  EXPECT_EQ(state.r6, 0);
  EXPECT_EQ(state.r7, 0);
}

TEST_F(CpuCoreTest, MovFOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R6, CpuCore::ZSCOI}});

  state.code.AddValue(Encode(kTestOp_MOV, CpuCore::FP, CpuCore::R6));
  state.code.AddValue(
      Encode(kTestOp_MOVF, CpuCore::Z | CpuCore::C, CpuCore::R0));
  state.code.AddValue(
      Encode(kTestOp_MOVF, CpuCore::S | CpuCore::O, CpuCore::R1));
  state.code.AddValue(Encode(kTestOp_MOVF, CpuCore::I, CpuCore::R2));
  state.code.AddValue(Encode(kTestOp_MOV, CpuCore::FP, CpuCore::R7));
  state.code.AddValue(Encode(kTestOp_MOVF, CpuCore::I, CpuCore::R3));
  state.code.AddValue(
      Encode(kTestOp_MOVF, CpuCore::Z | CpuCore::O, CpuCore::R4));
  state.code.AddValue(
      Encode(kTestOp_MOVF, CpuCore::S | CpuCore::C, CpuCore::R5));
  state.code.AddValue(Encode(kTestOp_HALT));

  ExecuteUntilHalt();
  EXPECT_EQ(state.r0, CpuCore::Z | CpuCore::C);
  EXPECT_EQ(state.r1, CpuCore::ZSCO);
  EXPECT_EQ(state.r2, CpuCore::ZSCOI);
  EXPECT_EQ(state.r3, CpuCore::ZSCO);
  EXPECT_EQ(state.r4, CpuCore::S | CpuCore::C);
  EXPECT_EQ(state.r5, 0);
  EXPECT_EQ(state.r6, CpuCore::ZSCOI);
  EXPECT_EQ(state.r7, 0);
}

TEST_F(CpuCoreTest, MstrOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.code.AddValue(Encode(kTestOp_MSR1));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_MSR2));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute the MSR1 instruction.
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r0, 1 | CpuCore::I);
  EXPECT_EQ(state.r1, 3 | CpuCore::I);
  EXPECT_EQ(state.r2, 7 | CpuCore::I);
  EXPECT_EQ(state.r3, 15 | CpuCore::I);
  EXPECT_EQ(state.r4, 14 | CpuCore::I);
  EXPECT_EQ(state.r5, 12 | CpuCore::I);
  EXPECT_EQ(state.r6, 8 | CpuCore::I);
  EXPECT_EQ(state.r7, 0 | CpuCore::I);

  // Execute the MSR2 instruction.
  ExecuteUntilHalt();
  EXPECT_EQ(state.r0, 0);
  EXPECT_EQ(state.r1, 0);
  EXPECT_EQ(state.r2, 0);
  EXPECT_EQ(state.r3, 0);
  EXPECT_EQ(state.r4, 15);
  EXPECT_EQ(state.r5, 15);
  EXPECT_EQ(state.r6, 15);
  EXPECT_EQ(state.r7, 15);
}

TEST_F(CpuCoreTest, AddiOp1) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, 0x0000},
                      {CpuCore::R1, 0x0001},
                      {CpuCore::R2, 0xFFFE},
                      {CpuCore::R3, 0xFFFF},
                      {CpuCore::R4, 0x7FFF}});

  state.code.AddValue(Encode(kTestOp_ADDI, CpuCore::R0));  // R0: 0x0000, IMM: 1
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ADDI, CpuCore::R1));  // R1: 0x0001, IMM: 1
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ADDI, CpuCore::R2));  // R2: 0xFFFE, IMM: 1
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ADDI, CpuCore::R3));  // R3: 0xFFFF, IMM: 1
  const uint16_t ip4 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ADDI, CpuCore::R4));  // R4: 0x7FFF, IMM: 1
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute the ADDI(R0,1) instruction. R0 = 0x0000
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r0, 0x0001);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the ADDI(R1,1) instruction. R1 = 0x0001
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r1, 0x0002);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the ADDI(R2,1) instruction. R2 = 0xFFFE
  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.r2, 0xFFFF);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S);

  // Execute the ADDI(R3,1) instruction. R3 = 0xFFFF
  ASSERT_TRUE(ExecuteUntilIp(ip4));
  EXPECT_EQ(state.r3, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z | CpuCore::C);

  // Execute the ADDI(R4,1) instruction. R4 = 0x7FFF
  ExecuteUntilHalt();
  EXPECT_EQ(state.r4, 0x8000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S | CpuCore::O);
}

TEST_F(CpuCoreTest, AddiOp2) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, 0x0000},
                      {CpuCore::R1, 0x0001},
                      {CpuCore::R2, 0x0002},
                      {CpuCore::R3, 0xFFFF},
                      {CpuCore::R4, 0x8000}});

  state.code.AddValue(Encode(kTestOp_SUBI, CpuCore::R0));  // 0x0000, -1
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_SUBI, CpuCore::R1));  // 0x0001, -1
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_SUBI, CpuCore::R2));  // 0x0002, -1
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_SUBI, CpuCore::R3));  // 0xFFFF, -1
  const uint16_t ip4 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_SUBI, CpuCore::R4));  // 0x8000, -1
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute the ADDI(R0,-1) instruction. R0 = 0x0000
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r0, 0xFFFF);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S);

  // Execute the ADDI(R1,-1) instruction. R1 = 0x0001
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r1, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z | CpuCore::C);

  // Execute the ADDI(R2,-1) instruction. R2 = 0x0002
  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.r2, 0x0001);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::C);

  // Execute the ADDI(R3,-1) instruction. R3 = 0xFFFF
  ASSERT_TRUE(ExecuteUntilIp(ip4));
  EXPECT_EQ(state.r3, 0xFFFE);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S | CpuCore::C);

  // Execute the ADDI(R4,-1) instruction. R4 = 0x8000
  ExecuteUntilHalt();
  EXPECT_EQ(state.r4, 0x7FFF);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::C | CpuCore::O);
}

TEST_F(CpuCoreTest, AddOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, 0x0000},
                      {CpuCore::R1, 0x0001},
                      {CpuCore::R2, 0xFFFE},
                      {CpuCore::R3, 0xFFFF},
                      {CpuCore::R4, 0x7FFF},
                      {CpuCore::R7, 0x0001}});

  state.code.AddValue(Encode(kTestOp_ADD, CpuCore::R0, CpuCore::R7));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ADD, CpuCore::R1, CpuCore::R7));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ADD, CpuCore::R2, CpuCore::R7));
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ADD, CpuCore::R3, CpuCore::R7));
  const uint16_t ip4 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ADD, CpuCore::R4, CpuCore::R7));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute the ADD(R0,R7) instruction. R0 = 0x0000, R7 = 0x0001
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r0, 0x0001);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the ADD(R1,R7) instruction. R1 = 0x0001, R7 = 0x0001
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r1, 0x0002);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the ADD(R2,R7) instruction. R2 = 0xFFFE, R7 = 0x0001
  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.r2, 0xFFFF);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S);

  // Execute the ADD(R3,R7) instruction. R3 = 0xFFFF, R7 = 0x0001
  ASSERT_TRUE(ExecuteUntilIp(ip4));
  EXPECT_EQ(state.r3, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z | CpuCore::C);

  // Execute the ADD(R4,R7) instruction. R4 = 0x8000, R7 = 0x0001
  ExecuteUntilHalt();
  EXPECT_EQ(state.r4, 0x8000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S | CpuCore::O);
}

TEST_F(CpuCoreTest, SubOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, 0x0000},
                      {CpuCore::R1, 0x0001},
                      {CpuCore::R2, 0x0002},
                      {CpuCore::R3, 0xFFFF},
                      {CpuCore::R4, 0x8000},
                      {CpuCore::R7, 0x0001}});

  state.code.AddValue(Encode(kTestOp_SUB, CpuCore::R0, CpuCore::R7));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_SUB, CpuCore::R1, CpuCore::R7));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_SUB, CpuCore::R2, CpuCore::R7));
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_SUB, CpuCore::R3, CpuCore::R7));
  const uint16_t ip4 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_SUB, CpuCore::R4, CpuCore::R7));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute the SUB(R0,R7) instruction. R0 = 0x0000, R7 = 0x0001
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r0, 0xFFFF);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S | CpuCore::C);

  // Execute the SUB(R1,R7) instruction. R1 = 0x0001, R7 = 0x0001
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r1, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z);

  // Execute the SUB(R2,R7) instruction. R2 = 0x0002, R7 = 0x0001
  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.r2, 0x0001);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the SUB(R3,R7) instruction. R3 = 0xFFFF, R7 = 0x0001
  ASSERT_TRUE(ExecuteUntilIp(ip4));
  EXPECT_EQ(state.r3, 0xFFFE);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S);

  // Execute the SUB(R4,R7) instruction. R4 = 0x8000, R7 = 0x0001
  ExecuteUntilHalt();
  EXPECT_EQ(state.r4, 0x7FFF);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::O);
}

TEST_F(CpuCoreTest, AdcOpNoCarry) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, 0x0000},
                      {CpuCore::R1, 0x0001},
                      {CpuCore::R2, 0xFFFE},
                      {CpuCore::R3, 0xFFFF},
                      {CpuCore::R4, 0x7FFF},
                      {CpuCore::R5, 0x0001},
                      {CpuCore::R6, 0xFFFF},
                      {CpuCore::R7, 0x0001}});

  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::C));
  state.code.AddValue(Encode(kTestOp_ADC, CpuCore::R0, CpuCore::R7));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::C));
  state.code.AddValue(Encode(kTestOp_ADC, CpuCore::R1, CpuCore::R7));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::C));
  state.code.AddValue(Encode(kTestOp_ADC, CpuCore::R2, CpuCore::R7));
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::C));
  state.code.AddValue(Encode(kTestOp_ADC, CpuCore::R3, CpuCore::R7));
  const uint16_t ip4 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::C));
  state.code.AddValue(Encode(kTestOp_ADC, CpuCore::R4, CpuCore::R7));
  const uint16_t ip5 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::C));
  state.code.AddValue(Encode(kTestOp_ADC, CpuCore::R5, CpuCore::R6));
  const uint16_t ip6 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::C));
  state.code.AddValue(Encode(kTestOp_ADC, CpuCore::R5, CpuCore::R5));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute the ADC(R0,R7) instruction. R0 = 0x0000, R7 = 0x0001, C = 0
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r0, 0x0001);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the ADC(R1,R7) instruction. R1 = 0x0001, R7 = 0x0001, C = 0
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r1, 0x0002);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the ADC(R2,R7) instruction. R2 = 0xFFFE, R7 = 0x0001, C = 0
  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.r2, 0xFFFF);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S);

  // Execute the ADC(R3,R7) instruction. R3 = 0xFFFF, R7 = 0x0001, C = 0
  ASSERT_TRUE(ExecuteUntilIp(ip4));
  EXPECT_EQ(state.r3, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z | CpuCore::C);

  // Execute the ADC(R4,R7) instruction. R4 = 0x7FFF, R7 = 0x0001, C = 0
  ASSERT_TRUE(ExecuteUntilIp(ip5));
  EXPECT_EQ(state.r4, 0x8000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S | CpuCore::O);

  // Execute the ADC(R5,R6) instruction. R5 = 0x0001, R6 = 0xFFFF, C = 0
  ASSERT_TRUE(ExecuteUntilIp(ip6));
  EXPECT_EQ(state.r5, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z | CpuCore::C);

  // Execute the ADC(R5,R5) instruction. R5 = 0x0000, C = 0
  ExecuteUntilHalt();
  EXPECT_EQ(state.r5, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z);
}

TEST_F(CpuCoreTest, AdcOpWithCarry) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, 0xFFFF},
                      {CpuCore::R1, 0x0000},
                      {CpuCore::R2, 0xFFFD},
                      {CpuCore::R3, 0xFFFE},
                      {CpuCore::R4, 0x7FFE},
                      {CpuCore::R5, 0x0000},
                      {CpuCore::R6, 0xFFFF},
                      {CpuCore::R7, 0x0001}});

  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::C));
  state.code.AddValue(Encode(kTestOp_ADC, CpuCore::R0, CpuCore::R7));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::C));
  state.code.AddValue(Encode(kTestOp_ADC, CpuCore::R1, CpuCore::R7));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::C));
  state.code.AddValue(Encode(kTestOp_ADC, CpuCore::R2, CpuCore::R7));
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::C));
  state.code.AddValue(Encode(kTestOp_ADC, CpuCore::R3, CpuCore::R7));
  const uint16_t ip4 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::C));
  state.code.AddValue(Encode(kTestOp_ADC, CpuCore::R4, CpuCore::R7));
  const uint16_t ip5 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::C));
  state.code.AddValue(Encode(kTestOp_ADC, CpuCore::R5, CpuCore::R6));
  const uint16_t ip6 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::C));
  state.code.AddValue(Encode(kTestOp_ADC, CpuCore::R5, CpuCore::R5));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute the ADC(R0,R7) instruction. R0 = 0xFFFF, R7 = 0x0001, C = 1
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r0, 0x0001);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::C);

  // Execute the ADC(R1,R7) instruction. R1 = 0x0000, R7 = 0x0001, C = 1
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r1, 0x0002);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the ADC(R2,R7) instruction. R2 = 0xFFFD, R7 = 0x0001, C = 1
  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.r2, 0xFFFF);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S);

  // Execute the ADC(R3,R7) instruction. R3 = 0xFFFE, R7 = 0x0001, C = 1
  ASSERT_TRUE(ExecuteUntilIp(ip4));
  EXPECT_EQ(state.r3, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z | CpuCore::C);

  // Execute the ADC(R4,R7) instruction. R4 = 0x7FFE, R7 = 0x0001, C = 1
  ASSERT_TRUE(ExecuteUntilIp(ip5));
  EXPECT_EQ(state.r4, 0x8000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S | CpuCore::O);

  // Execute the ADC(R5,R6) instruction. R5 = 0x0000, R6 = 0xFFFF, C = 1
  ASSERT_TRUE(ExecuteUntilIp(ip6));
  EXPECT_EQ(state.r5, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z | CpuCore::C);

  // Execute the ADC(R5,R5) instruction. R5 = 0x0000, C = 1
  ExecuteUntilHalt();
  EXPECT_EQ(state.r5, 0x0001);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);
}

TEST_F(CpuCoreTest, SbcOpNoCarry) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, 0x0000},
                      {CpuCore::R1, 0x0001},
                      {CpuCore::R2, 0x0002},
                      {CpuCore::R3, 0xFFFF},
                      {CpuCore::R4, 0x8000},
                      {CpuCore::R7, 0x0001}});

  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::C));
  state.code.AddValue(Encode(kTestOp_SBC, CpuCore::R0, CpuCore::R7));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::C));
  state.code.AddValue(Encode(kTestOp_SBC, CpuCore::R1, CpuCore::R7));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::C));
  state.code.AddValue(Encode(kTestOp_SBC, CpuCore::R2, CpuCore::R7));
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::C));
  state.code.AddValue(Encode(kTestOp_SBC, CpuCore::R3, CpuCore::R7));
  const uint16_t ip4 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::C));
  state.code.AddValue(Encode(kTestOp_SBC, CpuCore::R4, CpuCore::R7));
  const uint16_t ip5 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::C));
  state.code.AddValue(Encode(kTestOp_SBC, CpuCore::R1, CpuCore::R1));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute the SBC(R0,R7) instruction. R0 = 0x0000, R7 = 0x0001, C = 0
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r0, 0xFFFF);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S | CpuCore::C);

  // Execute the SBC(R1,R7) instruction. R1 = 0x0001, R7 = 0x0001, C = 0
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r1, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z);

  // Execute the SBC(R2,R7) instruction. R2 = 0x0002, R7 = 0x0001, C = 0
  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.r2, 0x0001);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the SBC(R3,R7) instruction. R3 = 0xFFFF, R7 = 0x0001, C = 0
  ASSERT_TRUE(ExecuteUntilIp(ip4));
  EXPECT_EQ(state.r3, 0xFFFE);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S);

  // Execute the SBC(R4,R7) instruction. R4 = 0x8000, R7 = 0x0001, C = 0
  ASSERT_TRUE(ExecuteUntilIp(ip5));
  EXPECT_EQ(state.r4, 0x7FFF);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::O);

  // Execute the SBC(R1,R1) instruction. R1 = 0x0000, C = 0
  ExecuteUntilHalt();
  EXPECT_EQ(state.r1, 0);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z);
}

TEST_F(CpuCoreTest, SbcOpWithCarry) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, 0x0000},
                      {CpuCore::R1, 0x0001},
                      {CpuCore::R2, 0x0002},
                      {CpuCore::R3, 0xFFFF},
                      {CpuCore::R4, 0x8001},
                      {CpuCore::R5, 0x0000},
                      {CpuCore::R6, 0xFFFF},
                      {CpuCore::R7, 0x0001}});

  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::C));
  state.code.AddValue(Encode(kTestOp_SBC, CpuCore::R0, CpuCore::R7));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::C));
  state.code.AddValue(Encode(kTestOp_SBC, CpuCore::R1, CpuCore::R7));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::C));
  state.code.AddValue(Encode(kTestOp_SBC, CpuCore::R2, CpuCore::R7));
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::C));
  state.code.AddValue(Encode(kTestOp_SBC, CpuCore::R3, CpuCore::R7));
  const uint16_t ip4 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::C));
  state.code.AddValue(Encode(kTestOp_SBC, CpuCore::R4, CpuCore::R7));
  const uint16_t ip5 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::C));
  state.code.AddValue(Encode(kTestOp_SBC, CpuCore::R5, CpuCore::R6));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute the SBC(R0,R7) instruction. R0 = 0x0000, R7 = 0x0001, C = 1
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r0, 0xFFFE);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S | CpuCore::C);

  // Execute the SBC(R1,R7) instruction. R1 = 0x0001, R7 = 0x0001, C = 1
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r1, 0xFFFF);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S | CpuCore::C);

  // Execute the SBC(R2,R7) instruction. R2 = 0x0002, R7 = 0x0001, C = 1
  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.r2, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z);

  // Execute the SBC(R3,R7) instruction. R3 = 0xFFFF, R7 = 0x0001, C = 1
  ASSERT_TRUE(ExecuteUntilIp(ip4));
  EXPECT_EQ(state.r3, 0xFFFD);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S);

  // Execute the SBC(R4,R7) instruction. R4 = 0x8001, R7 = 0x0001, C = 1
  ASSERT_TRUE(ExecuteUntilIp(ip5));
  EXPECT_EQ(state.r4, 0x7FFF);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::O);

  // Execute the SBC(R5,R6) instruction. R5 = 0x0000, R6 = 0xFFFF, C = 1
  ExecuteUntilHalt();
  EXPECT_EQ(state.r5, 0);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z | CpuCore::C);
}

TEST_F(CpuCoreTest, NegOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, 0x0000},
                      {CpuCore::R1, 0x0001},
                      {CpuCore::R2, 0x0002},
                      {CpuCore::R3, 0xFFFF},
                      {CpuCore::R4, 0x8000}});

  state.code.AddValue(Encode(kTestOp_NEG, CpuCore::R7, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_NEG, CpuCore::R7, CpuCore::R1));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_NEG, CpuCore::R7, CpuCore::R2));
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_NEG, CpuCore::R7, CpuCore::R3));
  const uint16_t ip4 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_NEG, CpuCore::R7, CpuCore::R4));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute the NEG(R7,R0) instruction. R0 = 0x0000
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r7, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z);

  // Execute the NEG(R7,R1) instruction. R1 = 0x0001
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r7, 0xFFFF);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S);

  // Execute the NEG(R7,R2) instruction. R2 = 0x0002
  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.r7, 0xFFFE);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S);

  // Execute the NEG(R7,R3) instruction. R3 = 0xFFFF
  ASSERT_TRUE(ExecuteUntilIp(ip4));
  EXPECT_EQ(state.r7, 0x0001);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the NEG(R7,R4) instruction. R4 = 0x8000
  ExecuteUntilHalt();
  EXPECT_EQ(state.r7, 0x8000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S | CpuCore::O);
}

TEST_F(CpuCoreTest, TstOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, 0x0000},
                      {CpuCore::R1, 0x0001},
                      {CpuCore::R2, 0x8000},
                      {CpuCore::R3, 0xFFFF}});

  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::Z));
  state.code.AddValue(Encode(kTestOp_TST, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO));
  state.code.AddValue(Encode(kTestOp_TST, CpuCore::R1));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::S));
  state.code.AddValue(Encode(kTestOp_TST, CpuCore::R2));
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::S));
  state.code.AddValue(Encode(kTestOp_TST, CpuCore::R3));
  state.code.AddValue(Encode(kTestOp_HALT));

  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.st, CpuCore::Z);
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.st, 0);
  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.st, CpuCore::S);
  ExecuteUntilHalt();
  EXPECT_EQ(state.st, CpuCore::S);
}

TEST_F(CpuCoreTest, CmpiOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, 15},
                      {CpuCore::R1, 16},
                      {CpuCore::R2, 17},
                      {CpuCore::R3, 0x8000}});

  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::S));
  state.code.AddValue(Encode(kTestOp_CMPI, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(
      Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::Z - CpuCore::C));
  state.code.AddValue(Encode(kTestOp_CMPI, CpuCore::R1));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::C));
  state.code.AddValue(Encode(kTestOp_CMPI, CpuCore::R2));
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(
      Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::C - CpuCore::O));
  state.code.AddValue(Encode(kTestOp_CMPI, CpuCore::R3));
  state.code.AddValue(Encode(kTestOp_HALT));

  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.st, CpuCore::S | CpuCore::C);
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.st, CpuCore::Z);
  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.st, 0);
  ExecuteUntilHalt();
  EXPECT_EQ(state.st, CpuCore::O);
}

TEST_F(CpuCoreTest, CmpOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, 0x0000},
                      {CpuCore::R1, 0x0001},
                      {CpuCore::R2, 0x0002},
                      {CpuCore::R3, 0xFFFF},
                      {CpuCore::R4, 0x8000},
                      {CpuCore::R7, 0x0001}});

  state.code.AddValue(Encode(kTestOp_CMP, CpuCore::R0, CpuCore::R7));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_CMP, CpuCore::R1, CpuCore::R7));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_CMP, CpuCore::R2, CpuCore::R7));
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_CMP, CpuCore::R3, CpuCore::R7));
  const uint16_t ip4 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_CMP, CpuCore::R4, CpuCore::R7));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute the CMP(R0,R7) instruction. R0 = 0x0000, R7 = 0x0001
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r0, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S | CpuCore::C);

  // Execute the CMP(R1,R7) instruction. R1 = 0x0001, R7 = 0x0001
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r1, 0x0001);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z);

  // Execute the CMP(R2,R7) instruction. R2 = 0x0002, R7 = 0x0001
  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.r2, 0x0002);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the CMP(R3,R7) instruction. R3 = 0xFFFF, R7 = 0x0001
  ASSERT_TRUE(ExecuteUntilIp(ip4));
  EXPECT_EQ(state.r3, 0xFFFF);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S);

  // Execute the CMP(R4,R7) instruction. R4 = 0x8000, R7 = 0x0001
  ExecuteUntilHalt();
  EXPECT_EQ(state.r4, 0x8000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::O);
}

TEST_F(CpuCoreTest, MskiOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, static_cast<uint16_t>(~12)},
                      {CpuCore::R1, 12},
                      {CpuCore::R2, 8},
                      {CpuCore::R3, 4}});

  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::Z));
  state.code.AddValue(Encode(kTestOp_MSKI, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO));
  state.code.AddValue(Encode(kTestOp_MSKI, CpuCore::R1));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO));
  state.code.AddValue(Encode(kTestOp_MSKI, CpuCore::R2));
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO));
  state.code.AddValue(Encode(kTestOp_MSKI, CpuCore::R3));
  state.code.AddValue(Encode(kTestOp_HALT));

  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.st, CpuCore::Z);
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.st, 0);
  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.st, 0);
  ExecuteUntilHalt();
  EXPECT_EQ(state.st, 0);
}

TEST_F(CpuCoreTest, Mski2Op) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, 0x007F},
                      {CpuCore::R1, 0x0080},
                      {CpuCore::R2, 0x8000},
                      {CpuCore::R3, 0xFFFF}});

  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::Z));
  state.code.AddValue(Encode(kTestOp_MSKI2, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO));
  state.code.AddValue(Encode(kTestOp_MSKI2, CpuCore::R1));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::S));
  state.code.AddValue(Encode(kTestOp_MSKI2, CpuCore::R2));
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::S));
  state.code.AddValue(Encode(kTestOp_MSKI2, CpuCore::R3));
  state.code.AddValue(Encode(kTestOp_HALT));

  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.st, CpuCore::Z);
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.st, 0);
  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.st, CpuCore::S);
  ExecuteUntilHalt();
  EXPECT_EQ(state.st, CpuCore::S);
}

TEST_F(CpuCoreTest, MskOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, 0xAAAA},
                      {CpuCore::R1, 0x5555},
                      {CpuCore::R2, 0xFFFF},
                      {CpuCore::R3, 0x7FFF},
                      {CpuCore::R4, 0x8000},
                      {CpuCore::R5, 0x8000},
                      {CpuCore::R6, 0xFFFF},
                      {CpuCore::R7, 0x0000}});

  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::Z));
  state.code.AddValue(Encode(kTestOp_MSK, CpuCore::R0, CpuCore::R1));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO));
  state.code.AddValue(Encode(kTestOp_MSK, CpuCore::R2, CpuCore::R3));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::S));
  state.code.AddValue(Encode(kTestOp_MSK, CpuCore::R4, CpuCore::R5));
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::Z));
  state.code.AddValue(Encode(kTestOp_MSK, CpuCore::R6, CpuCore::R7));
  state.code.AddValue(Encode(kTestOp_HALT));

  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.st, CpuCore::Z);
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.st, 0);
  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.st, CpuCore::S);
  ExecuteUntilHalt();
  EXPECT_EQ(state.st, CpuCore::Z);
}

TEST_F(CpuCoreTest, NotOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, 0x0000},
                      {CpuCore::R1, 0x1234},
                      {CpuCore::R2, 0x5678},
                      {CpuCore::R3, 0x9ABC},
                      {CpuCore::R4, 0xDEF0},
                      {CpuCore::R5, 0xFFFF}});

  state.code.AddValue(Encode(kTestOp_NOT, CpuCore::R7, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_NOT, CpuCore::R7, CpuCore::R1));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_NOT, CpuCore::R7, CpuCore::R2));
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_NOT, CpuCore::R7, CpuCore::R3));
  const uint16_t ip4 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_NOT, CpuCore::R7, CpuCore::R4));
  const uint16_t ip5 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_NOT, CpuCore::R7, CpuCore::R5));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute the NOT(R7,R0) instruction. R0 = 0x0000
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r7, 0xFFFF);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S);

  // Execute the NOT(R7,R1) instruction. R1 = 0x1234
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r7, 0xEDCB);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S);

  // Execute the NOT(R7,R2) instruction. R2 = 0x5678
  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.r7, 0xA987);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S);

  // Execute the NOT(R7,R3) instruction. R3 = 0x9ABC
  ASSERT_TRUE(ExecuteUntilIp(ip4));
  EXPECT_EQ(state.r7, 0x6543);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the NOT(R7,R4) instruction. R4 = 0xDEF0
  ASSERT_TRUE(ExecuteUntilIp(ip5));
  EXPECT_EQ(state.r7, 0x210F);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the NOT(R7,R5) instruction. R5 = 0xFFFF
  ExecuteUntilHalt();
  EXPECT_EQ(state.r7, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z);
}

TEST_F(CpuCoreTest, AndOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, 0x0000},
                      {CpuCore::R1, 0x1234},
                      {CpuCore::R2, 0x5678},
                      {CpuCore::R3, 0x9ABC},
                      {CpuCore::R4, 0xDEF0},
                      {CpuCore::R5, 0xA5C3},
                      {CpuCore::R6, 0xFFFF},
                      {CpuCore::R7, 0x5A3C}});

  state.code.AddValue(Encode(kTestOp_AND, CpuCore::R0, CpuCore::R7));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_AND, CpuCore::R1, CpuCore::R7));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_AND, CpuCore::R2, CpuCore::R7));
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_AND, CpuCore::R3, CpuCore::R7));
  const uint16_t ip4 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_AND, CpuCore::R4, CpuCore::R7));
  const uint16_t ip5 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_AND, CpuCore::R5, CpuCore::R6));
  const uint16_t ip6 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_AND, CpuCore::R5, CpuCore::R7));
  const uint16_t ip7 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_AND, CpuCore::R6, CpuCore::R7));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute the AND(R0,R7) instruction. R0 =  0x0000, R7 = 0x5A3C
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r0, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z);

  // Execute the AND(R1,R7) instruction. R1 = 0x1234, R7 = 0x5A3C
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r1, 0x1234);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the AND(R2,R7) instruction. R2 = 0x5678, R7 = 0x5A3C
  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.r2, 0x5238);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the AND(R3,R7) instruction. R3 = 0x9ABC, R7 = 0x5A3C
  ASSERT_TRUE(ExecuteUntilIp(ip4));
  EXPECT_EQ(state.r3, 0x1A3C);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the AND(R4,R7) instruction. R4 = 0xDEF0, R7 = 0x5A3C
  ASSERT_TRUE(ExecuteUntilIp(ip5));
  EXPECT_EQ(state.r4, 0x5A30);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the AND(R5,R6) instruction. R5 = 0xA5C3, R6 = 0xFFFF
  ASSERT_TRUE(ExecuteUntilIp(ip6));
  EXPECT_EQ(state.r5, 0xA5C3);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S);

  // Execute the AND(R5,R7) instruction. R5 = 0xA5C3, R7 = 0x5A3C
  ASSERT_TRUE(ExecuteUntilIp(ip7));
  EXPECT_EQ(state.r5, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z);

  // Execute the AND(R6,R7) instruction. R6 = 0xFFFF, R7 = 0x5A3C
  ExecuteUntilHalt();
  EXPECT_EQ(state.r6, 0x5A3C);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);
}

TEST_F(CpuCoreTest, OrOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, 0x0000},
                      {CpuCore::R1, 0x1234},
                      {CpuCore::R2, 0x5678},
                      {CpuCore::R3, 0x9ABC},
                      {CpuCore::R4, 0xDEF0},
                      {CpuCore::R5, 0xA5C3},
                      {CpuCore::R6, 0xFFFF},
                      {CpuCore::R7, 0x5A3C}});

  state.code.AddValue(Encode(kTestOp_OR, CpuCore::R0, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_OR, CpuCore::R1, CpuCore::R7));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_OR, CpuCore::R2, CpuCore::R7));
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_OR, CpuCore::R3, CpuCore::R7));
  const uint16_t ip4 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_OR, CpuCore::R4, CpuCore::R7));
  const uint16_t ip5 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_OR, CpuCore::R5, CpuCore::R6));
  const uint16_t ip6 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_OR, CpuCore::R5, CpuCore::R7));
  const uint16_t ip7 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_OR, CpuCore::R6, CpuCore::R7));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute the OR(R0,R0) instruction. R0 = 0x0000
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r0, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z);

  // Execute the OR(R1,R7) instruction. R1 = 0x1234, R7 = 0x5A3C
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r1, 0x5A3C);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the OR(R2,R7) instruction. R2 = 0x5678, R7 = 0x5A3C
  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.r2, 0x5E7C);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the OR(R3,R7) instruction. R3 = 0x9ABC, R7 = 0x5A3C
  ASSERT_TRUE(ExecuteUntilIp(ip4));
  EXPECT_EQ(state.r3, 0xDABC);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S);

  // Execute the OR(R4,R7) instruction. R4 = 0xDEF0, R7 = 0x5A3C
  ASSERT_TRUE(ExecuteUntilIp(ip5));
  EXPECT_EQ(state.r4, 0xDEFC);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S);

  // Execute the OR(R5,R6) instruction. R5 = 0xA5C3, R6 = 0xFFFF
  ASSERT_TRUE(ExecuteUntilIp(ip6));
  EXPECT_EQ(state.r5, 0xFFFF);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S);

  // Execute the OR(R5,R7) instruction. R5 = 0xFFFF, R7 = 0x5A3C
  ASSERT_TRUE(ExecuteUntilIp(ip7));
  EXPECT_EQ(state.r5, 0xFFFF);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S);

  // Execute the OR(R6,R7) instruction. R6 = 0xFFFF, R7 = 0x5A3C
  ExecuteUntilHalt();
  EXPECT_EQ(state.r6, 0xFFFF);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S);
}

TEST_F(CpuCoreTest, XorOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, 0x0000},
                      {CpuCore::R1, 0x1234},
                      {CpuCore::R2, 0x5678},
                      {CpuCore::R3, 0x9ABC},
                      {CpuCore::R4, 0xDEF0},
                      {CpuCore::R5, 0xA5C3},
                      {CpuCore::R6, 0xFFFF},
                      {CpuCore::R7, 0x5A3C}});

  state.code.AddValue(Encode(kTestOp_XOR, CpuCore::R0, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_XOR, CpuCore::R1, CpuCore::R1));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_XOR, CpuCore::R2, CpuCore::R7));
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_XOR, CpuCore::R3, CpuCore::R7));
  const uint16_t ip4 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_XOR, CpuCore::R4, CpuCore::R7));
  const uint16_t ip5 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_XOR, CpuCore::R5, CpuCore::R6));
  const uint16_t ip6 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_XOR, CpuCore::R5, CpuCore::R7));
  const uint16_t ip7 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_XOR, CpuCore::R6, CpuCore::R7));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute the XOR(R0,R0) instruction. R0 = 0x0000
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r0, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z);

  // Execute the XOR(R1,R1) instruction. R1 = 0x1234
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r1, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z);

  // Execute the XOR(R2,R7) instruction. R2 = 0x5678, R7 = 0x5A3C
  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.r2, 0x0C44);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the XOR(R3,R7) instruction. R3 = 0x9ABC, R7 = 0x5A3C
  ASSERT_TRUE(ExecuteUntilIp(ip4));
  EXPECT_EQ(state.r3, 0xC080);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S);

  // Execute the XOR(R4,R7) instruction. R4 = 0xDEF0, R7 = 0x5A3C
  ASSERT_TRUE(ExecuteUntilIp(ip5));
  EXPECT_EQ(state.r4, 0x84CC);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S);

  // Execute the XOR(R5,R6) instruction. R5 = 0xA5C3, R6 = 0xFFFF
  ASSERT_TRUE(ExecuteUntilIp(ip6));
  EXPECT_EQ(state.r5, 0x5A3C);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the XOR(R5,R7) instruction. R5 = 0x5A3C, R7 = 0x5A3C
  ASSERT_TRUE(ExecuteUntilIp(ip7));
  EXPECT_EQ(state.r5, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z);

  // Execute the XOR(R6,R7) instruction. R6 = 0xFFFF, R7 = 0x5A3C
  ExecuteUntilHalt();
  EXPECT_EQ(state.r6, 0xA5C3);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S);
}

TEST_F(CpuCoreTest, SlSrSraOps) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, 0x0001},
                      {CpuCore::R1, 0x8000},
                      {CpuCore::R2, 0xC000},
                      {CpuCore::R3, 0x8000},
                      {CpuCore::R4, 0x0001},
                      {CpuCore::R5, 0x8000},
                      {CpuCore::R6, 0x4001},
                      {CpuCore::R7, 0x8001}});

  state.code.AddValue(Encode(kTestOp_SL, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_SL, CpuCore::R1));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_SL, CpuCore::R2));
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_SR, CpuCore::R3));
  const uint16_t ip4 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_SR, CpuCore::R4));
  const uint16_t ip5 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_SRA, CpuCore::R5));
  const uint16_t ip6 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_SRA, CpuCore::R6));
  const uint16_t ip7 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_SRA, CpuCore::R7));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute the SL(R0) instruction. R0 = 0x0001
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r0, 0x0002);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the SL(R1) instruction. R1 = 0x8000
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r1, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z | CpuCore::C);

  // Execute the SL(R2) instruction. R2 = 0xC000
  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.r2, 0x8000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S | CpuCore::C);

  // Execute the SR(R3) instruction. R3 = 0x8000
  ASSERT_TRUE(ExecuteUntilIp(ip4));
  EXPECT_EQ(state.r3, 0x4000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the SR(R4) instruction. R4 = 0x0001
  ASSERT_TRUE(ExecuteUntilIp(ip5));
  EXPECT_EQ(state.r4, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z | CpuCore::C);

  // Execute the SRA(R5) instruction. R5 = 0x8000
  ASSERT_TRUE(ExecuteUntilIp(ip6));
  EXPECT_EQ(state.r5, 0xC000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S);

  // Execute the SRA(R6) instruction. R6 = 0x4001
  ASSERT_TRUE(ExecuteUntilIp(ip7));
  EXPECT_EQ(state.r6, 0x2000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::C);

  // Execute the SRA(R7) instruction. R7 = 0x8001
  ExecuteUntilHalt();
  EXPECT_EQ(state.r7, 0xC000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S | CpuCore::C);
}

TEST_F(CpuCoreTest, RlRrOps) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, 0x0001},
                      {CpuCore::R1, 0x8000},
                      {CpuCore::R2, 0xC000},
                      {CpuCore::R3, 0x8000},
                      {CpuCore::R4, 0x0001},
                      {CpuCore::R5, 0x8001},
                      {CpuCore::R6, 0x0000}});

  state.code.AddValue(Encode(kTestOp_RL, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_RL, CpuCore::R1));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_RL, CpuCore::R2));
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_RR, CpuCore::R3));
  const uint16_t ip4 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_RR, CpuCore::R4));
  const uint16_t ip5 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_RR, CpuCore::R5));
  const uint16_t ip6 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_RL, CpuCore::R6));
  const uint16_t ip7 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_RR, CpuCore::R6));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute the RL(R0) instruction. R0 = 0x0001
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r0, 0x0002);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the RL(R1) instruction. R1 = 0x8000
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r1, 0x0001);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::C);

  // Execute the RL(R2) instruction. R2 = 0xC000
  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.r2, 0x8001);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S | CpuCore::C);

  // Execute the RR(R3) instruction. R3 = 0x8000
  ASSERT_TRUE(ExecuteUntilIp(ip4));
  EXPECT_EQ(state.r3, 0x4000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the RR(R4) instruction. R4 = 0x0001
  ASSERT_TRUE(ExecuteUntilIp(ip5));
  EXPECT_EQ(state.r4, 0x8000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S | CpuCore::C);

  // Execute the RR(R5) instruction. R5 = 0x8001
  ASSERT_TRUE(ExecuteUntilIp(ip6));
  EXPECT_EQ(state.r5, 0xC000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S | CpuCore::C);

  // Execute the RL(R6) instruction. R6 = 0x0000
  ASSERT_TRUE(ExecuteUntilIp(ip7));
  EXPECT_EQ(state.r6, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z);

  // Execute the RR(R6) instruction. R6 = 0x0000
  ExecuteUntilHalt();
  EXPECT_EQ(state.r6, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z);
}

TEST_F(CpuCoreTest, RlcRrcOpsNoCarry) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, 0x0001},
                      {CpuCore::R1, 0x8000},
                      {CpuCore::R2, 0xC000},
                      {CpuCore::R3, 0x8000},
                      {CpuCore::R4, 0x0001},
                      {CpuCore::R5, 0x8001},
                      {CpuCore::R6, 0x0000},
                      {CpuCore::R7, 0x0000}});

  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::C));
  state.code.AddValue(Encode(kTestOp_RLC, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::C));
  state.code.AddValue(Encode(kTestOp_RLC, CpuCore::R1));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::C));
  state.code.AddValue(Encode(kTestOp_RLC, CpuCore::R2));
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::C));
  state.code.AddValue(Encode(kTestOp_RRC, CpuCore::R3));
  const uint16_t ip4 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::C));
  state.code.AddValue(Encode(kTestOp_RRC, CpuCore::R4));
  const uint16_t ip5 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::C));
  state.code.AddValue(Encode(kTestOp_RRC, CpuCore::R5));
  const uint16_t ip6 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::C));
  state.code.AddValue(Encode(kTestOp_RLC, CpuCore::R6));
  const uint16_t ip7 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::C));
  state.code.AddValue(Encode(kTestOp_RRC, CpuCore::R7));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute the RLC(R0) instruction. R0 = 0x0001, C = 0
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r0, 0x0002);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the RLC(R1) instruction. R1 = 0x8000, C = 0
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r1, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z | CpuCore::C);

  // Execute the RLC(R2) instruction. R2 = 0xC000, C = 0
  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.r2, 0x8000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S | CpuCore::C);

  // Execute the RRC(R3) instruction. R3 = 0x8000, C = 0
  ASSERT_TRUE(ExecuteUntilIp(ip4));
  EXPECT_EQ(state.r3, 0x4000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the RRC(R4) instruction. R4 = 0x0001, C = 0
  ASSERT_TRUE(ExecuteUntilIp(ip5));
  EXPECT_EQ(state.r4, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z | CpuCore::C);

  // Execute the RRC(R5) instruction. R5 = 0x8001, C = 0
  ASSERT_TRUE(ExecuteUntilIp(ip6));
  EXPECT_EQ(state.r5, 0x4000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::C);

  // Execute the RLC(R6) instruction. R6 = 0x0000, C = 0
  ASSERT_TRUE(ExecuteUntilIp(ip7));
  EXPECT_EQ(state.r6, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z);

  // Execute the RRC(R7) instruction. R7 = 0x0000, C = 0
  ExecuteUntilHalt();
  EXPECT_EQ(state.r7, 0x0000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::Z);
}

TEST_F(CpuCoreTest, RlcRrcOpsWithCarry) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, 0x0001},
                      {CpuCore::R1, 0x8000},
                      {CpuCore::R2, 0xC000},
                      {CpuCore::R3, 0x8000},
                      {CpuCore::R4, 0x0001},
                      {CpuCore::R5, 0x8001},
                      {CpuCore::R6, 0x0000},
                      {CpuCore::R7, 0x0000}});

  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::C));
  state.code.AddValue(Encode(kTestOp_RLC, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::C));
  state.code.AddValue(Encode(kTestOp_RLC, CpuCore::R1));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::C));
  state.code.AddValue(Encode(kTestOp_RLC, CpuCore::R2));
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::C));
  state.code.AddValue(Encode(kTestOp_RRC, CpuCore::R3));
  const uint16_t ip4 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::C));
  state.code.AddValue(Encode(kTestOp_RRC, CpuCore::R4));
  const uint16_t ip5 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::C));
  state.code.AddValue(Encode(kTestOp_RRC, CpuCore::R5));
  const uint16_t ip6 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::C));
  state.code.AddValue(Encode(kTestOp_RLC, CpuCore::R6));
  const uint16_t ip7 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::C));
  state.code.AddValue(Encode(kTestOp_RRC, CpuCore::R7));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute the RLC(R0) instruction. R0 = 0x0001, C = 1
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r0, 0x0003);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the RLC(R1) instruction. R1 = 0x8000, C = 1
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r1, 0x0001);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::C);

  // Execute the RLC(R2) instruction. R2 = 0xC000, C = 1
  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.r2, 0x8001);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S | CpuCore::C);

  // Execute the RRC(R3) instruction. R3 = 0x8000, C = 1
  ASSERT_TRUE(ExecuteUntilIp(ip4));
  EXPECT_EQ(state.r3, 0xC000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S);

  // Execute the RRC(R4) instruction. R4 = 0x0001, C = 1
  ASSERT_TRUE(ExecuteUntilIp(ip5));
  EXPECT_EQ(state.r4, 0x8000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S | CpuCore::C);

  // Execute the RRC(R5) instruction. R5 = 0x8001, C = 1
  ASSERT_TRUE(ExecuteUntilIp(ip6));
  EXPECT_EQ(state.r5, 0xC000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S | CpuCore::C);

  // Execute the RLC(R6) instruction. R6 = 0x0000, C = 1
  ASSERT_TRUE(ExecuteUntilIp(ip7));
  EXPECT_EQ(state.r6, 0x0001);
  EXPECT_EQ(state.st & CpuCore::ZSCO, 0);

  // Execute the RRC(R7) instruction. R7 = 0x0000, C = 1
  ExecuteUntilHalt();
  EXPECT_EQ(state.r7, 0x8000);
  EXPECT_EQ(state.st & CpuCore::ZSCO, CpuCore::S);
}

TEST_F(CpuCoreTest, MathOpsLeaveInterruptFlagAlone) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::ST, CpuCore::I}});

  state.code.AddValue(Encode(kTestOp_MATHI));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute MATHI instruction. ST = I
  ExecuteUntilHalt();
  EXPECT_EQ(state.st & CpuCore::I, CpuCore::I);
}

TEST_F(CpuCoreTest, JcJpEndOps) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.code.AddValue(Encode(kTestOp_ZSCO, 0));
  state.code.AddValue(Encode(kTestOp_JC, 1));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::Z));
  state.code.AddValue(Encode(kTestOp_JC, 2));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::S));
  state.code.AddValue(Encode(kTestOp_JC, 3));
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::C));
  state.code.AddValue(Encode(kTestOp_JC, 4));
  const uint16_t ip4 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::O));
  state.code.AddValue(Encode(kTestOp_JC, 5));
  const uint16_t ip5 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::Z | CpuCore::C));
  state.code.AddValue(Encode(kTestOp_JC, 6));
  const uint16_t ip6 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::S | CpuCore::O));
  state.code.AddValue(Encode(kTestOp_JC, 7));
  const uint16_t ip7 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO));
  state.code.AddValue(Encode(kTestOp_JC, 8));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute the JC instruction. ST = 0
  ExecuteUntilIp(ip1);
  EXPECT_EQ(state.r0, 0);
  EXPECT_EQ(state.r1, 1);
  EXPECT_EQ(state.r2, 0);
  EXPECT_EQ(state.r3, 1);
  EXPECT_EQ(state.r4, 0);
  EXPECT_EQ(state.r5, 1);
  EXPECT_EQ(state.r6, 0);
  EXPECT_EQ(state.r7, 1);

  // Execute the JC instruction. ST = Z
  ExecuteUntilIp(ip2);
  EXPECT_EQ(state.r0, 2);
  EXPECT_EQ(state.r1, 1);
  EXPECT_EQ(state.r2, 0);
  EXPECT_EQ(state.r3, 2);
  EXPECT_EQ(state.r4, 0);
  EXPECT_EQ(state.r5, 2);
  EXPECT_EQ(state.r6, 0);
  EXPECT_EQ(state.r7, 2);

  // Execute the JC instruction. ST = S
  ExecuteUntilIp(ip3);
  EXPECT_EQ(state.r0, 2);
  EXPECT_EQ(state.r1, 3);
  EXPECT_EQ(state.r2, 3);
  EXPECT_EQ(state.r3, 2);
  EXPECT_EQ(state.r4, 0);
  EXPECT_EQ(state.r5, 3);
  EXPECT_EQ(state.r6, 0);
  EXPECT_EQ(state.r7, 3);

  // Execute the JC instruction. ST = C
  ExecuteUntilIp(ip4);
  EXPECT_EQ(state.r0, 2);
  EXPECT_EQ(state.r1, 4);
  EXPECT_EQ(state.r2, 3);
  EXPECT_EQ(state.r3, 4);
  EXPECT_EQ(state.r4, 4);
  EXPECT_EQ(state.r5, 3);
  EXPECT_EQ(state.r6, 0);
  EXPECT_EQ(state.r7, 4);

  // Execute the JC instruction. ST = O
  ExecuteUntilIp(ip5);
  EXPECT_EQ(state.r0, 2);
  EXPECT_EQ(state.r1, 5);
  EXPECT_EQ(state.r2, 3);
  EXPECT_EQ(state.r3, 5);
  EXPECT_EQ(state.r4, 4);
  EXPECT_EQ(state.r5, 5);
  EXPECT_EQ(state.r6, 5);
  EXPECT_EQ(state.r7, 4);

  // Execute the JC instruction. ST = ZC
  ExecuteUntilIp(ip6);
  EXPECT_EQ(state.r0, 6);
  EXPECT_EQ(state.r1, 5);
  EXPECT_EQ(state.r2, 3);
  EXPECT_EQ(state.r3, 6);
  EXPECT_EQ(state.r4, 6);
  EXPECT_EQ(state.r5, 5);
  EXPECT_EQ(state.r6, 5);
  EXPECT_EQ(state.r7, 6);

  // Execute the JC instruction. ST = 0
  ExecuteUntilIp(ip7);
  EXPECT_EQ(state.r0, 6);
  EXPECT_EQ(state.r1, 7);
  EXPECT_EQ(state.r2, 7);
  EXPECT_EQ(state.r3, 6);
  EXPECT_EQ(state.r4, 6);
  EXPECT_EQ(state.r5, 7);
  EXPECT_EQ(state.r6, 7);
  EXPECT_EQ(state.r7, 6);

  // Execute the JC instruction. ST = ZCSO
  ExecuteUntilHalt();
  EXPECT_EQ(state.r0, 8);
  EXPECT_EQ(state.r1, 7);
  EXPECT_EQ(state.r2, 8);
  EXPECT_EQ(state.r3, 6);
  EXPECT_EQ(state.r4, 8);
  EXPECT_EQ(state.r5, 7);
  EXPECT_EQ(state.r6, 8);
  EXPECT_EQ(state.r7, 6);
}

TEST_F(CpuCoreTest, JcOpWithRegTrue) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::Z));
  state.code.AddValue(Encode(kTestOp_JCR, 4 | CpuCore::ZShift, CpuCore::R0));
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::S));
  state.code.AddValue(Encode(kTestOp_JCR, 4 | CpuCore::SShift, CpuCore::R1));
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::C));
  state.code.AddValue(Encode(kTestOp_JCR, 4 | CpuCore::CShift, CpuCore::R2));
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::O));
  state.code.AddValue(Encode(kTestOp_JCR, 4 | CpuCore::OShift, CpuCore::R3));
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::Z));
  state.code.AddValue(Encode(kTestOp_JCR, CpuCore::ZShift, CpuCore::R4));
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::S));
  state.code.AddValue(Encode(kTestOp_JCR, CpuCore::SShift, CpuCore::R5));
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::C));
  state.code.AddValue(Encode(kTestOp_JCR, CpuCore::CShift, CpuCore::R6));
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::O));
  state.code.AddValue(Encode(kTestOp_JCR, CpuCore::OShift, CpuCore::R7));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute the HALT instruction.
  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, 17);
  EXPECT_EQ(state.r0, 2);
  EXPECT_EQ(state.r1, 2);
  EXPECT_EQ(state.r2, 2);
  EXPECT_EQ(state.r3, 2);
  EXPECT_EQ(state.r4, 2);
  EXPECT_EQ(state.r5, 2);
  EXPECT_EQ(state.r6, 2);
  EXPECT_EQ(state.r7, 2);
}

TEST_F(CpuCoreTest, JcOpWithRegFalse) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::Z));
  state.code.AddValue(Encode(kTestOp_JCR, 4 | CpuCore::ZShift, CpuCore::R0));
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::S));
  state.code.AddValue(Encode(kTestOp_JCR, 4 | CpuCore::SShift, CpuCore::R1));
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::C));
  state.code.AddValue(Encode(kTestOp_JCR, 4 | CpuCore::CShift, CpuCore::R2));
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::ZSCO - CpuCore::O));
  state.code.AddValue(Encode(kTestOp_JCR, 4 | CpuCore::OShift, CpuCore::R3));
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::Z));
  state.code.AddValue(Encode(kTestOp_JCR, CpuCore::ZShift, CpuCore::R4));
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::S));
  state.code.AddValue(Encode(kTestOp_JCR, CpuCore::SShift, CpuCore::R5));
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::C));
  state.code.AddValue(Encode(kTestOp_JCR, CpuCore::CShift, CpuCore::R6));
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::O));
  state.code.AddValue(Encode(kTestOp_JCR, CpuCore::OShift, CpuCore::R7));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute the HALT instruction.
  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, 17);
  EXPECT_EQ(state.r0, 1);
  EXPECT_EQ(state.r1, 1);
  EXPECT_EQ(state.r2, 1);
  EXPECT_EQ(state.r3, 1);
  EXPECT_EQ(state.r4, 1);
  EXPECT_EQ(state.r5, 1);
  EXPECT_EQ(state.r6, 1);
  EXPECT_EQ(state.r7, 1);
}

TEST_F(CpuCoreTest, JdOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.code.AddValue(Encode(kTestOp_JD, 1));
  state.code.AddValue(Encode(kTestOp_JD, 10));
  state.code.AddValue(Encode(kTestOp_JD, 0));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute the JD instruction, loop once
  Execute(kCpuCoreFetchAndDecodeCycles + 1 + 2 * 1);
  EXPECT_EQ(state.core.GetCycles(), GetCycles());
  EXPECT_EQ(state.ip, 1);
  EXPECT_EQ(state.r7, 1);

  // Execute the JD instruction, loop 10 times
  Execute(kCpuCoreFetchAndDecodeCycles + 1 + 2 * 10);
  EXPECT_EQ(state.core.GetCycles(), GetCycles());
  EXPECT_EQ(state.ip, 2);
  EXPECT_EQ(state.r7, 10);

  // Execute the JD instruction, loop 65536 times
  Execute(kCpuCoreFetchAndDecodeCycles + 1 + 2 * 65536);
  EXPECT_EQ(state.core.GetCycles(), GetCycles());
  EXPECT_EQ(state.ip, 3);
  EXPECT_EQ(state.r7, 0);

  // Execute the HALT instruction.
  Execute(kCpuCoreFetchAndDecodeCycles + 1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kIdle);
}

TEST_F(CpuCoreTest, InterruptDuringExecution) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  // Main program
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(1);
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R1)).AddValue(100);
  // Interrupt 1 to 100
  state.code.AddValue(Encode(kTestOp_IST, CpuCore::R0, CpuCore::R1));
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::Z | CpuCore::O));
  state.code.AddValue(Encode(kTestOp_EI));
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R2)).AddValue(2);
  const uint16_t ip1 = state.code.GetAddress();
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R2)).AddValue(3);
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t ip2 = state.code.GetAddress();

  // Interrupt 1
  state.code.SetAddress(100);
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R3)).AddValue(42);
  state.code.AddValue(Encode(kTestOp_IRET));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute until R2 is being set to 2 and before it is set to 3
  ASSERT_TRUE(ExecuteUntilIp(ip1));

  // Trigger interrupt 1
  state.core.RaiseInterrupt(1);
  ASSERT_TRUE(ExecuteUntilIp(100));
  EXPECT_EQ(state.r2, 2);
  EXPECT_EQ(state.st, 0);
  EXPECT_EQ(state.sp, 0xFFFE);
  state.stack.SetAddress(state.sp);
  EXPECT_EQ(state.stack.GetValue(), CpuCore::I | CpuCore::Z | CpuCore::O);
  EXPECT_EQ(state.stack.GetValue(), ip1);

  // Execute the interrupt through the IRET instruction
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r3, 42);
  EXPECT_EQ(state.st, CpuCore::I | CpuCore::Z | CpuCore::O);

  // Execute through the HALT instruction
  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, ip2);
  EXPECT_EQ(state.r2, 3);
}

TEST_F(CpuCoreTest, InterruptDuringWait) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  // Main program
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(1);
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R1)).AddValue(100);
  // Interrupt 1 to 100
  state.code.AddValue(Encode(kTestOp_IST, CpuCore::R0, CpuCore::R1));
  state.code.AddValue(Encode(kTestOp_ZSCO, CpuCore::Z | CpuCore::O));
  state.code.AddValue(Encode(kTestOp_EI));
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R3)).AddValue(1000);
  state.code.AddValue(Encode(kTestOp_WAIT, CpuCore::R3));
  const uint16_t ip1 = state.code.GetAddress();
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R2)).AddValue(3);
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t ip2 = state.code.GetAddress();

  // Interrupt 1
  state.code.SetAddress(100);
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R3)).AddValue(5000);
  state.code.AddValue(Encode(kTestOp_WAIT, CpuCore::R3));
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_IRET));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute until waiting
  ASSERT_TRUE(ExecuteUntil(
      [&] { return state.core.GetState() == CpuCore::State::kWaiting; }));
  EXPECT_EQ(state.ip, ip1);
  const Cycles wait_start =
      state.core.GetCycles() - (kCpuCoreFetchAndDecodeCycles + 1);

  // Wait a little longer
  Execute(100);

  // Execute interrupt 1
  state.core.RaiseInterrupt(1);
  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.st, CpuCore::W | CpuCore::O);
  EXPECT_EQ(state.r3, 5000);
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.st, CpuCore::W | CpuCore::I | CpuCore::Z);
  EXPECT_EQ(state.ip, ip1);

  // Execute until waiting again
  ASSERT_TRUE(ExecuteUntil(
      [&] { return state.core.GetState() == CpuCore::State::kWaiting; }));
  ASSERT_TRUE(ExecuteUntil(
      [&] { return state.core.GetState() != CpuCore::State::kWaiting; }));
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kStartInstruction);
  const Cycles wait_end = state.core.GetCycles();
  EXPECT_EQ(wait_end - wait_start, 1000);
  EXPECT_EQ(state.r3, 0);

  // Execute through the HALT instruction
  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, ip2);
  EXPECT_EQ(state.r2, 3);
}

TEST_F(CpuCoreTest, InterruptDuringHalt) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  // Main program
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(1);
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R1)).AddValue(100);
  // Interrupt 1 to 100
  state.code.AddValue(Encode(kTestOp_IST, CpuCore::R0, CpuCore::R1));
  state.code.AddValue(Encode(kTestOp_EI));
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t ip1 = state.code.GetAddress();
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R2)).AddValue(3);
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t ip2 = state.code.GetAddress();

  // Interrupt 1
  state.code.SetAddress(100);
  state.code.AddValue(Encode(kTestOp_IRET));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute until halting the first time
  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, ip1);
  EXPECT_EQ(state.r2, 0);

  // Execute interrupt 1
  state.core.RaiseInterrupt(1);
  ASSERT_TRUE(ExecuteUntilIp(100));
  ASSERT_TRUE(ExecuteUntilIp(ip1));

  // Execute through the HALT instruction
  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, ip2);
  EXPECT_EQ(state.r2, 3);
}

TEST_F(CpuCoreTest, RaiseInterruptWhileDisabled) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  // Main program
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(1);
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R1)).AddValue(100);
  // Interrupt 1 to 100
  state.code.AddValue(Encode(kTestOp_IST, CpuCore::R0, CpuCore::R1));
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R2)).AddValue(1);
  state.code.AddValue(Encode(kTestOp_NOP));
  const uint16_t ip1 = state.code.GetAddress();
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R2)).AddValue(3);
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t ip2 = state.code.GetAddress();

  // Interrupt 1
  state.code.SetAddress(100);
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R3)).AddValue(42);
  state.code.AddValue(Encode(kTestOp_IRET));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute until halting the first time
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r2, 1);

  // Execute interrupt 1
  state.core.RaiseInterrupt(1);

  // Execute through the HALT instruction
  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, ip2);
  EXPECT_EQ(state.r3, 0);
  EXPECT_EQ(state.r2, 3);
}

TEST_F(CpuCoreTest, EnableInterruptAfterRaise) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  // Main program
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(1);
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R1)).AddValue(100);
  // Interrupt 1 to 100
  state.code.AddValue(Encode(kTestOp_IST, CpuCore::R0, CpuCore::R1));
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R2)).AddValue(2);
  state.code.AddValue(Encode(kTestOp_EI));
  const uint16_t ip1 = state.code.GetAddress();
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R2)).AddValue(3);
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t ip2 = state.code.GetAddress();

  // Interrupt 1
  state.code.SetAddress(100);
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R3)).AddValue(42);
  state.code.AddValue(Encode(kTestOp_IRET));
  state.code.AddValue(Encode(kTestOp_HALT));

  state.core.RaiseInterrupt(1);
  ASSERT_TRUE(ExecuteUntilIp(100));
  EXPECT_EQ(state.r2, 2);
  state.stack.SetAddress(state.sp);
  EXPECT_EQ(state.stack.GetValue(), CpuCore::I);
  EXPECT_EQ(state.stack.GetValue(), ip1);

  // Execute through the HALT instruction
  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, ip2);
  EXPECT_EQ(state.r2, 3);
}

TEST_F(CpuCoreTest, InterruptInInterrupt) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  // Main program
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(1);
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R1)).AddValue(100);
  // Interrupt 1 to 100
  state.code.AddValue(Encode(kTestOp_IST, CpuCore::R0, CpuCore::R1));
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(2);
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R1)).AddValue(200);
  // Interrupt 2 to 200
  state.code.AddValue(Encode(kTestOp_IST, CpuCore::R0, CpuCore::R1));
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(3);
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R1)).AddValue(300);
  // Interrupt 3 to 300
  state.code.AddValue(Encode(kTestOp_IST, CpuCore::R0, CpuCore::R1));
  state.code.AddValue(Encode(kTestOp_EI));
  state.code.AddValue(Encode(kTestOp_INT, 1));
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R2)).AddValue(3);
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t ip1 = state.code.GetAddress();

  // Interrupt 1
  state.code.SetAddress(100);
  state.code.AddValue(Encode(kTestOp_INT, 2));
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R3)).AddValue(42);
  state.code.AddValue(Encode(kTestOp_IRET));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Interrupt 2
  state.code.SetAddress(200);
  state.code.AddValue(Encode(kTestOp_EI));
  state.code.AddValue(Encode(kTestOp_INT, 3));
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R3)).AddValue(24);
  state.code.AddValue(Encode(kTestOp_IRET));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Interrupt 3
  state.code.SetAddress(300);
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R3)).AddValue(100);
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R4)).AddValue(321);
  state.code.AddValue(Encode(kTestOp_IRET));
  state.code.AddValue(Encode(kTestOp_HALT));

  ASSERT_TRUE(ExecuteUntilIp(100));
  EXPECT_EQ(state.r3, 0);
  ASSERT_TRUE(ExecuteUntilIp(200));
  EXPECT_EQ(state.r3, 42);
  ASSERT_TRUE(ExecuteUntilIp(300));
  EXPECT_EQ(state.r3, 42);
  ASSERT_TRUE(ExecuteUntil([&] { return state.ip < 300; }));
  EXPECT_EQ(state.r3, 100);
  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, ip1);
  EXPECT_EQ(state.r2, 3);
  EXPECT_EQ(state.r3, 24);
  EXPECT_EQ(state.r4, 321);
}

TEST_F(CpuCoreTest, LockCoreDuringInterrupt) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  // Main program
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(1);
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R1)).AddValue(100);
  state.code.AddValue(Encode(kTestOp_IST, CpuCore::R0, CpuCore::R1));
  state.code.AddValue(Encode(kTestOp_EI));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R2)).AddValue(3);
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t ip2 = state.code.GetAddress();

  // Interrupt 1
  state.code.SetAddress(100);
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R3)).AddValue(42);
  state.code.AddValue(Encode(kTestOp_IRET));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute until after interrupts are enabled.
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r2, 0);
  EXPECT_EQ(state.st, CpuCore::I);

  // Lock the core, but it will not *yet* be locked, as the core is in the
  // middle of an instruction (the NOP).
  auto lock = state.core.RequestLock();
  EXPECT_FALSE(lock->IsLocked());
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kRunInstruction);

  // Start the interrupt execution, but it will be stuck at kHandleInterrupt.
  state.core.RaiseInterrupt(1);
  Execute(kCpuCoreFetchAndDecodeCycles);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kHandleInterrupt);
  Execute(1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kHandleInterrupt);

  // Release the lock and finish execution
  lock = nullptr;
  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, ip2);
  EXPECT_EQ(state.r3, 42);
  EXPECT_EQ(state.r2, 3);
}

TEST_F(CpuCoreTest, LockMemoryDuringInterrupt) {
  ASSERT_TRUE(Init({.num_memory_banks = 2}));
  CoreState& state = GetState();
  state.ResetCore({.mb = CpuCore::Banks().SetStack(1).ToWord()});

  // Main program
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(1);
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R1)).AddValue(100);
  state.code.AddValue(Encode(kTestOp_IST, CpuCore::R0, CpuCore::R1));
  state.code.AddValue(Encode(kTestOp_EI));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R2)).AddValue(3);
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t ip2 = state.code.GetAddress();

  // Interrupt 1
  state.code.SetAddress(100);
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R3)).AddValue(42);
  state.code.AddValue(Encode(kTestOp_IRET));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute until after interrupts are enabled.
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r2, 0);
  EXPECT_EQ(state.st, CpuCore::I);

  // Lock the stack, which is not yet in use.
  auto lock = GetMemory(1).GetBank()->RequestLock();
  EXPECT_TRUE(lock->IsLocked());
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kRunInstruction);

  // Start the interrupt execution, but it will be stuck at kPushInterruptState.
  state.core.RaiseInterrupt(1);
  Execute(kCpuCoreFetchAndDecodeCycles);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kPushInterruptState);
  Execute(1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kPushInterruptState);

  // Release the lock on the stack and lock code
  lock = GetMemory().GetBank()->RequestLock();
  EXPECT_TRUE(lock->IsLocked());
  Execute(kCpuCoreStartInterruptCycles);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kStartInterrupt);
  Execute(1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kFetchInstruction);
  Execute(kCpuCoreFetchAndDecodeCycles);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kFetchInstruction);
  Execute(1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kFetchInstruction);

  // Release the code memory lock and complete the program.
  lock = nullptr;
  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, ip2);
  EXPECT_EQ(state.r3, 42);
  EXPECT_EQ(state.r2, 3);
}

TEST_F(CpuCoreTest, RaiseInterruptsThatAreNotMapped) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  // Main program
  state.code.AddValue(Encode(kTestOp_EI));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(1);
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R1)).AddValue(100);
  state.code.AddValue(Encode(kTestOp_IST, CpuCore::R0, CpuCore::R1));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R2)).AddValue(3);
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t ip4 = state.code.GetAddress();

  // Interrupt 1
  state.code.SetAddress(100);
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R3)).AddValue(42);
  state.code.AddValue(Encode(kTestOp_IRET));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute until after interrupts are enabled.
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r2, 0);
  EXPECT_EQ(state.r3, 0);
  EXPECT_EQ(state.st, CpuCore::I);

  // Raise all the interrupts, but none are mapped yet.
  for (int i = 0; i < CpuCore::kInterruptCount; ++i) {
    state.core.RaiseInterrupt(i);
  }

  // Run to the next instruction, and verify that no interrupt fired.
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r2, 0);
  EXPECT_EQ(state.r3, 0);

  // Raise all the interrupts again, now 1 is mapped
  for (int i = 0; i < CpuCore::kInterruptCount; ++i) {
    state.core.RaiseInterrupt(i);
  }

  // Run to the next instruction, and this time the interrupt fired.
  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.r2, 0);
  EXPECT_EQ(state.r3, 42);

  // Finish execution, and no interrupt is fired
  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, ip4);
  EXPECT_EQ(state.r2, 3);
  EXPECT_EQ(state.r3, 42);
}

// An interrupt with no handler is dropped, and the WAIT goes on to complete.
TEST_F(CpuCoreTest, UnmappedInterruptDuringWait) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.code.AddValue(Encode(kTestOp_EI));
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R3)).AddValue(1000);
  state.code.AddValue(Encode(kTestOp_WAIT, CpuCore::R3));
  const uint16_t ip1 = state.code.GetAddress();
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R2)).AddValue(3);
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t ip2 = state.code.GetAddress();

  ASSERT_TRUE(ExecuteUntil(
      [&] { return state.core.GetState() == CpuCore::State::kWaiting; }));
  const Cycles wait_start =
      state.core.GetCycles() - (kCpuCoreFetchAndDecodeCycles + 1);
  Execute(100);

  state.core.RaiseInterrupt(1);
  Execute(10);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kWaiting);
  EXPECT_EQ(state.core.GetInterrupts(), 0);
  EXPECT_EQ(state.ip, ip1);

  ASSERT_TRUE(ExecuteUntil(
      [&] { return state.core.GetState() != CpuCore::State::kWaiting; }));
  EXPECT_EQ(state.core.GetCycles() - wait_start, 1000);
  EXPECT_EQ(state.r3, 0);
  EXPECT_EQ(state.st & CpuCore::W, 0);
  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, ip2);
  EXPECT_EQ(state.r2, 3);
}

// An interrupt with no handler is dropped, and the core stays idle.
TEST_F(CpuCoreTest, UnmappedInterruptDuringHalt) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.code.AddValue(Encode(kTestOp_EI));
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t ip1 = state.code.GetAddress();
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R2)).AddValue(3);
  state.code.AddValue(Encode(kTestOp_HALT));

  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, ip1);

  state.core.RaiseInterrupt(1);
  Execute(10);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kIdle);
  EXPECT_EQ(state.core.GetInterrupts(), 0);
  EXPECT_EQ(state.ip, ip1);
  EXPECT_EQ(state.r2, 0);
}

// A raise is a duplicate while the interrupt is pending, whether or not
// interrupts are enabled, and is new again once the core takes it, whether it
// runs a handler or drops it.
TEST_F(CpuCoreTest, RaiseInterruptReportsDuplicates) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  // Main program
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(1);
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R1)).AddValue(100);
  // Interrupt 1 to 100
  state.code.AddValue(Encode(kTestOp_IST, CpuCore::R0, CpuCore::R1));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_EI));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Interrupt 1
  state.code.SetAddress(100);
  state.code.AddValue(Encode(kTestOp_IRET));

  // Interrupts are disabled, so interrupt 1 stays pending.
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_TRUE(state.core.RaiseInterrupt(1));
  EXPECT_FALSE(state.core.RaiseInterrupt(1));
  EXPECT_EQ(state.core.GetInterrupts(), 1u << 1);

  // EI lets the core take it, and the handler runs with interrupts disabled.
  ASSERT_TRUE(ExecuteUntilIp(100));
  EXPECT_EQ(state.core.GetInterrupts(), 0);
  EXPECT_TRUE(state.core.RaiseInterrupt(1));
  EXPECT_FALSE(state.core.RaiseInterrupt(1));

  // The handler runs again after IRET, then the core halts with interrupts
  // enabled, and drops interrupt 2, which has no handler.
  ExecuteUntilHalt();
  EXPECT_EQ(state.core.GetInterrupts(), 0);
  EXPECT_TRUE(state.core.RaiseInterrupt(2));
  EXPECT_FALSE(state.core.RaiseInterrupt(2));
  Execute(10);
  EXPECT_EQ(state.core.GetInterrupts(), 0);
  EXPECT_TRUE(state.core.RaiseInterrupt(2));
}

// Core 1 is idle, and can't drop its interrupt until it can prevent locks on
// itself. Core 0 locks it first and starts it with CRUN, so core 1 runs once it
// drops the interrupt, rather than going back to being idle.
TEST_F(CpuCoreTest, CrunWhileDroppingUnmappedInterrupt) {
  ASSERT_TRUE(Init({.num_cores = 2, .num_memory_banks = 2}));
  CoreState& state0 = GetState(0);
  CoreState& state1 = GetState(1);
  MemAccessor mem0 = GetMemory(0);
  MemAccessor mem1 = GetMemory(1);

  // Core 1 runs from bank 0, and core 0 from bank 1.
  mem0.AddValue(Encode(kTestOp_EI));
  mem0.AddValue(Encode(kTestOp_HALT));
  mem0.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(42);
  mem0.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip1 = mem0.GetAddress();
  mem1.AddValue(Encode(kTestOp_CRUN));
  mem1.AddValue(Encode(kTestOp_HALT));

  state1.ResetCore();
  ExecuteUntilHalt(1);

  // Core 1 is stuck in kHandleInterrupt while the test holds its lock.
  auto lock = state1.core.RequestLock();
  ASSERT_TRUE(lock->IsLocked());
  state1.core.RaiseInterrupt(1);
  Execute(1);
  EXPECT_EQ(state1.core.GetState(), CpuCore::State::kHandleInterrupt);

  // Core 0 waits for core 1's lock, which it gets next.
  state0.ResetCore({.mb = CpuCore::Banks().SetCode(1).ToWord()});
  state0.SetRegisters({{CpuCore::R6, 1}});
  Execute(10);
  EXPECT_EQ(state1.core.GetState(), CpuCore::State::kHandleInterrupt);
  lock = nullptr;

  ExecuteUntilHalt(0);
  ExecuteUntilHalt(1);
  EXPECT_EQ(state1.ip, end_ip1);
  EXPECT_EQ(state1.r0, 42);
  EXPECT_EQ(state1.core.GetInterrupts(), 0);
}

// Every core has a handler and interrupts enabled, so the first to check takes
// the shared interrupt: core 0, as cores run in index order. It takes it from
// the others, which never see it.
TEST_F(CpuCoreTest, SharedInterruptIsTakenByOneCore) {
  ASSERT_TRUE(Init({.num_cores = 3, .num_memory_banks = 3}));
  MemAccessor code = GetMemory(0);
  code.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(1);
  code.AddValue(Encode(kTestOp_LV, CpuCore::R1)).AddValue(100);
  // Interrupt 1 to 100
  code.AddValue(Encode(kTestOp_IST, CpuCore::R0, CpuCore::R1));
  code.AddValue(Encode(kTestOp_EI));
  code.AddValue(Encode(kTestOp_HALT));
  code.AddValue(Encode(kTestOp_HALT));

  // Interrupt 1, counting in R3
  code.SetAddress(100);
  code.AddValue(Encode(kTestOp_ADDI, CpuCore::R3));
  code.AddValue(Encode(kTestOp_IRET));

  // Each core runs the same code, with a stack of its own.
  for (int i = 0; i < 3; ++i) {
    GetState(i).ResetCore({.mb = CpuCore::Banks().SetStack(i).ToWord()});
    ExecuteUntilHalt(i);
  }

  EXPECT_EQ(GetProcessor().RaiseSharedInterrupt(1), 0b111);
  Execute(1);
  for (int i = 0; i < 3; ++i) {
    EXPECT_EQ(GetState(i).core.GetSharedInterrupts(), 0) << "core " << i;
  }
  ExecuteUntilHalt(0);
  EXPECT_EQ(GetState(0).r3, 1);
  EXPECT_EQ(GetState(1).r3, 0);
  EXPECT_EQ(GetState(2).r3, 0);
  EXPECT_EQ(GetProcessor().RaiseSharedInterrupt(1), 0b111);
}

// A core without a handler drops a shared interrupt on itself alone. So it is
// still pending on a core with a handler and interrupts disabled, which takes
// it once it enables them.
TEST_F(CpuCoreTest, SharedInterruptIsDroppedByCoreWithoutHandler) {
  ASSERT_TRUE(Init({.num_cores = 2, .num_memory_banks = 2}));

  // Core 0 runs from bank 1, and has no handler.
  MemAccessor code0 = GetMemory(1);
  code0.AddValue(Encode(kTestOp_EI));
  code0.AddValue(Encode(kTestOp_HALT));

  // Core 1 runs from bank 0, and has a handler.
  MemAccessor code1 = GetMemory(0);
  code1.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(1);
  code1.AddValue(Encode(kTestOp_LV, CpuCore::R1)).AddValue(100);
  // Interrupt 1 to 100
  code1.AddValue(Encode(kTestOp_IST, CpuCore::R0, CpuCore::R1));
  const uint16_t ip1 = code1.AddNopGetAddress();
  code1.AddValue(Encode(kTestOp_EI));
  code1.AddValue(Encode(kTestOp_HALT));
  code1.AddValue(Encode(kTestOp_HALT));

  // Interrupt 1, counting in R3
  code1.SetAddress(100);
  code1.AddValue(Encode(kTestOp_ADDI, CpuCore::R3));
  code1.AddValue(Encode(kTestOp_IRET));

  GetState(0).ResetCore(
      {.mb = CpuCore::Banks().SetCode(1).SetStack(1).ToWord()});
  ExecuteUntilHalt(0);
  GetState(1).ResetCore();
  ASSERT_TRUE(ExecuteUntilIp(1, ip1));

  // Core 0 drops it at once, while core 1 has interrupts disabled.
  EXPECT_EQ(GetProcessor().RaiseSharedInterrupt(1), 0b11);
  Execute(1);
  EXPECT_EQ(GetState(0).core.GetSharedInterrupts(), 0);
  EXPECT_EQ(GetState(1).core.GetSharedInterrupts(), 1u << 1);

  ExecuteUntilHalt(1);
  EXPECT_EQ(GetState(1).r3, 1);
  EXPECT_EQ(GetState(1).core.GetSharedInterrupts(), 0);
}

// A core only checks for interrupts between instructions while it runs, but
// every cycle while it is idle. So an idle core takes a shared interrupt raised
// while a core with a lower index runs a long instruction.
TEST_F(CpuCoreTest, IdleCoreTakesSharedInterruptFromBusyCore) {
  ASSERT_TRUE(Init({.num_cores = 2, .num_memory_banks = 2}));
  MemAccessor code = GetMemory(0);
  code.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(1);
  code.AddValue(Encode(kTestOp_LV, CpuCore::R1)).AddValue(100);
  // Interrupt 1 to 100
  code.AddValue(Encode(kTestOp_IST, CpuCore::R0, CpuCore::R1));
  code.AddValue(Encode(kTestOp_EI));
  code.AddValue(Encode(kTestOp_JD, 100));
  const uint16_t ip1 = code.GetAddress();
  code.AddValue(Encode(kTestOp_HALT));
  code.AddValue(Encode(kTestOp_HALT));

  // Interrupt 1, counting in R3
  code.SetAddress(100);
  code.AddValue(Encode(kTestOp_ADDI, CpuCore::R3));
  code.AddValue(Encode(kTestOp_IRET));

  GetState(1).ResetCore({.mb = CpuCore::Banks().SetStack(1).ToWord()});
  ExecuteUntilHalt(1);

  // Core 0 has started the JD, which loops for 200 cycles.
  GetState(0).ResetCore();
  ASSERT_TRUE(ExecuteUntilIp(0, ip1));
  EXPECT_EQ(GetProcessor().RaiseSharedInterrupt(1), 0b11);
  Execute(1);
  EXPECT_EQ(GetState(0).core.GetSharedInterrupts(), 0);
  EXPECT_EQ(GetState(1).core.GetSharedInterrupts(), 0);

  ExecuteUntilHalt(0);
  ExecuteUntilHalt(1);
  EXPECT_EQ(GetState(0).r3, 0);
  EXPECT_EQ(GetState(1).r3, 1);
}

// A line pending on a core both as a shared interrupt and as one that isn't is
// one interrupt there. Taking it clears both, and the shared one on every
// other core, including one with interrupts disabled.
TEST_F(CpuCoreTest, SharedAndUnsharedRaisesOfALineMerge) {
  ASSERT_TRUE(Init({.num_cores = 2}));
  MemAccessor code = GetMemory(0);
  code.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(1);
  code.AddValue(Encode(kTestOp_LV, CpuCore::R1)).AddValue(100);
  // Interrupt 1 to 100
  code.AddValue(Encode(kTestOp_IST, CpuCore::R0, CpuCore::R1));
  code.AddValue(Encode(kTestOp_EI));
  code.AddValue(Encode(kTestOp_HALT));
  code.AddValue(Encode(kTestOp_HALT));

  // Interrupt 1, counting in R3
  code.SetAddress(100);
  code.AddValue(Encode(kTestOp_ADDI, CpuCore::R3));
  code.AddValue(Encode(kTestOp_IRET));

  // Core 1 never starts, so it keeps interrupts disabled.
  GetState(0).ResetCore();
  ExecuteUntilHalt(0);
  EXPECT_TRUE(GetState(0).core.RaiseInterrupt(1));
  EXPECT_EQ(GetProcessor().RaiseSharedInterrupt(1), 0b11);
  Execute(1);
  EXPECT_EQ(GetState(0).core.GetInterrupts(), 0);
  EXPECT_EQ(GetState(0).core.GetSharedInterrupts(), 0);
  EXPECT_EQ(GetState(1).core.GetSharedInterrupts(), 0);

  ExecuteUntilHalt(0);
  EXPECT_EQ(GetState(0).r3, 1);
}

// A waiting core without a handler drops both copies of a line pending both
// ways, and keeps waiting.
TEST_F(CpuCoreTest, WaitingCoreDropsSharedInterruptWithoutHandler) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.code.AddValue(Encode(kTestOp_EI));
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R3)).AddValue(1000);
  state.code.AddValue(Encode(kTestOp_WAIT, CpuCore::R3));
  state.code.AddValue(Encode(kTestOp_HALT));

  ASSERT_TRUE(ExecuteUntil(
      [&] { return state.core.GetState() == CpuCore::State::kWaiting; }));
  EXPECT_TRUE(state.core.RaiseInterrupt(1));
  EXPECT_EQ(GetProcessor().RaiseSharedInterrupt(1), 0b1);
  Execute(1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kWaiting);
  EXPECT_EQ(state.core.GetInterrupts(), 0);
  EXPECT_EQ(state.core.GetSharedInterrupts(), 0);
}

// Taking a shared interrupt costs the same cycles as one that isn't shared.
TEST_F(CpuCoreTest, SharedInterruptTakesSameCycles) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(1);
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R1)).AddValue(100);
  // Interrupt 1 to 100
  state.code.AddValue(Encode(kTestOp_IST, CpuCore::R0, CpuCore::R1));
  state.code.AddValue(Encode(kTestOp_EI));
  state.code.AddValue(Encode(kTestOp_HALT));
  state.code.AddValue(Encode(kTestOp_HALT));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Interrupt 1
  state.code.SetAddress(100);
  state.code.AddValue(Encode(kTestOp_IRET));

  ExecuteUntilHalt();
  state.core.RaiseInterrupt(1);
  const Cycles unshared_cycles = CyclesUntilIp(100);
  ExecuteUntilHalt();
  GetProcessor().RaiseSharedInterrupt(1);
  const Cycles shared_cycles = CyclesUntilIp(100);
  ASSERT_GE(unshared_cycles, 0);
  EXPECT_EQ(shared_cycles, unshared_cycles);
}

// A core that can't begin to take a shared interrupt, as another holds its
// lock, hasn't claimed it. Another core takes it, and the first goes back to
// being idle once its lock is released.
TEST_F(CpuCoreTest, BlockedCoreLosesSharedInterrupt) {
  ASSERT_TRUE(Init({.num_cores = 2, .num_memory_banks = 2}));

  // Core 0 runs from bank 0, and enables interrupts once at ip0.
  MemAccessor code0 = GetMemory(0);
  code0.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(1);
  code0.AddValue(Encode(kTestOp_LV, CpuCore::R1)).AddValue(100);
  // Interrupt 1 to 100
  code0.AddValue(Encode(kTestOp_IST, CpuCore::R0, CpuCore::R1));
  const uint16_t ip0 = code0.AddNopGetAddress();
  code0.AddValue(Encode(kTestOp_EI));
  code0.AddValue(Encode(kTestOp_HALT));
  code0.AddValue(Encode(kTestOp_HALT));
  // Interrupt 1, counting in R3
  code0.SetAddress(100);
  code0.AddValue(Encode(kTestOp_ADDI, CpuCore::R3));
  code0.AddValue(Encode(kTestOp_IRET));

  // Core 1 runs the same from bank 1, but enables interrupts at once.
  MemAccessor code1 = GetMemory(1);
  code1.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(1);
  code1.AddValue(Encode(kTestOp_LV, CpuCore::R1)).AddValue(100);
  // Interrupt 1 to 100
  code1.AddValue(Encode(kTestOp_IST, CpuCore::R0, CpuCore::R1));
  code1.AddValue(Encode(kTestOp_EI));
  code1.AddValue(Encode(kTestOp_HALT));
  code1.AddValue(Encode(kTestOp_HALT));
  // Interrupt 1, counting in R3
  code1.SetAddress(100);
  code1.AddValue(Encode(kTestOp_ADDI, CpuCore::R3));
  code1.AddValue(Encode(kTestOp_IRET));

  GetState(1).ResetCore(
      {.mb = CpuCore::Banks().SetCode(1).SetStack(1).ToWord()});
  ExecuteUntilHalt(1);
  GetState(0).ResetCore();
  ASSERT_TRUE(ExecuteUntilIp(0, ip0));

  // Core 1 is stuck in kHandleInterrupt while the test holds its lock, and
  // core 0 has interrupts disabled, so the interrupt stays pending on both.
  auto lock = GetState(1).core.RequestLock();
  ASSERT_TRUE(lock->IsLocked());
  EXPECT_EQ(GetProcessor().RaiseSharedInterrupt(1), 0b11);
  Execute(1);
  EXPECT_EQ(GetState(1).core.GetState(), CpuCore::State::kHandleInterrupt);
  EXPECT_EQ(GetState(0).core.GetSharedInterrupts(), 1u << 1);
  EXPECT_EQ(GetState(1).core.GetSharedInterrupts(), 1u << 1);

  // Core 0 enables interrupts and takes it from core 1.
  ExecuteUntilHalt(0);
  EXPECT_EQ(GetState(0).r3, 1);
  EXPECT_EQ(GetState(1).core.GetSharedInterrupts(), 0);

  lock = nullptr;
  Execute(10);
  EXPECT_EQ(GetState(1).core.GetState(), CpuCore::State::kIdle);
  EXPECT_EQ(GetState(1).r3, 0);
}

TEST_F(CpuCoreTest, InterruptAddressUsesLowBitsOfIndex) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(33);
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R1)).AddValue(100);
  state.code.AddValue(Encode(kTestOp_IST, CpuCore::R0, CpuCore::R1));
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R2)).AddValue(0xFFE1);
  state.code.AddValue(Encode(kTestOp_ILD, CpuCore::R2, CpuCore::R3));
  state.code.AddValue(Encode(kTestOp_HALT));

  ExecuteUntilHalt();
  EXPECT_EQ(state.core.GetInterruptAddress(1), 100);
  EXPECT_EQ(state.r3, 100);
}

TEST_F(CpuCoreTest, LoadFromInvalidPort) {
  ASSERT_TRUE(Init({.num_ports = 10}));
  CoreState& state = GetState();
  state.ResetCore();

  state.SetRegisters({{CpuCore::R0, 42}, {CpuCore::R1, 24}});

  // Main program
  state.code.AddValue(Encode(kTestOp_PLDS, 10, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_PLDS, 11, CpuCore::R1));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip = state.code.GetAddress();

  // Execute code
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r0, 42);
  EXPECT_EQ(state.st, 0);

  auto lock = state.core.RequestLock();
  while (!lock->IsLocked()) {
    Execute(1);
  }
  state.core.SetWordRegister(*lock, CpuCore::ST, CpuCore::ZSCO);
  lock.reset();

  // A missing port is never ready to read, so S is cleared.
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r1, 24);
  EXPECT_EQ(state.st, CpuCore::Z | CpuCore::C | CpuCore::O);

  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, end_ip);
}

TEST_F(CpuCoreTest, LoadFromPortOnlyChangesFlagS) {
  ASSERT_TRUE(Init({.num_ports = 2}));
  CoreState& state = GetState();
  state.ResetCore();

  // Initialize processor
  state.SetRegisters(
      {{CpuCore::ST, CpuCore::ZSCOI}, {CpuCore::R0, 100}, {CpuCore::R1, 100}});
  auto lock = LockPort(0);
  GetPort(0).StoreWord(*lock, 0, 42);
  EXPECT_EQ(GetPort(0).GetStatus(), 0);
  lock = LockPort(1);
  GetPort(1).StoreWord(*lock, Port::S, 24);
  EXPECT_EQ(GetPort(1).GetStatus(), 1);
  lock.reset();

  // Main program
  state.code.AddValue(Encode(kTestOp_PLDS, 0, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_PLDS, 1, CpuCore::R1));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip = state.code.GetAddress();

  // Execute code
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r0, 42);
  EXPECT_EQ(state.st, CpuCore::I | CpuCore::Z | CpuCore::C | CpuCore::O);

  lock = state.core.RequestLock();
  while (!lock->IsLocked()) {
    Execute(1);
  }
  state.core.SetWordRegister(*lock, CpuCore::ST, 0);
  lock.reset();

  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r1, 24);
  EXPECT_EQ(state.st, CpuCore::S);

  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, end_ip);
}

TEST_F(CpuCoreTest, LoadWordFromPortMode0) {
  ASSERT_TRUE(Init({.num_ports = 2}));
  CoreState& state = GetState();
  state.ResetCore();

  // Initialize processor
  auto lock = LockPort(0);
  GetPort(0).StoreWord(*lock, 0, 1);
  EXPECT_EQ(GetPort(0).GetStatus(), 0);
  lock = LockPort(1);
  GetPort(1).StoreWord(*lock, Port::S, 0xFFFF);
  EXPECT_EQ(GetPort(1).GetStatus(), 1);
  lock.reset();

  // Main program
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(0);
  state.code.AddValue(Encode(kTestOp_PLD, 0, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(1);
  state.code.AddValue(Encode(kTestOp_PLD, 0, CpuCore::R1));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip = state.code.GetAddress();

  // Execute code
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r0, 1);
  EXPECT_EQ(state.st, 0);
  EXPECT_EQ(GetPort(0).GetAddress(), 0);
  EXPECT_EQ(GetPort(0).GetStatus(), 0);

  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r1, 0xFFFF);
  EXPECT_EQ(state.st, CpuCore::S);
  EXPECT_EQ(GetPort(1).GetAddress(), 0);
  EXPECT_EQ(GetPort(1).GetStatus(), 1);

  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, end_ip);
}

TEST_F(CpuCoreTest, LoadWordFromPortModeS) {
  ASSERT_TRUE(Init({.num_ports = 2}));
  CoreState& state = GetState();
  state.ResetCore();

  // Initialize processor
  auto lock = LockPort(0);
  GetPort(0).StoreWord(*lock, 0, 1);
  EXPECT_EQ(GetPort(0).GetStatus(), 0);
  lock = LockPort(1);
  GetPort(1).StoreWord(*lock, Port::S, 0xFFFF);
  EXPECT_EQ(GetPort(1).GetStatus(), 1);
  lock.reset();

  // Main program
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(0);
  state.code.AddValue(Encode(kTestOp_PLD, Port::S, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(1);
  state.code.AddValue(Encode(kTestOp_PLD, Port::S, CpuCore::R1));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip = state.code.GetAddress();

  // Execute code
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r0, 1);
  EXPECT_EQ(state.st, 0);
  EXPECT_EQ(GetPort(0).GetAddress(), 0);
  EXPECT_EQ(GetPort(0).GetStatus(), 0);

  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r1, 0xFFFF);
  EXPECT_EQ(state.st, CpuCore::S);
  EXPECT_EQ(GetPort(1).GetAddress(), 0);
  EXPECT_EQ(GetPort(1).GetStatus(), 0);

  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, end_ip);
}

TEST_F(CpuCoreTest, LoadWordFromPortModeA) {
  ASSERT_TRUE(Init({.num_ports = 2}));
  CoreState& state = GetState();
  state.ResetCore();

  // Initialize processor
  auto lock = LockPort(0);
  GetPort(0).StoreWord(*lock, 0, 1);
  EXPECT_EQ(GetPort(0).GetStatus(), 0);
  lock = LockPort(1);
  GetPort(1).StoreWord(*lock, Port::S, 0xFFFF);
  EXPECT_EQ(GetPort(1).GetStatus(), 1);
  lock.reset();

  // Main program
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(0);
  state.code.AddValue(Encode(kTestOp_PLD, Port::A, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(1);
  state.code.AddValue(Encode(kTestOp_PLD, Port::A, CpuCore::R1));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip = state.code.GetAddress();

  // Execute code
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r0, 1);
  EXPECT_EQ(state.st, 0);
  EXPECT_EQ(GetPort(0).GetAddress(), 1);
  EXPECT_EQ(GetPort(0).GetStatus(), 0);

  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r1, 0xFFFF);
  EXPECT_EQ(state.st, CpuCore::S);
  EXPECT_EQ(GetPort(1).GetAddress(), 1);
  EXPECT_EQ(GetPort(1).GetStatus(), 1);

  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, end_ip);
}

TEST_F(CpuCoreTest, LoadWordFromPortModeT) {
  ASSERT_TRUE(Init({.num_ports = 2}));
  CoreState& state = GetState();
  state.ResetCore();

  // Initialize processor
  auto lock = LockPort(0);
  GetPort(0).StoreWord(*lock, 0, 1);
  EXPECT_EQ(GetPort(0).GetStatus(), 0);
  lock = LockPort(1);
  GetPort(1).StoreWord(*lock, Port::S, 0xFFFF);
  EXPECT_EQ(GetPort(1).GetStatus(), 1);
  lock.reset();

  // Main program
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(0);
  state.code.AddValue(Encode(kTestOp_PLD, Port::T, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(1);
  state.code.AddValue(Encode(kTestOp_PLD, Port::T, CpuCore::R1));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip = state.code.GetAddress();

  // Execute code
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r0, 0);
  EXPECT_EQ(state.st, 0);
  EXPECT_EQ(GetPort(0).GetAddress(), 0);
  EXPECT_EQ(GetPort(0).GetStatus(), 0);

  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r1, 0xFFFF);
  EXPECT_EQ(state.st, CpuCore::S);
  EXPECT_EQ(GetPort(1).GetAddress(), 0);
  EXPECT_EQ(GetPort(1).GetStatus(), 1);

  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, end_ip);
}

TEST_F(CpuCoreTest, LoadWordFromPortModeTSA) {
  ASSERT_TRUE(Init({.num_ports = 3}));
  CoreState& state = GetState();
  state.ResetCore();

  // Initialize processor
  auto lock = LockPort(0);
  GetPort(0).StoreWord(*lock, 0, 1);
  EXPECT_EQ(GetPort(0).GetStatus(), 0);
  lock = LockPort(1);
  GetPort(1).StoreWord(*lock, Port::S, 0xFFFF);
  EXPECT_EQ(GetPort(1).GetStatus(), 1);
  lock = LockPort(2);
  GetPort(2).StoreWord(*lock, Port::S, 42);
  EXPECT_EQ(GetPort(2).GetStatus(), 1);
  lock.reset();

  // Main program
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(0);
  state.code.AddValue(
      Encode(kTestOp_PLD, Port::T | Port::S | Port::A, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(1);
  state.code.AddValue(
      Encode(kTestOp_PLD, Port::T | Port::S | Port::A, CpuCore::R1));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(2);
  state.code.AddValue(
      Encode(kTestOp_PLD, Port::T | Port::S | Port::A, CpuCore::R1));
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip = state.code.GetAddress();

  // Execute code
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.r0, 0);
  EXPECT_EQ(state.st, 0);
  EXPECT_EQ(GetPort(0).GetAddress(), 0);
  EXPECT_EQ(GetPort(0).GetStatus(), 0);

  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.r1, 0xFFFF);
  EXPECT_EQ(state.st, CpuCore::S);
  EXPECT_EQ(GetPort(1).GetAddress(), 1);
  EXPECT_EQ(GetPort(1).GetStatus(), 0);

  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.r1, 42);
  EXPECT_EQ(state.st, CpuCore::S);
  EXPECT_EQ(GetPort(1).GetAddress(), 1);
  EXPECT_EQ(GetPort(1).GetStatus(), 0);

  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, end_ip);
}

TEST_F(CpuCoreTest, StoreToInvalidPort) {
  ASSERT_TRUE(Init({.num_ports = 10}));
  CoreState& state = GetState();
  state.ResetCore();

  // Main program
  state.code.AddValue(Encode(kTestOp_PSTS, 10, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_PSTS, 11, CpuCore::R1));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip = state.code.GetAddress();

  // A missing port is never ready to write, so S is set.
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.st, CpuCore::S);

  auto lock = state.core.RequestLock();
  while (!lock->IsLocked()) {
    Execute(1);
  }
  state.core.SetWordRegister(*lock, CpuCore::ST,
                             CpuCore::Z | CpuCore::C | CpuCore::O);
  lock.reset();

  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.st, CpuCore::ZSCO);

  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, end_ip);
}

TEST_F(CpuCoreTest, StoreToPortOnlyChangesFlagS) {
  ASSERT_TRUE(Init({.num_ports = 2}));
  CoreState& state = GetState();
  state.ResetCore();

  // Initialize processor
  state.SetRegisters(
      {{CpuCore::ST, CpuCore::ZSCOI}, {CpuCore::R0, 42}, {CpuCore::R1, 24}});
  auto lock = LockPort(0);
  GetPort(0).StoreWord(*lock, 0, 100);
  EXPECT_EQ(GetPort(0).GetStatus(), 0);
  lock = LockPort(1);
  GetPort(1).StoreWord(*lock, Port::S, 100);
  EXPECT_EQ(GetPort(1).GetStatus(), 1);
  lock.reset();

  // Main program
  state.code.AddValue(Encode(kTestOp_PSTS, 0, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_PSTS, 1, CpuCore::R1));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip = state.code.GetAddress();

  // Execute code
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.st, CpuCore::I | CpuCore::Z | CpuCore::C | CpuCore::O);
  EXPECT_EQ(GetPort(0).GetStatus(), 1);
  EXPECT_EQ(GetPort(0).GetValue(0), 42);

  lock = state.core.RequestLock();
  while (!lock->IsLocked()) {
    Execute(1);
  }
  state.core.SetWordRegister(*lock, CpuCore::ST, 0);
  lock.reset();

  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.st, CpuCore::S);
  EXPECT_EQ(GetPort(1).GetStatus(), 1);
  EXPECT_EQ(GetPort(1).GetValue(0), 24);

  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, end_ip);
}

TEST_F(CpuCoreTest, StoreWordToPortMode0) {
  ASSERT_TRUE(Init({.num_ports = 2}));
  CoreState& state = GetState();
  state.ResetCore();

  // Initialize processor
  state.SetRegisters({{CpuCore::R0, 1}, {CpuCore::R1, 0xFFFF}});
  auto lock = LockPort(0);
  GetPort(0).StoreWord(*lock, 0, 100);
  EXPECT_EQ(GetPort(0).GetStatus(), 0);
  lock = LockPort(1);
  GetPort(1).StoreWord(*lock, Port::S, 100);
  EXPECT_EQ(GetPort(1).GetStatus(), 1);
  lock.reset();

  // Main program
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(0);
  state.code.AddValue(Encode(kTestOp_PST, 0, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(1);
  state.code.AddValue(Encode(kTestOp_PST, 0, CpuCore::R1));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip = state.code.GetAddress();

  // Execute code
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.st, 0);
  EXPECT_EQ(GetPort(0).GetAddress(), 0);
  EXPECT_EQ(GetPort(0).GetStatus(), 0);
  EXPECT_EQ(GetPort(0).GetValue(0), 1);

  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.st, CpuCore::S);
  EXPECT_EQ(GetPort(1).GetAddress(), 0);
  EXPECT_EQ(GetPort(1).GetStatus(), 1);
  EXPECT_EQ(GetPort(1).GetValue(0), 0xFFFF);

  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, end_ip);
}

TEST_F(CpuCoreTest, StoreWordToPortModeA) {
  ASSERT_TRUE(Init({.num_ports = 2}));
  CoreState& state = GetState();
  state.ResetCore();

  // Initialize processor
  state.SetRegisters({{CpuCore::R0, 1}, {CpuCore::R1, 0xFFFF}});
  auto lock = LockPort(0);
  GetPort(0).StoreWord(*lock, 0, 100);
  EXPECT_EQ(GetPort(0).GetStatus(), 0);
  lock = LockPort(1);
  GetPort(1).StoreWord(*lock, Port::S, 100);
  EXPECT_EQ(GetPort(1).GetStatus(), 1);
  lock.reset();

  // Main program
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(0);
  state.code.AddValue(Encode(kTestOp_PST, Port::A, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(1);
  state.code.AddValue(Encode(kTestOp_PST, Port::A, CpuCore::R1));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip = state.code.GetAddress();

  // Execute code
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.st, 0);
  EXPECT_EQ(GetPort(0).GetAddress(), 1);
  EXPECT_EQ(GetPort(0).GetStatus(), 0);
  EXPECT_EQ(GetPort(0).GetValue(0), 1);

  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.st, CpuCore::S);
  EXPECT_EQ(GetPort(1).GetAddress(), 1);
  EXPECT_EQ(GetPort(1).GetStatus(), 1);
  EXPECT_EQ(GetPort(1).GetValue(0), 0xFFFF);

  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, end_ip);
}

TEST_F(CpuCoreTest, StoreWordToPortModeS) {
  ASSERT_TRUE(Init({.num_ports = 2}));
  CoreState& state = GetState();
  state.ResetCore();

  // Initialize processor
  state.SetRegisters({{CpuCore::R0, 1}, {CpuCore::R1, 0xFFFF}});
  auto lock = LockPort(0);
  GetPort(0).StoreWord(*lock, 0, 100);
  EXPECT_EQ(GetPort(0).GetStatus(), 0);
  lock = LockPort(1);
  GetPort(1).StoreWord(*lock, Port::S, 100);
  EXPECT_EQ(GetPort(1).GetStatus(), 1);
  lock.reset();

  // Main program
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(0);
  state.code.AddValue(Encode(kTestOp_PST, Port::S, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(1);
  state.code.AddValue(Encode(kTestOp_PST, Port::S, CpuCore::R1));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip = state.code.GetAddress();

  // Execute code
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.st, 0);
  EXPECT_EQ(GetPort(0).GetAddress(), 0);
  EXPECT_EQ(GetPort(0).GetStatus(), 1);
  EXPECT_EQ(GetPort(0).GetValue(0), 1);

  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.st, CpuCore::S);
  EXPECT_EQ(GetPort(1).GetAddress(), 0);
  EXPECT_EQ(GetPort(1).GetStatus(), 1);
  EXPECT_EQ(GetPort(1).GetValue(0), 0xFFFF);

  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, end_ip);
}

TEST_F(CpuCoreTest, StoreWordToPortModeT) {
  ASSERT_TRUE(Init({.num_ports = 2}));
  CoreState& state = GetState();
  state.ResetCore();

  // Initialize processor
  state.SetRegisters({{CpuCore::R0, 1}, {CpuCore::R1, 0xFFFF}});
  auto lock = LockPort(0);
  GetPort(0).StoreWord(*lock, 0, 100);
  EXPECT_EQ(GetPort(0).GetStatus(), 0);
  lock = LockPort(1);
  GetPort(1).StoreWord(*lock, Port::S, 100);
  EXPECT_EQ(GetPort(1).GetStatus(), 1);
  lock.reset();

  // Main program
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(0);
  state.code.AddValue(Encode(kTestOp_PST, Port::T, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(1);
  state.code.AddValue(Encode(kTestOp_PST, Port::T, CpuCore::R1));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip = state.code.GetAddress();

  // Execute code
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.st, 0);
  EXPECT_EQ(GetPort(0).GetAddress(), 0);
  EXPECT_EQ(GetPort(0).GetStatus(), 0);
  EXPECT_EQ(GetPort(0).GetValue(0), 1);

  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.st, CpuCore::S);
  EXPECT_EQ(GetPort(1).GetAddress(), 0);
  EXPECT_EQ(GetPort(1).GetStatus(), 1);
  EXPECT_EQ(GetPort(1).GetValue(0), 100);

  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, end_ip);
}

TEST_F(CpuCoreTest, StoreWordToPortModeTSA) {
  ASSERT_TRUE(Init({.num_ports = 3}));
  CoreState& state = GetState();
  state.ResetCore();

  // Initialize processor
  state.SetRegisters(
      {{CpuCore::R0, 1}, {CpuCore::R1, 0xFFFF}, {CpuCore::R2, 42}});
  auto lock = LockPort(0);
  GetPort(0).StoreWord(*lock, 0, 100);
  EXPECT_EQ(GetPort(0).GetStatus(), 0);
  lock = LockPort(1);
  GetPort(1).StoreWord(*lock, Port::S, 100);
  EXPECT_EQ(GetPort(1).GetStatus(), 1);
  lock = LockPort(2);
  GetPort(2).StoreWord(*lock, 0, 100);
  EXPECT_EQ(GetPort(2).GetStatus(), 0);
  lock.reset();

  // Main program
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(0);
  state.code.AddValue(
      Encode(kTestOp_PST, Port::T | Port::S | Port::A, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(1);
  state.code.AddValue(
      Encode(kTestOp_PST, Port::T | Port::S | Port::A, CpuCore::R1));
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(2);
  state.code.AddValue(
      Encode(kTestOp_PST, Port::T | Port::S | Port::A, CpuCore::R2));
  const uint16_t ip3 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip = state.code.GetAddress();

  // Execute code
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.st, 0);
  EXPECT_EQ(GetPort(0).GetAddress(), 1);
  EXPECT_EQ(GetPort(0).GetStatus(), 1);
  EXPECT_EQ(GetPort(0).GetValue(0), 1);

  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state.st, CpuCore::S);
  EXPECT_EQ(GetPort(1).GetAddress(), 0);
  EXPECT_EQ(GetPort(1).GetStatus(), 1);
  EXPECT_EQ(GetPort(1).GetValue(0), 100);

  ASSERT_TRUE(ExecuteUntilIp(ip3));
  EXPECT_EQ(state.st, 0);
  EXPECT_EQ(GetPort(2).GetAddress(), 1);
  EXPECT_EQ(GetPort(2).GetStatus(), 1);
  EXPECT_EQ(GetPort(2).GetValue(0), 42);

  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, end_ip);
}

TEST_F(CpuCoreTest, LockPortBlocksCpuCore) {
  ASSERT_TRUE(Init({.num_ports = 2}));
  CoreState& state = GetState();
  state.ResetCore();

  // Initialize processor
  state.SetRegisters({{CpuCore::R0, 42}, {CpuCore::R1, 24}});
  auto lock = LockPort(0);
  GetPort(0).StoreWord(*lock, 0, 100);
  lock = LockPort(1);
  GetPort(1).StoreWord(*lock, 0, 100);
  lock.reset();

  // Main program
  state.code.AddValue(Encode(kTestOp_PSTS, 0, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_PSTS, 1, CpuCore::R1));
  const uint16_t blocked_ip = state.code.GetAddress();
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip = state.code.GetAddress();

  // Lock port 1, which should not effect writing to port 0
  lock = LockPort(1);

  // Execute code
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(GetPort(0).GetValue(0), 42);

  ASSERT_TRUE(ExecuteUntilIp(blocked_ip));
  EXPECT_EQ(GetPort(1).GetValue(0), 100);
  for (int i = 0; i < 10; ++i) {
    Execute(1);
  }
  EXPECT_EQ(state.ip, blocked_ip);
  EXPECT_EQ(GetPort(1).GetValue(0), 100);

  // Reset port 1 lock, which allows the CpuCore to continue
  lock.reset();

  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(GetPort(1).GetValue(0), 24);

  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, end_ip);
}

// Core 0 sends on its port to core 1, and core 1 receives on its port from
// core 0, which are different port numbers for the same mailbox.
TEST_F(CpuCoreTest, MailboxSendsToAnotherCore) {
  ASSERT_TRUE(Init({.num_cores = 2, .num_memory_banks = 2}));
  CoreState& state0 = GetState(0);
  CoreState& state1 = GetState(1);
  MemAccessor mem0 = GetMemory(0);
  MemAccessor mem1 = GetMemory(1);

  mem0.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(kMailboxSendPort + 1);
  mem0.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(42);
  mem0.AddValue(Encode(kTestOp_PST, Port::T | Port::S, CpuCore::R0));
  mem0.AddValue(Encode(kTestOp_HALT));
  mem1.AddValue(Encode(kTestOp_LV, CpuCore::R7))
      .AddValue(kMailboxReceivePort + 0);
  mem1.AddValue(Encode(kTestOp_PLD, Port::T | Port::S, CpuCore::R0));
  mem1.AddValue(Encode(kTestOp_HALT));

  state0.ResetCore();
  ExecuteUntilHalt(0);
  EXPECT_EQ(state0.st & CpuCore::S, 0);  // The mailbox was empty
  Port& mailbox = GetMailbox(0, 1);
  EXPECT_EQ(mailbox.GetValue(0), 42);
  EXPECT_EQ(mailbox.GetStatus(), 1);
  EXPECT_EQ(GetMailbox(1, 0).GetStatus(), 0);

  state1.ResetCore({.mb = CpuCore::Banks().SetCode(1).ToWord()});
  ExecuteUntilHalt(1);
  EXPECT_EQ(state1.r0, 42);
  EXPECT_EQ(state1.st & CpuCore::S, CpuCore::S);  // The mailbox was full
  EXPECT_EQ(mailbox.GetStatus(), 0);
}

// The same port number is a different mailbox on each core: core 0's port to
// core 1 is the mailbox from core 0 to core 1, but core 1's is the mailbox from
// core 1 to itself, which it receives from on its port from core 1.
TEST_F(CpuCoreTest, MailboxPortNumbersAreFromEachCoresSide) {
  ASSERT_TRUE(Init({.num_cores = 2, .num_memory_banks = 2}));
  CoreState& state0 = GetState(0);
  CoreState& state1 = GetState(1);
  MemAccessor mem0 = GetMemory(0);
  MemAccessor mem1 = GetMemory(1);

  mem0.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(kMailboxSendPort + 1);
  mem0.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(10);
  mem0.AddValue(Encode(kTestOp_PST, Port::S, CpuCore::R0));
  mem0.AddValue(Encode(kTestOp_HALT));
  mem1.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(kMailboxSendPort + 1);
  mem1.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(11);
  mem1.AddValue(Encode(kTestOp_PST, Port::S, CpuCore::R0));
  mem1.AddValue(Encode(kTestOp_LV, CpuCore::R7))
      .AddValue(kMailboxReceivePort + 1);
  mem1.AddValue(Encode(kTestOp_PLD, Port::T | Port::S, CpuCore::R1));
  mem1.AddValue(Encode(kTestOp_HALT));

  state0.ResetCore();
  ExecuteUntilHalt(0);
  state1.ResetCore({.mb = CpuCore::Banks().SetCode(1).ToWord()});
  ExecuteUntilHalt(1);

  EXPECT_EQ(GetMailbox(0, 1).GetValue(0), 10);
  EXPECT_EQ(GetMailbox(0, 1).GetStatus(), 1);
  Port& own_mailbox = GetMailbox(1, 1);
  EXPECT_EQ(own_mailbox.GetValue(0), 11);
  EXPECT_EQ(own_mailbox.GetStatus(), 0);
  EXPECT_EQ(state1.r1, 11);
  EXPECT_EQ(state1.st & CpuCore::S, CpuCore::S);
}

// Mailboxes to and from cores the processor doesn't have, and port numbers
// past the mailboxes, are never ready, like any port that doesn't exist.
// Mailboxes don't need configured ports, so this processor has none.
TEST_F(CpuCoreTest, MissingMailboxesAreNeverReady) {
  ASSERT_TRUE(Init({.num_cores = 2}));
  CoreState& state = GetState();
  state.ResetCore();

  struct MissingPort {
    uint16_t port;
    uint16_t load_ip = 0;
    uint16_t store_ip = 0;
  };
  std::vector<MissingPort> missing_ports = {
      {kMailboxSendPort + 2},
      {kMailboxSendPort + 7},
      {kMailboxReceivePort + 2},
      {kMailboxReceivePort + 7},
      {kMailboxReceivePort + kMaxCores},
      {0x1FF},
      {0x200},
      {0xFFFF},
  };
  for (MissingPort& missing : missing_ports) {
    state.code.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(missing.port);
    state.code.AddValue(Encode(kTestOp_PLD, Port::S, CpuCore::R0));
    missing.load_ip = state.code.AddNopGetAddress();
    state.code.AddValue(Encode(kTestOp_PST, Port::S, CpuCore::R0));
    missing.store_ip = state.code.AddNopGetAddress();
  }
  state.code.AddValue(Encode(kTestOp_HALT));

  for (const MissingPort& missing : missing_ports) {
    ASSERT_TRUE(ExecuteUntilIp(missing.load_ip));
    EXPECT_EQ(state.st & CpuCore::S, 0) << "Port " << missing.port;
    ASSERT_TRUE(ExecuteUntilIp(missing.store_ip));
    EXPECT_EQ(state.st & CpuCore::S, CpuCore::S) << "Port " << missing.port;
  }
  ExecuteUntilHalt();
}

// A mailbox has its own lock, which blocks a core that wants it, but not one
// that wants another mailbox.
TEST_F(CpuCoreTest, LockMailboxBlocksCpuCore) {
  ASSERT_TRUE(Init({.num_cores = 2}));
  CoreState& state = GetState();
  state.ResetCore();
  state.SetRegisters({{CpuCore::R0, 42}});

  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R7))
      .AddValue(kMailboxSendPort);
  state.code.AddValue(Encode(kTestOp_PST, Port::S, CpuCore::R0));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R7))
      .AddValue(kMailboxSendPort + 1);
  state.code.AddValue(Encode(kTestOp_PST, Port::S, CpuCore::R0));
  const uint16_t blocked_ip = state.code.GetAddress();
  const uint16_t ip2 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_HALT));

  auto lock = LockMailbox(0, 1);
  ASSERT_TRUE(lock->IsLocked());

  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(GetMailbox(0, 0).GetValue(0), 42);

  ASSERT_TRUE(ExecuteUntilIp(blocked_ip));
  Execute(10);
  EXPECT_EQ(state.ip, blocked_ip);
  EXPECT_EQ(GetMailbox(0, 1).GetStatus(), 0);

  lock.reset();
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(GetMailbox(0, 1).GetValue(0), 42);
  EXPECT_EQ(GetMailbox(0, 1).GetStatus(), 1);
  ExecuteUntilHalt();
}

// A mailbox's one lock blocks both of its cores, each on its own port number
// for it: core 0 sending to core 1, and core 1 receiving from core 0.
TEST_F(CpuCoreTest, LockedMailboxBlocksBothOfItsCores) {
  ASSERT_TRUE(Init({.num_cores = 2, .num_memory_banks = 2}));
  CoreState& state0 = GetState(0);
  CoreState& state1 = GetState(1);
  MemAccessor mem0 = GetMemory(0);
  MemAccessor mem1 = GetMemory(1);

  mem0.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(kMailboxSendPort + 1);
  mem0.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(42);
  mem0.AddValue(Encode(kTestOp_PST, Port::T | Port::S, CpuCore::R0));
  const uint16_t blocked_ip0 = mem0.GetAddress();
  mem0.AddValue(Encode(kTestOp_HALT));
  mem1.AddValue(Encode(kTestOp_LV, CpuCore::R7))
      .AddValue(kMailboxReceivePort + 0);
  mem1.AddValue(Encode(kTestOp_PLD, Port::T | Port::S, CpuCore::R1));
  const uint16_t blocked_ip1 = mem1.GetAddress();
  mem1.AddValue(Encode(kTestOp_HALT));

  auto lock = LockMailbox(0, 1);
  ASSERT_TRUE(lock->IsLocked());
  state0.ResetCore();
  state1.ResetCore({.mb = CpuCore::Banks().SetCode(1).ToWord()});
  ASSERT_TRUE(ExecuteUntilIp(0, blocked_ip0));
  ASSERT_TRUE(ExecuteUntilIp(1, blocked_ip1));
  Execute(10);
  EXPECT_EQ(state0.ip, blocked_ip0);
  EXPECT_EQ(state1.ip, blocked_ip1);
  EXPECT_EQ(GetMailbox(0, 1).GetStatus(), 0);

  lock.reset();
  ExecuteUntilHalt(0);
  ExecuteUntilHalt(1);
}

TEST_F(CpuCoreTest, SelfCoreOp) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  // Initialize processor
  state.SetRegisters({{CpuCore::R0, 1000},
                      {CpuCore::R1, 1001},
                      {CpuCore::R2, 1002},
                      {CpuCore::R3, 1003},
                      {CpuCore::R4, 1004},
                      {CpuCore::R5, 1005},
                      {CpuCore::R6, 1006},
                      {CpuCore::R7, 1007}});

  // Main program
  state.code.AddValue(Encode(kTestOp_CSELF));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip = state.code.GetAddress();

  // Execute code
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.mb, CpuCore::Banks().SetData(1).SetExtra(2).ToWord());
  EXPECT_EQ(state.r0, 1000);
  EXPECT_EQ(state.r1, 1005);
  EXPECT_EQ(state.r2, 1002);
  EXPECT_EQ(state.r3, 1007);
  EXPECT_EQ(state.r4, 1000);
  EXPECT_EQ(state.r5, 1005);
  EXPECT_EQ(state.r6, 1002);
  EXPECT_EQ(state.r7, 1007);
  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, end_ip);
}

TEST_F(CpuCoreTest, ModifyOtherCore) {
  ASSERT_TRUE(Init({.num_cores = 2, .num_memory_banks = 2}));
  CoreState& state0 = GetState(0);
  CoreState& state1 = GetState(1);
  state0.ResetCore();
  state1.ResetCore({.mb = CpuCore::Banks().SetCode(1).ToWord()});
  MemAccessor mem0 = GetMemory();
  MemAccessor mem1 = GetMemory(1);

  // Initialize processor
  state0.SetRegisters({{CpuCore::R0, 1000},
                       {CpuCore::R1, 1001},
                       {CpuCore::R2, 1002},
                       {CpuCore::R3, 1003},
                       {CpuCore::R6, 1}});
  state1.SetRegisters({{CpuCore::R0, 2000},
                       {CpuCore::R1, 2001},
                       {CpuCore::R2, 2002},
                       {CpuCore::R3, 2003}});

  // Main program
  mem0.AddValue(Encode(kTestOp_CLD, CpuCore::R0, CpuCore::R2));
  mem0.AddValue(Encode(kTestOp_CST, CpuCore::R1, CpuCore::R3));
  mem0.AddValue(Encode(kTestOp_CBK, CpuCore::CODE, 2));
  mem0.AddValue(Encode(kTestOp_CBK, CpuCore::STACK, 3));
  mem0.AddValue(Encode(kTestOp_CBK, CpuCore::DATA, 4));
  mem0.AddValue(Encode(kTestOp_CBK, CpuCore::EXTRA, 5));
  mem0.AddValue(Encode(kTestOp_CBK, CpuCore::EXTRA, 16));
  mem0.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip0 = mem0.GetAddress();

  mem1.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip1 = mem1.GetAddress();

  // Execute code
  ExecuteUntilHalt();
  EXPECT_EQ(state0.ip, end_ip0);
  EXPECT_EQ(state0.mb, 0);
  EXPECT_EQ(state0.r0, 1000);
  EXPECT_EQ(state0.r1, 1001);
  EXPECT_EQ(state0.r2, 2000);
  EXPECT_EQ(state0.r3, 1003);
  EXPECT_EQ(state1.ip, end_ip1);
  EXPECT_EQ(
      state1.mb,
      CpuCore::Banks().SetCode(2).SetStack(3).SetData(4).SetExtra(5).ToWord());
  EXPECT_EQ(state1.r0, 2000);
  EXPECT_EQ(state1.r1, 1003);
  EXPECT_EQ(state1.r2, 2002);
  EXPECT_EQ(state1.r3, 2003);
}

TEST_F(CpuCoreTest, ModifySelfWithCbk) {
  ASSERT_TRUE(Init({.num_memory_banks = 2}));
  CoreState& state = GetState();
  state.ResetCore();

  // Initialize processor
  state.SetRegisters({{CpuCore::R0, 1000},
                      {CpuCore::R1, 1001},
                      {CpuCore::R2, 1002},
                      {CpuCore::R3, 1003},
                      {CpuCore::R6, 0xFFFF}});

  // Main program
  state.code.AddValue(Encode(kTestOp_CLD, CpuCore::R0, CpuCore::R2));
  state.code.AddValue(Encode(kTestOp_CST, CpuCore::R1, CpuCore::R3));
  state.code.AddValue(Encode(kTestOp_CBK, CpuCore::STACK, 3));
  state.code.AddValue(Encode(kTestOp_CBK, CpuCore::DATA, 4));
  state.code.AddValue(Encode(kTestOp_CBK, CpuCore::EXTRA, 5));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute code
  ExecuteUntilHalt();
  EXPECT_EQ(
      state.mb,
      CpuCore::Banks().SetCode(0).SetStack(3).SetData(4).SetExtra(5).ToWord());
  EXPECT_EQ(state.r0, 1000);
  EXPECT_EQ(state.r1, 1003);
  EXPECT_EQ(state.r2, 1000);
  EXPECT_EQ(state.r3, 1003);
}

TEST_F(CpuCoreTest, CstWritesStatusFlagsOfOtherCore) {
  // Core 1 is left idle.
  ASSERT_TRUE(Init({.num_cores = 2}));
  CoreState& state0 = GetState(0);
  CoreState& state1 = GetState(1);
  state0.ResetCore();
  state0.SetRegisters({{CpuCore::R1, 0xFF00 | CpuCore::C | CpuCore::O},
                       {CpuCore::R2, 0},
                       {CpuCore::R6, 1}});
  state1.SetRegisters({{CpuCore::ST, CpuCore::Z | CpuCore::S}});

  // Only the low byte is written, so the control flags are kept.
  state0.code.AddValue(Encode(kTestOp_CSTST, CpuCore::R1));
  const uint16_t ip1 = state0.code.AddNopGetAddress();
  state0.code.AddValue(Encode(kTestOp_CSTST, CpuCore::R2));
  const uint16_t ip2 = state0.code.AddNopGetAddress();

  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state1.st, CpuCore::C | CpuCore::O);
  ASSERT_TRUE(ExecuteUntilIp(ip2));
  EXPECT_EQ(state1.st, 0);
  EXPECT_EQ(state0.st, 0);
}

TEST_F(CpuCoreTest, CstWritesStatusFlagsOfSelf) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();
  state.SetRegisters({{CpuCore::ST, CpuCore::Z | CpuCore::S},
                      {CpuCore::R1, 0xFF00 | CpuCore::C | CpuCore::O},
                      {CpuCore::R6, 0xFFFF}});

  // The flags are the ones the instruction ends with, and the control flags
  // are kept.
  state.code.AddValue(Encode(kTestOp_CSTST, CpuCore::R1));
  const uint16_t ip1 = state.code.AddNopGetAddress();

  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.st, CpuCore::C | CpuCore::O);
}

TEST_F(CpuCoreTest, SelfCoreInterrupt) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  // Main program
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(100);
  state.code.AddValue(Encode(kTestOp_CINT, CpuCore::R0, CpuCore::R1))
      .AddValue(0)
      .AddValue(7);
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip = state.code.GetAddress();

  // Execute code
  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, end_ip);
  EXPECT_EQ(state.core.GetInterrupts(), 1 << 7);
  EXPECT_EQ(state.core.GetInterruptAddress(7), 100);
  EXPECT_EQ(state.r1, 100);
}

TEST_F(CpuCoreTest, OtherCoreInterrupt) {
  ASSERT_TRUE(Init({.num_cores = 2}));
  CoreState& state0 = GetState(0);
  CoreState& state1 = GetState(1);
  state0.ResetCore();
  state1.ResetCore();

  state1.SetRegisters({{CpuCore::IP, 100}});

  // Core 0 program
  state0.code.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(100);
  state0.code.AddValue(Encode(kTestOp_CINT, CpuCore::R0, CpuCore::R1))
      .AddValue(1)
      .AddValue(7);
  state0.code.AddValue(Encode(kTestOp_LV, CpuCore::R2)).AddValue(200);
  state0.code.AddValue(Encode(kTestOp_CINT, CpuCore::R2, CpuCore::R3))
      .AddValue(2)
      .AddValue(8);
  state0.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip0 = state0.code.GetAddress();

  // Core 1 program
  state1.code.SetAddress(100);
  state1.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip1 = state1.code.GetAddress();

  // Execute code
  ExecuteUntilHalt();
  EXPECT_EQ(state1.ip, end_ip1);
  EXPECT_EQ(state0.ip, end_ip0);
  EXPECT_EQ(state1.core.GetInterrupts(), 1 << 7);
  EXPECT_EQ(state1.core.GetInterruptAddress(7), 100);
  EXPECT_EQ(state0.r1, 100);
  EXPECT_EQ(state0.r3, 0);
}

TEST_F(CpuCoreTest, CbkLeavesWaitOnOtherCore) {
  ASSERT_TRUE(Init({.num_cores = 2, .num_memory_banks = 3}));
  CoreState& state0 = GetState(0);
  CoreState& state1 = GetState(1);
  state0.ResetCore();
  state1.ResetCore({.mb = CpuCore::Banks().SetCode(1).ToWord()});
  MemAccessor mem0 = GetMemory(0);
  MemAccessor mem1 = GetMemory(1);
  MemAccessor mem2 = GetMemory(2);

  // Initialize processor
  state0.SetRegisters({{CpuCore::R6, 1}});
  state1.SetRegisters({{CpuCore::ST, CpuCore::ZSCO}, {CpuCore::R0, 2000}});

  // Main program
  mem0.AddValue(Encode(kTestOp_NOP));
  mem0.AddValue(Encode(kTestOp_NOP));
  mem0.AddValue(Encode(kTestOp_NOP));
  const uint16_t blocked_ip0 = mem0.GetAddress();
  mem0.AddValue(Encode(kTestOp_CBK, CpuCore::CODE, 2));
  mem0.AddValue(Encode(kTestOp_NOP));
  const uint16_t nop_ip0 = mem0.GetAddress();
  mem0.AddValue(Encode(kTestOp_HALT));

  mem1.AddValue(Encode(kTestOp_WAIT, CpuCore::R0));
  mem1.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip1 = mem1.GetAddress();

  mem2.AddValue(Encode(kTestOp_WAIT, CpuCore::R0));
  mem2.AddValue(Encode(kTestOp_NOP));
  mem2.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip2 = mem2.GetAddress();
  ASSERT_NE(end_ip1, end_ip2);

  // Execute code
  ASSERT_TRUE(ExecuteUntilIp(blocked_ip0));
  EXPECT_EQ(state1.core.GetState(), CpuCore::State::kWaiting);

  // Only the code bank changes, so core 1 keeps waiting, and then continues
  // in the new code bank.
  ASSERT_TRUE(ExecuteUntilIp(nop_ip0));
  EXPECT_EQ(state1.core.GetState(), CpuCore::State::kWaiting);
  EXPECT_EQ(state1.st, CpuCore::W | CpuCore::Z | CpuCore::S | CpuCore::C);
  EXPECT_EQ(state1.mb, CpuCore::Banks().SetCode(2).ToWord());

  ExecuteUntilHalt(1);
  EXPECT_EQ(state1.ip, end_ip2);
  EXPECT_GE(state1.core.GetCycles(), 2000);
}

TEST_F(CpuCoreTest, CrunEndsWaitOnOtherCore) {
  ASSERT_TRUE(Init({.num_cores = 2, .num_memory_banks = 3}));
  CoreState& state0 = GetState(0);
  CoreState& state1 = GetState(1);
  state0.ResetCore();
  state1.ResetCore({.mb = CpuCore::Banks().SetCode(1).ToWord()});
  MemAccessor mem0 = GetMemory(0);
  MemAccessor mem1 = GetMemory(1);
  MemAccessor mem2 = GetMemory(2);

  // Initialize processor
  state0.SetRegisters({{CpuCore::R6, 1}});
  state1.SetRegisters({{CpuCore::ST, CpuCore::ZSCO}, {CpuCore::R0, 2000}});

  // Main program
  mem0.AddValue(Encode(kTestOp_NOP));
  mem0.AddValue(Encode(kTestOp_NOP));
  mem0.AddValue(Encode(kTestOp_NOP));
  const uint16_t blocked_ip0 = mem0.GetAddress();
  mem0.AddValue(Encode(kTestOp_CBK, CpuCore::CODE, 2));
  mem0.AddValue(Encode(kTestOp_CRUN));
  mem0.AddValue(Encode(kTestOp_NOP));
  const uint16_t nop_ip0 = mem0.GetAddress();
  mem0.AddValue(Encode(kTestOp_NOP));
  mem0.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip0 = mem0.GetAddress();

  mem1.AddValue(Encode(kTestOp_WAIT, CpuCore::R0));
  mem1.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip1 = mem1.GetAddress();

  mem2.AddValue(Encode(kTestOp_WAIT, CpuCore::R0));
  mem2.AddValue(Encode(kTestOp_NOP));
  mem2.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip2 = mem2.GetAddress();
  ASSERT_NE(end_ip1, end_ip2);

  // Execute code
  ASSERT_TRUE(ExecuteUntilIp(blocked_ip0));
  EXPECT_NE(state0.core.GetState(), CpuCore::State::kWaiting);
  EXPECT_EQ(state0.ip, blocked_ip0);
  EXPECT_EQ(state1.core.GetState(), CpuCore::State::kWaiting);
  EXPECT_EQ(state1.st, CpuCore::W | CpuCore::Z | CpuCore::S | CpuCore::C);

  ASSERT_TRUE(ExecuteUntilIp(nop_ip0));
  EXPECT_NE(state1.core.GetState(), CpuCore::State::kWaiting);
  EXPECT_EQ(state1.st, CpuCore::ZSCO);  // The WAIT was ended, so O is set.

  ExecuteUntilHalt();
  EXPECT_EQ(state0.ip, end_ip0);
  EXPECT_EQ(state1.ip, end_ip2);
}

TEST_F(CpuCoreTest, CbkLeavesWaitOnSelf) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  // Initialize processor
  state.SetRegisters({{CpuCore::R0, 1000},
                      {CpuCore::R2, 100},
                      {CpuCore::ST, CpuCore::I | CpuCore::S}});

  // Main program
  state.code.AddValue(Encode(kTestOp_IST, CpuCore::R7, CpuCore::R2));
  state.code.AddValue(Encode(kTestOp_WAIT, CpuCore::R0));
  const uint16_t ip0 = state.code.GetAddress();
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip = state.code.GetAddress();

  state.code.SetAddress(100);
  state.code.AddValue(Encode(kTestOp_CBKS, 0));
  state.code.AddValue(Encode(kTestOp_NOP));
  const uint16_t ip1 = state.code.GetAddress();
  state.code.AddValue(Encode(kTestOp_IRET));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute code
  ASSERT_TRUE(ExecuteUntil(
      [&] { return state.core.GetState() == CpuCore::State::kWaiting; }));
  EXPECT_EQ(state.ip, ip0);
  state.core.RaiseInterrupt(0);
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.st, CpuCore::W);

  // The interrupt returns to the WAIT, which runs to completion.
  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, end_ip);
  EXPECT_EQ(state.st, CpuCore::I | CpuCore::S);
  EXPECT_GE(state.core.GetCycles(), 1000);
}

TEST_F(CpuCoreTest, CrunEndsWaitOnSelf) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  // Initialize processor
  state.SetRegisters({{CpuCore::R0, 1000},
                      {CpuCore::R2, 100},
                      {CpuCore::ST, CpuCore::I | CpuCore::S}});

  // Main program
  state.code.AddValue(Encode(kTestOp_IST, CpuCore::R7, CpuCore::R2));
  state.code.AddValue(Encode(kTestOp_WAIT, CpuCore::R0));
  const uint16_t ip0 = state.code.GetAddress();
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip = state.code.GetAddress();

  state.code.SetAddress(100);
  state.code.AddValue(Encode(kTestOp_CRUNS));
  state.code.AddValue(Encode(kTestOp_NOP));
  const uint16_t ip1 = state.code.GetAddress();
  state.code.AddValue(Encode(kTestOp_IRET));
  state.code.AddValue(Encode(kTestOp_HALT));

  // Execute code
  ASSERT_TRUE(ExecuteUntil(
      [&] { return state.core.GetState() == CpuCore::State::kWaiting; }));
  EXPECT_EQ(state.ip, ip0);
  EXPECT_EQ(state.st, CpuCore::W | CpuCore::I | CpuCore::S);
  state.core.RaiseInterrupt(0);
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.st, 0);

  // The WAIT's flags are on the stack, so O is set when the interrupt returns
  // to it.
  ASSERT_TRUE(ExecuteUntilIp(ip0));
  EXPECT_EQ(state.st, CpuCore::I | CpuCore::S | CpuCore::O);
  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, end_ip);
  EXPECT_EQ(state.st, CpuCore::I | CpuCore::S | CpuCore::O);
  EXPECT_LT(state.core.GetCycles(), 1000);
}

TEST_F(CpuCoreTest, CrunStartsIdleCore) {
  ASSERT_TRUE(Init({.num_cores = 2, .num_memory_banks = 2}));
  CoreState& state0 = GetState(0);
  CoreState& state1 = GetState(1);
  state0.ResetCore({.mb = CpuCore::Banks().SetCode(1).ToWord()});
  MemAccessor mem0 = GetMemory(0);
  MemAccessor mem1 = GetMemory(1);

  // Initialize processor
  state0.SetRegisters({{CpuCore::R6, 1}});

  // Core 1 has never been reset, so it is idle, and runs from address 0 of
  // bank 0 once started. Core 0 runs from bank 1.
  mem0.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(42);
  mem0.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip1 = mem0.GetAddress();
  mem1.AddValue(Encode(kTestOp_CRUN));
  mem1.AddValue(Encode(kTestOp_HALT));

  // Execute code
  EXPECT_EQ(state1.core.GetState(), CpuCore::State::kIdle);
  ExecuteUntilHalt(0);
  ExecuteUntilHalt(1);
  EXPECT_EQ(state1.ip, end_ip1);
  EXPECT_EQ(state1.r0, 42);
  EXPECT_EQ(state1.st, 0);  // Starting an idle core doesn't set N.
}

TEST_F(CpuCoreTest, CrunNotifiesRunningCore) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  // Initialize processor
  state.SetRegisters({{CpuCore::R0, 1000}, {CpuCore::ST, CpuCore::S}});

  // Main program
  state.code.AddValue(Encode(kTestOp_CRUNS));
  const uint16_t ip0 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_WAIT, CpuCore::R0));
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip = state.code.GetAddress();

  // Execute code
  ASSERT_TRUE(ExecuteUntilIp(ip0));
  EXPECT_EQ(state.st, CpuCore::N | CpuCore::S);

  // The WAIT clears N, sets O, and ends at once, without updating R0.
  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, end_ip);
  EXPECT_EQ(state.st, CpuCore::S | CpuCore::O);
  EXPECT_EQ(state.r0, 1000);
  EXPECT_LT(state.core.GetCycles(), 1000);
}

TEST_F(CpuCoreTest, ResetClearsNotify) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();
  state.SetRegisters({{CpuCore::ST, CpuCore::N | CpuCore::S}});
  state.ResetCore({.mask = CpuCore::ResetParams::MS});
  EXPECT_EQ(state.st, CpuCore::S);
}

TEST_F(CpuCoreTest, ResetDuringWait) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  // Initialize processor
  state.SetRegisters({{CpuCore::R0, 1000}, {CpuCore::ST, CpuCore::S}});

  // Main program
  state.code.AddValue(Encode(kTestOp_WAIT, CpuCore::R0));
  const uint16_t ip0 = state.code.GetAddress();
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip = state.code.GetAddress();

  // Execute code
  ASSERT_TRUE(ExecuteUntil(
      [&] { return state.core.GetState() == CpuCore::State::kWaiting; }));
  EXPECT_EQ(state.ip, ip0);
  EXPECT_EQ(state.st, CpuCore::W | CpuCore::S);

  auto lock = state.core.RequestLock();
  ASSERT_TRUE(lock->IsLocked());
  state.core.Reset(*lock, {.mask = CpuCore::ResetParams::MC, .mb = 0});
  lock.reset();

  ExecuteUntilHalt();
  EXPECT_EQ(state.ip, end_ip);
  EXPECT_EQ(state.st, CpuCore::S);
  EXPECT_LT(state.core.GetCycles(), 1000);
}

TEST_F(CpuCoreTest, CoreLockBlocks) {
  ASSERT_TRUE(Init({.num_cores = 2, .num_memory_banks = 2}));
  CoreState& state0 = GetState(0);
  CoreState& state1 = GetState(1);
  state0.ResetCore();
  state1.ResetCore({.mb = CpuCore::Banks().SetCode(1).ToWord()});
  MemAccessor mem0 = GetMemory(0);
  MemAccessor mem1 = GetMemory(1);

  // Initialize processor
  state0.SetRegisters({{CpuCore::R6, 1}});

  // Main program
  mem0.AddValue(Encode(kTestOp_CBK, CpuCore::DATA, 1));
  const uint16_t blocked_ip0 = mem0.GetAddress();
  mem0.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip0 = mem0.GetAddress();

  mem1.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip1 = mem1.GetAddress();

  // Start with core 1 locked, to block execution on core 0
  auto lock = state1.core.RequestLock();

  // Execute code
  ASSERT_TRUE(ExecuteUntilIp(blocked_ip0));
  EXPECT_EQ(state1.mb, CpuCore::Banks().SetCode(1).ToWord());
  for (int i = 0; i < 10; ++i) {
    Execute(1);
  }
  EXPECT_EQ(state0.ip, blocked_ip0);
  EXPECT_EQ(state1.mb, CpuCore::Banks().SetCode(1).ToWord());

  // Unblock execution of core 0 by releasing the lock.
  lock.reset();

  ExecuteUntilHalt();
  EXPECT_EQ(state0.ip, end_ip0);
  EXPECT_EQ(state0.mb, 0);
  EXPECT_EQ(state1.ip, end_ip1);
  EXPECT_EQ(state1.mb, CpuCore::Banks().SetCode(1).SetData(1).ToWord());
}

TEST_F(CpuCoreTest, ReadOnlyRegisters) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();

  // Main program
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R7)).AddValue(0xFFFF);
  state.code.AddValue(Encode(kTestOp_ROREG, CpuCore::R7));
  const uint16_t ip1 = state.code.AddNopGetAddress();
  state.code.AddValue(Encode(kTestOp_HALT));
  const uint16_t end_ip = state.code.GetAddress();

  // Execute code
  ASSERT_TRUE(ExecuteUntilIp(ip1));
  EXPECT_EQ(state.st, 0x0000);
  EXPECT_EQ(state.mb, 0x0000);
}

//==============================================================================
// Sleeping
//==============================================================================

// A program's run, one entry for each cycle: the registers, state, and pending
// interrupts of each core, which is everything a program can see of them. A
// sleeping core's cycles stay where it fell asleep, so they aren't here.
struct CoreTrace {
  struct Core {
    bool operator==(const Core&) const = default;

    CpuCore::Registers registers;
    CpuCore::State state;
    uint32_t interrupts;
    uint32_t shared_interrupts;
  };

  std::vector<std::vector<Core>> cycles;

  // The number of times a core began a cycle asleep, so the processor only ran
  // it in that cycle if something woke it first.
  int asleep = 0;
};

class CpuCoreSleepTest : public CpuCoreTest {
 protected:
  using Devices = std::vector<std::shared_ptr<const DeviceFactory>>;

  // Runs a program for `cycles` cycles twice, each time on a new machine of two
  // cores and two banks, with `devices`: first with the host waking every core
  // before each cycle, so each runs every cycle and none sleeps through one,
  // then as it is. `setup` loads the program and starts the cores, and
  // `before_cycle` is called before each cycle with the processor's cycles,
  // for the host to act on the machine. Expects both runs to match cycle for
  // cycle (see CoreTrace), and the cores to have slept in the second.
  void ExpectSameAsRunningEveryCycle(
      Cycles cycles, absl::FunctionRef<void()> setup,
      absl::FunctionRef<void(Cycles)> before_cycle = [](Cycles) {},
      const Devices& devices = {}) {
    const CoreTrace awake =
        Run(cycles, /*keep_awake=*/true, setup, before_cycle, devices);
    const CoreTrace asleep =
        Run(cycles, /*keep_awake=*/false, setup, before_cycle, devices);
    EXPECT_EQ(awake.asleep, 0);
    EXPECT_GT(asleep.asleep, 0);
    for (int i = 0; i < static_cast<int>(awake.cycles.size()); ++i) {
      if (awake.cycles[i] != asleep.cycles[i]) {
        ADD_FAILURE() << "The cores differ after cycle " << i + 1;
        break;
      }
    }
  }

 private:
  CoreTrace Run(Cycles cycles, bool keep_awake, absl::FunctionRef<void()> setup,
                absl::FunctionRef<void(Cycles)> before_cycle,
                const Devices& devices) {
    CoreTrace trace;
    CHECK(Init({.num_cores = 2, .num_memory_banks = 2, .devices = devices}));
    setup();
    Processor& processor = GetProcessor();
    for (Cycles cycle = 0; cycle < cycles; ++cycle) {
      before_cycle(processor.GetCycles());
      for (int i = 0; i < processor.GetNumCores(); ++i) {
        CpuCore* const core = processor.GetCore(i);
        if (keep_awake) {
          core->Wake();
        }
        if (core->GetDueCycle() > core->GetCycles()) {
          ++trace.asleep;
        }
      }
      Execute(1);
      std::vector<CoreTrace::Core>& cores = trace.cycles.emplace_back();
      for (int i = 0; i < processor.GetNumCores(); ++i) {
        const CpuCore* const core = processor.GetCore(i);
        CoreTrace::Core& traced = cores.emplace_back();
        traced.registers = GetState(i).r;
        traced.state = core->GetState();
        traced.interrupts = core->GetInterrupts();
        traced.shared_interrupts = core->GetSharedInterrupts();
      }
    }
    return trace;
  }
};

TEST_F(CpuCoreSleepTest, IdleCoreSleeps) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();

  // A core that never started checks once, and sleeps.
  Execute(10);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kIdle);
  EXPECT_EQ(state.core.GetCycles(), 1);
  EXPECT_EQ(state.core.GetDueCycle(), kSleepForever);

  // A reset wakes it, and it runs the next cycle. HALT ends its instruction
  // without a cycle, so the core checks in the cycle it halts in, and sleeps.
  state.code.AddValue(Encode(kTestOp_HALT));
  state.ResetCore();
  EXPECT_EQ(state.core.GetDueCycle(), 10);
  Execute(kCpuCoreFetchAndDecodeCycles + 10);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kIdle);
  EXPECT_EQ(state.ip, 1);
  EXPECT_EQ(state.core.GetCycles(), 10 + kCpuCoreFetchAndDecodeCycles + 1);
  EXPECT_EQ(state.core.GetDueCycle(), kSleepForever);
}

TEST_F(CpuCoreSleepTest, WaitingCoreSleepsUntilItsWaitEnds) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();
  state.SetRegisters({{CpuCore::R0, 1000}});
  state.code.AddValue(Encode(kTestOp_WAIT, CpuCore::R0));
  state.code.AddValue(Encode(kTestOp_HALT));

  // The WAIT starts at the fetch, and takes its first cycle of waiting in the
  // same step. The core checks the next cycle, and sleeps until the step that
  // ends the wait.
  Execute(kCpuCoreFetchAndDecodeCycles + 2);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kWaiting);
  EXPECT_EQ(state.core.GetDueCycle(), 999);
  Execute(999 - GetCycles());
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kWaiting);
  Execute(1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kStartInstruction);
  EXPECT_EQ(state.r0, 0);
}

// An interrupt changes what a core does only while its interrupts are enabled,
// so only then does raising one wake it.
TEST_F(CpuCoreSleepTest, RaiseInterruptWakesIdleCoreWithInterruptsEnabled) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  Execute(10);
  EXPECT_EQ(state.core.GetDueCycle(), kSleepForever);
  EXPECT_TRUE(state.core.RaiseInterrupt(1));
  EXPECT_EQ(state.core.GetDueCycle(), kSleepForever);

  // Enabling interrupts wakes it, and it drops the interrupt, which has no
  // handler, and sleeps again.
  state.SetRegisters({{CpuCore::ST, CpuCore::I}});
  EXPECT_EQ(state.core.GetDueCycle(), 10);
  Execute(10);
  EXPECT_EQ(state.core.GetInterrupts(), 0);
  EXPECT_EQ(state.core.GetDueCycle(), kSleepForever);
  EXPECT_TRUE(state.core.RaiseInterrupt(2));
  EXPECT_EQ(state.core.GetDueCycle(), GetCycles());
}

TEST_F(CpuCoreSleepTest, SetRegisterWakesIdleCore) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  Execute(10);
  EXPECT_EQ(state.core.GetDueCycle(), kSleepForever);
  state.SetRegisters({{CpuCore::R0, 1}});
  EXPECT_EQ(state.core.GetDueCycle(), 10);
}

TEST_F(CpuCoreSleepTest, WaitsOfEveryLengthEndOnTime) {
  ExpectSameAsRunningEveryCycle(200, [&] {
    CoreState& state = GetState();
    state.ResetCore();
    for (int i = 0; i < 8; ++i) {
      state.SetRegisters({{i, kCpuCoreFetchAndDecodeCycles + i - 2}});
      state.code.AddValue(Encode(kTestOp_WAIT, i));
    }
    state.code.AddValue(Encode(kTestOp_HALT));
  });
}

// Core `sleeper` is idle, never having been reset, or waits, and core `waker`
// starts it, or ends its WAIT, with CRUN, from bank 1.
TEST_F(CpuCoreSleepTest, CrunWakesSleepingCoreOnTime) {
  for (const bool wait : {false, true}) {
    for (const int sleeper : {0, 1}) {
      SCOPED_TRACE(absl::StrCat(wait ? "Waiting" : "Idle", " sleeper is core ",
                                sleeper));
      const int waker = 1 - sleeper;
      ExpectSameAsRunningEveryCycle(100, [&] {
        MemAccessor mem0 = GetMemory(0);
        MemAccessor mem1 = GetMemory(1);
        if (wait) {
          mem0.AddValue(Encode(kTestOp_WAIT, CpuCore::R0));
        }
        mem0.AddValue(Encode(kTestOp_LV, CpuCore::R1)).AddValue(42);
        mem0.AddValue(Encode(kTestOp_HALT));
        mem1.AddValue(Encode(kTestOp_NOP));
        mem1.AddValue(Encode(kTestOp_NOP));
        mem1.AddValue(Encode(kTestOp_CRUN));
        mem1.AddValue(Encode(kTestOp_HALT));
        if (wait) {
          GetState(sleeper).ResetCore();
          GetState(sleeper).SetRegisters({{CpuCore::R0, 1000}});
        }
        GetState(waker).ResetCore({.mb = CpuCore::Banks().SetCode(1).ToWord()});
        GetState(waker).SetRegisters({{CpuCore::R6, sleeper}});
      });
    }
  }
}

// Core `sleeper` enables interrupts, and is idle or waiting, and core `waker`
// sets a handler on it and raises the interrupt (CINT). The handler halts.
TEST_F(CpuCoreSleepTest, InterruptFromOtherCoreWakesSleepingCoreOnTime) {
  for (const bool wait : {false, true}) {
    for (const int sleeper : {0, 1}) {
      SCOPED_TRACE(absl::StrCat(wait ? "Waiting" : "Idle", " sleeper is core ",
                                sleeper));
      const int waker = 1 - sleeper;
      ExpectSameAsRunningEveryCycle(200, [&] {
        MemAccessor mem0 = GetMemory(0);
        MemAccessor mem1 = GetMemory(1);
        mem0.AddValue(Encode(kTestOp_EI));
        if (wait) {
          mem0.AddValue(Encode(kTestOp_WAIT, CpuCore::R0));
        }
        mem0.AddValue(Encode(kTestOp_HALT));
        mem0.SetAddress(100);
        mem0.AddValue(Encode(kTestOp_LV, CpuCore::R1)).AddValue(42);
        mem0.AddValue(Encode(kTestOp_HALT));
        mem1.AddValue(Encode(kTestOp_NOP));
        mem1.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(100);
        mem1.AddValue(Encode(kTestOp_CINT, CpuCore::R0, CpuCore::R1))
            .AddValue(sleeper)
            .AddValue(7);
        mem1.AddValue(Encode(kTestOp_HALT));
        GetState(sleeper).ResetCore();
        GetState(sleeper).SetRegisters({{CpuCore::R0, 1000}});
        GetState(waker).ResetCore({.mb = CpuCore::Banks().SetCode(1).ToWord()});
      });
    }
  }
}

// Core `sleeper` has a handler for interrupt 1, which the host raises while
// its interrupts are disabled, so it sleeps on. Core `waker` enables them on
// it (CST of ST).
TEST_F(CpuCoreSleepTest, EnablingInterruptsWakesSleepingCoreOnTime) {
  for (const int sleeper : {0, 1}) {
    SCOPED_TRACE(absl::StrCat("Sleeper is core ", sleeper));
    const int waker = 1 - sleeper;
    ExpectSameAsRunningEveryCycle(
        200,
        [&] {
          MemAccessor mem0 = GetMemory(0);
          MemAccessor mem1 = GetMemory(1);
          mem0.AddValue(Encode(kTestOp_IST, CpuCore::R0, CpuCore::R1));
          mem0.AddValue(Encode(kTestOp_HALT));
          mem0.SetAddress(100);
          mem0.AddValue(Encode(kTestOp_LV, CpuCore::R1)).AddValue(42);
          mem0.AddValue(Encode(kTestOp_HALT));
          for (int i = 0; i < 6; ++i) {
            mem1.AddValue(Encode(kTestOp_NOP));
          }
          mem1.AddValue(Encode(kTestOp_CSTST, CpuCore::R1));
          mem1.AddValue(Encode(kTestOp_HALT));
          GetState(sleeper).ResetCore();
          GetState(sleeper).SetRegisters(
              {{CpuCore::R0, 1}, {CpuCore::R1, 100}});
          GetState(waker).ResetCore(
              {.mb = CpuCore::Banks().SetCode(1).ToWord()});
          GetState(waker).SetRegisters(
              {{CpuCore::R6, sleeper}, {CpuCore::R1, CpuCore::I}});
        },
        [&](Cycles cycle) {
          if (cycle == 20) {
            GetProcessor().RaiseInterrupt(1, 1 << sleeper);
          }
        });
  }
}

// Both cores are idle, with interrupts enabled and a handler that counts in R7,
// after which they halt again. A device raises a shared interrupt on both, and
// then one on core 1 alone. The host also raises one on core 0 between cycles,
// and then resets core 1.
TEST_F(CpuCoreSleepTest, DeviceAndHostWakeSleepingCoresOnTime) {
  auto factory = std::make_shared<FakeDeviceFactory>(
      DeviceConfig{.name = "Fake",
                   .interrupts = {{.interrupt = 2, .shared = true},
                                  {.interrupt = 3, .cores = 0b10}}});
  ExpectSameAsRunningEveryCycle(
      300,
      [&] {
        MemAccessor mem0 = GetMemory(0);
        mem0.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(100);
        mem0.AddValue(Encode(kTestOp_IST, CpuCore::R1, CpuCore::R0));
        mem0.AddValue(Encode(kTestOp_IST, CpuCore::R2, CpuCore::R0));
        mem0.AddValue(Encode(kTestOp_IST, CpuCore::R3, CpuCore::R0));
        mem0.AddValue(Encode(kTestOp_EI));
        mem0.AddValue(Encode(kTestOp_HALT));
        mem0.AddValue(Encode(kTestOp_JMP)).AddValue(static_cast<uint16_t>(-3));
        mem0.SetAddress(100);
        mem0.AddValue(Encode(kTestOp_ADDI, CpuCore::R7));
        mem0.AddValue(Encode(kTestOp_IRET));
        for (int i = 0; i < 2; ++i) {
          GetState(i).ResetCore({.bs = static_cast<uint16_t>(i * 0x8000)});
          GetState(i).SetRegisters(
              {{CpuCore::R1, 1}, {CpuCore::R2, 2}, {CpuCore::R3, 3}});
        }
        GetFakeDevice(GetProcessor(), "Fake")->SetStep([](FakeDevice& device) {
          if (device.GetCycles() == 60) {
            device.RaiseInterrupt(0);
          } else if (device.GetCycles() == 120) {
            device.RaiseInterrupt(1);
          }
          return Cycles{1};
        });
      },
      [&](Cycles cycle) {
        if (cycle == 180) {
          GetProcessor().RaiseInterrupt(1, 0b01);
        } else if (cycle == 240) {
          GetState(1).ResetCore({.bs = 0x8000});
        }
      },
      {factory});
}

// Both cores trap before every instruction, and a trap handler stops the
// processor at some of them, letting the cores run on at the rest. Core
// `sleeper` enables interrupts and waits, and core `waker` sets a handler on it
// and raises the interrupt (CINT) during the wait. After the wait, `sleeper`
// halts, and the host raises the interrupt again. Expects the handler to be
// asked about the same traps, and told of the same stops and resumes, as when
// the cores run every cycle.
TEST_F(CpuCoreSleepTest, TrapsAndStopsOfSleepingCoresOnTime) {
  for (const int sleeper : {0, 1}) {
    SCOPED_TRACE(absl::StrCat("Sleeper is core ", sleeper));
    const int waker = 1 - sleeper;
    std::vector<std::unique_ptr<FakeTrapHandler>> handlers;
    ExpectSameAsRunningEveryCycle(
        300,
        [&] {
          MemAccessor mem0 = GetMemory(0);
          MemAccessor mem1 = GetMemory(1);
          mem0.AddValue(Encode(kTestOp_EI));
          mem0.AddValue(Encode(kTestOp_WAIT, CpuCore::R0));
          const uint16_t after_wait = mem0.GetAddress();
          mem0.AddValue(Encode(kTestOp_LV, CpuCore::R1)).AddValue(42);
          mem0.AddValue(Encode(kTestOp_HALT));
          mem0.SetAddress(100);
          mem0.AddValue(Encode(kTestOp_ADDI, CpuCore::R7));
          mem0.AddValue(Encode(kTestOp_IRET));
          mem1.AddValue(Encode(kTestOp_NOP));
          mem1.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(100);
          const uint16_t cint = mem1.GetAddress();
          mem1.AddValue(Encode(kTestOp_CINT, CpuCore::R0, CpuCore::R1))
              .AddValue(sleeper)
              .AddValue(7);
          mem1.AddValue(Encode(kTestOp_HALT));
          GetState(sleeper).ResetCore();
          GetState(sleeper).SetRegisters({{CpuCore::R0, 60}});
          GetState(waker).ResetCore(
              {.mb = CpuCore::Banks().SetCode(1).ToWord()});

          FakeTrapHandler& handler =
              *handlers.emplace_back(std::make_unique<FakeTrapHandler>());
          handler.StopAt(sleeper, after_wait);
          handler.StopAt(sleeper, 100);
          handler.StopAt(waker, cint);
          GetProcessor().SetTrapHandler(&handler);
          GetProcessor().SetTrap(0b11, true);
        },
        [&](Cycles cycle) {
          if (cycle == 200) {
            GetProcessor().RaiseInterrupt(7, 1 << sleeper);
          }
        });
    GetProcessor().SetTrapHandler(nullptr);
    ASSERT_EQ(handlers.size(), 2);
    EXPECT_EQ(handlers[0]->GetTraps(), handlers[1]->GetTraps());
    EXPECT_EQ(handlers[0]->GetEvents(), handlers[1]->GetEvents());
    EXPECT_EQ(GetState(sleeper).r7, 2);
    EXPECT_EQ(GetState(sleeper).r1, 42);

    // The handler stopped the processor before the interrupt handler twice,
    // the instruction after the wait, and the CINT.
    int stops = 0;
    for (const FakeTrapHandler::Event& event : handlers[1]->GetEvents()) {
      if (event.kind == FakeTrapHandler::Event::Kind::kStopped) {
        ++stops;
      }
    }
    EXPECT_EQ(stops, 4);
  }
}

//==============================================================================
// Traps and stops
//==============================================================================

// Executes `cycles` cycles of `processor`, resuming after each stop, and
// returns the number of stops.
int ExecuteThroughStops(Processor& processor, Cycles cycles) {
  int stops = 0;
  while (cycles > 0) {
    const Cycles executed = processor.Execute(cycles);
    EXPECT_GT(executed, 0);
    EXPECT_LE(executed, cycles);
    cycles -= executed;
    if (processor.GetStoppedCores() != 0) {
      ++stops;
    }
  }
  return stops;
}

// Everything a program running on a processor can change: each core's
// registers, cycles, and state, and the memory of bank 0. A core whose trap is
// set waits for its CODE lock in kPendingTrap rather than kFetchInstruction, so
// the two are the same here.
struct MachineSnapshot {
  explicit MachineSnapshot(Processor& processor)
      : cycles(processor.GetCycles()) {
    for (int i = 0; i < processor.GetNumCores(); ++i) {
      CpuCore* const core = processor.GetCore(i);
      CpuCore::Registers& core_registers = registers.emplace_back();
      core->GetRegisters(core_registers);
      core_cycles.push_back(core->GetCycles());
      states.push_back(core->GetState() == CpuCore::State::kPendingTrap
                           ? CpuCore::State::kFetchInstruction
                           : core->GetState());
    }
    const MemoryBank* const bank = processor.GetMemory(0);
    const absl::Span<const uint16_t> mem =
        bank->GetMem(0, bank->GetMemorySize());
    memory.assign(mem.begin(), mem.end());
  }

  bool operator==(const MachineSnapshot&) const = default;

  Cycles cycles;
  std::vector<CpuCore::Registers> registers;
  std::vector<Cycles> core_cycles;
  std::vector<CpuCore::State> states;
  std::vector<uint16_t> memory;
};

class CpuCoreTrapTest : public CpuCoreTest {
 protected:
  // The processor is destroyed first, as it tells its trap handler.
  void TearDown() override { DestroyProcessor(); }

  enum class StopMode {
    kNone,              // No core's trap is set.
    kEveryInstruction,  // Every core's trap is set, with no handler.
    kAtLoop,            // Every core's trap is set; core 1 stops at a loop.
  };

  // The cycles between the snapshots RunContention takes.
  static constexpr Cycles kCheckpointCycles = 100;

  struct ContentionResult {
    // The machine every kCheckpointCycles, or nullopt where a core had just
    // stopped (its step of the cycle isn't finished until it runs on).
    std::vector<std::optional<MachineSnapshot>> checkpoints;
    int stops = 0;
  };

  // Runs three cores contending for one memory bank, each adding to a counter
  // in memory they share and handling interrupts the host raises, and returns
  // the machine at each checkpoint, and the number of stops.
  ContentionResult RunContention(StopMode mode) {
    // The handler outlives the processor, which tells it when it is destroyed.
    FakeTrapHandler handler;
    Processor processor(
        ProcessorConfig::MultiCore(3, GetMicroTestInstructionSet()));

    MemAccessor code(processor.GetMemory(0));
    code.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(1);
    code.AddValue(Encode(kTestOp_LV, CpuCore::R1)).AddValue(100);
    code.AddValue(Encode(kTestOp_IST, CpuCore::R0, CpuCore::R1));
    code.AddValue(Encode(kTestOp_EI));
    const uint16_t loop = code.GetAddress();
    code.AddValue(Encode(kTestOp_LDATA, CpuCore::R2, 0));
    code.AddValue(Encode(kTestOp_ADDI, CpuCore::R2));
    code.AddValue(Encode(kTestOp_SDATA, 0, CpuCore::R2));
    code.AddValue(Encode(kTestOp_ADDI, CpuCore::R3));
    code.AddValue(Encode(kTestOp_JMP));
    code.AddValue(static_cast<uint16_t>(loop - (code.GetAddress() + 1)));
    code.SetAddress(100);
    code.AddValue(Encode(kTestOp_ADDI, CpuCore::R4));
    code.AddValue(Encode(kTestOp_IRET));

    for (int i = 0; i < 3; ++i) {
      CoreState state(*processor.GetCore(i));
      state.ResetCore(
          {.bs = static_cast<uint16_t>(0x8000 + i * 0x100), .bd = 1000});
    }
    if (mode != StopMode::kNone) {
      processor.SetTrap(kAllCores, true);
    }
    if (mode == StopMode::kAtLoop) {
      handler.StopAt(1, loop);
      processor.SetTrapHandler(&handler);
    }

    // The host raises interrupts between checkpoints 5 and 6, and 10 and 11,
    // which may be while a core is stopped. The last checkpoint is after the
    // traps are cleared, so no core is stopped there. Cores already about to
    // trap still do.
    ContentionResult result;
    for (int checkpoint = 1; checkpoint <= 31; ++checkpoint) {
      if (checkpoint == 6) {
        processor.RaiseInterrupt(1, 0b010);
      } else if (checkpoint == 11) {
        processor.RaiseInterrupt(1);
      } else if (checkpoint == 31) {
        processor.SetTrap(kAllCores, false);
      }
      result.stops += ExecuteThroughStops(processor, kCheckpointCycles);
      if (processor.GetStoppedCores() == 0) {
        result.checkpoints.emplace_back(MachineSnapshot(processor));
      } else {
        result.checkpoints.emplace_back(std::nullopt);
      }
    }
    return result;
  }

  // Runs a core looping in bank 0 while a device asks for the bank's lock and
  // sleeps until it is granted, again each time it has used it, for `cycles`
  // cycles, stopping before every instruction with `stops`. Returns the cycles
  // the device got the lock at, and the core's registers at the end.
  std::pair<std::vector<Cycles>, CpuCore::Registers> RunWithLockSleeper(
      bool stops, Cycles cycles) {
    auto factory =
        std::make_shared<FakeDeviceFactory>(DeviceConfig{.name = "Sleeper"});
    Processor processor(ProcessorConfig::OneCore(GetMicroTestInstructionSet())
                            .AddDevice(factory));
    MemAccessor code(processor.GetMemory(0));
    const uint16_t loop = code.GetAddress();
    code.AddValue(Encode(kTestOp_ADDI, CpuCore::R0));
    code.AddValue(Encode(kTestOp_NOP));
    code.AddValue(Encode(kTestOp_JMP));
    code.AddValue(static_cast<uint16_t>(loop - (code.GetAddress() + 1)));
    CoreState state(*processor.GetCore(0));
    state.ResetCore();

    std::vector<Cycles> locked_cycles;
    std::unique_ptr<Lock> lock;
    GetFakeDevice(processor, "Sleeper")->SetStep([&](FakeDevice& device) {
      if (lock == nullptr) {
        lock = device.GetMemory(0)->RequestLock(&device);
      }
      if (!lock->IsLocked()) {
        device.Sleep();
        return Cycles{0};
      }
      locked_cycles.push_back(device.GetCycles());
      lock.reset();
      return Cycles{3};
    });
    if (stops) {
      processor.SetTrap(0b1, true);
    }
    EXPECT_EQ(ExecuteThroughStops(processor, cycles) > 0, stops);
    CpuCore::Registers registers;
    processor.GetCore(0)->GetRegisters(registers);
    return {locked_cycles, registers};
  }

  // A trap handler for the fixture's processor.
  FakeTrapHandler handler_;
};

TEST_F(CpuCoreTrapTest, StopsBeforeEachInstructionWithoutHandler) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();
  state.code.AddValue(Encode(kTestOp_NOP));
  state.code.AddValue(Encode(kTestOp_NOP));
  state.code.AddValue(Encode(kTestOp_MOVI, CpuCore::R0));
  state.code.AddValue(Encode(kTestOp_HALT));
  Processor& processor = GetProcessor();
  processor.SetTrap(0b1, true);

  // Each stop finishes the cycle the core fetches in, which is where a run
  // without a trap fetches it too.
  std::vector<uint16_t> stop_ips;
  std::vector<Cycles> stop_cycles;
  while (true) {
    const Cycles executed = processor.Execute(1000);
    state.Update();
    if (processor.GetStoppedCores() == 0) {
      EXPECT_EQ(executed, 1000);
      break;
    }
    EXPECT_EQ(processor.GetStoppedCores(), 0b1);
    EXPECT_EQ(state.core.GetState(), CpuCore::State::kTrap);
    stop_ips.push_back(state.ip);
    stop_cycles.push_back(GetCycles());
    ASSERT_LT(stop_ips.size(), 10);
  }
  EXPECT_THAT(stop_ips, ElementsAre(0, 1, 2, 3));
  EXPECT_THAT(stop_cycles,
              ElementsAre(1, 1 + kCpuCoreFetchAndDecodeCycles,
                          1 + 2 * kCpuCoreFetchAndDecodeCycles, ::testing::_));
  EXPECT_EQ(state.r0, 42);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kIdle);
}

TEST_F(CpuCoreTrapTest, HandlerStopsAtOneAddress) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();
  for (int i = 0; i < 5; ++i) {
    state.code.AddValue(Encode(kTestOp_NOP));
  }
  state.code.AddValue(Encode(kTestOp_HALT));
  Processor& processor = GetProcessor();
  handler_.StopAt(0, 2);
  processor.SetTrapHandler(&handler_);
  processor.SetTrap(0b1, true);

  EXPECT_LT(processor.Execute(1000), 1000);
  EXPECT_EQ(processor.GetStoppedCores(), 0b1);
  state.Update();
  EXPECT_EQ(state.ip, 2);
  EXPECT_THAT(handler_.GetTrapAddresses(0), ElementsAre(0, 1, 2));

  // Resuming doesn't ask again at the instruction it stopped before.
  EXPECT_EQ(processor.Execute(1000), 1000);
  EXPECT_EQ(processor.GetStoppedCores(), 0);
  EXPECT_THAT(handler_.GetTrapAddresses(0), ElementsAre(0, 1, 2, 3, 4, 5));
}

TEST_F(CpuCoreTrapTest, TrapsInPhysicalBankAfterReset) {
  ASSERT_TRUE(Init({.num_memory_banks = 2}));
  CoreState& state = GetState();
  Processor& processor = GetProcessor();
  handler_.StopAlways();
  processor.SetTrapHandler(&handler_);
  processor.SetTrap(0b1, true);

  // An idle core fetches nothing, so it never traps.
  EXPECT_EQ(processor.Execute(100), 100);
  EXPECT_EQ(processor.GetStoppedCores(), 0);
  EXPECT_THAT(handler_.GetTraps(), IsEmpty());

  // A reset keeps the trap, so the core traps before its first instruction.
  state.ResetCore({.mb = CpuCore::Banks().SetCode(1).ToWord(), .bc = 100});
  EXPECT_EQ(processor.Execute(100), 1);
  EXPECT_EQ(processor.GetStoppedCores(), 0b1);
  EXPECT_THAT(handler_.GetTraps(),
              ElementsAre(FakeTrapHandler::Trap{0, 1, 100}));
}

TEST_F(CpuCoreTrapTest, TrapsBeforeInterruptHandler) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(1);
  state.code.AddValue(Encode(kTestOp_LV, CpuCore::R1)).AddValue(100);
  state.code.AddValue(Encode(kTestOp_IST, CpuCore::R0, CpuCore::R1));
  state.code.AddValue(Encode(kTestOp_EI));
  const uint16_t loop = state.code.GetAddress();
  state.code.AddValue(Encode(kTestOp_JMP)).AddValue(static_cast<uint16_t>(-2));
  state.code.SetAddress(100);
  state.code.AddValue(Encode(kTestOp_IRET));
  ASSERT_TRUE(ExecuteUntilIp(loop));

  Processor& processor = GetProcessor();
  handler_.StopAt(0, 100);
  processor.SetTrapHandler(&handler_);
  processor.SetTrap(0b1, true);
  processor.RaiseInterrupt(1);
  EXPECT_LT(processor.Execute(1000), 1000);
  EXPECT_EQ(processor.GetStoppedCores(), 0b1);
  state.Update();
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kTrap);
  EXPECT_EQ(state.ip, 100);
  EXPECT_EQ(state.st, 0);
  EXPECT_THAT(handler_.GetTrapAddresses(0), ElementsAre(100));

  // The handler returns to the loop, trapping before each instruction.
  EXPECT_EQ(processor.Execute(100), 100);
  const std::vector<uint16_t> addresses = handler_.GetTrapAddresses(0);
  ASSERT_GE(addresses.size(), 3);
  EXPECT_EQ(addresses[1], loop);
  EXPECT_EQ(addresses.back(), loop);
}

TEST_F(CpuCoreTrapTest, CoresStopInTheSameCycle) {
  ASSERT_TRUE(InitAndReset({.num_cores = 3, .num_memory_banks = 3}));
  Processor& processor = GetProcessor();
  processor.SetTrap(0b101, true);

  // Every core runs through the cycle, so both stops are reported, and the
  // core without a trap runs on.
  EXPECT_EQ(processor.Execute(100), 1);
  EXPECT_EQ(processor.GetStoppedCores(), 0b101);
  EXPECT_EQ(GetState(0).core.GetState(), CpuCore::State::kTrap);
  EXPECT_EQ(GetState(0).core.GetCycles(), 0);
  EXPECT_EQ(GetState(1).core.GetState(), CpuCore::State::kRunInstruction);
  EXPECT_EQ(GetState(1).core.GetCycles(), kCpuCoreFetchAndDecodeCycles);
  EXPECT_EQ(GetState(2).core.GetState(), CpuCore::State::kTrap);
  EXPECT_EQ(GetState(2).core.GetCycles(), 0);

  // Resuming finishes their steps in the cycle they stopped in, so they stop
  // together again before their next instructions.
  EXPECT_EQ(processor.Execute(100), kCpuCoreFetchAndDecodeCycles);
  EXPECT_EQ(processor.GetStoppedCores(), 0b101);
  for (int i : {0, 2}) {
    GetState(i).Update();
    EXPECT_EQ(GetState(i).ip, 1) << "Core " << i;
    EXPECT_EQ(GetState(i).core.GetCycles(), kCpuCoreFetchAndDecodeCycles)
        << "Core " << i;
  }
}

TEST_F(CpuCoreTrapTest, HandlerToldOfStopsAndResuming) {
  ASSERT_TRUE(InitAndReset({.num_cores = 3, .num_memory_banks = 3}));
  Processor& processor = GetProcessor();
  processor.SetTrapHandler(&handler_);
  handler_.StopAt(0, 0);
  handler_.StopAt(2, 0);
  processor.SetTrap(0b101, true);
  using Event = FakeTrapHandler::Event;
  const Event trap_0 = {.kind = Event::Kind::kTrap, .core = 0};
  const Event trap_2 = {.kind = Event::Kind::kTrap, .core = 2};
  const Event resumed = {.kind = Event::Kind::kResumed};

  // The handler is told of the stop once, after both cores trapped in its
  // cycle, with both cores.
  EXPECT_EQ(processor.Execute(100), 1);
  EXPECT_THAT(
      handler_.GetEvents(),
      ElementsAre(trap_0, trap_2,
                  Event{.kind = Event::Kind::kStopped, .cores = 0b101}));

  // Resuming tells it, even with no cycles to run, and only once.
  EXPECT_EQ(processor.Execute(0), 0);
  EXPECT_EQ(handler_.GetEvents().size(), 4);
  EXPECT_EQ(handler_.GetEvents().back(), resumed);
  EXPECT_EQ(processor.Execute(0), 0);
  EXPECT_EQ(handler_.GetEvents().size(), 4);

  // A run that doesn't stop tells it nothing but its traps.
  processor.SetTrap(0b101, false);
  EXPECT_EQ(processor.Execute(100), 100);
  for (int i = 4; i < static_cast<int>(handler_.GetEvents().size()); ++i) {
    EXPECT_EQ(handler_.GetEvents()[i].kind, Event::Kind::kTrap);
  }
}

TEST_F(CpuCoreTrapTest, WaitsForCodeLockBeforeTrapping) {
  ASSERT_TRUE(InitAndReset({.num_cores = 2}));
  Processor& processor = GetProcessor();
  processor.SetTrap(0b10, true);

  // Core 0 holds the bank's lock through its first instruction, so core 1
  // waits for it, and traps once it has it.
  EXPECT_EQ(processor.Execute(1), 1);
  EXPECT_EQ(processor.GetStoppedCores(), 0);
  EXPECT_EQ(GetState(1).core.GetState(), CpuCore::State::kPendingTrap);
  EXPECT_EQ(processor.Execute(100), kCpuCoreFetchAndDecodeCycles);
  EXPECT_EQ(processor.GetStoppedCores(), 0b10);
  EXPECT_EQ(GetState(1).core.GetState(), CpuCore::State::kTrap);
  EXPECT_EQ(GetState(1).core.GetInstructionBank(), 0);
  EXPECT_EQ(GetState(1).core.GetInstructionAddress(), 0);
}

TEST_F(CpuCoreTrapTest, SetTrapTakesEffectAtEachCoresNextInstruction) {
  ASSERT_TRUE(InitAndReset({.num_cores = 3, .num_memory_banks = 3}));
  for (int i = 0; i < 3; ++i) {
    for (int j = 0; j < 20; ++j) {
      GetState(i).code.AddValue(Encode(kTestOp_LV, CpuCore::R0)).AddValue(j);
    }
  }
  Processor& processor = GetProcessor();
  processor.SetTrapHandler(&handler_);

  // Each core's next fetch is at its IP, whether it is partway through an
  // instruction or between two.
  Execute(5);
  uint16_t next_ips[3];
  for (int i = 0; i < 3; ++i) {
    next_ips[i] = GetState(i).ip;
  }
  processor.SetTrap(0b101, true);
  EXPECT_EQ(processor.Execute(20), 20);
  EXPECT_EQ(handler_.GetTrapAddresses(0).front(), next_ips[0]);
  EXPECT_THAT(handler_.GetTrapAddresses(1), IsEmpty());
  EXPECT_EQ(handler_.GetTrapAddresses(2).front(), next_ips[2]);

  // Clearing the trap takes effect at each core's next instruction too, so no
  // core traps again.
  processor.SetTrap(0b101, false);
  const int trap_count = static_cast<int>(handler_.GetTraps().size());
  EXPECT_EQ(processor.Execute(20), 20);
  EXPECT_EQ(static_cast<int>(handler_.GetTraps().size()), trap_count);
}

TEST_F(CpuCoreTrapTest, TrapIsNotInStatusRegister) {
  ASSERT_TRUE(Init());
  CoreState& state = GetState();
  state.ResetCore();
  state.SetRegisters({{CpuCore::R5, 0xFFFF}, {CpuCore::R6, 0}});
  state.code.AddValue(Encode(kTestOp_SETF, CpuCore::Z, CpuCore::R0));
  state.code.AddValue(Encode(kTestOp_CLRF, CpuCore::ZSCOI, CpuCore::R1));
  state.code.AddValue(Encode(kTestOp_CSTST, CpuCore::R5));
  state.code.AddValue(Encode(kTestOp_NOP));
  state.code.AddValue(Encode(kTestOp_NOP));
  state.code.AddValue(Encode(kTestOp_HALT));
  Processor& processor = GetProcessor();
  processor.SetTrap(0b1, true);

  // A program can't see the trap in ST, and writing ST doesn't change it.
  for (uint16_t ip = 0; ip <= 3; ++ip) {
    EXPECT_LT(processor.Execute(1000), 1000);
    state.Update();
    EXPECT_EQ(state.ip, ip);
  }
  EXPECT_EQ(state.r0, CpuCore::Z);
  EXPECT_EQ(state.r1, 0);
  EXPECT_EQ(state.st, 0x00FF);

  // Clearing the trap while stopped takes effect at the instruction after the
  // one the core stopped before.
  processor.SetTrap(0b1, false);
  EXPECT_EQ(processor.Execute(1000), 1000);
  EXPECT_EQ(processor.GetStoppedCores(), 0);
  state.Update();
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kIdle);
}

TEST_F(CpuCoreTrapTest, RunsCycleForCycleAsWithoutStops) {
  ASSERT_TRUE(Init());  // For Encode.
  const ContentionResult without = RunContention(StopMode::kNone);
  EXPECT_EQ(without.stops, 0);
  ASSERT_EQ(without.checkpoints.size(), 31);
  ASSERT_TRUE(without.checkpoints.back().has_value());

  // The program ran: each core looped and handled its interrupts, and they
  // raced on the counter they share.
  const MachineSnapshot& end = *without.checkpoints.back();
  ASSERT_EQ(end.cycles, 31 * kCheckpointCycles);
  for (int i = 0; i < 3; ++i) {
    const CpuCore::Registers& r = end.registers[i];
    EXPECT_GT(r[CpuCore::R3], 10) << "Core " << i;
    EXPECT_EQ(r[CpuCore::R4], i == 1 ? 2 : 1) << "Core " << i;
  }
  EXPECT_GT(end.memory[1000], 10);

  // Each run with stops matches at every checkpoint where no core had just
  // stopped, the last always among them.
  for (StopMode mode : {StopMode::kEveryInstruction, StopMode::kAtLoop}) {
    const ContentionResult with = RunContention(mode);
    EXPECT_GT(with.stops, mode == StopMode::kAtLoop ? 10 : 100);
    ASSERT_EQ(with.checkpoints.size(), without.checkpoints.size());
    int compared = 0;
    for (int i = 0; i < static_cast<int>(with.checkpoints.size()); ++i) {
      if (with.checkpoints[i].has_value()) {
        EXPECT_TRUE(*with.checkpoints[i] == *without.checkpoints[i])
            << "Checkpoint " << i + 1 << ", mode " << static_cast<int>(mode);
        ++compared;
      }
    }
    EXPECT_TRUE(with.checkpoints.back().has_value());
    EXPECT_GE(compared, 20) << "Mode " << static_cast<int>(mode);
  }
}

TEST_F(CpuCoreTrapTest, DeviceSleepingForLockOfStoppedCore) {
  ASSERT_TRUE(Init());  // For Encode.

  // A stopped core holds its CODE bank's lock, so a device asleep for it stays
  // asleep through the stop, and is woken when the core releases it after
  // resuming, at the cycle it would be without stops.
  const auto [without_cycles, without_registers] =
      RunWithLockSleeper(/*stops=*/false, 500);
  const auto [with_cycles, with_registers] =
      RunWithLockSleeper(/*stops=*/true, 500);
  EXPECT_GT(without_cycles.size(), 10);
  EXPECT_EQ(with_cycles, without_cycles);
  EXPECT_EQ(with_registers, without_registers);
}

TEST_F(CpuCoreTrapTest, ResumingWithNoCyclesEndsTheTrap) {
  ASSERT_TRUE(InitAndReset());
  CoreState& state = GetState();
  Processor& processor = GetProcessor();
  processor.SetTrap(0b1, true);
  EXPECT_EQ(processor.Execute(10), 1);
  EXPECT_EQ(processor.GetStoppedCores(), 0b1);

  // Executing no cycles ends the trap, and the core fetches in the next cycle,
  // without trapping again.
  EXPECT_EQ(processor.Execute(0), 0);
  EXPECT_EQ(processor.GetStoppedCores(), 0);
  EXPECT_EQ(GetCycles(), 1);
  EXPECT_EQ(state.core.GetState(), CpuCore::State::kFetchInstruction);
  EXPECT_EQ(state.core.GetCycles(), 0);
  EXPECT_EQ(processor.Execute(1), 1);
  EXPECT_EQ(processor.GetStoppedCores(), 0);
  state.Update();
  EXPECT_EQ(state.ip, 1);
  EXPECT_EQ(state.core.GetCycles(), kCpuCoreFetchAndDecodeCycles);
}

}  // namespace
}  // namespace oz3
