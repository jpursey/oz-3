// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/registers_view.h"

#include <cstdint>
#include <memory>
#include <string>
#include <string_view>
#include <vector>

#include "absl/algorithm/container.h"
#include "absl/status/statusor.h"
#include "absl/strings/str_format.h"
#include "absl/types/span.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/asm/program_assembler.h"
#include "oz3/core/core_types.h"
#include "oz3/core/cpu_core.h"
#include "oz3/core/memory_bank.h"
#include "oz3/core/processor.h"
#include "oz3/debugger/debug_text.h"
#include "oz3/debugger/debugger.h"
#include "oz3/ozzy/app/debug_target.h"
#include "oz3/ozzy/machine/boot_rom.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/machine/ozzy_settings.h"
#include "oz3/ozzy/machine/ozzy_testing.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_testing.h"
#include "oz3/program/program_loader.h"
#include "oz3/program/program_map.h"

namespace oz3 {
namespace {

using ::testing::ContainsRegex;
using ::testing::Each;
using ::testing::ElementsAre;

// The most cycles a test runs the processor for to reach a stop.
constexpr Cycles kMaxCycles = 10000;

// The words of a program StartInBank1 copies, more than any test's.
constexpr int kCopiedWords = 64;

// Sets each general register to its number plus one, sets I and Z, and loops
// at STOP.
constexpr std::string_view kSetProgram = R"---(
    .STACK 16
    MAIN:
        MVQ R0, 1
        MVQ R1, 2
        MVQ R2, 3
        MVQ R3, 4
        MVQ R4, 5
        MVQ R5, 6
        MVQ R6, 7
        MVQ R7, 8
        EI
        CMP.W R0, R0
    STOP:
        JP STOP
)---";

// Counts in R0 forever.
constexpr std::string_view kCountProgram = R"---(
    .STACK 16
    LOOP:
        ADQ.W R0, 1
        JP LOOP
)---";

// Tests of the registers view, of an Ozzy whose debugger has a module, "TEST",
// for the program the test loads, on core 0.
class RegistersViewTest : public ::testing::Test {
 protected:
  // Creates an Ozzy of `cores` cores, with the debugger attached, and loads
  // `source` as the module, starting core 0 on it.
  void Start(int cores, std::string_view source) {
    OzzySettings settings;
    settings.cores = cores;
    settings.banks = {0x7FFE, 0xFFFF};
    ozzy_ = CreateTestOzzy(settings);
    ASSERT_NE(ozzy_, nullptr);
    processor_ = ozzy_->GetProcessor();
    debugger_.Attach(processor_,
                     {{.cores = kAllCores, .syntax = &GetDefaultSyntax()}});
    program_ = AssembleTestProgram(source);
    ASSERT_NE(program_, nullptr);
    loader_ = std::make_unique<ProgramLoader>(processor_);
    const ProgramLoader::Handle handle = loader_->Load(program_->GetProgram());
    ASSERT_NE(handle, ProgramLoader::kInvalidHandle);
    ASSERT_TRUE(
        debugger_
            .AddModule(1, MakeDebugModule(
                              "TEST", program_->GetProgram(),
                              *loader_->GetProgram(handle),
                              std::make_shared<ProgramMap>(program_->GetMap()),
                              /*cores=*/0b01))
            .ok());
    handle_ = handle;
    CpuCore* const core = processor_->GetCore(0);
    std::unique_ptr<Lock> lock = core->RequestLock();
    ASSERT_TRUE(lock->IsLocked());
    core->Reset(*lock, loader_->GetResetParams(handle));
  }

  // Copies the program's code to the same address in bank 1, and starts
  // `core` running it there, so it never waits on core 0's lock on bank 0.
  void StartInBank1(int core) {
    CpuCore::ResetParams params = loader_->GetResetParams(handle_);
    const absl::Span<const uint16_t> code =
        processor_->GetMemory(0)->GetMem(params.bc, kCopiedWords);
    absl::c_copy(
        code,
        processor_->GetMemory(1)->GetMem(params.bc, kCopiedWords).begin());
    params.mb = CpuCore::Banks::FromWord(params.mb).SetCode(1).ToWord();
    CpuCore* const cpu_core = processor_->GetCore(core);
    std::unique_ptr<Lock> lock = cpu_core->RequestLock();
    ASSERT_TRUE(lock->IsLocked());
    cpu_core->Reset(*lock, params);
  }

  // Runs the processor until it stops at the label `label` in core 0, failing
  // the test if it doesn't.
  void RunToLabel(std::string_view label) {
    const absl::StatusOr<DebugLocation> location =
        ParseLocation(absl::StrFormat("[%s]", label));
    ASSERT_TRUE(location.ok()) << location.status();
    ASSERT_TRUE(debugger_.AddBreakpoint(*location).ok());
    processor_->Execute(kMaxCycles);
    ASSERT_FALSE(debugger_.GetStops().empty());
  }

  // Sets the target live, the processor stopped with `core` the current core,
  // and updates `view`.
  void ShowLive(RegistersView& view, int core) {
    target_ = {.mode = DebugTarget::Mode::kLive,
               .debugger = &debugger_,
               .processor = processor_,
               .core = core};
    view.Update();
  }

  // Sets the target frozen, as the processor runs on, and updates `view`.
  void ShowFrozen(RegistersView& view) {
    target_ = {.mode = DebugTarget::Mode::kFrozen, .core = target_.core};
    view.Update();
  }

  // Sets the target to none, and updates `view`.
  void ShowNone(RegistersView& view) {
    target_ = {};
    view.Update();
  }

  // Returns the registers of `core`.
  CpuCore::Registers GetRegisters(int core) {
    CpuCore::Registers registers;
    processor_->GetCore(core)->GetRegisters(registers);
    return registers;
  }

  // Returns the view's rows at its preferred size within 80 by 25, without
  // trailing spaces.
  std::vector<std::string> GetText(const RegistersView& view) {
    std::vector<std::string> rows =
        GetRows(view.GetText(view.GetPreferredTextSize({80, 25})));
    for (std::string& row : rows) {
      row.erase(row.find_last_not_of(' ') + 1);
    }
    return rows;
  }

  Debugger debugger_;
  std::unique_ptr<Ozzy> ozzy_;
  Processor* processor_ = nullptr;
  std::unique_ptr<AsmProgram> program_;
  std::unique_ptr<ProgramLoader> loader_;
  ProgramLoader::Handle handle_ = ProgramLoader::kInvalidHandle;
  DebugTarget target_;
};

TEST_F(RegistersViewTest, Properties) {
  RegistersView view(&target_);
  EXPECT_EQ(view.GetName(), "registers");
  EXPECT_EQ(view.GetBorder(), ViewBorder::kNone);
  EXPECT_FALSE(view.IsModal());
  EXPECT_FALSE(view.TakesKeys());

  // With no stop, it says so.
  EXPECT_EQ(view.GetPreferredTextSize({.columns = 80, .rows = 25}),
            (TextSize{.columns = 23, .rows = 1}));
  EXPECT_THAT(GetText(view), ElementsAre("The Ozzy isn't stopped."));
}

TEST_F(RegistersViewTest, OneCoreAtAStop) {
  Start(1, kSetProgram);
  RunToLabel("STOP");
  RegistersView view(&target_);
  ShowLive(view, 0);

  const CpuCore::Registers r = GetRegisters(0);
  const CpuCore::Banks banks = CpuCore::Banks::FromWord(r[CpuCore::MB]);
  const std::vector<std::string> rows = GetText(view);
  ASSERT_EQ(rows.size(), 11);
  EXPECT_THAT(rows[0], ContainsRegex(absl::StrFormat(
                           "^Core 0: at \"TEST\"\\[STOP\\] \\(%X:%04X\\), "
                           "[^:]*:15$",
                           banks.code, r[CpuCore::BC] + r[CpuCore::IP])));
  EXPECT_THAT(
      std::vector<std::string>(rows.begin() + 1, rows.end()),
      ElementsAre(
          "R0 0001  R1 0002", "R2 0003  R3 0004", "R4 0005  R5 0006",
          "R6 0007  R7 0008",
          absl::StrFormat("IP %04X  SP %04X", r[CpuCore::IP], r[CpuCore::SP]),
          absl::StrFormat("FP %04X  MB %04X", r[CpuCore::FP], r[CpuCore::MB]),
          absl::StrFormat("BC %04X  BS %04X", r[CpuCore::BC], r[CpuCore::BS]),
          absl::StrFormat("BD %04X  BE %04X", r[CpuCore::BD], r[CpuCore::BE]),
          "ST 0011  Z---I--",
          absl::StrFormat("Banks C%X S%X D%X E%X", banks.code, banks.stack,
                          banks.data, banks.extra)));
}

TEST_F(RegistersViewTest, SeveralCores) {
  // Core 1 counts too, in bank 1, so it runs on while core 0 is stopped, and
  // it is partway through an instruction, as it runs ahead of the processor.
  // Core 2 never started.
  Start(3, kCountProgram);
  StartInBank1(1);
  RunToLabel("LOOP");
  const CpuCore* const core_1 = processor_->GetCore(1);
  ASSERT_EQ(core_1->GetState(), CpuCore::State::kRunInstruction);
  const std::string core_1_at =
      absl::StrFormat("Core 1: partway through the instruction at 1:%04X",
                      core_1->GetInstructionAddress());
  RegistersView view(&target_);
  ShowLive(view, 0);
  std::vector<std::string> rows = GetText(view);
  ASSERT_EQ(rows.size(), 13);
  EXPECT_THAT(rows[0], ContainsRegex("^Core 0: at \"TEST\"\\[LOOP\\] "));
  EXPECT_EQ(rows[11], core_1_at);
  EXPECT_EQ(rows[12], "Core 2: idle");

  // Core 1 as the current core, its IP past the instruction it is in.
  const CpuCore::Registers r = GetRegisters(1);
  ShowLive(view, 1);
  rows = GetText(view);
  ASSERT_EQ(rows.size(), 13);
  EXPECT_EQ(rows[0], core_1_at);
  EXPECT_EQ(rows[5], absl::StrFormat("IP %04X  SP %04X", r[CpuCore::IP],
                                     r[CpuCore::SP]));
  EXPECT_THAT(rows[10], ContainsRegex("^Banks C1 "));
  EXPECT_THAT(rows[11], ContainsRegex("^Core 0: at \"TEST\"\\[LOOP\\] "));
  EXPECT_EQ(rows[12], "Core 2: idle");

  // Core 2 as the current core.
  ShowLive(view, 2);
  rows = GetText(view);
  ASSERT_EQ(rows.size(), 13);
  EXPECT_EQ(rows[0], "Core 2: idle");
  EXPECT_EQ(rows[1], "R0 0000  R1 0000");
  EXPECT_EQ(rows[12], core_1_at);
}

TEST_F(RegistersViewTest, PreferredSizeIsTheLines) {
  Start(2, kSetProgram);
  RunToLabel("STOP");
  RegistersView view(&target_);
  ShowLive(view, 1);

  // The widest line is core 0's.
  const std::vector<std::string> rows = GetText(view);
  ASSERT_EQ(rows.size(), 12);
  EXPECT_EQ(
      view.GetPreferredTextSize({.columns = 80, .rows = 25}),
      (TextSize{.columns = static_cast<int>(rows[11].size()), .rows = 12}));
  EXPECT_EQ(view.GetPreferredTextSize({.columns = 10, .rows = 5}),
            (TextSize{.columns = 10, .rows = 5}));
  EXPECT_THAT(GetRows(view.GetText({.columns = 8, .rows = 2})),
              ElementsAre("Core 1: ", "R0 0000 "));
}

TEST_F(RegistersViewTest, ChangesOnlyWhenTheTextDiffers) {
  Start(2, kCountProgram);
  RunToLabel("LOOP");
  RegistersView view(&target_);
  ViewInSet in_set(&view);
  in_set.Changed();
  ShowLive(view, 0);
  EXPECT_TRUE(in_set.Changed());
  view.Update();
  EXPECT_FALSE(in_set.Changed());
  ShowLive(view, 0);
  EXPECT_FALSE(in_set.Changed());
  ShowLive(view, 1);
  EXPECT_TRUE(in_set.Changed());
  ShowLive(view, 0);
  in_set.Changed();

  // A step changes core 0's registers, which the next Update shows.
  debugger_.Step(0);
  processor_->Execute(kMaxCycles);
  ASSERT_FALSE(debugger_.GetStops().empty());
  EXPECT_FALSE(in_set.Changed());
  view.Update();
  EXPECT_TRUE(in_set.Changed());
  EXPECT_EQ(GetText(view)[1], "R0 0001  R1 0000");

  ShowNone(view);
  EXPECT_TRUE(in_set.Changed());
  EXPECT_THAT(GetText(view), ElementsAre("The Ozzy isn't stopped."));
}

TEST_F(RegistersViewTest, FrozenKeepsTheStopFaint) {
  Start(1, kCountProgram);
  RunToLabel("LOOP");
  RegistersView view(&target_);
  ViewInSet in_set(&view);
  ShowLive(view, 0);
  const std::vector<std::string> stopped = GetText(view);
  in_set.Changed();

  // Frozen, the lines stay as they were, faint, as the processor runs on.
  ShowFrozen(view);
  EXPECT_TRUE(in_set.Changed());
  debugger_.Continue();
  processor_->Execute(100);
  view.Update();
  EXPECT_EQ(GetText(view), stopped);
  const TextContent& text =
      view.GetText(view.GetPreferredTextSize({.columns = 80, .rows = 25}));
  for (int row = 0; row < text.size.rows; ++row) {
    EXPECT_THAT(GetRowAttributes(text, row), Each(kTextFaint)) << row;
  }
  ShowFrozen(view);
  EXPECT_FALSE(in_set.Changed());

  // The next stop is live again, and not faint.
  RunToLabel("LOOP");
  ShowLive(view, 0);
  EXPECT_TRUE(in_set.Changed());
  EXPECT_THAT(GetRowAttributes(view.GetText({.columns = 16, .rows = 1}), 0),
              Each(0));

  // With no stop, it says so, not faint.
  ShowNone(view);
  EXPECT_THAT(GetText(view), ElementsAre("The Ozzy isn't stopped."));
  EXPECT_THAT(GetRowAttributes(view.GetText({.columns = 23, .rows = 1}), 0),
              Each(0));
}

}  // namespace
}  // namespace oz3
