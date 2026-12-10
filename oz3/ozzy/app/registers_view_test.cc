// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/registers_view.h"

#include <cstdint>
#include <iterator>
#include <memory>
#include <string>
#include <string_view>
#include <utility>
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
#include "oz3/devices/keyboard/keyboard.h"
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
using ::testing::StartsWith;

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

// Returns the view's rows four to a row with no values, after `first`.
std::vector<std::string> GetNoValueRows(std::string first) {
  return {std::move(first),
          "R0 ????  R1 ????  R2 ????  R3 ????",
          "R4 ????  R5 ????  R6 ????  R7 ????",
          "IP ????  SP ????  FP ????  MB ????",
          "BC ????  BS ????  BD ????  BE ????",
          "ST ????  ???????",
          "MB C:? S:? D:? E:?"};
}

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

  // Sets the Ozzy stopped, with `core` the current core, and updates `view`.
  void ShowStopped(RegistersView& view, int core) {
    target_.SetStopped(&debugger_, processor_, core);
    view.Update();
  }

  // Ends the stop, as the Ozzy runs on, and updates `view`.
  void ShowEndStop(RegistersView& view) {
    target_.EndStop();
    view.Update();
  }

  // Sets the Ozzy off, and updates `view`.
  void ShowOff(RegistersView& view) {
    target_.SetOff();
    view.Update();
  }

  // Steps core 0 with no stop for the target, as only the processor stops.
  void Step() {
    debugger_.Step(0);
    processor_->Execute(kMaxCycles);
    ASSERT_FALSE(debugger_.GetStops().empty());
  }

  // Returns the row of IP that core 0's registers are written in, four to a
  // row.
  std::string GetIpRow() {
    const CpuCore::Registers r = GetRegisters(0);
    return absl::StrFormat("IP %04X  SP %04X  FP %04X  MB %04X", r[CpuCore::IP],
                           r[CpuCore::SP], r[CpuCore::FP], r[CpuCore::MB]);
  }

  // Returns the registers of `core`.
  CpuCore::Registers GetRegisters(int core) {
    CpuCore::Registers registers;
    processor_->GetCore(core)->GetRegisters(registers);
    return registers;
  }

  // Returns the view's rows at its preferred size within `columns` by 25,
  // without trailing spaces.
  std::vector<std::string> GetText(const RegistersView& view,
                                   int columns = 80) {
    return GetTextAt(
        view, view.GetPreferredTextSize({.columns = columns, .rows = 25}));
  }

  // Returns the view's rows laid out at `size`, without trailing spaces.
  std::vector<std::string> GetTextAt(const RegistersView& view, TextSize size) {
    std::vector<std::string> rows = GetRows(view.GetText(size));
    for (std::string& row : rows) {
      row.erase(row.find_last_not_of(' ') + 1);
    }
    return rows;
  }

  // Returns the attributes of every cell of the view at its preferred size
  // within 80 by 25.
  std::vector<uint8_t> GetAttributes(const RegistersView& view) {
    const TextContent& text =
        view.GetText(view.GetPreferredTextSize({.columns = 80, .rows = 25}));
    std::vector<uint8_t> attributes;
    for (int row = 0; row < text.size.rows; ++row) {
      absl::c_copy(GetRowAttributes(text, row), std::back_inserter(attributes));
    }
    return attributes;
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
}

TEST_F(RegistersViewTest, OffShowsNoValuesFaint) {
  RegistersView view(&target_);
  view.Update();
  EXPECT_EQ(GetText(view), GetNoValueRows("Core 0: off"));
  EXPECT_THAT(GetAttributes(view), Each(kTextFaint));
  EXPECT_THAT(
      GetText(view, RegistersView::kWideColumns - 1),
      ElementsAre("Core 0: off", "R0 ????  R1 ????", "R2 ????  R3 ????",
                  "R4 ????  R5 ????", "R6 ????  R7 ????", "IP ????  SP ????",
                  "FP ????  MB ????", "BC ????  BS ????", "BD ????  BE ????",
                  "ST ????  ???????", "MB C:? S:? D:? E:?"));
}

TEST_F(RegistersViewTest, RunningBeforeAStopShowsNoValuesFaint) {
  RegistersView view(&target_);
  target_.SetRunning();
  view.Update();
  EXPECT_EQ(GetText(view), GetNoValueRows("Core 0: running"));
  EXPECT_THAT(GetAttributes(view), Each(kTextFaint));
}

TEST_F(RegistersViewTest, StoppedFourToARow) {
  Start(1, kSetProgram);
  RunToLabel("STOP");
  RegistersView view(&target_);
  ShowStopped(view, 0);

  const CpuCore::Registers r = GetRegisters(0);
  const CpuCore::Banks banks = CpuCore::Banks::FromWord(r[CpuCore::MB]);
  const std::vector<std::string> rows = GetText(view);
  ASSERT_EQ(rows.size(), 7);
  EXPECT_THAT(rows[0], ContainsRegex(absl::StrFormat(
                           "^Core 0: at \"TEST\"\\[STOP\\] \\(%X:%04X\\), "
                           "[^:]*:15$",
                           banks.code, r[CpuCore::BC] + r[CpuCore::IP])));
  EXPECT_THAT(
      std::vector<std::string>(rows.begin() + 1, rows.end()),
      ElementsAre(
          "R0 0001  R1 0002  R2 0003  R3 0004",
          "R4 0005  R5 0006  R6 0007  R7 0008",
          absl::StrFormat("IP %04X  SP %04X  FP %04X  MB %04X", r[CpuCore::IP],
                          r[CpuCore::SP], r[CpuCore::FP], r[CpuCore::MB]),
          absl::StrFormat("BC %04X  BS %04X  BD %04X  BE %04X", r[CpuCore::BC],
                          r[CpuCore::BS], r[CpuCore::BD], r[CpuCore::BE]),
          "ST 0011  Z---I--",
          absl::StrFormat("MB C:%X S:%X D:%X E:%X", banks.code, banks.stack,
                          banks.data, banks.extra)));
  EXPECT_THAT(GetAttributes(view), Each(0));
}

TEST_F(RegistersViewTest, StoppedTwoToARow) {
  Start(1, kSetProgram);
  RunToLabel("STOP");
  RegistersView view(&target_);
  ShowStopped(view, 0);

  const CpuCore::Registers r = GetRegisters(0);
  const CpuCore::Banks banks = CpuCore::Banks::FromWord(r[CpuCore::MB]);
  const std::vector<std::string> rows =
      GetText(view, RegistersView::kWideColumns - 1);
  ASSERT_EQ(rows.size(), 11);
  EXPECT_THAT(rows[0], ContainsRegex("^Core 0: at \"TEST\"\\[STOP\\] "));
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
          absl::StrFormat("MB C:%X S:%X D:%X E:%X", banks.code, banks.stack,
                          banks.data, banks.extra)));
}

TEST_F(RegistersViewTest, LaysOutForItsSize) {
  RegistersView view(&target_);
  view.Update();

  // kPreferredColumns wide where there is room, and four to a row where they
  // fit, and otherwise two.
  EXPECT_EQ(view.GetPreferredTextSize({.columns = 80, .rows = 25}),
            (TextSize{.columns = RegistersView::kPreferredColumns, .rows = 7}));
  EXPECT_EQ(view.GetPreferredTextSize(
                {.columns = RegistersView::kWideColumns - 1, .rows = 25}),
            (TextSize{.columns = RegistersView::kWideColumns - 1, .rows = 11}));
  EXPECT_EQ(view.GetPreferredTextSize({.columns = 10, .rows = 5}),
            (TextSize{.columns = 10, .rows = 5}));
  EXPECT_THAT(GetRows(view.GetText({.columns = 8, .rows = 3})),
              ElementsAre("Core 0: ", "R0 ???? ", "R2 ???? "));
  EXPECT_THAT(GetRows(view.GetText(
                  {.columns = RegistersView::kWideColumns, .rows = 2})),
              ElementsAre("Core 0: off                       ",
                          "R0 ????  R1 ????  R2 ????  R3 ????"));

  // A stop's first line is longer, which doesn't change the size.
  Start(1, kSetProgram);
  RunToLabel("STOP");
  ShowStopped(view, 0);
  const std::vector<std::string> rows = GetText(view);
  ASSERT_GT(static_cast<int>(rows[0].size()), RegistersView::kWideColumns);
  EXPECT_EQ(view.GetPreferredTextSize({.columns = 80, .rows = 25}),
            (TextSize{.columns = RegistersView::kPreferredColumns, .rows = 7}));
  EXPECT_EQ(view.GetPreferredTextSize({.columns = 40, .rows = 25}),
            (TextSize{.columns = 40, .rows = 7}));
}

TEST_F(RegistersViewTest, PrefersTheRowsItWrites) {
  // Laid out with rows to spare, wide and narrow, off and at a stop, the view
  // writes exactly the rows it prefers.
  RegistersView view(&target_);
  view.Update();
  for (int pass = 0; pass < 2; ++pass) {
    if (pass == 1) {
      Start(1, kSetProgram);
      RunToLabel("STOP");
      ShowStopped(view, 0);
    }
    for (const int columns :
         {RegistersView::kWideColumns, RegistersView::kWideColumns - 1}) {
      const TextSize max = {.columns = columns, .rows = 30};
      const std::vector<std::string> rows = GetRows(view.GetText(max));
      int written = 0;
      for (int row = 0; row < static_cast<int>(rows.size()); ++row) {
        if (rows[row].find_first_not_of(' ') != std::string::npos) {
          written = row + 1;
        }
      }
      EXPECT_EQ(view.GetPreferredTextSize(max).rows, written)
          << "columns " << columns << ", pass " << pass;
    }
  }
}

TEST_F(RegistersViewTest, OnlyACoreBetweenInstructionsHasValues) {
  // Core 1 counts too, in bank 1, so it runs on while core 0 is stopped, and
  // it is partway through an instruction, as it runs ahead of the processor.
  // Core 2 never started.
  Start(3, kCountProgram);
  StartInBank1(1);
  RunToLabel("LOOP");
  const CpuCore* const core_1 = processor_->GetCore(1);
  ASSERT_EQ(core_1->GetState(), CpuCore::State::kRunInstruction);
  RegistersView view(&target_);

  // Partway through an instruction, it has no values, and isn't faint.
  ShowStopped(view, 1);
  EXPECT_EQ(GetText(view),
            GetNoValueRows(absl::StrFormat(
                "Core 1: partway through the instruction at 1:%04X",
                core_1->GetInstructionAddress())));
  EXPECT_THAT(GetAttributes(view), Each(0));

  // Idle, it has its values.
  ShowStopped(view, 2);
  const std::vector<std::string> rows = GetText(view);
  ASSERT_EQ(rows.size(), 7);
  EXPECT_EQ(rows[0], "Core 2: idle");
  EXPECT_EQ(rows[1], "R0 0000  R1 0000  R2 0000  R3 0000");
  EXPECT_EQ(rows[5], "ST 0000  -------");
}

TEST_F(RegistersViewTest, ChangesOnlyWhenTheTextDiffers) {
  Start(2, kCountProgram);
  RunToLabel("LOOP");
  RegistersView view(&target_);
  ViewInSet in_set(&view);
  in_set.Changed();

  // Off at first, as it was created.
  view.Update();
  EXPECT_FALSE(in_set.Changed());
  ShowStopped(view, 0);
  EXPECT_TRUE(in_set.Changed());
  view.Update();
  EXPECT_FALSE(in_set.Changed());
  ShowStopped(view, 0);
  EXPECT_FALSE(in_set.Changed());
  ShowStopped(view, 1);
  EXPECT_TRUE(in_set.Changed());
  ShowStopped(view, 0);
  in_set.Changed();

  // A step changes core 0's registers, which its stop shows.
  debugger_.Step(0);
  processor_->Execute(kMaxCycles);
  ASSERT_FALSE(debugger_.GetStops().empty());
  EXPECT_FALSE(in_set.Changed());
  ShowStopped(view, 0);
  EXPECT_TRUE(in_set.Changed());
  EXPECT_EQ(GetText(view)[1], "R0 0001  R1 0000  R2 0000  R3 0000");
}

TEST_F(RegistersViewTest, ReadsOnlyWhenTheStopTheCoreOrTheModulesChange) {
  Start(2, kCountProgram);
  RunToLabel("LOOP");
  RegistersView view(&target_);
  ViewInSet in_set(&view);
  ShowStopped(view, 0);
  const std::vector<std::string> stopped = GetText(view);
  in_set.Changed();

  // Registers that change within a stop aren't read again: the view shows
  // what was read at the stop.
  Step();
  view.Update();
  EXPECT_FALSE(in_set.Changed());
  EXPECT_EQ(GetText(view), stopped);

  // A core change by key reads it again.
  ASSERT_TRUE(view.HandleKey(kKeyRight | kKeyCtrl));
  ASSERT_TRUE(view.HandleKey(kKeyLeft | kKeyCtrl));
  EXPECT_TRUE(in_set.Changed());
  EXPECT_EQ(GetText(view)[3], GetIpRow());

  // So does a core change by `core N`.
  Step();
  target_.SetCore(1);
  view.Update();
  target_.SetCore(0);
  view.Update();
  EXPECT_EQ(GetText(view)[3], GetIpRow());

  // So does a module added.
  Step();
  view.Update();
  EXPECT_NE(GetText(view)[3], GetIpRow());
  ASSERT_TRUE(debugger_.AddModule(1, *debugger_.GetModule(1)).ok());
  view.Update();
  EXPECT_EQ(GetText(view)[3], GetIpRow());

  // And a new stop.
  Step();
  view.Update();
  EXPECT_NE(GetText(view)[3], GetIpRow());
  ShowStopped(view, 0);
  EXPECT_EQ(GetText(view)[3], GetIpRow());
}

TEST_F(RegistersViewTest, RunningKeepsTheStopFaintUntilOff) {
  Start(1, kCountProgram);
  RunToLabel("LOOP");
  RegistersView view(&target_);
  ViewInSet in_set(&view);
  ShowStopped(view, 0);
  const std::vector<std::string> stopped = GetText(view);
  in_set.Changed();

  // Running, the lines stay as they were, faint, as the processor runs on.
  ShowEndStop(view);
  EXPECT_TRUE(in_set.Changed());
  debugger_.Continue();
  processor_->Execute(100);
  view.Update();
  EXPECT_FALSE(in_set.Changed());
  EXPECT_EQ(GetText(view), stopped);
  EXPECT_THAT(GetAttributes(view), Each(kTextFaint));

  // The next stop is read again, and not faint.
  RunToLabel("LOOP");
  ShowStopped(view, 0);
  EXPECT_TRUE(in_set.Changed());
  EXPECT_THAT(GetAttributes(view), Each(0));

  // Off, it has no values again, and running on doesn't bring them back.
  ShowEndStop(view);
  ShowOff(view);
  EXPECT_TRUE(in_set.Changed());
  EXPECT_EQ(GetText(view), GetNoValueRows("Core 0: off"));
  EXPECT_THAT(GetAttributes(view), Each(kTextFaint));
  target_.SetRunning();
  view.Update();
  EXPECT_TRUE(in_set.Changed());
  EXPECT_EQ(GetText(view), GetNoValueRows("Core 0: running"));
  EXPECT_THAT(GetAttributes(view), Each(kTextFaint));
}

TEST_F(RegistersViewTest, CtrlLeftAndRightShowTheCoreBeforeAndAfter) {
  Start(3, kSetProgram);
  RunToLabel("STOP");
  RegistersView view(&target_);
  ViewInSet in_set(&view);
  ShowStopped(view, 0);
  in_set.Changed();

  // Each key shows the other core at once, and the next stays at the last.
  EXPECT_TRUE(view.HandleKey(kKeyRight | kKeyCtrl));
  EXPECT_TRUE(in_set.Changed());
  EXPECT_EQ(GetText(view)[0], "Core 1: idle");
  EXPECT_TRUE(view.HandleKey(kKeyRight | kKeyCtrl));
  EXPECT_EQ(GetText(view)[0], "Core 2: idle");
  in_set.Changed();
  EXPECT_TRUE(view.HandleKey(kKeyRight | kKeyCtrl));
  EXPECT_FALSE(in_set.Changed());
  EXPECT_EQ(GetText(view)[0], "Core 2: idle");

  // The view's core is its own: the current core stays core 0.
  EXPECT_EQ(target_.GetCore(), 0);
  view.Update();
  EXPECT_EQ(GetText(view)[0], "Core 2: idle");

  // Ctrl+Left stays at the first.
  EXPECT_TRUE(view.HandleKey(kKeyLeft | kKeyCtrl));
  EXPECT_EQ(GetText(view)[0], "Core 1: idle");
  EXPECT_TRUE(view.HandleKey(kKeyLeft | kKeyCtrl));
  EXPECT_TRUE(view.HandleKey(kKeyLeft | kKeyCtrl));
  EXPECT_THAT(GetText(view)[0], StartsWith("Core 0: at \"TEST\"[STOP]"));

  // Other keys aren't taken.
  EXPECT_FALSE(view.HandleKey('a'));
}

TEST_F(RegistersViewTest, LeftAndRightAreNotTaken) {
  Start(3, kSetProgram);
  RunToLabel("STOP");
  RegistersView view(&target_);
  ViewInSet in_set(&view);
  ShowStopped(view, 0);
  ASSERT_TRUE(view.HandleKey(kKeyRight | kKeyCtrl));
  const std::vector<std::string> shown = GetText(view);
  ASSERT_EQ(shown[0], "Core 1: idle");
  in_set.Changed();

  EXPECT_FALSE(view.HandleKey(kKeyLeft));
  EXPECT_FALSE(view.HandleKey(kKeyRight));
  EXPECT_FALSE(in_set.Changed());
  EXPECT_EQ(GetText(view), shown);
  view.Update();
  EXPECT_EQ(GetText(view), shown);
}

TEST_F(RegistersViewTest, FollowsTheCurrentCoreWhenItChangesOrIsChosen) {
  Start(3, kSetProgram);
  RunToLabel("STOP");
  RegistersView view(&target_);
  ShowStopped(view, 0);
  ASSERT_TRUE(view.HandleKey(kKeyRight | kKeyCtrl));
  ASSERT_EQ(GetText(view)[0], "Core 1: idle");

  // A stop on the core that was already current keeps the view's core.
  ShowEndStop(view);
  EXPECT_EQ(GetText(view)[0], "Core 1: idle");
  ShowStopped(view, 0);
  EXPECT_EQ(GetText(view)[0], "Core 1: idle");

  // A stop on another core shows it.
  ShowStopped(view, 2);
  EXPECT_EQ(GetText(view)[0], "Core 2: idle");

  // So do stops on another core and back again before the view updates.
  ASSERT_TRUE(view.HandleKey(kKeyLeft | kKeyCtrl));
  ASSERT_EQ(GetText(view)[0], "Core 1: idle");
  target_.SetStopped(&debugger_, processor_, 0);
  ShowStopped(view, 2);
  EXPECT_EQ(GetText(view)[0], "Core 2: idle");

  // Choosing a core shows it, even the one that is already current.
  ASSERT_TRUE(view.HandleKey(kKeyLeft | kKeyCtrl));
  ASSERT_EQ(GetText(view)[0], "Core 1: idle");
  target_.SetCore(2);
  view.Update();
  EXPECT_EQ(GetText(view)[0], "Core 2: idle");

  // A key after a choice the view hasn't updated for starts from the chosen
  // core.
  target_.SetCore(0);
  ASSERT_TRUE(view.HandleKey(kKeyRight | kKeyCtrl));
  EXPECT_EQ(GetText(view)[0], "Core 1: idle");
  view.Update();
  EXPECT_EQ(GetText(view)[0], "Core 1: idle");
}

TEST_F(RegistersViewTest, ScrollsWhenItDoesNotFit) {
  Start(1, kSetProgram);
  RunToLabel("STOP");
  RegistersView view(&target_);
  ViewInSet in_set(&view);
  ShowStopped(view, 0);

  // Four to a row, the 7 lines scroll by 4 in 3 rows, from the top.
  constexpr TextSize kWide = {.columns = RegistersView::kWideColumns,
                              .rows = 3};
  EXPECT_THAT(GetTextAt(view, kWide)[0], StartsWith("Core 0: "));
  EXPECT_TRUE(view.HandleKey(kKeyUp));
  EXPECT_THAT(GetTextAt(view, kWide)[0], StartsWith("Core 0: "));
  in_set.Changed();
  EXPECT_TRUE(view.HandleKey(kKeyDown));
  EXPECT_TRUE(in_set.Changed());
  EXPECT_THAT(GetTextAt(view, kWide)[0], StartsWith("R0 0001  R1 0002"));
  EXPECT_TRUE(view.HandleKey(kKeyPageDown));
  EXPECT_THAT(GetTextAt(view, kWide)[0], StartsWith("IP "));
  EXPECT_TRUE(view.HandleKey(kKeyPageDown));
  EXPECT_THAT(
      GetTextAt(view, kWide),
      ElementsAre(StartsWith("BC "), "ST 0011  Z---I--", StartsWith("MB C:")));
  in_set.Changed();
  EXPECT_TRUE(view.HandleKey(kKeyDown));
  EXPECT_FALSE(in_set.Changed());
  EXPECT_TRUE(view.HandleKey(kKeyPageUp));
  EXPECT_THAT(GetTextAt(view, kWide)[0], StartsWith("R4 0005  R5 0006"));
  EXPECT_TRUE(view.HandleKey(kKeyHome));
  EXPECT_THAT(GetTextAt(view, kWide)[0], StartsWith("Core 0: "));
  EXPECT_TRUE(view.HandleKey(kKeyEnd));
  EXPECT_THAT(GetTextAt(view, kWide)[0], StartsWith("BC "));

  // Two to a row, the 11 lines scroll by 8, and End goes to the last.
  constexpr TextSize kNarrow = {.columns = RegistersView::kWideColumns - 1,
                                .rows = 3};
  EXPECT_THAT(GetTextAt(view, kNarrow)[0], StartsWith("R6 0007  R7 0008"));
  EXPECT_TRUE(view.HandleKey(kKeyEnd));
  EXPECT_THAT(
      GetTextAt(view, kNarrow),
      ElementsAre(StartsWith("BD "), "ST 0011  Z---I--", StartsWith("MB C:")));

  // Four to a row again, it is kept within the lines, and scrolls from there.
  EXPECT_THAT(GetTextAt(view, kWide)[0], StartsWith("BC "));
  EXPECT_TRUE(view.HandleKey(kKeyUp));
  EXPECT_THAT(GetTextAt(view, kWide)[0], StartsWith("IP "));

  // Where they fit, they don't scroll.
  constexpr TextSize kTall = {.columns = RegistersView::kWideColumns,
                              .rows = 7};
  EXPECT_THAT(GetTextAt(view, kTall)[0], StartsWith("Core 0: "));
  EXPECT_TRUE(view.HandleKey(kKeyDown));
  EXPECT_THAT(GetTextAt(view, kTall)[0], StartsWith("Core 0: "));
}

TEST_F(RegistersViewTest, KeysScrollThroughEveryLineItWrites) {
  // The keys count the lines the view writes in each layout: Down reaches the
  // last of them, and stops there, and Up from End shows the one before it.
  Start(1, kSetProgram);
  RunToLabel("STOP");
  RegistersView view(&target_);
  ShowStopped(view, 0);
  for (const int columns :
       {RegistersView::kWideColumns, RegistersView::kWideColumns - 1}) {
    SCOPED_TRACE(columns);
    const int lines =
        view.GetPreferredTextSize({.columns = columns, .rows = 25}).rows;
    const TextSize size = {.columns = columns, .rows = 1};
    GetTextAt(view, size);
    ASSERT_TRUE(view.HandleKey(kKeyHome));
    for (int line = 1; line < lines; ++line) {
      ASSERT_TRUE(view.HandleKey(kKeyDown));
    }
    EXPECT_THAT(GetTextAt(view, size)[0], StartsWith("MB C:"));
    ASSERT_TRUE(view.HandleKey(kKeyDown));
    EXPECT_THAT(GetTextAt(view, size)[0], StartsWith("MB C:"));
    ASSERT_TRUE(view.HandleKey(kKeyEnd));
    ASSERT_TRUE(view.HandleKey(kKeyUp));
    EXPECT_THAT(GetTextAt(view, size)[0], StartsWith("ST "));
  }
}

TEST_F(RegistersViewTest, OnlyScrollsWhileRunningOrOff) {
  Start(2, kSetProgram);
  RegistersView view(&target_);
  constexpr TextSize kSize = {.columns = RegistersView::kWideColumns,
                              .rows = 3};

  // Off, Ctrl+Left and Ctrl+Right do nothing, and the rest scroll.
  view.Update();
  GetTextAt(view, kSize);
  EXPECT_FALSE(view.HandleKey(kKeyRight | kKeyCtrl));
  EXPECT_FALSE(view.HandleKey(kKeyLeft | kKeyCtrl));
  EXPECT_TRUE(view.HandleKey(kKeyDown));
  EXPECT_EQ(GetTextAt(view, kSize)[0], "R0 ????  R1 ????  R2 ????  R3 ????");
  EXPECT_TRUE(view.HandleKey(kKeyHome));

  // Running before a stop, the same.
  target_.SetRunning();
  view.Update();
  EXPECT_FALSE(view.HandleKey(kKeyRight | kKeyCtrl));
  EXPECT_TRUE(view.HandleKey(kKeyEnd));
  EXPECT_EQ(GetTextAt(view, kSize)[2], "MB C:? S:? D:? E:?");
  EXPECT_TRUE(view.HandleKey(kKeyHome));

  // Running on from a stop, even before the view next updates, Ctrl+Right
  // reads no core, and Down scrolls the stop's lines.
  RunToLabel("STOP");
  ShowStopped(view, 0);
  const std::vector<std::string> stopped = GetText(view);
  GetTextAt(view, kSize);
  target_.EndStop();
  EXPECT_FALSE(view.HandleKey(kKeyRight | kKeyCtrl));
  EXPECT_TRUE(view.HandleKey(kKeyDown));
  view.Update();
  EXPECT_EQ(GetTextAt(view, kSize)[0], stopped[1]);
  EXPECT_EQ(GetText(view), stopped);
}

TEST_F(RegistersViewTest, OffDropsItsCoreAndScroll) {
  // As a restart powers the Ozzy off and on again in one frame, only the
  // view's Update at off sees it off.
  Start(2, kSetProgram);
  RunToLabel("STOP");
  RegistersView view(&target_);
  ShowStopped(view, 0);
  constexpr TextSize kSize = {.columns = RegistersView::kWideColumns,
                              .rows = 3};
  GetTextAt(view, kSize);
  ASSERT_TRUE(view.HandleKey(kKeyRight | kKeyCtrl));
  ASSERT_TRUE(view.HandleKey(kKeyDown));
  ASSERT_EQ(GetTextAt(view, kSize)[0], "R0 0000  R1 0000  R2 0000  R3 0000");

  ShowOff(view);
  EXPECT_EQ(GetTextAt(view, kSize)[0], "Core 0: off");
  target_.SetRunning();
  target_.SetStopped(&debugger_, processor_, 0);
  view.Update();
  EXPECT_THAT(GetTextAt(view, kSize)[0], StartsWith("Core 0: at "));
}

TEST_F(RegistersViewTest, RestartBetweenUpdatesShowsTheCurrentCore) {
  // Even if the view never updated while the Ozzy was off, it follows the
  // current core of the next stop.
  Start(2, kSetProgram);
  RunToLabel("STOP");
  RegistersView view(&target_);
  ShowStopped(view, 0);
  ASSERT_TRUE(view.HandleKey(kKeyRight | kKeyCtrl));
  ASSERT_EQ(GetText(view)[0], "Core 1: idle");

  target_.SetOff();
  target_.SetRunning();
  target_.SetStopped(&debugger_, processor_, 0);
  view.Update();
  EXPECT_THAT(GetText(view)[0], StartsWith("Core 0: at "));
}

}  // namespace
}  // namespace oz3
