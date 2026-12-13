// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/debug_commands.h"

#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <utility>

#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "absl/time/time.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/asm/program_assembler.h"
#include "oz3/core/cpu_core.h"
#include "oz3/core/lockable.h"
#include "oz3/debugger/debugger.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/app/app_state_testing.h"
#include "oz3/ozzy/app/break_state.h"
#include "oz3/ozzy/app/off_state.h"
#include "oz3/ozzy/app/on_state.h"
#include "oz3/ozzy/app/run_state.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/machine/ozzy_settings.h"
#include "oz3/ozzy/machine/ozzy_testing.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_set.h"
#include "oz3/ozzy/ui/view_testing.h"
#include "oz3/program/program_map.h"
#include "oz3/program/program_map_file.h"

namespace oz3 {
namespace {

using ::testing::ElementsAre;
using ::testing::HasSubstr;
using ::testing::IsEmpty;
using ::testing::StartsWith;

// The program of the test's modules, whose LOOP is the word after MAIN.
constexpr std::string_view kModuleSource = R"(
    .SEGMENT code CODE
    MAIN:
        MVQ R0, 1
    LOOP:
        JP LOOP
)";

// A program with two segments, whose map fits none of the test's modules.
constexpr std::string_view kTwoSegmentSource = R"(
    .SEGMENT code CODE
        HALT
    .SEGMENT data DATA
        .DW 0
)";

// Tells the debug port of module 5, "AB", at 0:2000, then halts.
constexpr std::string_view kAnnounceAb = R"---(
    .SEGMENT main CODE
    start:
        OUTS.ID 5, 00010001h    ; Start a loaded record
        JC NS, start
        MOV R1, record
        MVQ R7, 15
    send:
        OUTR.IW 5, (R1)
        JC NS, send
    wait:
        TSTP.I 5
        JC S, wait
        HALT
    .SEGMENT vars DATA
    record:
        .DW 5, 0FFFFh, 4241h, 0, 0, 0, 0, 0, 0, 0, 1, 1
        .DW 0, 2000h, 10h
)---";

// The time of an update, at about 60 frames a second.
constexpr absl::Duration kFrameTime = absl::Microseconds(16667);

// Tests of the commands, run by the app's states on an Ozzy that is on, with
// two cores and two modules of kModuleSource added: "A" at 1:1000 and "B" at
// 1:2000.
class DebugCommandsTest : public AppStateTest {
 protected:
  void SetUp() override {
    OzzySettings settings;
    settings.cores = 2;
    CreateStates(std::move(settings));
    Enter<OnState>();
    ASSERT_TRUE(IsActive<RunState>());

    program_ = AssembleTestProgram(kModuleSource);
    ASSERT_NE(program_, nullptr);
    AddModule(1, "A", 0x1000);
    AddModule(2, "B", 0x2000);
  }

  // Adds a module of kModuleSource named `name`, with its map, at `address`
  // in bank 1.
  void AddModule(int id, std::string_view name, uint16_t address) {
    const absl::Status status = debugger()->AddModule(
        id, {.name = std::string(name),
             .segments = {{.bank = 1, .address = address, .size = 0x10}},
             .map = std::make_shared<const ProgramMap>(program_->GetMap())});
    ASSERT_TRUE(status.ok()) << status;
  }

  // Writes the map of the program `source` to `path`.
  void WriteMap(std::string_view path, std::string_view source) {
    std::unique_ptr<AsmProgram> program = AssembleTestProgram(source);
    ASSERT_NE(program, nullptr);
    const absl::Status status =
        WriteProgramMapFile(file_system_, path, program->GetMap());
    ASSERT_TRUE(status.ok()) << status;
  }

  // Powers the Ozzy off, then on, with the commands, as `off` and `on` do.
  void PowerCycle() {
    Run("off");
    states_->Update(absl::ZeroDuration());
    ASSERT_TRUE(IsActive<OffState>());
    Run("on");
    states_->Update(absl::ZeroDuration());
    ASSERT_TRUE(IsActive<OnState>());
  }

  // Gives the debugger's views the processor, as a stop does, and opens the
  // panel.
  void ShowStop() {
    debugger_views_->Show(debugger(), host_->GetOzzy()->GetProcessor(), 0);
    panel_.SetOpen(true);
  }

  Debugger* debugger() { return host_->GetDebugger(); }

  std::unique_ptr<AsmProgram> program_;
};

//==============================================================================
// bp
//==============================================================================

TEST_F(DebugCommandsTest, HelpListsWhatEachDoes) {
  absl::StatusOr<std::string> help = panel_.GetCommands()->GetHelp("bp");
  ASSERT_TRUE(help.ok()) << help.status();
  EXPECT_THAT(*help, HasSubstr("\nbp toggle [<location>]: "));
  help = panel_.GetCommands()->GetHelp("module");
  ASSERT_TRUE(help.ok()) << help.status();
  EXPECT_THAT(*help, HasSubstr("\nmodule map \"<name>\" \"<map>\": "));
}

TEST_F(DebugCommandsTest, BpWithoutWhatToDo) {
  EXPECT_THAT(RunError("bp"), HasSubstr("Expected set, clear, toggle"));
  EXPECT_THAT(RunError("bp frob"), HasSubstr("Expected set, clear, toggle"));
  EXPECT_THAT(RunError("bp set"), HasSubstr("Expected a location"));
  EXPECT_THAT(RunError("bp clear"), HasSubstr("Expected a breakpoint's id"));
  EXPECT_THAT(RunError("bp list 1"), HasSubstr("Unexpected text"));
}

TEST_F(DebugCommandsTest, BpCompletesItsActions) {
  CommandRegistry* const commands = panel_.GetCommands();
  EXPECT_THAT(commands->Complete("bp ").words,
              ElementsAre("set", "clear", "toggle", "enable", "disable",
                          "switch", "list"));
  EXPECT_THAT(commands->Complete("bp s").words, ElementsAre("set", "switch"));
  EXPECT_THAT(commands->Complete("BP L").words, ElementsAre("list"));
  EXPECT_THAT(commands->Complete("bp list ").words, IsEmpty());
  EXPECT_THAT(commands->Complete("bp toggle ").words, IsEmpty());
}

TEST_F(DebugCommandsTest, BpCompletesIdsAsTheyChange) {
  CommandRegistry* const commands = panel_.GetCommands();
  EXPECT_THAT(commands->Complete("bp clear ").words, ElementsAre("all"));
  Run("bp set [MAIN]");
  Run("bp set [LOOP]");
  EXPECT_THAT(commands->Complete("bp clear ").words,
              ElementsAre("1", "2", "all"));
  EXPECT_THAT(commands->Complete("bp enable 2").words, ElementsAre("2"));
  Run("bp clear 1");
  EXPECT_THAT(commands->Complete("BP DISABLE ").words, ElementsAre("2", "all"));
  EXPECT_THAT(commands->Complete("bp clear 2 ").words, IsEmpty());
}

TEST_F(DebugCommandsTest, BpSetCompletesCoresAfterItsLocation) {
  CommandRegistry* const commands = panel_.GetCommands();
  EXPECT_THAT(commands->Complete("bp set ").words, IsEmpty());
  EXPECT_THAT(commands->Complete("bp set [MAIN] ").words,
              ElementsAre("core", "all"));
  EXPECT_THAT(commands->Complete("bp set \"A\"[\"my program\":5] c").words,
              ElementsAre("core"));
  EXPECT_THAT(commands->Complete("bp set [MAIN] core ").words, IsEmpty());
}

TEST_F(DebugCommandsTest, BpSetInAModule) {
  EXPECT_EQ(Run("bp set \"a\"[loop]"),
            "Breakpoint 1: \"a\"[loop], set at 1:1001.");
  EXPECT_EQ(Run("BP SET \"B\"[MAIN+1]"),
            "Breakpoint 2: \"B\"[MAIN+1], set at 1:2001.");
}

TEST_F(DebugCommandsTest, BpSetOnASourceLine) {
  // Line 5 is LOOP's, which writes nothing, so it is at the next line's JP.
  EXPECT_EQ(Run("bp set \"A\"[\"program\":5]"),
            "Breakpoint 1: \"A\"[\"program\":5], set at 1:1001.");
}

TEST_F(DebugCommandsTest, BpSetInSeveralPlaces) {
  EXPECT_EQ(Run("bp set [LOOP]"),
            "Breakpoint 1: [LOOP], set at 1:1001, 1:2001.");
}

TEST_F(DebugCommandsTest, BpSetPending) {
  EXPECT_EQ(Run("bp set \"C\"[LOOP]"), "Breakpoint 1: \"C\"[LOOP], pending.");
  AddModule(3, "C", 0x3000);
  EXPECT_EQ(Run("bp list"), "1: \"C\"[LOOP], set at 1:3001");
}

TEST_F(DebugCommandsTest, BpSetModuleNameWithAQuote) {
  AddModule(3, "C\"D", 0x3000);
  EXPECT_EQ(Run("bp set \"C\"\"D\"[LOOP]"),
            "Breakpoint 1: \"C\"\"D\"[LOOP], set at 1:3001.");
}

TEST_F(DebugCommandsTest, BpSetOnCores) {
  EXPECT_EQ(Run("bp set 1:1000 core 1"),
            "Breakpoint 1: 1:1000, core 1, set at 1:1000.");
  EXPECT_EQ(Run("bp set 1:1000 all"),
            "Breakpoint 2: 1:1000, all cores, set at 1:1000.");
  EXPECT_EQ(debugger()->GetBreakpoints()[0].cores, 0x02);
  EXPECT_EQ(debugger()->GetBreakpoints()[1].cores, kAllCores);
}

TEST_F(DebugCommandsTest, BpSetErrors) {
  EXPECT_THAT(RunError("bp set 1:1000 core 9"),
              HasSubstr("9 isn't a core. The Ozzy's cores are 0 to 1."));
  EXPECT_THAT(RunError("bp set 1:1000 core"), HasSubstr("Expected a core"));
  EXPECT_THAT(RunError("bp set [\"a.oza\"]"),
              StartsWith("[\"a.oza\"] isn't a location: "));
  EXPECT_THAT(RunError("bp set 1:1000 core 0 x"), HasSubstr("Unexpected text"));
  EXPECT_THAT(debugger()->GetBreakpoints(), IsEmpty());
}

TEST_F(DebugCommandsTest, BpClear) {
  Run("bp set [MAIN]");
  Run("bp set [LOOP]");
  Run("bp set 1:1000");
  EXPECT_EQ(Run("bp clear 2"), "Cleared breakpoint 2.");
  EXPECT_EQ(RunError("bp clear 2"), "There is no breakpoint 2.");
  EXPECT_EQ(Run("bp clear all"), "Cleared breakpoints 1, 3.");
  EXPECT_THAT(debugger()->GetBreakpoints(), IsEmpty());
  EXPECT_EQ(Run("bp clear all"), "There are no breakpoints.");
}

TEST_F(DebugCommandsTest, BpEnableAndDisable) {
  Run("bp set [MAIN]");
  Run("bp set \"C\"[LOOP]");
  EXPECT_EQ(Run("bp disable 1"), "Disabled breakpoint 1.");
  EXPECT_EQ(Run("bp list"),
            "1: [MAIN], disabled at 1:1000, 1:2000\n"
            "2: \"C\"[LOOP], pending");
  EXPECT_EQ(Run("bp disable all"), "Disabled breakpoints 1, 2.");
  EXPECT_EQ(Run("bp list"),
            "1: [MAIN], disabled at 1:1000, 1:2000\n"
            "2: \"C\"[LOOP], pending, disabled");
  EXPECT_EQ(Run("bp enable 2"), "Enabled breakpoint 2.");
  EXPECT_EQ(Run("bp enable all"), "Enabled breakpoints 1, 2.");
  EXPECT_EQ(Run("bp list"),
            "1: [MAIN], set at 1:1000, 1:2000\n"
            "2: \"C\"[LOOP], pending");
  EXPECT_EQ(RunError("bp enable 3"), "There is no breakpoint 3.");
}

TEST_F(DebugCommandsTest, BpToggleSetsThenClears) {
  EXPECT_EQ(Run("bp toggle \"A\"[LOOP]"),
            "Breakpoint 1: \"A\"[LOOP], set at 1:1001.");

  // Every breakpoint at the address is cleared, however it was written.
  Run("bp set 1:1001 core 1");
  Run("bp set \"B\"[LOOP]");
  EXPECT_EQ(Run("bp toggle 1:1001"), "Cleared breakpoints 1, 2.");
  EXPECT_EQ(Run("bp list"), "3: \"B\"[LOOP], set at 1:2001");
}

TEST_F(DebugCommandsTest, BpTogglePendingSetsThenClears) {
  EXPECT_EQ(Run("bp toggle \"C\"[LOOP]"),
            "Breakpoint 1: \"C\"[LOOP], pending.");
  Run("bp set \"C\"[MAIN]");
  EXPECT_EQ(Run("bp toggle \"c\"[loop]"), "Cleared breakpoint 1.");
  EXPECT_EQ(Run("bp list"), "2: \"C\"[MAIN], pending");
}

TEST_F(DebugCommandsTest, BpToggleInSeveralPlacesFails) {
  EXPECT_EQ(RunError("bp toggle [LOOP]"),
            "[LOOP] is in several places: \"A\"[LOOP] (1:1001), program:6, "
            "\"B\"[LOOP] (1:2001), program:6. Name its module, or give an "
            "address.");
  EXPECT_THAT(debugger()->GetBreakpoints(), IsEmpty());
}

TEST_F(DebugCommandsTest, BpSwitchDisablesThenEnables) {
  Run("bp set \"A\"[LOOP]");
  Run("bp set 1:1001 core 1");
  Run("bp set \"B\"[LOOP]");
  EXPECT_EQ(Run("bp switch \"A\"[MAIN+1]"), "Disabled breakpoints 1, 2.");
  EXPECT_EQ(Run("bp switch 1:1001"), "Enabled breakpoints 1, 2.");

  // They are enabled only if all are disabled.
  Run("bp disable 1");
  EXPECT_EQ(Run("bp switch 1:1001"), "Disabled breakpoints 1, 2.");
  EXPECT_EQ(Run("bp list"),
            "1: \"A\"[LOOP], disabled at 1:1001\n"
            "2: 1:1001, core 1, disabled at 1:1001\n"
            "3: \"B\"[LOOP], set at 1:2001");
}

TEST_F(DebugCommandsTest, BpSwitchPending) {
  Run("bp set \"C\"[LOOP]");
  EXPECT_EQ(Run("bp switch \"C\"[LOOP]"), "Disabled breakpoint 1.");
}

TEST_F(DebugCommandsTest, BpSwitchWithoutBreakpointsFails) {
  EXPECT_EQ(RunError("bp switch \"A\"[LOOP]"),
            "There are no breakpoints at \"A\"[LOOP].");
  EXPECT_EQ(RunError("bp switch \"C\"[LOOP]"),
            "There are no breakpoints at \"C\"[LOOP].");
  EXPECT_THAT(RunError("bp switch [MAIN]"), HasSubstr("several places"));
}

TEST_F(DebugCommandsTest, BpListWithNone) {
  EXPECT_EQ(Run("bp list"), "There are no breakpoints.");
}

TEST_F(DebugCommandsTest, BreakpointsStopTheOzzyAndWorkWhileItIsStopped) {
  Run("bp set 0:0");
  Run("bp disable 1");
  states_->Update(kFrameTime);
  EXPECT_TRUE(IsActive<RunState>());

  // The breakpoint is kept through a restart, and the commands while stopped.
  Run("bp enable all");
  Run("restart");
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<BreakState>());
  EXPECT_EQ(status_part_.GetText(), ", stopped: core 0 at breakpoint 1");
  EXPECT_EQ(Run("bp list"), "1: 0:0000, set at 0:0000");
  EXPECT_THAT(Run("module list"), StartsWith("0: \"<BOOTROM>\""));
  EXPECT_EQ(Run("bp clear 1"), "Cleared breakpoint 1.");
}

TEST_F(DebugCommandsTest, ThereOnlyWhileTheOzzyIsOn) {
  EXPECT_TRUE(HasCommand("bp"));
  EXPECT_TRUE(HasCommand("module"));
  Run("off");
  states_->Update(absl::ZeroDuration());
  ASSERT_TRUE(IsActive<OffState>());
  EXPECT_FALSE(HasCommand("bp"));
  EXPECT_FALSE(HasCommand("module"));
}

//==============================================================================
// module
//==============================================================================

TEST_F(DebugCommandsTest, ModuleWithoutWhatToDo) {
  EXPECT_THAT(RunError("module"), HasSubstr("Expected list or map"));
  EXPECT_THAT(RunError("module map \"A\""), HasSubstr("Expected the map's"));
  EXPECT_THAT(RunError("module map A \"a.oz3m\""),
              HasSubstr("Expected the module's name"));
}

TEST_F(DebugCommandsTest, ModuleCompletesItsActions) {
  CommandRegistry* const commands = panel_.GetCommands();
  EXPECT_THAT(commands->Complete("module ").words, ElementsAre("list", "map"));
  EXPECT_THAT(commands->Complete("module m").words, ElementsAre("map"));
  EXPECT_THAT(commands->Complete("module map ").words, IsEmpty());
}

TEST_F(DebugCommandsTest, ModuleList) {
  ASSERT_TRUE(debugger()
                  ->AddModule(3, {.name = "C\"D",
                                  .cores = 0x05,
                                  .segments = {{.bank = 2, .size = 0x10000},
                                               {.bank = 3, .size = 1}}})
                  .ok());
  ASSERT_TRUE(debugger()
                  ->AddModule(4, {.name = "E",
                                  .cores = 0,
                                  .segments = {{.bank = 4, .size = 1}}})
                  .ok());
  EXPECT_EQ(Run("module list"),
            "0: \"<BOOTROM>\", core 0, at 0:0000-0FFF, 0:10E0-11FF, with a "
            "map\n"
            "1: \"A\", all cores, at 1:1000-100F, with a map\n"
            "2: \"B\", all cores, at 1:2000-200F, with a map\n"
            "3: \"C\"\"D\", cores 0, 2, at 2:0000-FFFF, 3:0000-0000, no map\n"
            "4: \"E\", no cores, at 4:0000-0000, no map");
}

TEST_F(DebugCommandsTest, ModuleMapIsKeptThroughAPowerCycle) {
  ASSERT_NO_FATAL_FAILURE(WriteMap("mem:/ab.oz3m", kModuleSource));
  on_power_on_ = [](Ozzy& ozzy) {
    EXPECT_TRUE(LoadOnCore0(ozzy, kAnnounceAb));
  };
  PowerCycle();
  states_->Update(kFrameTime);
  ASSERT_NE(debugger()->GetModule(5), nullptr);
  EXPECT_EQ(debugger()->GetModule(5)->map, nullptr);

  EXPECT_EQ(Run("module map \"ab\" \"mem:/ab.oz3m\""),
            "Modules named \"ab\" have the map mem:/ab.oz3m, now and "
            "whenever one loads.");
  EXPECT_EQ(Run("bp set \"AB\"[LOOP]"),
            "Breakpoint 1: \"AB\"[LOOP], set at 0:2001.");

  // The module is announced again after the power cycle, and given the map.
  PowerCycle();
  EXPECT_EQ(Run("bp list"), "1: \"AB\"[LOOP], pending");
  states_->Update(kFrameTime);
  EXPECT_EQ(Run("bp list"), "1: \"AB\"[LOOP], set at 0:2001");
}

TEST_F(DebugCommandsTest, ModuleMapNameWithAQuote) {
  ASSERT_NO_FATAL_FAILURE(WriteMap("mem:/cd.oz3m", kModuleSource));
  ASSERT_TRUE(
      debugger()
          ->AddModule(
              3, {.name = "C\"D",
                  .segments = {{.bank = 1, .address = 0x3000, .size = 0x10}}})
          .ok());
  EXPECT_EQ(Run("module map \"C\"\"D\" \"mem:/cd.oz3m\""),
            "Modules named \"C\"\"D\" have the map mem:/cd.oz3m, now and "
            "whenever one loads.");
  ASSERT_NE(debugger()->GetModule(3), nullptr);
  EXPECT_NE(debugger()->GetModule(3)->map, nullptr);
}

TEST_F(DebugCommandsTest, ModuleMapErrors) {
  EXPECT_THAT(RunError("module map \"A\" \"mem:/none.oz3m\""),
              StartsWith("Failed to give \"A\" a map: "));

  // The test's modules have one segment, and the map two.
  ASSERT_NO_FATAL_FAILURE(WriteMap("mem:/two.oz3m", kTwoSegmentSource));
  EXPECT_THAT(RunError("module map \"A\" \"mem:/two.oz3m\""),
              HasSubstr("has 2 segments"));

  // The boot ROM's map is built in.
  EXPECT_THAT(RunError("module map \"<BOOTROM>\" \"mem:/two.oz3m\""),
              HasSubstr("built in"));
}

//==============================================================================
// mem
//==============================================================================

// Tests of `mem`, whose memory view shows the processor as if it were
// stopped once ShowStop is called.
class MemCommandTest : public DebugCommandsTest {
 protected:
  // Returns the memory view's first row, at 8 columns, if it is drawn, or
  // "<not drawn>".
  std::string GetMemoryRow() {
    View* const memory = FindView("memory");
    if (!panel_.GetViews()->IsDrawn(memory)) {
      return "<not drawn>";
    }
    panel_.GetViews()->Update();
    return GetRowText(memory->GetText({.columns = 8, .rows = 1}), 0);
  }
};

TEST_F(MemCommandTest, ThereWhileTheOzzyIsOn) {
  EXPECT_TRUE(HasCommand("mem"));
  Run("off");
  states_->Update(absl::ZeroDuration());
  EXPECT_FALSE(HasCommand("mem"));
}

TEST_F(MemCommandTest, NeedsAStop) {
  // It says so before it reads the location.
  constexpr std::string_view kError =
      "The memory view needs a stop: the Ozzy isn't stopped.";
  EXPECT_EQ(RunError("mem 1:1000"), kError);
  EXPECT_EQ(RunError("mem [NOWHERE]"), kError);
  EXPECT_EQ(GetMemoryRow(), "<not drawn>");
}

TEST_F(MemCommandTest, ShowsTheMemoryAndSelectsItsTab) {
  ShowStop();
  EXPECT_EQ(Run("mem 1:1000"), "");
  EXPECT_EQ(GetMemoryRow(), "1:1000  ");
  EXPECT_EQ(panel_.GetViews()->GetSelectedTab(ViewArea::kBottom), "Memory");

  // A location in a module, read as typed, and no log shown.
  EXPECT_EQ(Run(R"(mem "b"[0:4])"), "");
  EXPECT_EQ(GetMemoryRow(), "1:2004 -");
  EXPECT_FALSE(panel_.GetViews()->IsShown(panel_.GetLog()));
}

TEST_F(MemCommandTest, Errors) {
  ShowStop();
  EXPECT_EQ(RunError("mem [NOWHERE]"), "No module has [NOWHERE].");
  EXPECT_THAT(RunError("mem 10:0"), HasSubstr("bank"));
  EXPECT_THAT(RunError("mem ["), HasSubstr("[ isn't a location: "));

  // Text that is no label alone fails as written.
  EXPECT_EQ(RunError("mem NOWHERE"), "No module has [NOWHERE].");
  EXPECT_THAT(RunError("mem 12"), StartsWith("12 isn't a location: "));
  EXPECT_THAT(RunError("mem \"a\":1"),
              StartsWith("\"a\":1 isn't a location: "));
}

TEST_F(MemCommandTest, Registers) {
  // Core 0's DATA bank is 1 and its other banks 0, each from its own base.
  CpuCore* const core = host_->GetOzzy()->GetProcessor()->GetCore(0);
  {
    const std::unique_ptr<Lock> lock = core->RequestLock();
    ASSERT_TRUE(lock->IsLocked());
    core->Reset(*lock, {.mb = CpuCore::Banks{.data = 1}.ToWord(),
                        .bc = 0x1000,
                        .bs = 0x2000,
                        .bd = 0x3000,
                        .be = 0x4000});
    core->SetWordRegister(*lock, CpuCore::R0, 0x10);
    core->SetWordRegister(*lock, CpuCore::R4, 0x14);
    core->SetWordRegister(*lock, CpuCore::R6, 0x16);
    core->SetWordRegister(*lock, CpuCore::IP, 0x20);
    core->SetWordRegister(*lock, CpuCore::SP, 0x40);
  }
  ShowStop();

  // Each in any case, from the bank its MB gives it.
  struct Expected {
    std::string_view command;
    std::string_view row;
  };
  for (const Expected& expected : {
           Expected{"mem R0", "1:3010"},
           Expected{"mem r4", "0:4014"},
           Expected{"mem R6", "0:2016"},
           Expected{"mem IP", "0:1020"},
           Expected{"mem sp", "0:2040"},
           Expected{"mem BC", "0:1000"},
           Expected{"mem BS", "0:2000"},
           Expected{"mem Bd", "1:3000"},
           Expected{"mem BE", "0:4000"},
       }) {
    EXPECT_EQ(Run(expected.command), "") << expected.command;
    EXPECT_EQ(GetMemoryRow().substr(0, 6), expected.row) << expected.command;
  }
  EXPECT_EQ(RunError("mem MB"), "MB doesn't point into memory.");

  // The registers only microcode names are read as labels.
  EXPECT_EQ(RunError("mem C0"), "No module has [C0].");
  EXPECT_EQ(RunError("mem ST"), "No module has [ST].");

  // A core with an enabled interrupt pending starts it before its next
  // instruction, so it isn't between instructions.
  {
    const std::unique_ptr<Lock> lock = core->RequestLock();
    ASSERT_TRUE(lock->IsLocked());
    core->SetWordRegister(*lock, CpuCore::ST, CpuCore::I);
  }
  core->RaiseInterrupt(0);
  EXPECT_EQ(RunError("mem R0"),
            "R0 points nowhere: core 0 isn't between instructions, so its "
            "registers are partway through a change.");
}

TEST_F(MemCommandTest, RegistersNeedAStop) {
  EXPECT_EQ(RunError("mem R0"),
            "The memory view needs a stop: the Ozzy isn't stopped.");
}

TEST_F(MemCommandTest, LabelAlone) {
  ShowStop();
  AddModule(3, "C", 0x3000);
  debugger()->RemoveModule(1);
  debugger()->RemoveModule(2);
  EXPECT_EQ(Run("mem loop"), "");
  EXPECT_THAT(GetMemoryRow(), StartsWith("1:3001"));
  EXPECT_EQ(Run("mem MAIN+2"), "");
  EXPECT_THAT(GetMemoryRow(), StartsWith("1:3002"));
}

TEST_F(MemCommandTest, PrefersTheCodeViewsModule) {
  ShowStop();
  EXPECT_EQ(Run("code \"B\"[MAIN]"), "");
  EXPECT_EQ(Run("mem LOOP"), "");
  EXPECT_THAT(GetMemoryRow(), StartsWith("1:2001"));
  EXPECT_EQ(Run("mem [MAIN+1]"), "");
  EXPECT_THAT(GetMemoryRow(), StartsWith("1:2001"));
  EXPECT_EQ(Run("mem [0:2]"), "");
  EXPECT_THAT(GetMemoryRow(), StartsWith("1:2002"));

  // A module it names is still its own.
  EXPECT_EQ(Run("mem \"a\"[LOOP]"), "");
  EXPECT_THAT(GetMemoryRow(), StartsWith("1:1001"));
  EXPECT_FALSE(panel_.GetViews()->IsDrawn(FindView("choice")));

  // Not while the debugger is closed.
  Run("debug");
  ASSERT_FALSE(debugger_views_->IsOpen());
  EXPECT_EQ(Run("mem LOOP"), "");
  EXPECT_TRUE(panel_.GetViews()->IsDrawn(FindView("choice")));
}

TEST_F(MemCommandTest, ChoosesAmongSeveralPlaces) {
  // The code view shows the boot ROM, which has no LOOP.
  ShowStop();
  const std::string before = GetMemoryRow();
  EXPECT_EQ(Run("mem LOOP"), "");
  View* const choice = FindView("choice");
  ASSERT_TRUE(panel_.GetViews()->IsDrawn(choice));
  const std::vector<std::string> rows =
      GetRows(choice->GetText({.columns = 76, .rows = 3}));
  EXPECT_THAT(rows[0], StartsWith("[LOOP] is in several places."));
  EXPECT_THAT(rows[1], StartsWith(" \"A\"[LOOP] (1:1001)"));
  EXPECT_THAT(rows[2], StartsWith(" \"B\"[LOOP] (1:2001)"));

  // Escape cancels it.
  panel_.HandleKeys({.typed = {kKeyEscape}});
  EXPECT_FALSE(panel_.GetViews()->IsDrawn(choice));
  EXPECT_EQ(GetMemoryRow(), before);

  // Enter shows the chosen place, as does a location in a module that is in
  // several places.
  EXPECT_EQ(Run("mem [LOOP]"), "");
  panel_.HandleKeys({.typed = {kKeyDown, kKeyEnter}});
  EXPECT_FALSE(panel_.GetViews()->IsDrawn(choice));
  EXPECT_THAT(GetMemoryRow(), StartsWith("1:2001"));
  AddModule(3, "A", 0x3000);
  EXPECT_EQ(Run("mem \"a\"[MAIN]"), "");
  panel_.HandleKeys({.typed = {kKeyEnter}});
  EXPECT_THAT(GetMemoryRow(), StartsWith("1:1000"));
}

TEST_F(MemCommandTest, ChoiceEndsAsTheOzzyPowersOff) {
  ShowStop();
  EXPECT_EQ(Run("mem LOOP"), "");
  ASSERT_TRUE(panel_.GetViews()->IsDrawn(FindView("choice")));
  Run("off");
  states_->Update(absl::ZeroDuration());
  ASSERT_TRUE(IsActive<OffState>());
  EXPECT_FALSE(panel_.GetViews()->IsDrawn(FindView("choice")));
}

//==============================================================================
// code, and the breakpoint keys
//==============================================================================

// Tests of `code`, and of `bp toggle` and `bp switch` at the code view's
// selected line, with the source of the modules' map in the host's source
// files.
class CodeCommandTest : public DebugCommandsTest {
 protected:
  void SetUp() override {
    ASSERT_NO_FATAL_FAILURE(DebugCommandsTest::SetUp());
    host_->GetSourceFiles()->AddFile("program", kModuleSource);
    panel_.SetOpen(true);
  }

  // Returns row `row` of the code view's text, at 24 columns, if it is drawn,
  // or "<not drawn>".
  std::string GetCodeRow(int row) {
    View* const code = FindView("code");
    if (!panel_.GetViews()->IsDrawn(code)) {
      return "<not drawn>";
    }
    panel_.GetViews()->Update();
    return GetRowText(code->GetText({.columns = 24, .rows = 8}), row);
  }

  // Runs the hot key `key` as the panel does, expecting it to run a command
  // that succeeds, and returns what it says.
  std::string RunHotKey(uint16_t key) {
    std::optional<absl::StatusOr<std::string>> result =
        panel_.GetCommands()->RunHotKey(key);
    if (!result.has_value()) {
      ADD_FAILURE() << "No command has the hot key";
      return std::string();
    }
    EXPECT_TRUE(result->ok()) << result->status();
    return result->ok() ? **std::move(result) : std::string();
  }
};

TEST_F(CodeCommandTest, ThereWhileTheOzzyIsOn) {
  EXPECT_TRUE(HasCommand("code"));
  Run("off");
  states_->Update(absl::ZeroDuration());
  EXPECT_FALSE(HasCommand("code"));
}

TEST_F(CodeCommandTest, ShowsSourceWhileTheOzzyRuns) {
  ASSERT_TRUE(IsActive<RunState>());
  EXPECT_EQ(Run("code \"a\"[LOOP]"), "");
  EXPECT_EQ(panel_.GetViews()->GetSelectedTab(ViewArea::kRight), "Debug");
  EXPECT_EQ(GetCodeRow(0), "\"A\" program             ");
  EXPECT_EQ(GetCodeRow(6), "   1001         JP LOOP ");
  EXPECT_FALSE(panel_.GetViews()->IsShown(panel_.GetLog()));
}

TEST_F(CodeCommandTest, ShowsASourceLineAtItsCode) {
  // Line 5 is LOOP's, which writes nothing, so the view selects the next
  // line's JP, which is where the location is.
  EXPECT_EQ(Run("code \"B\"[\"program\":5]"), "");
  EXPECT_EQ(GetCodeRow(0), "\"B\" program             ");
  EXPECT_EQ(Run("bp toggle"),
            "Breakpoint 1: \"B\"[\"program\":6], set at 1:2001.");
}

TEST_F(CodeCommandTest, ShowsThatAnAddressHasNoSource) {
  EXPECT_EQ(Run("code 1:3000"), "");
  EXPECT_EQ(GetCodeRow(0), "No source at 1:3000.    ");
  EXPECT_EQ(Run("bp toggle"), "Breakpoint 1: 1:3000, set at 1:3000.");
}

TEST_F(CodeCommandTest, NoSourceLineGoesWithTheOzzy) {
  // A restart powers the Ozzy off and on at once.
  Run("code 1:3000");
  Run("restart");
  states_->Update(absl::ZeroDuration());
  EXPECT_EQ(GetCodeRow(0), "The Ozzy isn't stopped. ");
  EXPECT_EQ(RunError("bp toggle"), "The code view shows no code.");
}

TEST_F(CodeCommandTest, Errors) {
  EXPECT_EQ(RunError("code [NOWHERE]"), "No module has [NOWHERE].");
  EXPECT_THAT(RunError("code ["), HasSubstr("[ isn't a location: "));
  EXPECT_EQ(RunError("code [LOOP]"), RunError("bp toggle [LOOP]"));
  EXPECT_EQ(GetCodeRow(0), "<not drawn>");
}

TEST_F(CodeCommandTest, KeysToggleAndSwitchAtTheSelectedSourceLine) {
  Run("code \"A\"[MAIN]");
  EXPECT_EQ(RunHotKey(kKeyF9),
            "Breakpoint 1: \"A\"[\"program\":4], set at 1:1000.");
  EXPECT_EQ(RunHotKey(kKeyF9 | kKeyCtrl), "Disabled breakpoint 1.");
  EXPECT_EQ(Run("bp switch"), "Enabled breakpoint 1.");
  EXPECT_EQ(RunHotKey(kKeyF9), "Cleared breakpoint 1.");

  // With a location, they act there, not at the selected line.
  EXPECT_EQ(Run("bp toggle \"B\"[MAIN]"),
            "Breakpoint 2: \"B\"[MAIN], set at 1:2000.");
}

TEST_F(CodeCommandTest, KeysAtALabelInDisassembly) {
  ShowStop();
  Run("code \"A\"[LOOP]");
  View* const code = FindView("code");
  ASSERT_TRUE(code->HandleKey(kKeyTab));
  EXPECT_EQ(RunHotKey(kKeyF9), "Breakpoint 1: \"A\"[LOOP], set at 1:1001.");
}

TEST_F(CodeCommandTest, KeysNeedTheDebuggerOpenAndALine) {
  EXPECT_EQ(RunError("bp toggle"), "The debugger is closed: debug opens it.");
  EXPECT_EQ(RunError("bp switch"), "The debugger is closed: debug opens it.");
  Run("debug");
  EXPECT_EQ(RunError("bp toggle"), "The code view shows no code.");
  EXPECT_THAT(debugger()->GetBreakpoints(), IsEmpty());
}

}  // namespace
}  // namespace oz3
