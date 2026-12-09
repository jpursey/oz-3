// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/debug_commands.h"

#include <memory>
#include <string>
#include <string_view>
#include <utility>

#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "absl/time/time.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/asm/program_assembler.h"
#include "oz3/debugger/debugger.h"
#include "oz3/ozzy/app/app_state_testing.h"
#include "oz3/ozzy/app/break_state.h"
#include "oz3/ozzy/app/off_state.h"
#include "oz3/ozzy/app/on_state.h"
#include "oz3/ozzy/app/run_state.h"
#include "oz3/ozzy/machine/ozzy_settings.h"
#include "oz3/ozzy/machine/ozzy_testing.h"
#include "oz3/program/program_map.h"

namespace oz3 {
namespace {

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

  Debugger* debugger() { return host_->GetDebugger(); }

  std::unique_ptr<AsmProgram> program_;
};

//==============================================================================
// bp
//==============================================================================

TEST_F(DebugCommandsTest, HelpListsWhatEachDoes) {
  absl::StatusOr<std::string> help = panel_.GetCommands()->GetHelp("bp");
  ASSERT_TRUE(help.ok()) << help.status();
  EXPECT_THAT(*help, HasSubstr("\nbp toggle <location>: "));
}

TEST_F(DebugCommandsTest, BpWithoutWhatToDo) {
  EXPECT_THAT(RunError("bp"), HasSubstr("Expected set, clear, toggle"));
  EXPECT_THAT(RunError("bp frob"), HasSubstr("Expected set, clear, toggle"));
  EXPECT_THAT(RunError("bp set"), HasSubstr("Expected a location"));
  EXPECT_THAT(RunError("bp clear"), HasSubstr("Expected a breakpoint's id"));
  EXPECT_THAT(RunError("bp list 1"), HasSubstr("Unexpected text"));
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
  EXPECT_EQ(status_part_.text, ", stopped: core 0 at breakpoint 1");
  EXPECT_EQ(Run("bp list"), "1: 0:0000, set at 0:0000");
  EXPECT_EQ(Run("bp clear 1"), "Cleared breakpoint 1.");
}

TEST_F(DebugCommandsTest, ThereOnlyWhileTheOzzyIsOn) {
  EXPECT_TRUE(HasCommand("bp"));
  Run("off");
  states_->Update(absl::ZeroDuration());
  ASSERT_TRUE(IsActive<OffState>());
  EXPECT_FALSE(HasCommand("bp"));
}

}  // namespace
}  // namespace oz3
