// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/break_state.h"

#include <cstdint>
#include <string>
#include <string_view>
#include <vector>

#include "absl/time/time.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/app/app_state_testing.h"
#include "oz3/ozzy/app/off_state.h"
#include "oz3/ozzy/app/on_state.h"
#include "oz3/ozzy/app/run_state.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/machine/ozzy_testing.h"
#include "oz3/ozzy/ui/keys.h"

namespace oz3 {
namespace {

using ::testing::ElementsAre;
using ::testing::IsEmpty;

// The panel key.
constexpr uint16_t kPanelKey = CtrlKey('P') | kKeyAlt;

// The time of an update, at about 60 frames a second.
constexpr absl::Duration kFrameTime = absl::Microseconds(16667);

// Loops, never stopping by itself.
constexpr std::string_view kLoop = R"---(
    .STACK 0
    loop:
        JP loop
)---";

class BreakStateTest : public AppStateTest {
 protected:
  // Loads `program` on core 0 at the first power on, leaving the Ozzys of later
  // ones to boot as they would.
  void LoadAtFirstPowerOn(std::string_view program) {
    on_power_on_ = [this, program](Ozzy& ozzy) {
      if (power_on_count_ == 1) {
        EXPECT_TRUE(LoadOnCore0(ozzy, program));
      }
    };
  }

  // Powers on with `program` on core 0, and runs it to its first stop.
  void StopAtFirstBreak(std::string_view program = kStateTestBreakThenCall) {
    LoadAtFirstPowerOn(program);
    Enter<OnState>();
    states_->Update(kFrameTime);
    ASSERT_TRUE(IsActive<BreakState>());
  }

  // Returns the name of the view that has focus.
  std::string_view GetFocus() {
    return panel_.GetViews()->GetFocus()->GetName();
  }

  // Shows the log, and gives it focus.
  void RevealLogWithFocus() {
    panel_.GetViews()->Reveal(panel_.GetLog());
    panel_.GetViews()->SetFocus(panel_.GetLog());
  }

  // Returns the addresses the log says core 0 is at, in order.
  std::vector<std::string> GetCore0Places() {
    constexpr std::string_view kPrefix = "Core 0 is at ";
    std::vector<std::string> places;
    for (const std::string& line : GetLog()) {
      if (line.starts_with(kPrefix)) {
        places.push_back(line.substr(kPrefix.size()));
      }
    }
    return places;
  }
};

TEST_F(BreakStateTest, StopEntersBreakState) {
  CreateStates();
  StopAtFirstBreak();

  // The stop is in the log, which isn't shown, and is the status's part. The
  // panel opens, and the Ozzy gets no keys.
  EXPECT_THAT(GetLog(), ElementsAre("Stopped: core 0 at a break",
                                    "Core 0 is at 0:100B."));
  EXPECT_FALSE(panel_.GetViews()->IsDrawn(panel_.GetLog()));
  EXPECT_EQ(status_part_.text, ", stopped: core 0 at a break");
  EXPECT_TRUE(panel_.IsOpen());
  EXPECT_FALSE(machine_view_.TakesKeys());
  for (const std::string_view name :
       {"continue", "step", "over", "out", "core"}) {
    EXPECT_TRUE(HasCommand(name)) << name;
  }

  // Updates don't run the Ozzy while it is stopped.
  const int64_t frames = stats_.frames;
  states_->Update(kFrameTime);
  EXPECT_EQ(stats_.frames, frames);
  EXPECT_TRUE(IsActive<BreakState>());
}

TEST_F(BreakStateTest, ContinueRunsAndClosesThePanelItOpened) {
  CreateStates();
  StopAtFirstBreak();
  EXPECT_EQ(Run("continue"), "");
  states_->Update(kFrameTime);
  EXPECT_TRUE(IsActive<RunState>());
  EXPECT_FALSE(panel_.IsOpen());
  EXPECT_TRUE(machine_view_.TakesKeys());
  EXPECT_FALSE(HasCommand("continue"));
  EXPECT_EQ(status_part_.text, "");
}

TEST_F(BreakStateTest, ContinueKeepsAPanelThatWasOpen) {
  CreateStates();
  panel_.SetOpen(true);
  RevealLogWithFocus();
  StopAtFirstBreak();

  // The stop leaves the panel and its focus as they were.
  EXPECT_EQ(GetFocus(), "log");
  Run("continue");
  states_->Update(kFrameTime);
  EXPECT_TRUE(IsActive<RunState>());
  EXPECT_TRUE(panel_.IsOpen());

  // The Ozzy runs on, so the machine view has focus by the next frame's keys.
  panel_.HandleKeys({});
  EXPECT_EQ(GetFocus(), "machine");
}

TEST_F(BreakStateTest, StopTakesFocusFromTheMachineView) {
  CreateStates();
  panel_.SetOpen(true);
  panel_.GetViews()->SetFocus(&machine_view_);
  StopAtFirstBreak();
  EXPECT_EQ(GetFocus(), "prompt");
}

TEST_F(BreakStateTest, StepsLeaveThePanelAsItIs) {
  CreateStates();
  StopAtFirstBreak();

  // A step that stops again leaves the panel the stop opened, and its focus,
  // as they are, at the prompt or another view.
  Run("step");
  states_->Update(kFrameTime);
  panel_.HandleKeys({});
  ASSERT_TRUE(IsActive<BreakState>());
  EXPECT_TRUE(panel_.IsOpen());
  EXPECT_EQ(GetFocus(), "prompt");
  RevealLogWithFocus();
  Run("step");
  states_->Update(kFrameTime);
  panel_.HandleKeys({});
  EXPECT_EQ(GetFocus(), "log");

  // Continue closes the panel the first stop opened.
  Run("continue");
  states_->Update(kFrameTime);
  EXPECT_TRUE(IsActive<RunState>());
  EXPECT_FALSE(panel_.IsOpen());
}

TEST_F(BreakStateTest, StepsAndContinueKeepAPanelThatWasOpen) {
  CreateStates();
  panel_.SetOpen(true);
  StopAtFirstBreak();
  for (const std::string_view line : {"step", "step", "continue"}) {
    Run(line);
    states_->Update(kFrameTime);
  }
  EXPECT_TRUE(IsActive<RunState>());
  EXPECT_TRUE(panel_.IsOpen());
}

TEST_F(BreakStateTest, StepThatRunsOnKeepsThePanelOpen) {
  OzzySettings settings;
  settings.cores = 2;
  CreateStates(std::move(settings));
  StopAtFirstBreak();

  // A step on idle core 1 runs on, with the panel open, and the machine view
  // has focus by the next frame's keys. The next stop gives the prompt focus,
  // and changes nothing else in the panel. Continue then closes the panel the
  // first stop opened.
  Run("core 1");
  Run("step");
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<RunState>());
  panel_.HandleKeys({});
  EXPECT_TRUE(panel_.IsOpen());
  EXPECT_EQ(GetFocus(), "machine");
  Run("break");
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<BreakState>());
  EXPECT_TRUE(panel_.IsOpen());
  EXPECT_EQ(GetFocus(), "prompt");
  Run("continue");
  states_->Update(kFrameTime);
  EXPECT_FALSE(panel_.IsOpen());
}

TEST_F(BreakStateTest, FocusMovedWhileRunningStaysAtTheNextStop) {
  CreateStates();
  panel_.SetOpen(true);
  LoadAtFirstPowerOn(kLoop);
  Enter<OnState>();
  states_->Update(kFrameTime);
  Run("break");
  states_->Update(kFrameTime);
  Run("continue");
  states_->Update(kFrameTime);
  panel_.HandleKeys({});
  ASSERT_EQ(GetFocus(), "machine");
  RevealLogWithFocus();
  Run("break");
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<BreakState>());
  EXPECT_EQ(GetFocus(), "log");
}

TEST_F(BreakStateTest, PowerChangesMoveNoFocus) {
  CreateStates();
  panel_.SetOpen(true);
  LoadAtFirstPowerOn(kLoop);
  Enter<OnState>();
  states_->Update(kFrameTime);
  panel_.HandleKeys({});
  ASSERT_EQ(GetFocus(), "prompt");

  // A restart, while running or while stopped.
  Run("restart");
  states_->Update(kFrameTime);
  panel_.HandleKeys({});
  EXPECT_EQ(GetFocus(), "prompt");
  Run("break");
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<BreakState>());
  Run("restart");
  states_->Update(kFrameTime);
  panel_.HandleKeys({});
  EXPECT_TRUE(IsActive<RunState>());
  EXPECT_EQ(GetFocus(), "prompt");

  // A resume that a restart in the same frame overtakes.
  Run("break");
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<BreakState>());
  Run("step");
  Run("restart");
  states_->Update(kFrameTime);
  panel_.HandleKeys({});
  EXPECT_TRUE(IsActive<RunState>());
  EXPECT_EQ(GetFocus(), "prompt");

  // Off and on.
  Run("off");
  states_->Update(kFrameTime);
  Run("on");
  states_->Update(kFrameTime);
  panel_.HandleKeys({});
  EXPECT_TRUE(IsActive<RunState>());
  EXPECT_EQ(GetFocus(), "prompt");
}

TEST_F(BreakStateTest, PanelClosedAndOpenedByHandStaysOpen) {
  CreateStates();
  StopAtFirstBreak();
  panel_.HandleKeys({.typed = {kPanelKey, kPanelKey}});
  ASSERT_TRUE(panel_.IsOpen());
  Run("continue");
  states_->Update(kFrameTime);
  EXPECT_TRUE(IsActive<RunState>());
  EXPECT_TRUE(panel_.IsOpen());
}

TEST_F(BreakStateTest, StepsStopAgainInTheSameUpdate) {
  CreateStates();
  StopAtFirstBreak();
  for (const std::string_view line :
       {"step", "step", "step", "over", "continue"}) {
    Run(line);
    states_->Update(kFrameTime);
  }
  EXPECT_TRUE(IsActive<RunState>());
  Run("break");
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<BreakState>());
  EXPECT_THAT(GetCore0Places(), ElementsAre("0:100B.", "0:100D.", "0:100F.",
                                            "0:1010.", "0:1012.", "0:1013."));
}

TEST_F(BreakStateTest, StepIntoAndOut) {
  CreateStates();
  StopAtFirstBreak();
  for (const std::string_view line :
       {"step", "step", "step", "step", "step", "out"}) {
    Run(line);
    states_->Update(kFrameTime);
    ASSERT_TRUE(IsActive<BreakState>()) << line;
    EXPECT_TRUE(panel_.IsOpen()) << line;
  }
  EXPECT_THAT(GetCore0Places(),
              ElementsAre("0:100B.", "0:100D.", "0:100F.", "0:1010.", "0:1015.",
                          "0:1016.", "0:1012."));
}

TEST_F(BreakStateTest, CoreMakesACoreCurrent) {
  OzzySettings settings;
  settings.cores = 4;
  CreateStates(std::move(settings));
  StopAtFirstBreak();
  EXPECT_EQ(Run("core 1"), "Core 1 is the current core, idle.");
  EXPECT_EQ(Run("core 0"), "Core 0 is the current core, at 0:100B.");
  EXPECT_EQ(RunError("core 4"), "4 isn't a core. The Ozzy's cores are 0 to 3.");

  // A step on idle core 1 doesn't stop, so the Ozzy runs on.
  Run("core 1");
  Run("step");
  states_->Update(kFrameTime);
  EXPECT_TRUE(IsActive<RunState>());
}

TEST_F(BreakStateTest, BreakStopsEveryCore) {
  CreateStates();
  LoadAtFirstPowerOn(kLoop);
  Enter<OnState>();
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<RunState>());
  EXPECT_EQ(Run("break"), "");
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<BreakState>());
  EXPECT_EQ(status_part_.text, ", stopped: core 0 at a break");
  EXPECT_EQ(RunError("break"), "The Ozzy is stopped already.");
}

TEST_F(BreakStateTest, RestartRunsTheNewOzzyAndKeepsThePanel) {
  CreateStates();
  StopAtFirstBreak();
  EXPECT_EQ(Run("restart"), "The Ozzy restarted.");
  states_->Update(kFrameTime);
  EXPECT_TRUE(IsActive<RunState>());
  EXPECT_TRUE(panel_.IsOpen());
  EXPECT_FALSE(HasCommand("continue"));
  EXPECT_EQ(status_part_.text, "");
  EXPECT_GT(stats_.cycles, 0);

  // The stop that opened the panel ended with the old Ozzy, so continuing from
  // a later stop leaves the panel open.
  Run("break");
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<BreakState>());
  Run("continue");
  states_->Update(kFrameTime);
  EXPECT_TRUE(panel_.IsOpen());
}

TEST_F(BreakStateTest, CommandsRefuseOnceTheOzzyIsntStopped) {
  CreateStates();
  StopAtFirstBreak();

  // A restart replaces the Ozzy, and the state leaves only at its next update,
  // so its commands refuse until then, leaving the panel as it is.
  Run("restart");
  for (const std::string_view line :
       {"continue", "step", "over", "out", "core 0"}) {
    EXPECT_EQ(RunError(line), "The Ozzy isn't stopped.") << line;
  }
  EXPECT_TRUE(panel_.IsOpen());
  states_->Update(kFrameTime);
  EXPECT_TRUE(IsActive<RunState>());
}

TEST_F(BreakStateTest, OffLeavesBreakState) {
  CreateStates();
  StopAtFirstBreak();
  EXPECT_EQ(Run("off"), "The Ozzy is off.");
  states_->Update(kFrameTime);
  EXPECT_TRUE(IsActive<OffState>());
  EXPECT_FALSE(HasCommand("continue"));
  EXPECT_FALSE(HasCommand("break"));
  EXPECT_THAT(status_part_.text, IsEmpty());
}

}  // namespace
}  // namespace oz3
