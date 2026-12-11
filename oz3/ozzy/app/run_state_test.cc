// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/run_state.h"

#include <optional>
#include <string_view>

#include "absl/time/time.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/ozzy/app/app_state_testing.h"
#include "oz3/ozzy/app/off_state.h"
#include "oz3/ozzy/app/on_state.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/machine/ozzy_testing.h"

namespace oz3 {
namespace {

using ::testing::ElementsAre;
using ::testing::HasSubstr;
using ::testing::Optional;

// The time of an update, at about 60 frames a second.
constexpr absl::Duration kFrameTime = absl::Microseconds(16667);

// A program that asks the debug port to break core 3, which the Ozzy doesn't
// have, then halts.
constexpr std::string_view kBreakCore3Program = R"---(
    .STACK 16
        MVQ R1, 3
    start:
        OUTS.ID 5, 00010003h    ; Start a break
        JC NS, start
    core:
        OUTS.IW 5, R1
        JC NS, core
    wait:
        TSTP.I 5
        JC S, wait
        HALT
)---";

class RunStateTest : public AppStateTest {
 protected:
  // Loads `program` on core 0 at the first power on, leaving the Ozzys of
  // later ones to boot as they would.
  void LoadAtFirstPowerOn(std::string_view program) {
    on_power_on_ = [this, program](Ozzy& ozzy) {
      if (power_on_count_ == 1) {
        EXPECT_TRUE(LoadOnCore0(ozzy, program));
      }
    };
  }
};

TEST_F(RunStateTest, UpdateOfNoTimeRunsNothing) {
  CreateStates();
  Enter<OnState>();
  ASSERT_TRUE(IsActive<RunState>());
  states_->Update(absl::ZeroDuration());
  EXPECT_EQ(stats_.frames, 0);
  EXPECT_EQ(stats_.cycles, 0);
}

TEST_F(RunStateTest, EachUpdateRunsTheOzzyAndAddsToTheStats) {
  CreateStates();
  Enter<OnState>();
  states_->Update(absl::Milliseconds(10));
  states_->Update(absl::Milliseconds(20));
  EXPECT_EQ(stats_.frames, 2);
  EXPECT_EQ(stats_.time, absl::Milliseconds(30));
  EXPECT_EQ(stats_.cycles, 30'000);

  // The app times the frames, not the state.
  EXPECT_EQ(stats_.frame_time, absl::ZeroDuration());
}

TEST_F(RunStateTest, RunTimeIsCapped) {
  CreateStates();
  Enter<OnState>();
  states_->Update(absl::Seconds(1));
  EXPECT_EQ(stats_.frames, 1);
  EXPECT_EQ(stats_.time, absl::Seconds(1));
  EXPECT_EQ(stats_.cycles, absl::ToInt64Microseconds(RunState::kMaxRunTime));
}

TEST_F(RunStateTest, SpeedIsTheStatusPartOnceASecondHasRun) {
  CreateStates();
  Enter<OnState>();
  for (int frame = 0; frame < 59; ++frame) {
    states_->Update(kFrameTime);
  }
  EXPECT_EQ(speed_.percent, std::nullopt);
  EXPECT_EQ(status_part_.GetText(), "");
  EXPECT_EQ(status_part_.GetChangeCount(), 0);
  states_->Update(kFrameTime);
  EXPECT_THAT(speed_.percent, Optional(100));
  EXPECT_EQ(status_part_.GetText(), ", 100%");
  EXPECT_EQ(status_part_.GetChangeCount(), 1);

  // Each time the speed is measured, it is of the second since it last was,
  // which here runs half the time, as each update is twice kMaxRunTime.
  for (int frame = 0; frame < 4; ++frame) {
    states_->Update(RunState::kMaxRunTime * 2);
  }
  EXPECT_THAT(speed_.percent, Optional(100));
  EXPECT_EQ(status_part_.GetChangeCount(), 1);
  states_->Update(RunState::kMaxRunTime * 2);
  EXPECT_THAT(speed_.percent, Optional(50));
  EXPECT_EQ(status_part_.GetText(), ", 50%");
  EXPECT_EQ(status_part_.GetChangeCount(), 2);
}

TEST_F(RunStateTest, ExitingClearsTheSpeedAndTheStatusPart) {
  CreateStates();
  Enter<OnState>();
  for (int frame = 0; frame < 60; ++frame) {
    states_->Update(kFrameTime);
  }
  ASSERT_NE(speed_.percent, std::nullopt);
  EXPECT_EQ(Run("off"), "The Ozzy is off.");
  states_->Update(kFrameTime);
  EXPECT_EQ(speed_.percent, std::nullopt);
  EXPECT_EQ(status_part_.GetText(), "");
}

TEST_F(RunStateTest, ShutDownLogsTheExitCodeAndChangesToOffState) {
  CreateStates();
  LoadAtFirstPowerOn(kStateTestShutDownWithMinus3);
  Enter<OnState>();
  states_->Update(kFrameTime);
  EXPECT_TRUE(IsActive<OffState>());
  EXPECT_FALSE(IsActive<OnState>());
  EXPECT_FALSE(host_->IsOn());
  EXPECT_EQ(stats_.frames, 1);
  EXPECT_THAT(GetLog(), ElementsAre("The Ozzy shut down, exit code -3."));

  // The panel opens, without showing the log.
  EXPECT_TRUE(panel_.IsOpen());
  EXPECT_FALSE(panel_.GetViews()->IsDrawn(panel_.GetLog()));
}

TEST_F(RunStateTest, DroppedDebugPortRecordIsLoggedWithoutShowingTheLog) {
  CreateStates();
  LoadAtFirstPowerOn(kBreakCore3Program);
  Enter<OnState>();
  states_->Update(kFrameTime);
  EXPECT_TRUE(IsActive<RunState>());
  EXPECT_TRUE(host_->GetDebugger()->GetStops().empty());
  EXPECT_THAT(GetLog(),
              ElementsAre("Debug port: break for core 3 dropped: the Ozzy has "
                          "1 core."));
  EXPECT_FALSE(panel_.IsOpen());
  EXPECT_FALSE(panel_.GetViews()->IsDrawn(panel_.GetLog()));

  // Later updates drop nothing more.
  states_->Update(kFrameTime);
  EXPECT_EQ(GetLog().size(), 1);
}

TEST_F(RunStateTest, RestartPowersOnANewOzzyThatRunsInTheNextUpdate) {
  CreateStates();
  LoadAtFirstPowerOn(kStateTestRestart);
  Enter<OnState>();
  states_->Update(kFrameTime);
  EXPECT_TRUE(IsActive<RunState>());
  EXPECT_TRUE(host_->IsOn());
  EXPECT_EQ(power_on_count_, 2);
  EXPECT_TRUE(HasCommand("off"));
  EXPECT_THAT(GetLog(), ElementsAre("The Ozzy restarted."));
  EXPECT_FALSE(panel_.IsOpen());

  // The update that restarted the Ozzy didn't run the new one.
  EXPECT_EQ(stats_.frames, 1);
  states_->Update(kFrameTime);
  EXPECT_EQ(stats_.frames, 2);
}

TEST_F(RunStateTest, RestartThatFailsChangesToOffState) {
  CreateStatesWithDrive();

  // The image can't be read by the time the Ozzy restarts.
  on_power_on_ = [this](Ozzy& ozzy) {
    EXPECT_TRUE(LoadOnCore0(ozzy, kStateTestRestart));
    protocol_->SetLimits({.reads = 0});
  };
  Enter<OnState>();
  states_->Update(kFrameTime);
  EXPECT_TRUE(IsActive<OffState>());
  EXPECT_FALSE(host_->IsOn());
  EXPECT_EQ(power_on_count_, 1);
  EXPECT_THAT(GetLog(),
              ElementsAre(HasSubstr("Failed to power on the Ozzy: ")));
  EXPECT_TRUE(panel_.IsOpen());
}

}  // namespace
}  // namespace oz3
