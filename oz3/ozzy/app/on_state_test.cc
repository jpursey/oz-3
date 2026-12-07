// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/on_state.h"

#include <utility>

#include "absl/time/time.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/ozzy/app/app_state_testing.h"
#include "oz3/ozzy/app/off_state.h"
#include "oz3/ozzy/app/run_state.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/machine/ozzy_settings.h"

namespace oz3 {
namespace {

using ::testing::ElementsAre;
using ::testing::HasSubstr;
using ::testing::IsEmpty;
using ::testing::Not;

using OnStateTest = AppStateTest;

TEST_F(OnStateTest, EnteringPowersOnAndRuns) {
  CreateStates();
  Ozzy* attached = nullptr;
  on_power_on_ = [this, &attached](Ozzy& ozzy) {
    // The callback has the Ozzy before the machine view does.
    EXPECT_THAT(GetMachineText(), HasSubstr("The Ozzy is off."));
    attached = &ozzy;
  };
  Enter<OnState>();
  EXPECT_TRUE(IsActive<OnState>());
  EXPECT_TRUE(IsActive<RunState>());
  EXPECT_TRUE(host_->IsOn());
  EXPECT_EQ(attached, host_->GetOzzy());
  EXPECT_EQ(power_on_count_, 1);
  EXPECT_THAT(GetMachineText(), Not(HasSubstr("The Ozzy is off.")));
  EXPECT_TRUE(HasCommand("off"));
  EXPECT_TRUE(HasCommand("restart"));
  EXPECT_FALSE(HasCommand("on"));

  // Powering on doesn't open the panel, or log anything.
  EXPECT_FALSE(panel_.IsOpen());
  EXPECT_THAT(GetLog(), IsEmpty());
}

TEST_F(OnStateTest, EnteringKeepsAnOzzyThatIsOn) {
  CreateStates();
  ASSERT_TRUE(host_->PowerOn().ok());
  Ozzy* const ozzy = host_->GetOzzy();
  Enter<OnState>();
  EXPECT_EQ(host_->GetOzzy(), ozzy);
  EXPECT_EQ(power_on_count_, 1);
  EXPECT_THAT(GetMachineText(), Not(HasSubstr("The Ozzy is off.")));
}

TEST_F(OnStateTest, PowerOnThatFailsChangesToOffStateInTheSameUpdate) {
  OzzySettings settings;
  settings.drives = {{.image = "mem:/missing.ozd"}};
  CreateStates(std::move(settings));
  Enter<OnState>();
  EXPECT_FALSE(IsActive<OnState>());
  EXPECT_FALSE(IsActive<RunState>());
  EXPECT_TRUE(IsActive<OffState>());
  EXPECT_FALSE(host_->IsOn());
  EXPECT_EQ(power_on_count_, 0);
  EXPECT_TRUE(panel_.IsOpen());
  EXPECT_TRUE(HasCommand("on"));
  EXPECT_FALSE(HasCommand("off"));
  EXPECT_FALSE(HasCommand("restart"));
  EXPECT_THAT(GetLog(),
              ElementsAre(HasSubstr("Failed to power on the Ozzy: ")));
  EXPECT_THAT(GetMachineText(), HasSubstr("The Ozzy is off."));
}

TEST_F(OnStateTest, OffChangesToOffState) {
  CreateStates();
  Enter<OnState>();
  EXPECT_EQ(Run("off"), "The Ozzy is off.");
  states_->Update(absl::Milliseconds(10));
  EXPECT_TRUE(IsActive<OffState>());
  EXPECT_FALSE(IsActive<OnState>());
  EXPECT_FALSE(host_->IsOn());
  EXPECT_THAT(GetMachineText(), HasSubstr("The Ozzy is off."));
  EXPECT_FALSE(HasCommand("off"));
  EXPECT_FALSE(HasCommand("restart"));
  EXPECT_TRUE(HasCommand("on"));
  EXPECT_EQ(stats_.frames, 0);
}

TEST_F(OnStateTest, RestartPowersOnANewOzzy) {
  CreateStates();
  Enter<OnState>();
  EXPECT_EQ(Run("restart"), "The Ozzy restarted.");
  EXPECT_TRUE(host_->IsOn());
  EXPECT_EQ(power_on_count_, 2);
  EXPECT_THAT(GetMachineText(), Not(HasSubstr("The Ozzy is off.")));
  states_->Update(absl::Milliseconds(10));
  EXPECT_TRUE(IsActive<OnState>());
  EXPECT_TRUE(IsActive<RunState>());
  EXPECT_TRUE(HasCommand("restart"));
  EXPECT_EQ(stats_.frames, 1);

  // Restarting doesn't open the panel.
  EXPECT_FALSE(panel_.IsOpen());
}

TEST_F(OnStateTest, RestartThatFailsChangesToOffState) {
  CreateStatesWithDrive();
  Enter<OnState>();

  // The image can't be read by the time the Ozzy restarts.
  protocol_->SetLimits({.reads = 0});
  EXPECT_EQ(Run("restart"), "");
  EXPECT_FALSE(host_->IsOn());
  EXPECT_EQ(power_on_count_, 1);
  EXPECT_THAT(GetLog(),
              ElementsAre(HasSubstr("Failed to power on the Ozzy: ")));
  states_->Update(absl::Milliseconds(10));
  EXPECT_TRUE(IsActive<OffState>());
  EXPECT_FALSE(IsActive<OnState>());
  EXPECT_TRUE(HasCommand("on"));
  EXPECT_EQ(stats_.frames, 0);
}

TEST_F(OnStateTest, ExitingPowersOffAndDropsTheCommands) {
  CreateStates();
  Enter<OnState>();
  states_.reset();
  EXPECT_FALSE(host_->IsOn());
  EXPECT_THAT(GetMachineText(), HasSubstr("The Ozzy is off."));
  EXPECT_FALSE(HasCommand("off"));
  EXPECT_FALSE(HasCommand("restart"));
}

}  // namespace
}  // namespace oz3
