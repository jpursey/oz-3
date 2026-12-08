// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/off_state.h"

#include <utility>

#include "absl/time/time.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/ozzy/app/app_state_testing.h"
#include "oz3/ozzy/app/on_state.h"
#include "oz3/ozzy/app/run_state.h"
#include "oz3/ozzy/machine/ozzy_settings.h"

namespace oz3 {
namespace {

using ::testing::HasSubstr;

using OffStateTest = AppStateTest;

TEST_F(OffStateTest, EnteringOpensThePanelAndRegistersOn) {
  CreateStates();
  EXPECT_FALSE(panel_.IsOpen());
  Enter<OffState>();
  EXPECT_TRUE(IsActive<OffState>());
  EXPECT_TRUE(panel_.IsOpen());
  EXPECT_TRUE(HasCommand("on"));
  EXPECT_FALSE(HasCommand("off"));
  EXPECT_FALSE(HasCommand("restart"));
  EXPECT_FALSE(host_->IsOn());

  // The log isn't shown.
  EXPECT_FALSE(panel_.GetViews()->IsDrawn(panel_.GetLog()));
}

TEST_F(OffStateTest, OnPowersOnAndChangesToOnState) {
  CreateStates();
  Enter<OffState>();
  EXPECT_EQ(Run("on"), "The Ozzy is on.");
  EXPECT_TRUE(host_->IsOn());

  // The state changes in the next update, which runs the Ozzy, and the panel
  // stays open.
  states_->Update(absl::Milliseconds(10));
  EXPECT_FALSE(IsActive<OffState>());
  EXPECT_TRUE(IsActive<OnState>());
  EXPECT_TRUE(IsActive<RunState>());
  EXPECT_FALSE(HasCommand("on"));
  EXPECT_EQ(power_on_count_, 1);
  EXPECT_EQ(stats_.frames, 1);
  EXPECT_TRUE(panel_.IsOpen());
}

TEST_F(OffStateTest, OnThatFailsStaysOff) {
  OzzySettings settings;
  settings.drives = {{.image = "mem:/missing.ozd"}};
  CreateStates(std::move(settings));
  Enter<OffState>();
  EXPECT_THAT(RunError("on"), HasSubstr("Failed to power on the Ozzy: "));
  states_->Update(absl::Milliseconds(10));
  EXPECT_TRUE(IsActive<OffState>());
  EXPECT_FALSE(host_->IsOn());
  EXPECT_TRUE(HasCommand("on"));
  EXPECT_EQ(power_on_count_, 0);
}

TEST_F(OffStateTest, ExitingDropsOn) {
  CreateStates();
  Enter<OffState>();
  states_.reset();
  EXPECT_FALSE(HasCommand("on"));
}

}  // namespace
}  // namespace oz3
