// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/debug_target.h"

#include <memory>

#include "gtest/gtest.h"
#include "oz3/core/processor.h"
#include "oz3/debugger/debugger.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/machine/ozzy_settings.h"
#include "oz3/ozzy/machine/ozzy_testing.h"

namespace oz3 {
namespace {

class DebugTargetTest : public ::testing::Test {
 protected:
  void SetUp() override {
    OzzySettings settings;
    settings.cores = 2;
    ozzy_ = CreateTestOzzy(settings);
    ASSERT_NE(ozzy_, nullptr);
    processor_ = ozzy_->GetProcessor();
  }

  std::unique_ptr<Ozzy> ozzy_;
  const Processor* processor_ = nullptr;
  Debugger debugger_;
  DebugTarget target_;
};

TEST_F(DebugTargetTest, OffRunningAndStopped) {
  EXPECT_EQ(target_.GetState(), DebugTarget::State::kOff);
  EXPECT_EQ(target_.GetCore(), 0);

  target_.SetRunning();
  EXPECT_EQ(target_.GetState(), DebugTarget::State::kRunning);
  EXPECT_EQ(target_.GetDebugger(), nullptr);
  EXPECT_EQ(target_.GetProcessor(), nullptr);

  target_.SetStopped(&debugger_, processor_, 1);
  EXPECT_EQ(target_.GetState(), DebugTarget::State::kStopped);
  EXPECT_EQ(target_.GetDebugger(), &debugger_);
  EXPECT_EQ(target_.GetProcessor(), processor_);
  EXPECT_EQ(target_.GetCore(), 1);
  target_.SetCore(0);
  EXPECT_EQ(target_.GetCore(), 0);
  target_.SetCore(1);

  // Running again, it lets go of the processor, keeping the current core.
  target_.EndStop();
  EXPECT_EQ(target_.GetState(), DebugTarget::State::kRunning);
  EXPECT_EQ(target_.GetDebugger(), nullptr);
  EXPECT_EQ(target_.GetProcessor(), nullptr);
  EXPECT_EQ(target_.GetCore(), 1);

  target_.SetOff();
  EXPECT_EQ(target_.GetState(), DebugTarget::State::kOff);
  EXPECT_EQ(target_.GetProcessor(), nullptr);
  EXPECT_EQ(target_.GetCore(), 0);
}

TEST_F(DebugTargetTest, CountsEachSelectionOfTheCurrentCore) {
  // A stop selects the current core only if it is another core.
  target_.SetStopped(&debugger_, processor_, 0);
  EXPECT_EQ(target_.GetCoreSelectCount(), 0);
  target_.SetStopped(&debugger_, processor_, 1);
  EXPECT_EQ(target_.GetCoreSelectCount(), 1);
  target_.EndStop();
  target_.SetStopped(&debugger_, processor_, 1);
  EXPECT_EQ(target_.GetCoreSelectCount(), 1);

  // SetCore selects it each time, even naming the current core.
  target_.SetCore(1);
  EXPECT_EQ(target_.GetCoreSelectCount(), 2);
  target_.SetCore(0);
  EXPECT_EQ(target_.GetCoreSelectCount(), 3);

  // Off selects core 0, so the count only grows.
  target_.SetOff();
  EXPECT_EQ(target_.GetCoreSelectCount(), 4);
  target_.SetRunning();
  target_.SetStopped(&debugger_, processor_, 0);
  EXPECT_EQ(target_.GetCoreSelectCount(), 4);
}

TEST_F(DebugTargetTest, CountsEachStop) {
  EXPECT_EQ(target_.GetStopCount(), 0);
  target_.SetStopped(&debugger_, processor_, 0);
  EXPECT_EQ(target_.GetStopCount(), 1);

  // Only a stop counts, and each does, even on the same core.
  target_.SetCore(1);
  target_.EndStop();
  target_.SetOff();
  target_.SetRunning();
  EXPECT_EQ(target_.GetStopCount(), 1);
  target_.SetStopped(&debugger_, processor_, 0);
  target_.SetStopped(&debugger_, processor_, 0);
  EXPECT_EQ(target_.GetStopCount(), 3);
}

TEST_F(DebugTargetTest, EndStopOnlyEndsAStop) {
  // A stop that ends as the Ozzy powers off leaves it off.
  target_.SetStopped(&debugger_, processor_, 1);
  target_.SetOff();
  target_.EndStop();
  EXPECT_EQ(target_.GetState(), DebugTarget::State::kOff);

  target_.SetRunning();
  target_.EndStop();
  EXPECT_EQ(target_.GetState(), DebugTarget::State::kRunning);
}

}  // namespace
}  // namespace oz3
