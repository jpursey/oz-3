// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/debug_target.h"

#include "gtest/gtest.h"
#include "oz3/core/processor.h"
#include "oz3/core/processor_config.h"
#include "oz3/debugger/debugger.h"

namespace oz3 {
namespace {

TEST(DebugTargetTest, LiveFrozenAndNone) {
  Processor processor(ProcessorConfig::MultiBank(1));
  Debugger debugger;
  DebugTarget target;
  EXPECT_EQ(target.mode, DebugTarget::Mode::kNone);

  // Freezing with no stop changes nothing.
  target.Freeze();
  EXPECT_EQ(target.mode, DebugTarget::Mode::kNone);

  target.SetLive(&debugger, &processor, 1);
  EXPECT_EQ(target.mode, DebugTarget::Mode::kLive);
  EXPECT_EQ(target.debugger, &debugger);
  EXPECT_EQ(target.processor, &processor);
  EXPECT_EQ(target.core, 1);

  // Frozen, it lets go of the processor, keeping the current core.
  target.Freeze();
  EXPECT_EQ(target.mode, DebugTarget::Mode::kFrozen);
  EXPECT_EQ(target.debugger, nullptr);
  EXPECT_EQ(target.processor, nullptr);
  EXPECT_EQ(target.core, 1);
  target.Freeze();
  EXPECT_EQ(target.mode, DebugTarget::Mode::kFrozen);

  target.Clear();
  EXPECT_EQ(target.mode, DebugTarget::Mode::kNone);
  EXPECT_EQ(target.processor, nullptr);
  EXPECT_EQ(target.core, 0);
}

}  // namespace
}  // namespace oz3
