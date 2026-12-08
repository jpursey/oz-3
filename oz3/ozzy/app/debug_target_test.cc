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

TEST(DebugTargetTest, LiveFrozenAndNone) {
  OzzySettings settings;
  settings.cores = 2;
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy(settings);
  ASSERT_NE(ozzy, nullptr);
  const Processor& processor = *ozzy->GetProcessor();
  Debugger debugger;
  DebugTarget target;
  EXPECT_EQ(target.GetMode(), DebugTarget::Mode::kNone);

  // Freezing with no stop changes nothing.
  target.Freeze();
  EXPECT_EQ(target.GetMode(), DebugTarget::Mode::kNone);

  target.SetLive(&debugger, &processor, 1);
  EXPECT_EQ(target.GetMode(), DebugTarget::Mode::kLive);
  EXPECT_EQ(target.GetDebugger(), &debugger);
  EXPECT_EQ(target.GetProcessor(), &processor);
  EXPECT_EQ(target.GetCore(), 1);
  target.SetCore(0);
  EXPECT_EQ(target.GetCore(), 0);
  target.SetCore(1);

  // Frozen, it lets go of the processor, keeping the current core.
  target.Freeze();
  EXPECT_EQ(target.GetMode(), DebugTarget::Mode::kFrozen);
  EXPECT_EQ(target.GetDebugger(), nullptr);
  EXPECT_EQ(target.GetProcessor(), nullptr);
  EXPECT_EQ(target.GetCore(), 1);
  target.Freeze();
  EXPECT_EQ(target.GetMode(), DebugTarget::Mode::kFrozen);

  target.Clear();
  EXPECT_EQ(target.GetMode(), DebugTarget::Mode::kNone);
  EXPECT_EQ(target.GetProcessor(), nullptr);
  EXPECT_EQ(target.GetCore(), 0);
}

}  // namespace
}  // namespace oz3
