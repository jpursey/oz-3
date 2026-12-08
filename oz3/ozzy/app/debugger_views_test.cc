// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/debugger_views.h"

#include <memory>
#include <string>
#include <vector>

#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/core/core_types.h"
#include "oz3/debugger/debugger.h"
#include "oz3/ozzy/machine/boot_rom.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/machine/ozzy_settings.h"
#include "oz3/ozzy/machine/ozzy_testing.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_set.h"
#include "oz3/ozzy/ui/view_testing.h"

namespace oz3 {
namespace {

using ::testing::ElementsAre;
using ::testing::StartsWith;

// A view the set's focus is on, which takes keys.
class FocusView final : public View {
 public:
  FocusView() : View("focus") {}
  bool TakesKeys() const override { return true; }

 protected:
  void LayOutText(TextContent&) const override {}
};

class DebuggerViewsTest : public ::testing::Test {
 protected:
  DebuggerViewsTest() {
    OzzySettings settings;
    settings.cores = 2;
    ozzy_ = CreateTestOzzy(settings);
    debugger_.Attach(ozzy_->GetProcessor(),
                     {{.cores = kAllCores, .syntax = &GetDefaultSyntax()}});
    focus_registration_ =
        views_.Add(&focus_, {.area = ViewArea::kBottom, .tab = "Log"});
    views_.SetToolViewsShown(true);
    views_.SetShown(&focus_, true);
    views_.SetFocus(&focus_);
  }

  // Returns the registers view, or null if it isn't in the set.
  View* GetRegisters() {
    for (View* const view : views_.GetViews()) {
      if (view->GetName() == "registers") {
        return view;
      }
    }
    return nullptr;
  }

  // Returns the first row of the registers view's text.
  std::string GetFirstRow() {
    return GetRowText(GetRegisters()->GetText({.columns = 7, .rows = 1}), 0);
  }

  Debugger debugger_;
  std::unique_ptr<Ozzy> ozzy_;
  ViewSet views_;
  FocusView focus_;
  ViewRegistration focus_registration_;
};

TEST_F(DebuggerViewsTest, AddedShownAndDisabled) {
  {
    DebuggerViews debugger_views(&views_);
    View* const registers = GetRegisters();
    ASSERT_NE(registers, nullptr);
    EXPECT_EQ(
        views_.GetPlacement(registers),
        (ViewPlacement{.area = ViewArea::kRight, .tab = "Debug", .order = 1}));
    EXPECT_TRUE(views_.IsShown(registers));
    EXPECT_FALSE(views_.IsEnabled(registers));
    EXPECT_THAT(views_.GetDrawn(), ElementsAre(&focus_));
  }
  EXPECT_EQ(GetRegisters(), nullptr);
}

TEST_F(DebuggerViewsTest, EnabledWhileTheyHaveAStop) {
  DebuggerViews debugger_views(&views_);
  View* const registers = GetRegisters();
  debugger_views.Show(&debugger_, ozzy_->GetProcessor(), 0);
  EXPECT_TRUE(views_.IsEnabled(registers));
  EXPECT_THAT(views_.GetDrawn(), ElementsAre(&focus_, registers));
  EXPECT_EQ(views_.GetFocus(), &focus_);
  EXPECT_THAT(GetFirstRow(), StartsWith("Core 0:"));

  debugger_views.SetCore(1);
  EXPECT_THAT(GetFirstRow(), StartsWith("Core 1:"));

  debugger_views.Clear();
  EXPECT_FALSE(views_.IsEnabled(registers));
  EXPECT_THAT(views_.GetDrawn(), ElementsAre(&focus_));
  EXPECT_EQ(GetFirstRow(), "       ");
}

}  // namespace
}  // namespace oz3
