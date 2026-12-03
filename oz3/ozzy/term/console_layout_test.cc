// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/term/console_layout.h"

#include <vector>

#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/ozzy/term/console.h"
#include "oz3/ozzy/ui/fake_view.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"

namespace oz3 {
namespace {

using ::testing::ElementsAre;
using ::testing::IsEmpty;

// Returns the place of `view` at `column` and `row`, of `columns` by `rows`.
ConsoleViewPlace Place(const View& view, int column, int row, int columns,
                       int rows) {
  return {.view = &view,
          .position = {.column = column, .row = row},
          .size = {.columns = columns, .rows = rows}};
}

// Views as the app's panel has them, bottom up.
class ConsoleLayoutTest : public ::testing::Test {
 protected:
  ConsoleLayoutTest() {
    status_.SetPreferredSize(TextSize{.columns = 1000, .rows = 1});
    log_.SetPreferredSize(TextSize{.columns = 1000, .rows = 5});
    prompt_.SetPreferredSize(TextSize{.columns = 1000, .rows = 1});
    error_.SetPreferredSize(TextSize{.columns = 20, .rows = 3});
  }

  std::vector<const View*> GetViews() const {
    return {&machine_, &status_, &log_, &prompt_, &error_};
  }

  FakeView machine_{"machine", ViewPlacement::kMain};
  FakeView status_{"status", ViewPlacement::kAbove};
  FakeView log_{"log", ViewPlacement::kBelow, ViewBorder::kNormal};
  FakeView prompt_{"prompt", ViewPlacement::kBelow};
  FakeView error_{"error", ViewPlacement::kFloating, ViewBorder::kBold,
                  ViewInput::kModal};
};

TEST_F(ConsoleLayoutTest, EachPlacement) {
  // The prompt is the bottom row, with the log above it inside its border,
  // and the status the top row. The machine has the rows between, and the
  // error is centered inside its border.
  EXPECT_THAT(
      LayOutConsole(GetViews(), {.columns = 80, .rows = 25}),
      ElementsAre(Place(machine_, 0, 1, 80, 16), Place(status_, 0, 0, 80, 1),
                  Place(log_, 1, 18, 78, 5), Place(prompt_, 0, 24, 80, 1),
                  Place(error_, 30, 11, 20, 3)));

  // Each was offered what was left, less its border.
  EXPECT_EQ(prompt_.GetOffered(), (TextSize{.columns = 80, .rows = 25}));
  EXPECT_EQ(log_.GetOffered(), (TextSize{.columns = 78, .rows = 22}));
  EXPECT_EQ(status_.GetOffered(), (TextSize{.columns = 80, .rows = 17}));
  EXPECT_EQ(error_.GetOffered(), (TextSize{.columns = 78, .rows = 23}));
}

TEST_F(ConsoleLayoutTest, SmallConsole) {
  // The log gets the one row its border leaves, and the status and the
  // machine get none. The error is cut to the console, less its border.
  EXPECT_THAT(LayOutConsole(GetViews(), {.columns = 10, .rows = 4}),
              ElementsAre(Place(log_, 1, 1, 8, 1), Place(prompt_, 0, 3, 10, 1),
                          Place(error_, 1, 1, 8, 2)));
}

TEST_F(ConsoleLayoutTest, TooShortForAll) {
  // The log is placed after the prompt, and has no room for its border.
  EXPECT_THAT(
      LayOutConsole(GetViews(), {.columns = 20, .rows = 3}),
      ElementsAre(Place(machine_, 0, 1, 20, 1), Place(status_, 0, 0, 20, 1),
                  Place(prompt_, 0, 2, 20, 1), Place(error_, 1, 1, 18, 1)));
}

TEST_F(ConsoleLayoutTest, EmptyConsole) {
  EXPECT_THAT(LayOutConsole(GetViews(), {}), IsEmpty());
}

TEST(ConsoleLayoutPlacementTest, ViewsStackOutwardInOrder) {
  // The first view below is nearest the main view, and the first above too.
  FakeView main("main", ViewPlacement::kMain);
  FakeView below_1("below 1", ViewPlacement::kBelow);
  FakeView below_2("below 2", ViewPlacement::kBelow);
  FakeView above_1("above 1", ViewPlacement::kAbove);
  FakeView above_2("above 2", ViewPlacement::kAbove);
  below_1.SetPreferredSize(TextSize{.columns = 20, .rows = 2});
  below_2.SetPreferredSize(TextSize{.columns = 20, .rows = 3});
  above_1.SetPreferredSize(TextSize{.columns = 20, .rows = 1});
  above_2.SetPreferredSize(TextSize{.columns = 20, .rows = 2});
  const std::vector<const View*> views = {&main, &below_1, &below_2, &above_1,
                                          &above_2};
  EXPECT_THAT(
      LayOutConsole(views, {.columns = 20, .rows = 12}),
      ElementsAre(Place(main, 0, 3, 20, 4), Place(below_1, 0, 7, 20, 2),
                  Place(below_2, 0, 9, 20, 3), Place(above_1, 0, 2, 20, 1),
                  Place(above_2, 0, 0, 20, 2)));
}

TEST(ConsoleLayoutPlacementTest, FloatingCentered) {
  // Any odd cell is on the right and the bottom.
  FakeView floating("floating", ViewPlacement::kFloating);
  floating.SetPreferredSize(TextSize{.columns = 10, .rows = 3});
  const std::vector<const View*> views = {&floating};
  EXPECT_THAT(LayOutConsole(views, {.columns = 21, .rows = 10}),
              ElementsAre(Place(floating, 5, 3, 10, 3)));
}

TEST(ConsoleLayoutPlacementTest, FloatingCenteredWithItsBorder) {
  FakeView floating("floating", ViewPlacement::kFloating, ViewBorder::kBold);
  floating.SetPreferredSize(TextSize{.columns = 10, .rows = 3});
  const std::vector<const View*> views = {&floating};
  EXPECT_THAT(LayOutConsole(views, {.columns = 21, .rows = 10}),
              ElementsAre(Place(floating, 5, 3, 10, 3)));

  // Too big for the console, it is cut to the console less its border.
  floating.SetPreferredSize(TextSize{.columns = 50, .rows = 50});
  EXPECT_THAT(LayOutConsole(views, {.columns = 21, .rows = 10}),
              ElementsAre(Place(floating, 1, 1, 19, 8)));
}

TEST(ConsoleLayoutPlacementTest, MainViewWithABorder) {
  FakeView main("main", ViewPlacement::kMain, ViewBorder::kNormal);
  const std::vector<const View*> views = {&main};
  EXPECT_THAT(LayOutConsole(views, {.columns = 10, .rows = 5}),
              ElementsAre(Place(main, 1, 1, 8, 3)));
  EXPECT_THAT(LayOutConsole(views, {.columns = 10, .rows = 2}), IsEmpty());
}

}  // namespace
}  // namespace oz3
