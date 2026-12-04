// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/term/console_layout.h"

#include <utility>
#include <vector>

#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/ozzy/term/console.h"
#include "oz3/ozzy/ui/fake_view.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_set.h"

namespace oz3 {
namespace {

using ::testing::ElementsAre;
using ::testing::IsEmpty;

// Returns the place of `view` at `column` and `row`, of `columns` by `rows`,
// inside `border`.
ConsoleViewPlace Place(const View& view, int column, int row, int columns,
                       int rows, ViewBorder border = ViewBorder::kNone) {
  return {.view = &view,
          .position = {.column = column, .row = row},
          .size = {.columns = columns, .rows = rows},
          .border = border};
}

// Shows `view` in `views` at `placement`, with the tool views.
ViewRegistration AddShown(ViewSet& views, FakeView* view,
                          ViewPlacement placement) {
  ViewRegistration registration = views.Add(view, std::move(placement));
  views.SetShown(view, true);
  views.SetToolViewsShown(true);
  return registration;
}

// Views as the app's panel has them.
class ConsoleLayoutTest : public ::testing::Test {
 protected:
  ConsoleLayoutTest() {
    status_.SetPreferredSize(TextSize{.columns = 1000, .rows = 1});
    log_.SetPreferredSize(TextSize{.columns = 1000, .rows = 5});
    prompt_.SetPreferredSize(TextSize{.columns = 1000, .rows = 1});
    error_.SetPreferredSize(TextSize{.columns = 20, .rows = 3});
  }

  FakeView machine_{"machine"};
  FakeView status_{"status"};
  FakeView log_{"log"};
  FakeView prompt_{"prompt"};
  FakeView error_{"error", ViewBorder::kBold, ViewInput::kModal};
  ViewSet views_;
  ViewRegistration machine_registration_ =
      AddShown(views_, &machine_, {.area = ViewArea::kMain});
  ViewRegistration status_registration_ =
      AddShown(views_, &status_, {.area = ViewArea::kHeader});
  ViewRegistration log_registration_ =
      AddShown(views_, &log_, {.area = ViewArea::kBottom, .tab = "Log"});
  ViewRegistration prompt_registration_ =
      AddShown(views_, &prompt_, {.area = ViewArea::kFooter});
  ViewRegistration error_registration_ =
      AddShown(views_, &error_, {.area = ViewArea::kFloating});
};

TEST_F(ConsoleLayoutTest, EachArea) {
  // The prompt is the bottom row, with the log above it inside a frame, and
  // the status the top row. The machine has the rows between, and the error
  // is centered inside its border.
  EXPECT_THAT(
      LayOutConsole(views_, {.columns = 80, .rows = 25}),
      ElementsAre(Place(prompt_, 0, 24, 80, 1),
                  Place(log_, 1, 18, 78, 5, ViewBorder::kNormal),
                  Place(status_, 0, 0, 80, 1), Place(machine_, 0, 1, 80, 16),
                  Place(error_, 30, 11, 20, 3, ViewBorder::kBold)));

  // Each was offered what was left, less its border.
  EXPECT_EQ(prompt_.GetOffered(), (TextSize{.columns = 80, .rows = 25}));
  EXPECT_EQ(log_.GetOffered(), (TextSize{.columns = 78, .rows = 22}));
  EXPECT_EQ(status_.GetOffered(), (TextSize{.columns = 80, .rows = 17}));
  EXPECT_EQ(error_.GetOffered(), (TextSize{.columns = 78, .rows = 23}));
}

TEST_F(ConsoleLayoutTest, SmallConsole) {
  // The log gets the one row its frame leaves, and the status and the
  // machine get none. The error is cut to the console, less its border.
  EXPECT_THAT(LayOutConsole(views_, {.columns = 10, .rows = 4}),
              ElementsAre(Place(prompt_, 0, 3, 10, 1),
                          Place(log_, 1, 1, 8, 1, ViewBorder::kNormal),
                          Place(error_, 1, 1, 8, 2, ViewBorder::kBold)));
}

TEST_F(ConsoleLayoutTest, TooShortForAll) {
  // The log is placed after the prompt, and has no room for its frame.
  EXPECT_THAT(
      LayOutConsole(views_, {.columns = 20, .rows = 3}),
      ElementsAre(Place(prompt_, 0, 2, 20, 1), Place(status_, 0, 0, 20, 1),
                  Place(machine_, 0, 1, 20, 1),
                  Place(error_, 1, 1, 18, 1, ViewBorder::kBold)));
}

TEST_F(ConsoleLayoutTest, EmptyConsole) {
  EXPECT_THAT(LayOutConsole(views_, {}), IsEmpty());
}

TEST_F(ConsoleLayoutTest, OnlyDrawnViews) {
  // The panel closed leaves the machine the whole console, unframed.
  views_.SetToolViewsShown(false);
  EXPECT_THAT(LayOutConsole(views_, {.columns = 80, .rows = 25}),
              ElementsAre(Place(machine_, 0, 0, 80, 25),
                          Place(error_, 30, 11, 20, 3, ViewBorder::kBold)));
}

TEST(ConsoleLayoutAreaTest, ViewsStackInOrder) {
  // Each area's views are stacked in their order, the first at the top.
  FakeView main("main");
  FakeView footer_1("footer 1");
  FakeView footer_2("footer 2");
  FakeView header_1("header 1");
  FakeView header_2("header 2");
  footer_1.SetPreferredSize(TextSize{.columns = 20, .rows = 2});
  footer_2.SetPreferredSize(TextSize{.columns = 20, .rows = 3});
  header_1.SetPreferredSize(TextSize{.columns = 20, .rows = 1});
  header_2.SetPreferredSize(TextSize{.columns = 20, .rows = 2});
  ViewSet views;
  const ViewRegistration main_registration =
      AddShown(views, &main, {.area = ViewArea::kMain});
  const ViewRegistration footer_2_registration =
      AddShown(views, &footer_2, {.area = ViewArea::kFooter, .order = 1});
  const ViewRegistration footer_1_registration =
      AddShown(views, &footer_1, {.area = ViewArea::kFooter, .order = 0});
  const ViewRegistration header_2_registration =
      AddShown(views, &header_2, {.area = ViewArea::kHeader, .order = 2});
  const ViewRegistration header_1_registration =
      AddShown(views, &header_1, {.area = ViewArea::kHeader, .order = 1});
  EXPECT_THAT(
      LayOutConsole(views, {.columns = 20, .rows = 12}),
      ElementsAre(Place(footer_2, 0, 9, 20, 3), Place(footer_1, 0, 7, 20, 2),
                  Place(header_1, 0, 0, 20, 1), Place(header_2, 0, 1, 20, 2),
                  Place(main, 0, 3, 20, 4)));
}

TEST(ConsoleLayoutAreaTest, AreasAroundTheMainViewBelowIt) {
  // The left, right, and bottom are each framed, below the main view, and
  // only their selected tabs are drawn.
  FakeView main("main");
  FakeView left("left");
  FakeView right("right");
  FakeView bottom("bottom");
  FakeView other_tab("other tab");
  for (FakeView* view : {&left, &right, &bottom, &other_tab}) {
    view->SetPreferredSize(TextSize{.columns = 20, .rows = 1});
  }
  ViewSet views;
  const ViewRegistration main_registration =
      AddShown(views, &main, {.area = ViewArea::kMain});
  const ViewRegistration left_registration =
      AddShown(views, &left, {.area = ViewArea::kLeft, .tab = "L"});
  const ViewRegistration right_registration =
      AddShown(views, &right, {.area = ViewArea::kRight, .tab = "R"});
  const ViewRegistration bottom_registration =
      AddShown(views, &bottom, {.area = ViewArea::kBottom, .tab = "B"});
  const ViewRegistration other_tab_registration = AddShown(
      views, &other_tab, {.area = ViewArea::kBottom, .tab = "O", .order = 1});
  EXPECT_THAT(LayOutConsole(views, {.columns = 20, .rows = 12}),
              ElementsAre(Place(bottom, 1, 10, 18, 1, ViewBorder::kNormal),
                          Place(right, 1, 7, 18, 1, ViewBorder::kNormal),
                          Place(left, 1, 4, 18, 1, ViewBorder::kNormal),
                          Place(main, 0, 0, 20, 3)));
}

TEST(ConsoleLayoutAreaTest, FloatingCentered) {
  // Any odd cell is on the right and the bottom.
  FakeView floating("floating");
  floating.SetPreferredSize(TextSize{.columns = 10, .rows = 3});
  ViewSet views;
  const ViewRegistration registration =
      AddShown(views, &floating, {.area = ViewArea::kFloating});
  EXPECT_THAT(LayOutConsole(views, {.columns = 21, .rows = 10}),
              ElementsAre(Place(floating, 5, 3, 10, 3)));
}

TEST(ConsoleLayoutAreaTest, FloatingCenteredWithItsBorder) {
  FakeView floating("floating", ViewBorder::kBold);
  floating.SetPreferredSize(TextSize{.columns = 10, .rows = 3});
  ViewSet views;
  const ViewRegistration registration =
      AddShown(views, &floating, {.area = ViewArea::kFloating});
  EXPECT_THAT(LayOutConsole(views, {.columns = 21, .rows = 10}),
              ElementsAre(Place(floating, 5, 3, 10, 3, ViewBorder::kBold)));

  // Too big for the console, it is cut to the console less its border.
  floating.SetPreferredSize(TextSize{.columns = 50, .rows = 50});
  EXPECT_THAT(LayOutConsole(views, {.columns = 21, .rows = 10}),
              ElementsAre(Place(floating, 1, 1, 19, 8, ViewBorder::kBold)));
}

TEST(ConsoleLayoutAreaTest, OnlyFloatingViewsHaveTheirBorders) {
  FakeView main("main", ViewBorder::kNormal);
  FakeView header("header", ViewBorder::kNormal);
  header.SetPreferredSize(TextSize{.columns = 10, .rows = 1});
  ViewSet views;
  const ViewRegistration main_registration =
      AddShown(views, &main, {.area = ViewArea::kMain});
  const ViewRegistration header_registration =
      AddShown(views, &header, {.area = ViewArea::kHeader});
  EXPECT_THAT(
      LayOutConsole(views, {.columns = 10, .rows = 5}),
      ElementsAre(Place(header, 0, 0, 10, 1), Place(main, 0, 1, 10, 4)));
}

}  // namespace
}  // namespace oz3
