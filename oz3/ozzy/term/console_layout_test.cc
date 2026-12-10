// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/term/console_layout.h"

#include <string_view>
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

//==============================================================================
// Helpers
//==============================================================================

// Returns the place of `view` at `column` and `row`, of `columns` by `rows`,
// inside `border`.
ConsoleViewPlace Place(const View& view, int column, int row, int columns,
                       int rows, ViewBorder border = ViewBorder::kNone) {
  return {.view = &view,
          .position = {.column = column, .row = row},
          .size = {.columns = columns, .rows = rows},
          .border = border};
}

// Returns the frame of `area` around the inside at `column` and `row`, of
// `columns` by `rows`, with `splits` (side by side in the bottom), none with a
// title, and one tab, `tab`, unless it is empty.
ConsoleFrame Frame(ViewArea area, int column, int row, int columns, int rows,
                   std::string_view tab = {}, std::vector<int> splits = {}) {
  ConsoleFrame frame = {.area = area,
                        .position = {.column = column, .row = row},
                        .size = {.columns = columns, .rows = rows},
                        .side_by_side = area == ViewArea::kBottom,
                        .splits = std::move(splits)};
  frame.split_titles.resize(frame.splits.size());
  if (!tab.empty()) {
    frame.tabs = {tab};
    frame.selected_tab = tab;
  }
  return frame;
}

// Returns `frame`, with focus on all of its inside.
ConsoleFrame Focused(ConsoleFrame frame) {
  frame.focused = true;
  frame.focus_position = frame.position;
  frame.focus_size = frame.size;
  return frame;
}

// Shows `view` in `views` at `placement`, with the tool views.
ViewRegistration AddShown(ViewSet& views, FakeView* view,
                          ViewPlacement placement) {
  ViewRegistration registration = views.Add(view, std::move(placement));
  views.SetShown(view, true);
  views.SetToolViewsShown(true);
  return registration;
}

// Returns a view that prefers `columns` by `rows`.
FakeView& Prefer(FakeView& view, int columns, int rows) {
  view.SetPreferredSize(TextSize{.columns = columns, .rows = rows});
  return view;
}

//==============================================================================
// The app's panel
//==============================================================================

// Views as the app's panel has them.
class ConsoleLayoutTest : public ::testing::Test {
 protected:
  ConsoleLayoutTest() {
    Prefer(status_, 1000, 1);
    Prefer(log_, 1000, 5);
    Prefer(prompt_, 1000, 1);
    Prefer(error_, 20, 3);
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

TEST_F(ConsoleLayoutTest, Panel) {
  // The prompt is the bottom row and the status the top row. The machine and
  // the log are framed between them, sharing a line, and the error is
  // centered inside its border.
  const ConsoleLayout layout =
      LayOutConsole(views_, {.columns = 80, .rows = 25});
  EXPECT_THAT(layout.frames,
              ElementsAre(Frame(ViewArea::kMain, 1, 2, 78, 15),
                          Frame(ViewArea::kBottom, 1, 18, 78, 5, "Log")));
  EXPECT_THAT(
      layout.places,
      ElementsAre(Place(prompt_, 0, 24, 80, 1), Place(status_, 0, 0, 80, 1),
                  Place(machine_, 1, 2, 78, 15), Place(log_, 1, 18, 78, 5),
                  Place(error_, 30, 11, 20, 3, ViewBorder::kBold)));

  // The stacked views were offered what was left, and the framed views the
  // rows between the header and footer less a frame.
  EXPECT_EQ(prompt_.GetOffered(), (TextSize{.columns = 80, .rows = 25}));
  EXPECT_EQ(status_.GetOffered(), (TextSize{.columns = 80, .rows = 24}));
  EXPECT_EQ(error_.GetOffered(), (TextSize{.columns = 78, .rows = 23}));
}

TEST_F(ConsoleLayoutTest, BottomHeldToAQuarter) {
  // The machine wants every row, so the log gets a quarter of the console's.
  Prefer(log_, 1000, 50);
  const ConsoleLayout layout =
      LayOutConsole(views_, {.columns = 80, .rows = 25});
  EXPECT_THAT(layout.frames,
              ElementsAre(Frame(ViewArea::kMain, 1, 2, 78, 14),
                          Frame(ViewArea::kBottom, 1, 17, 78, 6, "Log")));
}

TEST_F(ConsoleLayoutTest, PanelClosed) {
  // The machine has the whole console, unframed.
  views_.SetToolViewsShown(false);
  const ConsoleLayout layout =
      LayOutConsole(views_, {.columns = 80, .rows = 25});
  EXPECT_THAT(layout.frames, IsEmpty());
  EXPECT_THAT(layout.places,
              ElementsAre(Place(machine_, 0, 0, 80, 25),
                          Place(error_, 30, 11, 20, 3, ViewBorder::kBold)));
}

TEST_F(ConsoleLayoutTest, BottomHidden) {
  views_.SetAreaShown(ViewArea::kBottom, false);
  const ConsoleLayout layout =
      LayOutConsole(views_, {.columns = 80, .rows = 25});
  EXPECT_THAT(layout.frames, ElementsAre(Frame(ViewArea::kMain, 1, 2, 78, 21)));
  EXPECT_THAT(
      layout.places,
      ElementsAre(Place(prompt_, 0, 24, 80, 1), Place(status_, 0, 0, 80, 1),
                  Place(machine_, 1, 2, 78, 21),
                  Place(error_, 30, 11, 20, 3, ViewBorder::kBold)));
}

TEST_F(ConsoleLayoutTest, SmallConsole) {
  // The prompt and status take the rows first, leaving none for the frames.
  // The error is cut to the console, less its border.
  const ConsoleLayout layout =
      LayOutConsole(views_, {.columns = 10, .rows = 4});
  EXPECT_THAT(layout.frames, IsEmpty());
  EXPECT_THAT(
      layout.places,
      ElementsAre(Place(prompt_, 0, 3, 10, 1), Place(status_, 0, 0, 10, 1),
                  Place(error_, 1, 1, 8, 2, ViewBorder::kBold)));
}

TEST_F(ConsoleLayoutTest, TooShortForTheBottom) {
  // Three rows between the header and footer are only enough for the machine
  // in its frame.
  const ConsoleLayout layout =
      LayOutConsole(views_, {.columns = 20, .rows = 5});
  EXPECT_THAT(layout.frames, ElementsAre(Frame(ViewArea::kMain, 1, 2, 18, 1)));
}

TEST_F(ConsoleLayoutTest, EmptyConsole) {
  const ConsoleLayout layout = LayOutConsole(views_, {});
  EXPECT_THAT(layout.frames, IsEmpty());
  EXPECT_THAT(layout.places, IsEmpty());
}

TEST_F(ConsoleLayoutTest, FocusedArea) {
  views_.SetShown(&error_, false);
  views_.SetFocus(&log_);
  EXPECT_THAT(
      LayOutConsole(views_, {.columns = 80, .rows = 25}).frames,
      ElementsAre(Frame(ViewArea::kMain, 1, 2, 78, 15),
                  Focused(Frame(ViewArea::kBottom, 1, 18, 78, 5, "Log"))));
  views_.SetFocus(&machine_);
  EXPECT_THAT(LayOutConsole(views_, {.columns = 80, .rows = 25}).frames,
              ElementsAre(Focused(Frame(ViewArea::kMain, 1, 2, 78, 15)),
                          Frame(ViewArea::kBottom, 1, 18, 78, 5, "Log")));

  // The header and footer have no frame to show focus.
  views_.SetFocus(&prompt_);
  EXPECT_THAT(LayOutConsole(views_, {.columns = 80, .rows = 25}).frames,
              ElementsAre(Frame(ViewArea::kMain, 1, 2, 78, 15),
                          Frame(ViewArea::kBottom, 1, 18, 78, 5, "Log")));
}

//==============================================================================
// Areas
//==============================================================================

// A main view and a view in each of the left, right, and bottom, each shown,
// and none in the header or footer.
class ConsoleLayoutAreaTest : public ::testing::Test {
 protected:
  ConsoleLayout LayOut(int columns, int rows) {
    return LayOutConsole(views_, {.columns = columns, .rows = rows});
  }

  FakeView main_{"main"};
  FakeView left_{"left"};
  FakeView right_{"right"};
  FakeView bottom_{"bottom"};
  ViewSet views_;
  ViewRegistration main_registration_ =
      AddShown(views_, &main_, {.area = ViewArea::kMain});
  ViewRegistration left_registration_ = AddShown(
      views_, &Prefer(left_, 6, 100), {.area = ViewArea::kLeft, .tab = "L"});
  ViewRegistration right_registration_ = AddShown(
      views_, &Prefer(right_, 8, 100), {.area = ViewArea::kRight, .tab = "R"});
  ViewRegistration bottom_registration_ =
      AddShown(views_, &Prefer(bottom_, 100, 3),
               {.area = ViewArea::kBottom, .tab = "B"});
};

TEST_F(ConsoleLayoutAreaTest, Full) {
  // The bottom is below the others, across the whole width. The left and
  // right are as tall as the main view.
  const ConsoleLayout layout = LayOut(40, 20);
  EXPECT_THAT(layout.frames,
              ElementsAre(Frame(ViewArea::kMain, 8, 1, 22, 14),
                          Frame(ViewArea::kLeft, 1, 1, 6, 14, "L"),
                          Frame(ViewArea::kRight, 31, 1, 8, 14, "R"),
                          Frame(ViewArea::kBottom, 1, 16, 38, 3, "B")));
  EXPECT_THAT(
      layout.places,
      ElementsAre(Place(main_, 8, 1, 22, 14), Place(left_, 1, 1, 6, 14),
                  Place(right_, 31, 1, 8, 14), Place(bottom_, 1, 16, 38, 3)));

  // Each was last offered its area.
  EXPECT_EQ(left_.GetOffered(), (TextSize{.columns = 6, .rows = 14}));
  EXPECT_EQ(bottom_.GetOffered(), (TextSize{.columns = 38, .rows = 3}));
}

TEST_F(ConsoleLayoutAreaTest, Between) {
  // The bottom is below the main view only, and the left and right run from
  // the top to the bottom.
  views_.SetBottomLayout(ViewBottomLayout::kBetween);
  const ConsoleLayout layout = LayOut(40, 20);
  EXPECT_THAT(layout.frames,
              ElementsAre(Frame(ViewArea::kMain, 8, 1, 22, 14),
                          Frame(ViewArea::kLeft, 1, 1, 6, 18, "L"),
                          Frame(ViewArea::kRight, 31, 1, 8, 18, "R"),
                          Frame(ViewArea::kBottom, 8, 16, 22, 3, "B")));
}

TEST_F(ConsoleLayoutAreaTest, EachAlone) {
  views_.SetAreaShown(ViewArea::kRight, false);
  views_.SetAreaShown(ViewArea::kBottom, false);
  EXPECT_THAT(LayOut(40, 20).frames,
              ElementsAre(Frame(ViewArea::kMain, 8, 1, 31, 18),
                          Frame(ViewArea::kLeft, 1, 1, 6, 18, "L")));

  views_.SetAreaShown(ViewArea::kLeft, false);
  views_.SetAreaShown(ViewArea::kRight, true);
  EXPECT_THAT(LayOut(40, 20).frames,
              ElementsAre(Frame(ViewArea::kMain, 1, 1, 29, 18),
                          Frame(ViewArea::kRight, 31, 1, 8, 18, "R")));

  views_.SetAreaShown(ViewArea::kRight, false);
  views_.SetAreaShown(ViewArea::kBottom, true);
  EXPECT_THAT(LayOut(40, 20).frames,
              ElementsAre(Frame(ViewArea::kMain, 1, 1, 38, 14),
                          Frame(ViewArea::kBottom, 1, 16, 38, 3, "B")));

  // Between or full, a bottom alone is the same.
  views_.SetBottomLayout(ViewBottomLayout::kBetween);
  EXPECT_THAT(LayOut(40, 20).frames,
              ElementsAre(Frame(ViewArea::kMain, 1, 1, 38, 14),
                          Frame(ViewArea::kBottom, 1, 16, 38, 3, "B")));
}

TEST_F(ConsoleLayoutAreaTest, AreaWithNothingDrawnIsNotFramed) {
  views_.SetShown(&left_, false);
  EXPECT_THAT(LayOut(40, 20).frames,
              ElementsAre(Frame(ViewArea::kMain, 1, 1, 29, 14),
                          Frame(ViewArea::kRight, 31, 1, 8, 14, "R"),
                          Frame(ViewArea::kBottom, 1, 16, 38, 3, "B")));
}

TEST_F(ConsoleLayoutAreaTest, PreferredSizesWithRoomToSpare) {
  // The main view prefers less than it gets, and the areas get only what
  // they want.
  Prefer(main_, 10, 5);
  EXPECT_THAT(LayOut(40, 20).frames,
              ElementsAre(Frame(ViewArea::kMain, 8, 1, 22, 14),
                          Frame(ViewArea::kLeft, 1, 1, 6, 14, "L"),
                          Frame(ViewArea::kRight, 31, 1, 8, 14, "R"),
                          Frame(ViewArea::kBottom, 1, 16, 38, 3, "B")));
}

TEST_F(ConsoleLayoutAreaTest, AreasPastAQuarterOnlyWhereTheMainViewFits) {
  // A quarter is 10 columns and 5 rows. What the main view doesn't want goes
  // to the right first, up to all it wants, and then to the left, and to the
  // bottom.
  Prefer(main_, 10, 8);
  Prefer(left_, 15, 100);
  Prefer(right_, 15, 100);
  Prefer(bottom_, 100, 20);
  EXPECT_THAT(LayOut(40, 20).frames,
              ElementsAre(Frame(ViewArea::kMain, 13, 1, 10, 8),
                          Frame(ViewArea::kLeft, 1, 1, 11, 8, "L"),
                          Frame(ViewArea::kRight, 24, 1, 15, 8, "R"),
                          Frame(ViewArea::kBottom, 1, 10, 38, 9, "B")));
}

TEST_F(ConsoleLayoutAreaTest, MainViewDoesNotFitAreasKeepAQuarter) {
  Prefer(main_, 100, 100);
  Prefer(left_, 15, 100);
  Prefer(right_, 15, 100);
  Prefer(bottom_, 100, 20);
  EXPECT_THAT(LayOut(40, 20).frames,
              ElementsAre(Frame(ViewArea::kMain, 12, 1, 16, 12),
                          Frame(ViewArea::kLeft, 1, 1, 10, 12, "L"),
                          Frame(ViewArea::kRight, 29, 1, 10, 12, "R"),
                          Frame(ViewArea::kBottom, 1, 14, 38, 5, "B")));
}

TEST_F(ConsoleLayoutAreaTest, ConsoleTooSmallForTheQuarters) {
  // Each quarter is 2 columns, which leave the main view none, so the left
  // gives up one.
  Prefer(left_, 15, 100);
  Prefer(right_, 15, 100);
  views_.SetAreaShown(ViewArea::kBottom, false);
  EXPECT_THAT(LayOut(8, 5).frames,
              ElementsAre(Frame(ViewArea::kMain, 3, 1, 1, 3),
                          Frame(ViewArea::kLeft, 1, 1, 1, 3, "L"),
                          Frame(ViewArea::kRight, 5, 1, 2, 3, "R")));

  // With quarters of 1, the left has no room, and isn't framed.
  EXPECT_THAT(LayOut(6, 5).frames,
              ElementsAre(Frame(ViewArea::kMain, 1, 1, 2, 3),
                          Frame(ViewArea::kRight, 4, 1, 1, 3, "R")));
}

TEST_F(ConsoleLayoutAreaTest, Tabs) {
  // Only the selected tab's views are drawn, and the frame has every tab.
  FakeView other("other");
  const ViewRegistration registration = AddShown(
      views_, &other, {.area = ViewArea::kBottom, .tab = "O", .order = 1});
  views_.SelectTab(ViewArea::kBottom, "O");
  const ConsoleLayout layout = LayOut(40, 20);
  ConsoleFrame bottom = Frame(ViewArea::kBottom, 1, 14, 38, 5);
  bottom.tabs = {"B", "O"};
  bottom.selected_tab = "O";
  EXPECT_EQ(layout.frames.back(), bottom);
  EXPECT_EQ(layout.places.back(), Place(other, 1, 14, 38, 5));
}

TEST_F(ConsoleLayoutAreaTest, MainFramedWithNoMainView) {
  main_registration_.Reset();
  EXPECT_THAT(LayOut(40, 20).frames,
              ElementsAre(Frame(ViewArea::kMain, 8, 1, 22, 14),
                          Frame(ViewArea::kLeft, 1, 1, 6, 14, "L"),
                          Frame(ViewArea::kRight, 31, 1, 8, 14, "R"),
                          Frame(ViewArea::kBottom, 1, 16, 38, 3, "B")));
}

//==============================================================================
// Splits
//==============================================================================

// Views in the right or bottom alone, each preferring all it can get by
// default.
class ConsoleLayoutSplitTest : public ::testing::Test {
 protected:
  ConsoleLayoutSplitTest() {
    for (FakeView* view : {&view_1_, &view_2_, &view_3_}) {
      Prefer(*view, 10, 20);
    }
  }

  // Shows `count` of the views in `area`, in order.
  void ShowIn(ViewArea area, int count) {
    FakeView* const views[] = {&view_1_, &view_2_, &view_3_};
    for (int index = 0; index < count; ++index) {
      registrations_.push_back(AddShown(
          views_, views[index], {.area = area, .tab = "T", .order = index}));
    }
  }

  FakeView main_{"main"};
  FakeView view_1_{"view 1"};
  FakeView view_2_{"view 2"};
  FakeView view_3_{"view 3"};
  ViewSet views_;
  ViewRegistration main_registration_ =
      AddShown(views_, &main_, {.area = ViewArea::kMain});
  std::vector<ViewRegistration> registrations_;
};

TEST_F(ConsoleLayoutSplitTest, OneView) {
  ShowIn(ViewArea::kRight, 1);
  const ConsoleLayout layout =
      LayOutConsole(views_, {.columns = 40, .rows = 20});
  EXPECT_EQ(layout.frames.back(), Frame(ViewArea::kRight, 29, 1, 10, 18, "T"));
  EXPECT_THAT(layout.places, ElementsAre(Place(main_, 1, 1, 27, 18),
                                         Place(view_1_, 29, 1, 10, 18)));
}

TEST_F(ConsoleLayoutSplitTest, StackedFillingViewsShareTheRest) {
  // The first prefers 3 rows, and the others share the rest, the odd row
  // going to the first of them.
  Prefer(view_1_, 10, 3);
  ShowIn(ViewArea::kRight, 3);
  const ConsoleLayout layout =
      LayOutConsole(views_, {.columns = 40, .rows = 20});
  EXPECT_EQ(layout.frames.back(),
            Frame(ViewArea::kRight, 29, 1, 10, 18, "T", {4, 12}));
  EXPECT_THAT(
      layout.places,
      ElementsAre(Place(main_, 1, 1, 27, 18), Place(view_1_, 29, 1, 10, 3),
                  Place(view_2_, 29, 5, 10, 7), Place(view_3_, 29, 13, 10, 6)));

  // Each was offered the area, less the lines between them.
  EXPECT_EQ(view_1_.GetOffered(), (TextSize{.columns = 10, .rows = 16}));
}

TEST_F(ConsoleLayoutSplitTest, PreferredSizesLeaveTheRestEmpty) {
  Prefer(view_1_, 10, 3);
  Prefer(view_2_, 10, 4);
  ShowIn(ViewArea::kRight, 2);
  const ConsoleLayout layout =
      LayOutConsole(views_, {.columns = 40, .rows = 20});
  EXPECT_EQ(layout.frames.back(),
            Frame(ViewArea::kRight, 29, 1, 10, 18, "T", {4}));
  EXPECT_THAT(layout.places, ElementsAre(Place(main_, 1, 1, 27, 18),
                                         Place(view_1_, 29, 1, 10, 3),
                                         Place(view_2_, 29, 5, 10, 4)));
}

TEST_F(ConsoleLayoutSplitTest, PreferredSizesCutToTheArea) {
  // The 9 rows left between two lines are too few for all three, so the third
  // has none. Its line goes to the second.
  Prefer(view_1_, 10, 5);
  Prefer(view_2_, 10, 5);
  Prefer(view_3_, 10, 2);
  ShowIn(ViewArea::kRight, 3);
  const ConsoleLayout layout =
      LayOutConsole(views_, {.columns = 40, .rows = 13});
  EXPECT_EQ(layout.frames.back(),
            Frame(ViewArea::kRight, 29, 1, 10, 11, "T", {6}));
  EXPECT_THAT(layout.places, ElementsAre(Place(main_, 1, 1, 27, 11),
                                         Place(view_1_, 29, 1, 10, 5),
                                         Place(view_2_, 29, 7, 10, 5)));
}

TEST_F(ConsoleLayoutSplitTest, ViewPreferringNothingHasNoLine) {
  // The second view prefers no rows, so the others share all but one line.
  Prefer(view_2_, 10, 0);
  ShowIn(ViewArea::kRight, 3);
  const ConsoleLayout layout =
      LayOutConsole(views_, {.columns = 40, .rows = 20});
  EXPECT_EQ(layout.frames.back(),
            Frame(ViewArea::kRight, 29, 1, 10, 18, "T", {10}));
  EXPECT_THAT(layout.places, ElementsAre(Place(main_, 1, 1, 27, 18),
                                         Place(view_1_, 29, 1, 10, 9),
                                         Place(view_3_, 29, 11, 10, 8)));
}

TEST_F(ConsoleLayoutSplitTest, SideBySideInTheBottom) {
  Prefer(view_1_, 10, 3);
  Prefer(view_2_, 100, 3);
  Prefer(view_3_, 100, 3);
  ShowIn(ViewArea::kBottom, 3);
  const ConsoleLayout layout =
      LayOutConsole(views_, {.columns = 40, .rows = 20});
  EXPECT_EQ(layout.frames.back(),
            Frame(ViewArea::kBottom, 1, 16, 38, 3, "T", {11, 25}));
  EXPECT_THAT(layout.places, ElementsAre(Place(main_, 1, 1, 38, 14),
                                         Place(view_1_, 1, 16, 10, 3),
                                         Place(view_2_, 12, 16, 13, 3),
                                         Place(view_3_, 26, 16, 13, 3)));
}

TEST_F(ConsoleLayoutSplitTest, SplitsHaveTheTitlesOfTheViewsAfterThem) {
  // The first view's title has no line to be in.
  ShowIn(ViewArea::kRight, 3);
  views_.SetPlacement(&view_1_,
                      {.area = ViewArea::kRight, .tab = "T", .title = "One"});
  views_.SetPlacement(
      &view_3_,
      {.area = ViewArea::kRight, .tab = "T", .order = 2, .title = "Three"});
  const ConsoleLayout layout =
      LayOutConsole(views_, {.columns = 40, .rows = 20});
  EXPECT_THAT(layout.frames.back().splits, ElementsAre(7, 13));
  EXPECT_THAT(layout.frames.back().split_titles, ElementsAre("", "Three"));
}

TEST_F(ConsoleLayoutSplitTest, FocusIsOnTheFocusedViewsPart) {
  // The first two prefer 3 rows each, and the third 4, which leaves 6 below
  // it.
  Prefer(view_1_, 10, 3);
  Prefer(view_2_, 10, 3);
  Prefer(view_3_, 10, 4);
  ShowIn(ViewArea::kRight, 3);
  views_.SetFocus(&view_2_);
  ConsoleFrame frame =
      LayOutConsole(views_, {.columns = 40, .rows = 20}).frames.back();
  EXPECT_THAT(frame.splits, ElementsAre(4, 8));
  EXPECT_TRUE(frame.focused);
  EXPECT_EQ(frame.focus_position, (TextPosition{.column = 29, .row = 5}));
  EXPECT_EQ(frame.focus_size, (TextSize{.columns = 10, .rows = 3}));

  // The last view's part runs to the frame, past the rows it leaves empty.
  views_.SetFocus(&view_3_);
  frame = LayOutConsole(views_, {.columns = 40, .rows = 20}).frames.back();
  EXPECT_EQ(frame.focus_position, (TextPosition{.column = 29, .row = 9}));
  EXPECT_EQ(frame.focus_size, (TextSize{.columns = 10, .rows = 10}));

  // Another area's focus leaves the frame with none.
  views_.SetFocus(&main_);
  frame = LayOutConsole(views_, {.columns = 40, .rows = 20}).frames.back();
  EXPECT_EQ(frame, Frame(ViewArea::kRight, 29, 1, 10, 18, "T", {4, 8}));
}

TEST_F(ConsoleLayoutSplitTest, FocusOnAViewWithNoRoomIsOnTheWholeArea) {
  // The third view has no room (see PreferredSizesCutToTheArea).
  Prefer(view_1_, 10, 5);
  Prefer(view_2_, 10, 5);
  Prefer(view_3_, 10, 2);
  ShowIn(ViewArea::kRight, 3);
  views_.SetFocus(&view_3_);
  EXPECT_EQ(LayOutConsole(views_, {.columns = 40, .rows = 13}).frames.back(),
            Focused(Frame(ViewArea::kRight, 29, 1, 10, 11, "T", {6})));
}

TEST_F(ConsoleLayoutSplitTest, FocusSideBySideInTheBottom) {
  Prefer(view_1_, 10, 3);
  Prefer(view_2_, 100, 3);
  Prefer(view_3_, 100, 3);
  ShowIn(ViewArea::kBottom, 3);
  views_.SetFocus(&view_2_);
  const ConsoleFrame frame =
      LayOutConsole(views_, {.columns = 40, .rows = 20}).frames.back();
  EXPECT_THAT(frame.splits, ElementsAre(11, 25));
  EXPECT_EQ(frame.focus_position, (TextPosition{.column = 12, .row = 16}));
  EXPECT_EQ(frame.focus_size, (TextSize{.columns = 13, .rows = 3}));
}

//==============================================================================
// Header, footer, and floating
//==============================================================================

TEST(ConsoleLayoutStackTest, ViewsStackInOrder) {
  // Each of the header's and footer's views are stacked in their order, the
  // first at the top.
  FakeView main("main");
  FakeView footer_1("footer 1");
  FakeView footer_2("footer 2");
  FakeView header_1("header 1");
  FakeView header_2("header 2");
  ViewSet views;
  const ViewRegistration main_registration =
      AddShown(views, &main, {.area = ViewArea::kMain});
  const ViewRegistration footer_2_registration = AddShown(
      views, &Prefer(footer_2, 20, 3), {.area = ViewArea::kFooter, .order = 1});
  const ViewRegistration footer_1_registration = AddShown(
      views, &Prefer(footer_1, 20, 2), {.area = ViewArea::kFooter, .order = 0});
  const ViewRegistration header_2_registration = AddShown(
      views, &Prefer(header_2, 20, 2), {.area = ViewArea::kHeader, .order = 2});
  const ViewRegistration header_1_registration = AddShown(
      views, &Prefer(header_1, 20, 1), {.area = ViewArea::kHeader, .order = 1});
  EXPECT_THAT(
      LayOutConsole(views, {.columns = 20, .rows = 12}).places,
      ElementsAre(Place(footer_2, 0, 9, 20, 3), Place(footer_1, 0, 7, 20, 2),
                  Place(header_1, 0, 0, 20, 1), Place(header_2, 0, 1, 20, 2),
                  Place(main, 1, 4, 18, 2)));
}

TEST(ConsoleLayoutFloatingTest, Centered) {
  // Any odd cell is on the right and the bottom.
  FakeView floating("floating");
  ViewSet views;
  const ViewRegistration registration =
      AddShown(views, &Prefer(floating, 10, 3), {.area = ViewArea::kFloating});
  EXPECT_THAT(LayOutConsole(views, {.columns = 21, .rows = 10}).places,
              ElementsAre(Place(floating, 5, 3, 10, 3)));
}

TEST(ConsoleLayoutFloatingTest, CenteredWithItsBorder) {
  FakeView floating("floating", ViewBorder::kBold);
  ViewSet views;
  const ViewRegistration registration =
      AddShown(views, &Prefer(floating, 10, 3), {.area = ViewArea::kFloating});
  EXPECT_THAT(LayOutConsole(views, {.columns = 21, .rows = 10}).places,
              ElementsAre(Place(floating, 5, 3, 10, 3, ViewBorder::kBold)));

  // Too big for the console, it is cut to the console less its border.
  Prefer(floating, 50, 50);
  EXPECT_THAT(LayOutConsole(views, {.columns = 21, .rows = 10}).places,
              ElementsAre(Place(floating, 1, 1, 19, 8, ViewBorder::kBold)));
}

TEST(ConsoleLayoutFloatingTest, OnlyFloatingViewsHaveTheirBorders) {
  FakeView main("main", ViewBorder::kNormal);
  FakeView header("header", ViewBorder::kNormal);
  ViewSet views;
  const ViewRegistration main_registration =
      AddShown(views, &main, {.area = ViewArea::kMain});
  const ViewRegistration header_registration =
      AddShown(views, &Prefer(header, 10, 1), {.area = ViewArea::kHeader});
  EXPECT_THAT(LayOutConsole(views, {.columns = 10, .rows = 5}).places,
              ElementsAre(Place(header, 0, 0, 10, 1), Place(main, 1, 2, 8, 2)));
}

}  // namespace
}  // namespace oz3
