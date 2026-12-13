// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/ui/view_set.h"

#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/devices/screen/screen.h"
#include "oz3/ozzy/ui/keys.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_testing.h"

namespace oz3 {
namespace {

using ::testing::ElementsAre;
using ::testing::IsEmpty;

//==============================================================================
// Test views
//==============================================================================

// A view that records the keys it is given, and takes them while `takes_keys`
// is set, and records each time it is told it gained or lost focus. It closes
// itself on kCloseKey. It is added to a set in `area` (see AddTo).
class TestView final : public View {
 public:
  explicit TestView(std::string_view name, ViewArea area = ViewArea::kMain,
                    ViewInput input = ViewInput::kFocused,
                    bool takes_keys = true)
      : View(name, ViewBorder::kNone, input),
        area_(area),
        takes_keys_(takes_keys) {}

  // Adds the view to `views` in its area, with no tab.
  [[nodiscard]] ViewRegistration AddTo(ViewSet& views) {
    return views.Add(this, {.area = area_});
  }

  void SetTakesKeys(bool takes_keys) { takes_keys_ = takes_keys; }
  void Change() { Changed(); }

  // Sets the text the view lays out on its top row, with its cursor after it.
  // The cursor's column counts bytes, so tests give it ASCII.
  void SetText(std::string_view text) {
    text_ = text;
    Changed();
  }

  int GetLayOutCount() const { return lay_out_count_; }
  int GetUpdateCount() const { return update_count_; }
  const std::vector<uint16_t>& GetKeys() const { return keys_; }
  const std::vector<KeyChange>& GetKeyChanges() const { return changes_; }

  // Returns what the view was told of gaining and losing focus since the last
  // call.
  std::vector<bool> TakeFocusChanges() {
    return std::exchange(focus_changes_, {});
  }

  void Update() override { ++update_count_; }
  bool TakesKeys() const override { return takes_keys_; }
  bool HandleKey(uint16_t key) override {
    keys_.push_back(key);
    if (key == kCloseKey) {
      Close();
    }
    return key != kRefusedKey;
  }
  bool HandleKeyChange(const KeyChange& change) override {
    changes_.push_back(change);
    return true;
  }

  // A key the view is given but doesn't take.
  static constexpr uint16_t kRefusedKey = 0xFFFF;

  // A key that closes the view.
  static constexpr uint16_t kCloseKey = 0xFFFE;

 protected:
  void OnFocusChange(bool has_focus) override {
    focus_changes_.push_back(has_focus);
  }

  void LayOutText(TextContent& content) const override {
    ++lay_out_count_;
    WriteText(content, {}, text_);
    if (!text_.empty()) {
      content.cursor_mode = TextCursorMode::kFocus;
      content.cursor = {.column = static_cast<int>(text_.size()), .row = 0};
      content.cursor_style = ScreenCursorStyle::kUnderline;
    }
  }

 private:
  const ViewArea area_;
  std::string text_;
  mutable int lay_out_count_ = 0;
  bool takes_keys_;
  int update_count_ = 0;
  std::vector<uint16_t> keys_;
  std::vector<KeyChange> changes_;
  std::vector<bool> focus_changes_;
};

//==============================================================================
// ViewSet: the views' text
//==============================================================================

TEST(ViewTest, GetTextInASet) {
  ViewSet views;
  TestView view("view");
  ViewRegistration registration = view.AddTo(views);
  view.GetText({.columns = 2, .rows = 1});
  view.SetText("a");
  EXPECT_THAT(GetRows(view.GetText({.columns = 2, .rows = 1})),
              ElementsAre("a "));
  EXPECT_EQ(view.GetLayOutCount(), 2);

  // Showing, focus, and keys aren't changes to the view's text.
  views.SetShown(&view, true);
  views.SetFocus(&view);
  views.HandleKey('x');
  view.GetText({.columns = 2, .rows = 1});
  EXPECT_EQ(view.GetLayOutCount(), 2);
}

//==============================================================================
// ViewSet: views and shown
//==============================================================================

TEST(ViewSetTest, AddedViewsAreHidden) {
  ViewSet views;
  TestView a("a");
  TestView b("b");
  ViewRegistration a_reg = a.AddTo(views);
  ViewRegistration b_reg = b.AddTo(views);
  EXPECT_THAT(views.GetDrawn(), IsEmpty());
  EXPECT_EQ(views.GetFocus(), nullptr);
  EXPECT_EQ(views.GetKeyFocus(), nullptr);
}

TEST(ViewSetTest, DrawnViewsInOrder) {
  // The main view is drawn while shown, and the tool views also while they are
  // shown as a group.
  ViewSet views;
  TestView a("a");
  TestView b("b", ViewArea::kBottom);
  TestView c("c", ViewArea::kBottom);
  ViewRegistration a_reg = a.AddTo(views);
  ViewRegistration b_reg = b.AddTo(views);
  ViewRegistration c_reg = c.AddTo(views);
  EXPECT_FALSE(views.AreToolViewsShown());

  views.SetShown(&c, true);
  views.SetShown(&a, true);
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&a));
  EXPECT_TRUE(views.IsShown(&c));
  EXPECT_FALSE(views.IsDrawn(&c));

  views.SetToolViewsShown(true);
  EXPECT_TRUE(views.AreToolViewsShown());
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&a, &c));
  EXPECT_TRUE(views.IsDrawn(&c));

  views.SetShown(&b, true);
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&a, &b, &c));

  views.SetShown(&a, false);
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&b, &c));
  EXPECT_FALSE(views.IsShown(&a));

  // Each view keeps its own state while the tool views are hidden.
  views.SetToolViewsShown(false);
  EXPECT_THAT(views.GetDrawn(), IsEmpty());
  views.SetShown(&a, true);
  views.SetToolViewsShown(true);
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&a, &b, &c));
}

TEST(ViewSetTest, HidingToolViewsMovesFocusOffThem) {
  ViewSet views;
  TestView a("a");
  TestView b("b", ViewArea::kBottom);
  ViewRegistration a_reg = a.AddTo(views);
  ViewRegistration b_reg = b.AddTo(views);
  views.SetShown(&a, true);
  views.SetShown(&b, true);
  views.SetToolViewsShown(true);
  views.SetFocus(&b);
  views.SetToolViewsShown(false);
  EXPECT_EQ(views.GetFocus(), &a);
}

TEST(ViewSetTest, RegistrationDestroyedRemovesView) {
  ViewSet views;
  TestView a("a");
  TestView b("b");
  ViewRegistration a_reg = a.AddTo(views);
  {
    ViewRegistration b_reg = b.AddTo(views);
    views.SetShown(&a, true);
    views.SetShown(&b, true);
    views.SetFocus(&b);
    EXPECT_THAT(views.GetDrawn(), ElementsAre(&a, &b));
  }
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&a));
  EXPECT_EQ(views.GetFocus(), &a);

  // The view can be added again, hidden, and once reset, added to another set.
  ViewRegistration b_reg = b.AddTo(views);
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&a));
  b_reg.Reset();
  ViewSet other;
  ViewRegistration other_reg = b.AddTo(other);
  other.SetShown(&b, true);
  EXPECT_THAT(other.GetDrawn(), ElementsAre(&b));
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&a));
}

TEST(ViewSetTest, RegistrationMoves) {
  ViewSet views;
  TestView a("a");
  TestView b("b");
  ViewRegistration a_reg = a.AddTo(views);
  ViewRegistration moved = std::move(a_reg);
  views.SetShown(&a, true);

  // The moved from registration holds nothing.
  a_reg.Reset();
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&a));

  // Assigning removes the view the registration held.
  moved = b.AddTo(views);
  views.SetShown(&b, true);
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&b));
  moved = ViewRegistration();
  EXPECT_THAT(views.GetDrawn(), IsEmpty());
}

TEST(ViewSetTest, UpdateCallsEveryView) {
  ViewSet views;
  TestView a("a");
  TestView b("b");
  ViewRegistration a_reg = a.AddTo(views);
  ViewRegistration b_reg = b.AddTo(views);
  views.SetShown(&a, true);
  views.Update();
  views.Update();
  EXPECT_EQ(a.GetUpdateCount(), 2);
  EXPECT_EQ(b.GetUpdateCount(), 2);
}

//==============================================================================
// ViewSet: focus
//==============================================================================

// Moves focus in `views` `count` times, forward or `backward`, and returns the
// name of the focused view after each move.
std::vector<std::string_view> MoveFocus(ViewSet& views, int count,
                                        bool backward) {
  std::vector<std::string_view> names;
  names.reserve(count);
  for (int i = 0; i < count; ++i) {
    views.FocusNext(backward);
    const View* const focus = views.GetFocus();
    names.push_back(focus != nullptr ? focus->GetName() : "");
  }
  return names;
}

TEST(ViewSetTest, FocusNextAmongShownViewsThatTakeKeys) {
  ViewSet views;
  TestView a("a");
  TestView b("b", ViewArea::kHeader, ViewInput::kFocused,
             /*takes_keys=*/false);
  TestView c("c");
  TestView d("d");
  TestView e("e");
  ViewRegistration a_reg = a.AddTo(views);
  ViewRegistration b_reg = b.AddTo(views);
  ViewRegistration c_reg = c.AddTo(views);
  ViewRegistration d_reg = d.AddTo(views);
  ViewRegistration e_reg = e.AddTo(views);
  views.SetShown(&a, true);
  views.SetShown(&b, true);
  views.SetShown(&c, true);
  views.SetShown(&e, true);

  // With no focus, forward starts at the first, and backward at the last.
  views.FocusNext(/*backward=*/false);
  EXPECT_EQ(views.GetFocus(), &a);
  views.SetFocus(nullptr);
  views.FocusNext(/*backward=*/true);
  EXPECT_EQ(views.GetFocus(), &e);

  // Forward skips b (no keys) and d (hidden), and wraps.
  views.SetFocus(&a);
  views.FocusNext(/*backward=*/false);
  EXPECT_EQ(views.GetFocus(), &c);
  views.FocusNext(/*backward=*/false);
  EXPECT_EQ(views.GetFocus(), &e);
  views.FocusNext(/*backward=*/false);
  EXPECT_EQ(views.GetFocus(), &a);

  // Backward the same, wrapping the other way.
  views.FocusNext(/*backward=*/true);
  EXPECT_EQ(views.GetFocus(), &e);
  views.FocusNext(/*backward=*/true);
  EXPECT_EQ(views.GetFocus(), &c);
  views.FocusNext(/*backward=*/true);
  EXPECT_EQ(views.GetFocus(), &a);
}

TEST(ViewSetTest, FocusNextWithNoOtherViewKeepsFocus) {
  ViewSet views;
  TestView a("a");
  TestView b("b", ViewArea::kHeader, ViewInput::kFocused,
             /*takes_keys=*/false);
  ViewRegistration a_reg = a.AddTo(views);
  ViewRegistration b_reg = b.AddTo(views);
  views.SetShown(&a, true);
  views.SetShown(&b, true);
  views.SetFocus(&a);
  views.FocusNext(/*backward=*/false);
  EXPECT_EQ(views.GetFocus(), &a);
  views.FocusNext(/*backward=*/true);
  EXPECT_EQ(views.GetFocus(), &a);

  // With nothing that takes keys, there is still no focus.
  a.SetTakesKeys(false);
  views.SetFocus(nullptr);
  views.FocusNext(/*backward=*/false);
  EXPECT_EQ(views.GetFocus(), nullptr);
}

TEST(ViewSetTest, ModalViewKeepsFocus) {
  ViewSet views;
  TestView a("a");
  TestView b("b");
  TestView modal("modal", ViewArea::kFloating, ViewInput::kModal);
  ViewRegistration a_reg = a.AddTo(views);
  ViewRegistration b_reg = b.AddTo(views);
  ViewRegistration modal_reg = modal.AddTo(views);
  views.SetShown(&a, true);
  views.SetShown(&b, true);
  views.SetFocus(&b);

  // A modal view is drawn whether or not the tool views are, and takes focus,
  // which doesn't move off it.
  views.SetShown(&modal, true);
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&a, &b, &modal));
  EXPECT_EQ(views.GetFocus(), &modal);
  views.FocusNext(/*backward=*/false);
  EXPECT_EQ(views.GetFocus(), &modal);
  views.FocusNext(/*backward=*/true);
  EXPECT_EQ(views.GetFocus(), &modal);

  // Focus set on another view goes to it once the modal view hides.
  views.SetFocus(&a);
  EXPECT_EQ(views.GetFocus(), &modal);
  views.SetShown(&modal, false);
  EXPECT_EQ(views.GetFocus(), &a);

  // Moving focus never lands on a modal view.
  views.FocusNext(/*backward=*/false);
  EXPECT_EQ(views.GetFocus(), &b);
  views.FocusNext(/*backward=*/false);
  EXPECT_EQ(views.GetFocus(), &a);
}

TEST(ViewSetTest, HidingFocusedViewMovesFocus) {
  ViewSet views;
  TestView a("a");
  TestView b("b", ViewArea::kHeader, ViewInput::kFocused,
             /*takes_keys=*/false);
  TestView c("c");
  TestView d("d");
  ViewRegistration a_reg = a.AddTo(views);
  ViewRegistration b_reg = b.AddTo(views);
  ViewRegistration c_reg = c.AddTo(views);
  ViewRegistration d_reg = d.AddTo(views);
  views.SetShown(&a, true);
  views.SetShown(&b, true);
  views.SetShown(&c, true);
  views.SetShown(&d, true);

  // Focus moves forward from the hidden view, past b, which takes no keys.
  views.SetFocus(&a);
  views.SetShown(&a, false);
  EXPECT_EQ(views.GetFocus(), &c);

  // And wraps around.
  views.SetShown(&a, true);
  views.SetFocus(&d);
  views.SetShown(&d, false);
  EXPECT_EQ(views.GetFocus(), &a);

  // Hiding a view without focus leaves focus where it is.
  views.SetShown(&c, false);
  EXPECT_EQ(views.GetFocus(), &a);

  // With no other view to take keys, there is no focus.
  views.SetShown(&a, false);
  EXPECT_EQ(views.GetFocus(), nullptr);
}

TEST(ViewSetTest, FocusedViewThatTakesNoKeysKeepsFocus) {
  ViewSet views;
  TestView a("a");
  ViewRegistration a_reg = a.AddTo(views);
  views.SetShown(&a, true);
  a.SetTakesKeys(false);
  views.SetFocus(&a);
  EXPECT_EQ(views.GetFocus(), &a);
  EXPECT_EQ(views.GetKeyFocus(), nullptr);
  EXPECT_FALSE(views.HandleKey('x'));
  EXPECT_FALSE(views.HandleKeyChange({.key = 'x', .held = true}));
  EXPECT_THAT(a.GetKeys(), IsEmpty());
  EXPECT_THAT(a.GetKeyChanges(), IsEmpty());

  // Once it takes keys, it is given them.
  a.SetTakesKeys(true);
  EXPECT_EQ(views.GetKeyFocus(), &a);
  EXPECT_TRUE(views.HandleKey('x'));
  EXPECT_THAT(a.GetKeys(), ElementsAre('x'));
}

TEST(ViewSetTest, AcceptsFocusInATabbedAreaOrWhileItTakesKeys) {
  ViewSet views;
  TestView main("main", ViewArea::kMain, ViewInput::kFocused,
                /*takes_keys=*/false);
  TestView log("log", ViewArea::kBottom, ViewInput::kFocused,
               /*takes_keys=*/false);
  ViewRegistration main_reg = main.AddTo(views);
  ViewRegistration log_reg = log.AddTo(views);

  // Whether or not either is shown or has focus.
  EXPECT_FALSE(views.AcceptsFocus(&main));
  EXPECT_TRUE(views.AcceptsFocus(&log));
  main.SetTakesKeys(true);
  EXPECT_TRUE(views.AcceptsFocus(&main));
}

TEST(ViewSetTest, ViewInATabbedAreaHasFocusWhetherOrNotItTakesKeys) {
  ViewSet views;
  TestView main("main");
  TestView header("header", ViewArea::kHeader, ViewInput::kFocused,
                  /*takes_keys=*/false);
  TestView left("left", ViewArea::kLeft, ViewInput::kFocused,
                /*takes_keys=*/false);
  TestView right("right", ViewArea::kRight, ViewInput::kFocused,
                 /*takes_keys=*/false);
  TestView log("log", ViewArea::kBottom, ViewInput::kFocused,
               /*takes_keys=*/false);
  TestView memory("memory", ViewArea::kBottom, ViewInput::kFocused,
                  /*takes_keys=*/false);
  TestView footer("footer", ViewArea::kFooter, ViewInput::kFocused,
                  /*takes_keys=*/false);
  ViewRegistration main_reg = main.AddTo(views);
  ViewRegistration header_reg = header.AddTo(views);
  ViewRegistration left_reg = left.AddTo(views);
  ViewRegistration right_reg = right.AddTo(views);
  ViewRegistration log_reg =
      views.Add(&log, {.area = ViewArea::kBottom, .tab = "Log"});
  ViewRegistration memory_reg = views.Add(
      &memory, {.area = ViewArea::kBottom, .tab = "Memory", .order = 1});
  ViewRegistration footer_reg = footer.AddTo(views);
  for (View* view : {&main, &header, &left, &right, &log, &memory, &footer}) {
    views.SetShown(view, true);
  }
  views.SetToolViewsShown(true);

  // FocusNext visits every view of the left, right, and bottom, in every tab,
  // both ways, and passes over the header and footer, which take no keys.
  views.SetFocus(&main);
  views.FocusNext(/*backward=*/false);
  EXPECT_EQ(views.GetFocus(), &left);
  views.FocusNext(/*backward=*/false);
  EXPECT_EQ(views.GetFocus(), &right);
  views.FocusNext(/*backward=*/false);
  EXPECT_EQ(views.GetFocus(), &log);
  views.FocusNext(/*backward=*/false);
  EXPECT_EQ(views.GetFocus(), &memory);
  views.FocusNext(/*backward=*/false);
  EXPECT_EQ(views.GetFocus(), &main);
  views.FocusNext(/*backward=*/true);
  EXPECT_EQ(views.GetFocus(), &memory);
  views.FocusNext(/*backward=*/true);
  EXPECT_EQ(views.GetFocus(), &log);
  views.FocusNext(/*backward=*/true);
  EXPECT_EQ(views.GetFocus(), &right);

  // A focused view in a tabbed area is the key focus, and is given keys.
  views.SetFocus(&left);
  EXPECT_EQ(views.GetKeyFocus(), &left);
  EXPECT_TRUE(views.HandleKey('x'));
  EXPECT_TRUE(views.HandleKeyChange({.key = 'x', .held = true}));
  EXPECT_THAT(left.GetKeys(), ElementsAre('x'));
  EXPECT_THAT(left.GetKeyChanges(),
              ElementsAre(KeyChange{.key = 'x', .held = true}));

  // A main view that takes no keys is passed over.
  main.SetTakesKeys(false);
  views.SetFocus(&left);
  views.FocusNext(/*backward=*/true);
  EXPECT_EQ(views.GetFocus(), &memory);

  // Selecting another tab keeps focus in the area, and so does hiding the
  // focused view, the focus going to the first drawn view of its area.
  views.SelectTab(ViewArea::kBottom, "Log");
  EXPECT_EQ(views.GetFocus(), &log);
  views.SelectTab(ViewArea::kBottom, "Memory");
  EXPECT_EQ(views.GetFocus(), &memory);
  EXPECT_EQ(views.GetKeyFocus(), &memory);
  views.SelectTab(ViewArea::kBottom, "Log");
  EXPECT_EQ(views.GetFocus(), &log);
  views.SetShown(&log, false);
  EXPECT_EQ(views.GetFocus(), &memory);
}

TEST(ViewSetTest, FocusNextVisitsEveryTabOfAnArea) {
  // The left has tabs A, with two views, and B, after the main view.
  ViewSet views;
  TestView main("main");
  TestView a_1("a 1");
  TestView a_2("a 2");
  TestView b("b");
  ViewRegistration main_reg = main.AddTo(views);
  ViewRegistration b_reg =
      views.Add(&b, {.area = ViewArea::kLeft, .tab = "B", .order = 1});
  ViewRegistration a_2_reg =
      views.Add(&a_2, {.area = ViewArea::kLeft, .tab = "A", .order = 1});
  ViewRegistration a_1_reg =
      views.Add(&a_1, {.area = ViewArea::kLeft, .tab = "A", .order = 0});
  for (View* view : {&main, &a_1, &a_2, &b}) {
    views.SetShown(view, true);
  }
  views.SetToolViewsShown(true);
  views.SetFocus(&main);

  // Tabs in order, and each tab's views in theirs, both ways.
  EXPECT_THAT(MoveFocus(views, 4, /*backward=*/false),
              ElementsAre("a 1", "a 2", "b", "main"));
  EXPECT_THAT(MoveFocus(views, 4, /*backward=*/true),
              ElementsAre("b", "a 2", "a 1", "main"));
}

TEST(ViewSetTest, FocusNextVisitsTabsInTwoAreas) {
  // The areas are in the order of their first views: the bottom, whose first
  // view was added before the left's, and then the left.
  ViewSet views;
  TestView main("main");
  TestView log("log");
  TestView left_a("left a");
  TestView left_b("left b");
  TestView memory("memory");
  ViewRegistration main_reg = main.AddTo(views);
  ViewRegistration log_reg =
      views.Add(&log, {.area = ViewArea::kBottom, .tab = "Log"});
  ViewRegistration left_a_reg =
      views.Add(&left_a, {.area = ViewArea::kLeft, .tab = "A"});
  ViewRegistration left_b_reg =
      views.Add(&left_b, {.area = ViewArea::kLeft, .tab = "B"});
  ViewRegistration memory_reg =
      views.Add(&memory, {.area = ViewArea::kBottom, .tab = "Memory"});
  for (View* view : {&main, &log, &left_a, &left_b, &memory}) {
    views.SetShown(view, true);
  }
  views.SetToolViewsShown(true);
  views.SetFocus(&main);
  EXPECT_THAT(MoveFocus(views, 5, /*backward=*/false),
              ElementsAre("log", "memory", "left a", "left b", "main"));
  EXPECT_THAT(MoveFocus(views, 5, /*backward=*/true),
              ElementsAre("left b", "left a", "memory", "log", "main"));
}

TEST(ViewSetTest, FocusNextSelectsTheTabOfTheViewItFocuses) {
  ViewSet views;
  TestView main("main");
  TestView log("log");
  TestView memory("memory");
  ViewRegistration main_reg = main.AddTo(views);
  ViewRegistration log_reg =
      views.Add(&log, {.area = ViewArea::kBottom, .tab = "Log"});
  ViewRegistration memory_reg =
      views.Add(&memory, {.area = ViewArea::kBottom, .tab = "Memory"});
  for (View* view : {&main, &log, &memory}) {
    views.SetShown(view, true);
  }
  views.SetToolViewsShown(true);
  views.SetFocus(&log);
  ASSERT_FALSE(views.IsDrawn(&memory));
  log.TakeFocusChanges();

  // The memory's tab is selected, so it is drawn, and the log isn't. The log
  // loses focus to the memory alone.
  int64_t stamp = views.GetStamp();
  views.FocusNext(/*backward=*/false);
  EXPECT_EQ(views.GetFocus(), &memory);
  EXPECT_GT(views.GetStamp(), stamp);
  EXPECT_EQ(views.GetSelectedTab(ViewArea::kBottom), "Memory");
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&main, &memory));
  EXPECT_EQ(views.GetKeyFocus(), &memory);
  EXPECT_THAT(log.TakeFocusChanges(), ElementsAre(false));
  EXPECT_THAT(memory.TakeFocusChanges(), ElementsAre(true));

  // The tab stays selected as focus moves on.
  views.FocusNext(/*backward=*/false);
  EXPECT_EQ(views.GetFocus(), &main);
  EXPECT_EQ(views.GetSelectedTab(ViewArea::kBottom), "Memory");
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&main, &memory));
}

TEST(ViewSetTest, FocusOrderIsTheSameWhicheverTabsAreSelected) {
  ViewSet views;
  TestView main("main");
  TestView left_a("left a");
  TestView left_b("left b");
  TestView log("log");
  TestView memory("memory");
  ViewRegistration main_reg = main.AddTo(views);
  ViewRegistration left_a_reg =
      views.Add(&left_a, {.area = ViewArea::kLeft, .tab = "A"});
  ViewRegistration left_b_reg =
      views.Add(&left_b, {.area = ViewArea::kLeft, .tab = "B"});
  ViewRegistration log_reg =
      views.Add(&log, {.area = ViewArea::kBottom, .tab = "Log"});
  ViewRegistration memory_reg =
      views.Add(&memory, {.area = ViewArea::kBottom, .tab = "Memory"});
  for (View* view : {&main, &left_a, &left_b, &log, &memory}) {
    views.SetShown(view, true);
  }
  views.SetToolViewsShown(true);
  for (std::string_view left_tab : {"A", "B"}) {
    for (std::string_view bottom_tab : {"Log", "Memory"}) {
      views.SelectTab(ViewArea::kLeft, left_tab);
      views.SelectTab(ViewArea::kBottom, bottom_tab);
      views.SetFocus(&main);
      EXPECT_THAT(MoveFocus(views, 5, /*backward=*/false),
                  ElementsAre("left a", "left b", "log", "memory", "main"))
          << left_tab << ", " << bottom_tab;
      views.SelectTab(ViewArea::kLeft, left_tab);
      views.SelectTab(ViewArea::kBottom, bottom_tab);
      EXPECT_THAT(MoveFocus(views, 5, /*backward=*/true),
                  ElementsAre("memory", "log", "left b", "left a", "main"))
          << left_tab << ", " << bottom_tab;
    }
  }
}

TEST(ViewSetTest, FocusNextPassesOverViewsThatWouldNotBeDrawn) {
  ViewSet views;
  TestView main("main");
  TestView hidden("hidden");
  TestView disabled("disabled");
  TestView log("log");
  TestView right("right");
  ViewRegistration main_reg = main.AddTo(views);
  ViewRegistration hidden_reg =
      views.Add(&hidden, {.area = ViewArea::kBottom, .tab = "Hidden"});
  ViewRegistration disabled_reg =
      views.Add(&disabled, {.area = ViewArea::kBottom, .tab = "Disabled"});
  ViewRegistration log_reg =
      views.Add(&log, {.area = ViewArea::kBottom, .tab = "Log"});
  ViewRegistration right_reg =
      views.Add(&right, {.area = ViewArea::kRight, .tab = "Right"});
  for (View* view : {&main, &disabled, &log, &right}) {
    views.SetShown(view, true);
  }
  views.SetEnabled(&disabled, false);
  views.SetToolViewsShown(true);
  views.SetFocus(&main);

  // A hidden view and a disabled view are passed over, whatever their tabs.
  EXPECT_THAT(MoveFocus(views, 3, /*backward=*/false),
              ElementsAre("log", "right", "main"));

  // So is a view in a hidden area.
  views.SetAreaShown(ViewArea::kRight, false);
  EXPECT_THAT(MoveFocus(views, 2, /*backward=*/false),
              ElementsAre("log", "main"));

  // And with the tool views hidden, so is every view but the main view.
  views.SetToolViewsShown(false);
  EXPECT_THAT(MoveFocus(views, 1, /*backward=*/false), ElementsAre("main"));
}

TEST(ViewSetTest, FocusNextVisitsTheMainViewWhileItTakesKeys) {
  ViewSet views;
  TestView main("main");
  TestView log("log");
  TestView memory("memory");
  ViewRegistration main_reg = main.AddTo(views);
  ViewRegistration log_reg =
      views.Add(&log, {.area = ViewArea::kBottom, .tab = "Log"});
  ViewRegistration memory_reg =
      views.Add(&memory, {.area = ViewArea::kBottom, .tab = "Memory"});
  for (View* view : {&main, &log, &memory}) {
    views.SetShown(view, true);
  }
  views.SetToolViewsShown(true);
  views.SetFocus(&log);
  EXPECT_THAT(MoveFocus(views, 3, /*backward=*/false),
              ElementsAre("memory", "main", "log"));

  // Taking no keys, the main view is passed over, and visited again once it
  // takes them.
  main.SetTakesKeys(false);
  EXPECT_THAT(MoveFocus(views, 2, /*backward=*/false),
              ElementsAre("memory", "log"));
  main.SetTakesKeys(true);
  EXPECT_THAT(MoveFocus(views, 2, /*backward=*/true),
              ElementsAre("main", "memory"));
}

TEST(ViewSetTest, ModalViewKeepsFocusFromViewsInOtherTabs) {
  ViewSet views;
  TestView log("log");
  TestView memory("memory");
  TestView modal("modal", ViewArea::kFloating, ViewInput::kModal);
  ViewRegistration log_reg =
      views.Add(&log, {.area = ViewArea::kBottom, .tab = "Log"});
  ViewRegistration memory_reg =
      views.Add(&memory, {.area = ViewArea::kBottom, .tab = "Memory"});
  ViewRegistration modal_reg = modal.AddTo(views);
  views.SetShown(&log, true);
  views.SetShown(&memory, true);
  views.SetToolViewsShown(true);
  views.SetFocus(&log);
  views.SetShown(&modal, true);
  ASSERT_EQ(views.GetFocus(), &modal);

  // Focus stays on the modal view, and no tab is selected.
  views.FocusNext(/*backward=*/false);
  EXPECT_EQ(views.GetFocus(), &modal);
  views.FocusNext(/*backward=*/true);
  EXPECT_EQ(views.GetFocus(), &modal);
  EXPECT_EQ(views.GetSelectedTab(ViewArea::kBottom), "Log");

  // Once it hides, focus is back on the log, and moves on to the memory.
  views.SetShown(&modal, false);
  EXPECT_EQ(views.GetFocus(), &log);
  views.FocusNext(/*backward=*/false);
  EXPECT_EQ(views.GetFocus(), &memory);
}

//==============================================================================
// ViewSet: input
//==============================================================================

TEST(ViewSetTest, KeysGoToFocusedView) {
  ViewSet views;
  TestView a("a");
  TestView b("b");
  ViewRegistration a_reg = a.AddTo(views);
  ViewRegistration b_reg = b.AddTo(views);
  views.SetShown(&a, true);
  views.SetShown(&b, true);
  views.SetFocus(&b);
  EXPECT_EQ(views.GetKeyFocus(), &b);

  EXPECT_TRUE(views.HandleKey('x'));
  EXPECT_TRUE(views.HandleKeyChange({.key = 'x', .held = true}));
  EXPECT_FALSE(views.HandleKey(TestView::kRefusedKey));
  EXPECT_THAT(a.GetKeys(), IsEmpty());
  EXPECT_THAT(b.GetKeys(), ElementsAre('x', TestView::kRefusedKey));
  EXPECT_THAT(b.GetKeyChanges(),
              ElementsAre(KeyChange{.key = 'x', .held = true}));
}

TEST(ViewSetTest, NoViewTakesKeys) {
  ViewSet views;
  EXPECT_FALSE(views.HandleKey('x'));
  EXPECT_FALSE(views.HandleKeyChange({.key = 'x', .held = true}));

  TestView a("a");
  ViewRegistration a_reg = a.AddTo(views);
  views.SetShown(&a, true);
  EXPECT_FALSE(views.HandleKey('x'));
  EXPECT_FALSE(views.HandleKeyChange({.key = 'x', .held = true}));
  EXPECT_THAT(a.GetKeys(), IsEmpty());
}

TEST(ViewSetTest, ModalViewsAreAStack) {
  ViewSet views;
  TestView a("a");
  TestView modal_1("modal_1", ViewArea::kFloating, ViewInput::kModal);
  TestView modal_2("modal_2", ViewArea::kFloating, ViewInput::kModal);
  TestView floating("floating", ViewArea::kFloating);
  ViewRegistration a_reg = a.AddTo(views);
  ViewRegistration modal_1_reg = modal_1.AddTo(views);
  ViewRegistration modal_2_reg = modal_2.AddTo(views);
  ViewRegistration floating_reg = floating.AddTo(views);
  views.SetShown(&a, true);
  views.SetShown(&floating, true);
  views.SetToolViewsShown(true);
  views.SetFocus(&a);

  // A floating view that isn't modal takes no focus.
  EXPECT_TRUE(views.HandleKey('1'));
  EXPECT_THAT(a.GetKeys(), ElementsAre('1'));
  EXPECT_EQ(views.GetKeyFocus(), &a);

  // The last modal view shown has focus, and takes every key, even one it
  // refuses.
  views.SetShown(&modal_1, true);
  views.SetShown(&modal_2, true);
  EXPECT_EQ(views.GetFocus(), &modal_2);
  EXPECT_EQ(views.GetKeyFocus(), &modal_2);
  EXPECT_TRUE(views.HandleKey('2'));
  EXPECT_FALSE(views.HandleKey(TestView::kRefusedKey));
  EXPECT_TRUE(views.HandleKeyChange({.key = '2', .held = true}));
  EXPECT_THAT(modal_2.GetKeys(), ElementsAre('2', TestView::kRefusedKey));
  EXPECT_THAT(modal_2.GetKeyChanges(),
              ElementsAre(KeyChange{.key = '2', .held = true}));
  EXPECT_THAT(modal_1.GetKeys(), IsEmpty());
  EXPECT_THAT(a.GetKeys(), ElementsAre('1'));
  EXPECT_THAT(a.GetKeyChanges(), IsEmpty());

  // Hiding the top one gives focus to the one below it, and hiding that gives
  // it back to the view that had it.
  views.SetShown(&modal_2, false);
  EXPECT_EQ(views.GetFocus(), &modal_1);
  EXPECT_TRUE(views.HandleKey('3'));
  EXPECT_THAT(modal_1.GetKeys(), ElementsAre('3'));
  views.SetShown(&modal_1, false);
  EXPECT_EQ(views.GetFocus(), &a);
  EXPECT_TRUE(views.HandleKey('4'));
  EXPECT_THAT(a.GetKeys(), ElementsAre('1', '4'));

  // Hidden out of order, the top one keeps focus, and gives it back to the
  // view that had it before both.
  views.SetShown(&modal_1, true);
  views.SetShown(&modal_2, true);
  views.SetShown(&modal_1, false);
  EXPECT_EQ(views.GetFocus(), &modal_2);
  views.SetShown(&modal_2, false);
  EXPECT_EQ(views.GetFocus(), &a);

  // Focus given back to a view hidden since moves on, as hiding it would.
  views.SetShown(&modal_1, true);
  views.SetShown(&a, false);
  views.SetShown(&modal_1, false);
  EXPECT_EQ(views.GetFocus(), &floating);
}

//==============================================================================
// ViewSet: areas and tabs
//==============================================================================

TEST(ViewSetTest, PlacedAndPlacedAgain) {
  // An area's views are in order, those of the same order as added.
  ViewSet views;
  TestView a("a");
  TestView b("b");
  TestView c("c");
  ViewRegistration a_reg =
      views.Add(&a, {.area = ViewArea::kHeader, .order = 2});
  ViewRegistration b_reg =
      views.Add(&b, {.area = ViewArea::kHeader, .order = 1});
  ViewRegistration c_reg =
      views.Add(&c, {.area = ViewArea::kHeader, .order = 2});
  views.SetShown(&a, true);
  views.SetShown(&b, true);
  views.SetShown(&c, true);
  views.SetToolViewsShown(true);
  EXPECT_THAT(views.GetDrawnIn(ViewArea::kHeader), ElementsAre(&b, &a, &c));
  EXPECT_THAT(views.GetDrawnIn(ViewArea::kFooter), IsEmpty());

  // Placed again, in another area and order, which changes the stamp.
  int64_t stamp = views.GetStamp();
  views.SetPlacement(&b, {.area = ViewArea::kFooter});
  EXPECT_GT(views.GetStamp(), stamp);
  EXPECT_THAT(views.GetDrawnIn(ViewArea::kHeader), ElementsAre(&a, &c));
  EXPECT_THAT(views.GetDrawnIn(ViewArea::kFooter), ElementsAre(&b));
  views.SetPlacement(&c, {.area = ViewArea::kHeader, .order = 1});
  EXPECT_THAT(views.GetDrawnIn(ViewArea::kHeader), ElementsAre(&c, &a));

  // Drawing order is still the order added.
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&a, &b, &c));

  // The same placement is no change.
  stamp = views.GetStamp();
  views.SetPlacement(&c, {.area = ViewArea::kHeader, .order = 1});
  EXPECT_EQ(views.GetStamp(), stamp);
}

TEST(ViewSetTest, PlacedOutOfTheMainAreaIsAToolView) {
  ViewSet views;
  TestView a("a");
  ViewRegistration a_reg = a.AddTo(views);
  views.SetShown(&a, true);
  EXPECT_TRUE(views.IsDrawn(&a));
  views.SetPlacement(&a, {.area = ViewArea::kRight, .tab = "A"});
  EXPECT_FALSE(views.IsDrawn(&a));
  views.SetToolViewsShown(true);
  EXPECT_TRUE(views.IsDrawn(&a));
}

TEST(ViewSetTest, TabsInOrderAndSelectedByName) {
  // A tab is in the order of its lowest view, and its views are drawn while it
  // is selected. The first tab is selected at first.
  ViewSet views;
  TestView log("log");
  TestView memory("memory");
  TestView watch("watch");
  TestView code("code");
  ViewRegistration log_reg =
      views.Add(&log, {.area = ViewArea::kBottom, .tab = "Log", .order = 1});
  ViewRegistration memory_reg = views.Add(
      &memory, {.area = ViewArea::kBottom, .tab = "Memory", .order = 2});
  ViewRegistration watch_reg = views.Add(
      &watch, {.area = ViewArea::kBottom, .tab = "Memory", .order = 0});
  ViewRegistration code_reg =
      views.Add(&code, {.area = ViewArea::kRight, .tab = "Side"});
  for (View* view : {&log, &memory, &watch, &code}) {
    views.SetShown(view, true);
  }
  views.SetToolViewsShown(true);
  EXPECT_THAT(views.GetTabs(ViewArea::kBottom), ElementsAre("Memory", "Log"));
  EXPECT_THAT(views.GetTabs(ViewArea::kRight), ElementsAre("Side"));
  EXPECT_THAT(views.GetTabs(ViewArea::kLeft), IsEmpty());
  EXPECT_EQ(views.GetSelectedTab(ViewArea::kBottom), "Memory");
  EXPECT_EQ(views.GetSelectedTab(ViewArea::kLeft), "");
  EXPECT_THAT(views.GetDrawnIn(ViewArea::kBottom),
              ElementsAre(&watch, &memory));
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&memory, &watch, &code));

  // Selecting a tab is a change, and selecting it again isn't.
  int64_t stamp = views.GetStamp();
  views.SelectTab(ViewArea::kBottom, "Log");
  EXPECT_GT(views.GetStamp(), stamp);
  EXPECT_EQ(views.GetSelectedTab(ViewArea::kBottom), "Log");
  EXPECT_THAT(views.GetDrawnIn(ViewArea::kBottom), ElementsAre(&log));
  stamp = views.GetStamp();
  views.SelectTab(ViewArea::kBottom, "Log");
  EXPECT_EQ(views.GetStamp(), stamp);

  // A tab whose views are all hidden isn't one, so the first tab is drawn,
  // until the selected tab has a shown view again.
  views.SetShown(&log, false);
  EXPECT_THAT(views.GetTabs(ViewArea::kBottom), ElementsAre("Memory"));
  EXPECT_EQ(views.GetSelectedTab(ViewArea::kBottom), "Memory");
  EXPECT_THAT(views.GetDrawnIn(ViewArea::kBottom),
              ElementsAre(&watch, &memory));
  views.SetShown(&log, true);
  EXPECT_THAT(views.GetDrawnIn(ViewArea::kBottom), ElementsAre(&log));

  // A tab that has no view yet is selected once it has one.
  views.SelectTab(ViewArea::kBottom, "Later");
  EXPECT_EQ(views.GetSelectedTab(ViewArea::kBottom), "Memory");
  views.SetPlacement(&log,
                     {.area = ViewArea::kBottom, .tab = "Later", .order = 1});
  EXPECT_EQ(views.GetSelectedTab(ViewArea::kBottom), "Later");
  EXPECT_THAT(views.GetDrawnIn(ViewArea::kBottom), ElementsAre(&log));
}

TEST(ViewSetTest, TabsOfTheSameOrderAsTheirLowestViewsWereAdded) {
  // A's first view is added first, but B's view of the lowest order is added
  // before A's.
  ViewSet views;
  TestView a_1("a 1");
  TestView b("b");
  TestView a_2("a 2");
  ViewRegistration a_1_reg =
      views.Add(&a_1, {.area = ViewArea::kLeft, .tab = "A", .order = 1});
  ViewRegistration b_reg =
      views.Add(&b, {.area = ViewArea::kLeft, .tab = "B", .order = 0});
  ViewRegistration a_2_reg =
      views.Add(&a_2, {.area = ViewArea::kLeft, .tab = "A", .order = 0});
  for (View* view : {&a_1, &b, &a_2}) {
    views.SetShown(view, true);
  }
  EXPECT_THAT(views.GetTabs(ViewArea::kLeft), ElementsAre("B", "A"));
  EXPECT_EQ(views.GetSelectedTab(ViewArea::kLeft), "B");
}

TEST(ViewSetTest, AreasShownAndHiddenThroughThePanel) {
  // Each tabbed area is shown at first, and keeps its state while the tool
  // views are hidden.
  ViewSet views;
  TestView main("main");
  TestView left("left");
  TestView right("right");
  TestView bottom("bottom");
  ViewRegistration main_reg = main.AddTo(views);
  ViewRegistration left_reg =
      views.Add(&left, {.area = ViewArea::kLeft, .tab = "Left"});
  ViewRegistration right_reg =
      views.Add(&right, {.area = ViewArea::kRight, .tab = "Right"});
  ViewRegistration bottom_reg = views.Add(&bottom, {.area = ViewArea::kBottom});
  for (View* view : {&main, &left, &right, &bottom}) {
    views.SetShown(view, true);
  }
  views.SetToolViewsShown(true);
  for (const ViewArea area :
       {ViewArea::kLeft, ViewArea::kRight, ViewArea::kBottom}) {
    EXPECT_TRUE(views.IsAreaShown(area));
  }
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&main, &left, &right, &bottom));

  int64_t stamp = views.GetStamp();
  views.SetAreaShown(ViewArea::kLeft, false);
  EXPECT_GT(views.GetStamp(), stamp);
  views.SetAreaShown(ViewArea::kBottom, false);
  EXPECT_FALSE(views.IsAreaShown(ViewArea::kLeft));
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&main, &right));
  EXPECT_TRUE(views.IsShown(&left));
  stamp = views.GetStamp();
  views.SetAreaShown(ViewArea::kLeft, false);
  EXPECT_EQ(views.GetStamp(), stamp);

  views.SetToolViewsShown(false);
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&main));
  views.SetAreaShown(ViewArea::kBottom, true);
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&main));
  views.SetToolViewsShown(true);
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&main, &right, &bottom));
}

TEST(ViewSetTest, RevealShowsTheViewItsAreaAndItsTab) {
  ViewSet views;
  TestView log("log");
  TestView memory("memory");
  TestView status("status");
  ViewRegistration log_reg =
      views.Add(&log, {.area = ViewArea::kBottom, .tab = "Log"});
  ViewRegistration memory_reg =
      views.Add(&memory, {.area = ViewArea::kBottom, .tab = "Memory"});
  ViewRegistration status_reg = views.Add(&status, {.area = ViewArea::kHeader});
  views.SetToolViewsShown(true);
  views.SetShown(&memory, true);
  views.SetAreaShown(ViewArea::kBottom, false);
  views.Reveal(&log);
  EXPECT_TRUE(views.IsAreaShown(ViewArea::kBottom));
  EXPECT_EQ(views.GetSelectedTab(ViewArea::kBottom), "Log");
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&log));
  views.Reveal(&status);
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&log, &status));
}

TEST(ViewSetTest, ViewRevealsItselfInItsSet) {
  TestView log("log");
  log.Reveal();  // In no set, it does nothing.
  ViewSet views;
  ViewRegistration log_reg =
      views.Add(&log, {.area = ViewArea::kBottom, .tab = "Log"});
  views.SetToolViewsShown(true);
  views.SetAreaShown(ViewArea::kBottom, false);
  log.Reveal();
  EXPECT_TRUE(views.IsAreaShown(ViewArea::kBottom));
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&log));
}

TEST(ViewSetTest, DisabledViewIsntDrawnAndKeepsItsShownState) {
  ViewSet views;
  TestView main("main");
  TestView log("log", ViewArea::kBottom);
  TestView side("side");
  ViewRegistration main_reg = main.AddTo(views);
  ViewRegistration log_reg =
      views.Add(&log, {.area = ViewArea::kBottom, .tab = "Log"});
  ViewRegistration side_reg =
      views.Add(&side, {.area = ViewArea::kRight, .tab = "Side"});
  views.SetToolViewsShown(true);
  views.SetShown(&main, true);
  views.SetShown(&log, true);
  views.SetShown(&side, true);
  views.SetFocus(&side);
  EXPECT_TRUE(views.IsEnabled(&side));

  // Disabled, it isn't drawn, its tab is gone, and focus moves off it.
  int64_t stamp = views.GetStamp();
  views.SetEnabled(&side, false);
  EXPECT_GT(views.GetStamp(), stamp);
  EXPECT_FALSE(views.IsEnabled(&side));
  EXPECT_TRUE(views.IsShown(&side));
  EXPECT_FALSE(views.IsDrawn(&side));
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&main, &log));
  EXPECT_THAT(views.GetTabs(ViewArea::kRight), IsEmpty());
  EXPECT_EQ(views.GetSelectedTab(ViewArea::kRight), "");
  EXPECT_NE(views.GetFocus(), &side);
  views.FocusNext(/*backward=*/false);
  EXPECT_NE(views.GetFocus(), &side);
  views.FocusNext(/*backward=*/false);
  EXPECT_NE(views.GetFocus(), &side);
  stamp = views.GetStamp();
  views.SetEnabled(&side, false);
  EXPECT_EQ(views.GetStamp(), stamp);

  // Hidden while disabled, it stays hidden when enabled.
  views.SetShown(&side, false);
  views.SetEnabled(&side, true);
  EXPECT_FALSE(views.IsDrawn(&side));

  // Shown while disabled, it is drawn once enabled, taking no focus.
  views.SetEnabled(&side, false);
  views.SetShown(&side, true);
  View* const focus = views.GetFocus();
  views.SetEnabled(&side, true);
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&main, &log, &side));
  EXPECT_THAT(views.GetTabs(ViewArea::kRight), ElementsAre("Side"));
  EXPECT_EQ(views.GetFocus(), focus);
}

TEST(ViewSetTest, RevealingADisabledViewOnlyShowsIt) {
  ViewSet views;
  TestView log("log");
  TestView side("side");
  ViewRegistration log_reg =
      views.Add(&log, {.area = ViewArea::kRight, .tab = "Log"});
  ViewRegistration side_reg =
      views.Add(&side, {.area = ViewArea::kRight, .tab = "Side"});
  views.SetToolViewsShown(true);
  views.SetShown(&log, true);
  views.SetEnabled(&side, false);
  views.SetAreaShown(ViewArea::kRight, false);

  // Its area stays hidden, and its tab unselected.
  views.Reveal(&side);
  EXPECT_TRUE(views.IsShown(&side));
  EXPECT_FALSE(views.IsAreaShown(ViewArea::kRight));
  views.SetAreaShown(ViewArea::kRight, true);
  EXPECT_EQ(views.GetSelectedTab(ViewArea::kRight), "Log");
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&log));
}

TEST(ViewSetTest, TryEnableRunsADisabledViewsEnabler) {
  ViewSet views;
  TestView log("log");
  TestView side("side");
  ViewRegistration log_reg = views.Add(&log, {.area = ViewArea::kRight});
  int enables = 0;
  ViewRegistration side_reg = views.Add(&side, {.area = ViewArea::kRight}, {},
                                        [&views, &side, &enables] {
                                          ++enables;
                                          views.SetEnabled(&side, true);
                                        });
  views.SetToolViewsShown(true);
  views.SetShown(&side, true);
  views.SetShown(&log, true);
  views.SetEnabled(&side, false);
  views.SetEnabled(&log, false);

  // Without an enabler, it stays disabled.
  EXPECT_FALSE(views.TryEnable(&log));

  EXPECT_TRUE(views.TryEnable(&side));
  EXPECT_EQ(enables, 1);
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&side));

  // An enabled view's enabler doesn't run.
  EXPECT_TRUE(views.TryEnable(&side));
  EXPECT_EQ(enables, 1);
}

TEST(ViewSetTest, ViewsFoundByTheirKeys) {
  ViewSet views;
  TestView log("log");
  TestView side("side");
  TestView none("none");
  ViewRegistration log_reg =
      views.Add(&log, {.area = ViewArea::kBottom},
                {.focus_key = CtrlKey('L'), .show_key = kKeyF2});
  ViewRegistration side_reg =
      views.Add(&side, {.area = ViewArea::kRight}, {.focus_key = CtrlKey('S')});
  ViewRegistration none_reg = views.Add(&none, {.area = ViewArea::kLeft});
  EXPECT_EQ(views.FindByFocusKey(CtrlKey('L')), &log);
  EXPECT_EQ(views.FindByShowKey(kKeyF2), &log);
  EXPECT_EQ(views.FindByFocusKey(CtrlKey('S')), &side);
  EXPECT_EQ(views.FindByShowKey(CtrlKey('S')), nullptr);
  EXPECT_EQ(views.FindByFocusKey(kKeyF2), nullptr);
  EXPECT_EQ(views.FindByFocusKey(0), nullptr);
  EXPECT_EQ(views.FindByShowKey(0), nullptr);
  EXPECT_EQ(views.GetKeys(&side).focus_key, CtrlKey('S'));
  EXPECT_EQ(views.GetKeys(&none).focus_key, 0);

  // A removed view's keys are free again.
  log_reg.Reset();
  EXPECT_EQ(views.FindByFocusKey(CtrlKey('L')), nullptr);
  ViewRegistration again =
      views.Add(&log, {.area = ViewArea::kBottom}, {.focus_key = CtrlKey('L')});
  EXPECT_EQ(views.FindByFocusKey(CtrlKey('L')), &log);
}

TEST(ViewSetDeathTest, ViewsKeysAreTheirOwn) {
  EXPECT_DEATH_IF_SUPPORTED(
      {
        ViewSet views;
        TestView log("log");
        TestView side("side");
        ViewRegistration log_reg = views.Add(&log, {.area = ViewArea::kBottom},
                                             {.show_key = CtrlKey('L')});
        ViewRegistration side_reg = views.Add(&side, {.area = ViewArea::kRight},
                                              {.focus_key = CtrlKey('L')});
      },
      "Key Ctrl\\+L of view \"side\" is view \"log\"'s");
  EXPECT_DEATH_IF_SUPPORTED(
      {
        ViewSet views;
        TestView log("log");
        ViewRegistration log_reg =
            views.Add(&log, {.area = ViewArea::kBottom},
                      {.focus_key = kKeyF2, .show_key = kKeyF2});
      },
      "View \"log\" has one key for both");
}

TEST(ViewSetTest, ViewsAndTheirPlacements) {
  ViewSet views;
  TestView main("main");
  TestView log("log");
  ViewRegistration main_reg = main.AddTo(views);
  ViewRegistration log_reg =
      views.Add(&log, {.area = ViewArea::kBottom, .tab = "Log", .order = 2});
  EXPECT_THAT(views.GetViews(), ElementsAre(&main, &log));
  EXPECT_EQ(views.GetPlacement(&main), ViewPlacement{});
  EXPECT_EQ(
      views.GetPlacement(&log),
      (ViewPlacement{.area = ViewArea::kBottom, .tab = "Log", .order = 2}));
}

TEST(ViewSetTest, BottomLayout) {
  ViewSet views;
  EXPECT_EQ(views.GetBottomLayout(), ViewBottomLayout::kFull);
  int64_t stamp = views.GetStamp();
  views.SetBottomLayout(ViewBottomLayout::kBetween);
  EXPECT_EQ(views.GetBottomLayout(), ViewBottomLayout::kBetween);
  EXPECT_GT(views.GetStamp(), stamp);
  stamp = views.GetStamp();
  views.SetBottomLayout(ViewBottomLayout::kBetween);
  EXPECT_EQ(views.GetStamp(), stamp);
}

TEST(ViewSetTest, AreaWithFocus) {
  ViewSet views;
  TestView main("main");
  TestView prompt("prompt");
  TestView log("log");
  TestView memory("memory");
  TestView watch("watch");
  ViewRegistration main_reg = main.AddTo(views);
  ViewRegistration prompt_reg = views.Add(&prompt, {.area = ViewArea::kFooter});
  ViewRegistration log_reg =
      views.Add(&log, {.area = ViewArea::kBottom, .tab = "Log"});
  ViewRegistration memory_reg = views.Add(
      &memory, {.area = ViewArea::kBottom, .tab = "Memory", .order = 1});
  ViewRegistration watch_reg = views.Add(
      &watch, {.area = ViewArea::kBottom, .tab = "Memory", .order = 0});
  for (View* view : {&main, &prompt, &log, &memory, &watch}) {
    views.SetShown(view, true);
  }
  views.SetToolViewsShown(true);
  EXPECT_EQ(views.GetFocusArea(), std::nullopt);
  views.SetFocus(&main);
  EXPECT_EQ(views.GetFocusArea(), ViewArea::kMain);
  views.FocusNext(/*backward=*/false);
  EXPECT_EQ(views.GetFocus(), &prompt);
  EXPECT_EQ(views.GetFocusArea(), ViewArea::kFooter);
  views.FocusNext(/*backward=*/false);
  EXPECT_EQ(views.GetFocus(), &log);
  EXPECT_EQ(views.GetFocusArea(), ViewArea::kBottom);

  // Selecting another tab keeps focus in the area, on the tab's first view,
  // whether or not it takes keys.
  views.SelectTab(ViewArea::kBottom, "Memory");
  EXPECT_EQ(views.GetFocus(), &watch);
  watch.SetTakesKeys(false);
  views.SelectTab(ViewArea::kBottom, "Log");
  views.SelectTab(ViewArea::kBottom, "Memory");
  EXPECT_EQ(views.GetFocus(), &watch);
  views.SetShown(&watch, false);
  EXPECT_EQ(views.GetFocus(), &memory);

  // Hiding the area moves focus out of it.
  views.SetAreaShown(ViewArea::kBottom, false);
  EXPECT_EQ(views.GetFocus(), &main);
  EXPECT_EQ(views.GetFocusArea(), ViewArea::kMain);
}

//==============================================================================
// ViewSet: stamps
//==============================================================================

TEST(ViewSetTest, StampsFromOneSequence) {
  ViewSet views;
  TestView a("a");
  TestView b("b");
  EXPECT_EQ(views.GetStamp(), 0);
  ViewRegistration a_reg = a.AddTo(views);
  ViewRegistration b_reg = b.AddTo(views);
  EXPECT_GT(b.GetStamp(), a.GetStamp());
  EXPECT_EQ(views.GetStamp(), b.GetStamp());

  // Each change is newer than every stamp before it, in either view, and the
  // set's stamp is the newest.
  a.Change();
  EXPECT_GT(a.GetStamp(), b.GetStamp());
  EXPECT_EQ(views.GetStamp(), a.GetStamp());
  const int64_t a_stamp = a.GetStamp();
  b.Change();
  EXPECT_GT(b.GetStamp(), a_stamp);
  EXPECT_EQ(a.GetStamp(), a_stamp);
  EXPECT_EQ(views.GetStamp(), b.GetStamp());

  // Reading a stamp changes nothing.
  EXPECT_EQ(views.GetStamp(), b.GetStamp());
}

TEST(ViewSetTest, StampsForShownAndFocus) {
  ViewSet views;
  TestView a("a");
  TestView b("b");
  ViewRegistration a_reg = a.AddTo(views);
  ViewRegistration b_reg = b.AddTo(views);

  int64_t stamp = views.GetStamp();
  views.SetShown(&a, true);
  EXPECT_GT(views.GetStamp(), stamp);

  // Showing a view that is shown is no change.
  stamp = views.GetStamp();
  views.SetShown(&a, true);
  EXPECT_EQ(views.GetStamp(), stamp);

  views.SetShown(&b, true);
  EXPECT_GT(views.GetStamp(), stamp);

  stamp = views.GetStamp();
  views.SetFocus(&a);
  EXPECT_GT(views.GetStamp(), stamp);

  // Focusing the focused view is no change.
  stamp = views.GetStamp();
  views.SetFocus(&a);
  EXPECT_EQ(views.GetStamp(), stamp);

  views.FocusNext(/*backward=*/false);
  EXPECT_GT(views.GetStamp(), stamp);

  stamp = views.GetStamp();
  views.SetShown(&a, false);
  EXPECT_GT(views.GetStamp(), stamp);

  stamp = views.GetStamp();
  b_reg.Reset();
  EXPECT_GT(views.GetStamp(), stamp);

  // Neither keys nor updates are a change.
  stamp = views.GetStamp();
  views.HandleKey('x');
  views.Update();
  EXPECT_EQ(views.GetStamp(), stamp);
}

//==============================================================================
// Closing, and changes of focus
//==============================================================================

TEST(ViewSetTest, ViewClosesItself) {
  ViewSet set;
  TestView a("a");
  TestView b("b");
  ViewRegistration a_registration = a.AddTo(set);
  ViewRegistration b_registration = b.AddTo(set);
  set.SetShown(&a, true);
  set.SetShown(&b, true);
  set.SetFocus(&b);
  const int64_t stamp = set.GetStamp();
  EXPECT_TRUE(set.HandleKey(TestView::kCloseKey));
  EXPECT_THAT(set.GetDrawn(), ElementsAre(&a));
  EXPECT_EQ(set.GetFocus(), &a);
  EXPECT_GT(set.GetStamp(), stamp);

  // A view in no set closes as nothing.
  TestView alone("alone");
  EXPECT_TRUE(alone.HandleKey(TestView::kCloseKey));
}

TEST(ViewSetTest, ViewsToldOfFocusChanges) {
  ViewSet views;
  TestView a("a");
  TestView b("b");
  TestView modal("modal", ViewArea::kFloating, ViewInput::kModal);
  ViewRegistration a_reg = a.AddTo(views);
  ViewRegistration b_reg = b.AddTo(views);
  ViewRegistration modal_reg = modal.AddTo(views);
  views.SetShown(&a, true);
  views.SetShown(&b, true);
  EXPECT_THAT(a.TakeFocusChanges(), IsEmpty());

  views.SetFocus(&a);
  EXPECT_THAT(a.TakeFocusChanges(), ElementsAre(true));
  views.FocusNext(/*backward=*/false);
  EXPECT_THAT(a.TakeFocusChanges(), ElementsAre(false));
  EXPECT_THAT(b.TakeFocusChanges(), ElementsAre(true));

  // A modal view takes focus while shown, and gives it back when it closes.
  views.SetShown(&modal, true);
  EXPECT_THAT(b.TakeFocusChanges(), ElementsAre(false));
  EXPECT_THAT(modal.TakeFocusChanges(), ElementsAre(true));
  EXPECT_TRUE(views.HandleKey(TestView::kCloseKey));
  EXPECT_THAT(modal.TakeFocusChanges(), ElementsAre(false));
  EXPECT_THAT(b.TakeFocusChanges(), ElementsAre(true));

  // A view that stops taking keys keeps focus.
  b.SetTakesKeys(false);
  views.Update();
  EXPECT_THAT(b.TakeFocusChanges(), IsEmpty());
  b.SetTakesKeys(true);

  // Hiding the focused view moves focus, and removing one tells it it lost
  // focus.
  views.SetShown(&b, false);
  EXPECT_THAT(b.TakeFocusChanges(), ElementsAre(false));
  EXPECT_THAT(a.TakeFocusChanges(), ElementsAre(true));
  a_reg.Reset();
  EXPECT_THAT(a.TakeFocusChanges(), ElementsAre(false));
  EXPECT_EQ(views.GetFocus(), nullptr);
  EXPECT_THAT(b.TakeFocusChanges(), IsEmpty());
}

}  // namespace
}  // namespace oz3
