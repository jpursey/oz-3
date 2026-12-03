// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/ui/view_set.h"

#include <cstdint>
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
// itself on kCloseKey.
class TestView final : public View {
 public:
  explicit TestView(std::string_view name,
                    ViewPlacement placement = ViewPlacement::kMain,
                    ViewInput input = ViewInput::kFocused,
                    bool takes_keys = true)
      : View(name, placement, ViewBorder::kNone, input),
        takes_keys_(takes_keys) {}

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
  ViewRegistration registration = views.Add(&view);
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
  ViewRegistration a_reg = views.Add(&a);
  ViewRegistration b_reg = views.Add(&b);
  EXPECT_THAT(views.GetDrawn(), IsEmpty());
  EXPECT_EQ(views.GetFocus(), nullptr);
  EXPECT_EQ(views.GetKeyFocus(), nullptr);
}

TEST(ViewSetTest, DrawnViewsInOrder) {
  // The main view is drawn while shown, and the tool views also while they are
  // shown as a group.
  ViewSet views;
  TestView a("a");
  TestView b("b", ViewPlacement::kBelow);
  TestView c("c", ViewPlacement::kBelow);
  ViewRegistration a_reg = views.Add(&a);
  ViewRegistration b_reg = views.Add(&b);
  ViewRegistration c_reg = views.Add(&c);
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
  TestView b("b", ViewPlacement::kBelow);
  ViewRegistration a_reg = views.Add(&a);
  ViewRegistration b_reg = views.Add(&b);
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
  ViewRegistration a_reg = views.Add(&a);
  {
    ViewRegistration b_reg = views.Add(&b);
    views.SetShown(&a, true);
    views.SetShown(&b, true);
    views.SetFocus(&b);
    EXPECT_THAT(views.GetDrawn(), ElementsAre(&a, &b));
  }
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&a));
  EXPECT_EQ(views.GetFocus(), &a);

  // The view can be added again, hidden, and once reset, added to another set.
  ViewRegistration b_reg = views.Add(&b);
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&a));
  b_reg.Reset();
  ViewSet other;
  ViewRegistration other_reg = other.Add(&b);
  other.SetShown(&b, true);
  EXPECT_THAT(other.GetDrawn(), ElementsAre(&b));
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&a));
}

TEST(ViewSetTest, RegistrationMoves) {
  ViewSet views;
  TestView a("a");
  TestView b("b");
  ViewRegistration a_reg = views.Add(&a);
  ViewRegistration moved = std::move(a_reg);
  views.SetShown(&a, true);

  // The moved from registration holds nothing.
  a_reg.Reset();
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&a));

  // Assigning removes the view the registration held.
  moved = views.Add(&b);
  views.SetShown(&b, true);
  EXPECT_THAT(views.GetDrawn(), ElementsAre(&b));
  moved = ViewRegistration();
  EXPECT_THAT(views.GetDrawn(), IsEmpty());
}

TEST(ViewSetTest, UpdateCallsEveryView) {
  ViewSet views;
  TestView a("a");
  TestView b("b");
  ViewRegistration a_reg = views.Add(&a);
  ViewRegistration b_reg = views.Add(&b);
  views.SetShown(&a, true);
  views.Update();
  views.Update();
  EXPECT_EQ(a.GetUpdateCount(), 2);
  EXPECT_EQ(b.GetUpdateCount(), 2);
}

//==============================================================================
// ViewSet: focus
//==============================================================================

TEST(ViewSetTest, FocusNextAmongShownViewsThatTakeKeys) {
  ViewSet views;
  TestView a("a");
  TestView b("b", ViewPlacement::kAbove, ViewInput::kFocused,
             /*takes_keys=*/false);
  TestView c("c");
  TestView d("d");
  TestView e("e");
  ViewRegistration a_reg = views.Add(&a);
  ViewRegistration b_reg = views.Add(&b);
  ViewRegistration c_reg = views.Add(&c);
  ViewRegistration d_reg = views.Add(&d);
  ViewRegistration e_reg = views.Add(&e);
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
  TestView b("b", ViewPlacement::kAbove, ViewInput::kFocused,
             /*takes_keys=*/false);
  ViewRegistration a_reg = views.Add(&a);
  ViewRegistration b_reg = views.Add(&b);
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
  TestView modal("modal", ViewPlacement::kFloating, ViewInput::kModal);
  ViewRegistration a_reg = views.Add(&a);
  ViewRegistration b_reg = views.Add(&b);
  ViewRegistration modal_reg = views.Add(&modal);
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
  TestView b("b", ViewPlacement::kAbove, ViewInput::kFocused,
             /*takes_keys=*/false);
  TestView c("c");
  TestView d("d");
  ViewRegistration a_reg = views.Add(&a);
  ViewRegistration b_reg = views.Add(&b);
  ViewRegistration c_reg = views.Add(&c);
  ViewRegistration d_reg = views.Add(&d);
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
  ViewRegistration a_reg = views.Add(&a);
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

//==============================================================================
// ViewSet: input
//==============================================================================

TEST(ViewSetTest, KeysGoToFocusedView) {
  ViewSet views;
  TestView a("a");
  TestView b("b");
  ViewRegistration a_reg = views.Add(&a);
  ViewRegistration b_reg = views.Add(&b);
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
  ViewRegistration a_reg = views.Add(&a);
  views.SetShown(&a, true);
  EXPECT_FALSE(views.HandleKey('x'));
  EXPECT_FALSE(views.HandleKeyChange({.key = 'x', .held = true}));
  EXPECT_THAT(a.GetKeys(), IsEmpty());
}

TEST(ViewSetTest, ModalViewsAreAStack) {
  ViewSet views;
  TestView a("a");
  TestView modal_1("modal_1", ViewPlacement::kFloating, ViewInput::kModal);
  TestView modal_2("modal_2", ViewPlacement::kFloating, ViewInput::kModal);
  TestView floating("floating", ViewPlacement::kFloating);
  ViewRegistration a_reg = views.Add(&a);
  ViewRegistration modal_1_reg = views.Add(&modal_1);
  ViewRegistration modal_2_reg = views.Add(&modal_2);
  ViewRegistration floating_reg = views.Add(&floating);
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
// ViewSet: stamps
//==============================================================================

TEST(ViewSetTest, StampsFromOneSequence) {
  ViewSet views;
  TestView a("a");
  TestView b("b");
  EXPECT_EQ(views.GetStamp(), 0);
  ViewRegistration a_reg = views.Add(&a);
  ViewRegistration b_reg = views.Add(&b);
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
  ViewRegistration a_reg = views.Add(&a);
  ViewRegistration b_reg = views.Add(&b);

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
  ViewRegistration a_registration = set.Add(&a);
  ViewRegistration b_registration = set.Add(&b);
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
  TestView modal("modal", ViewPlacement::kFloating, ViewInput::kModal);
  ViewRegistration a_reg = views.Add(&a);
  ViewRegistration b_reg = views.Add(&b);
  ViewRegistration modal_reg = views.Add(&modal);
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
