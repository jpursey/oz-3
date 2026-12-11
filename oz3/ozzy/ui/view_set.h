// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_UI_VIEW_SET_H_
#define OZ3_OZZY_UI_VIEW_SET_H_

#include <array>
#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

#include "absl/functional/any_invocable.h"
#include "oz3/ozzy/ui/keys.h"
#include "oz3/ozzy/ui/view.h"

namespace oz3 {

//==============================================================================
// ViewRegistration
//==============================================================================

// Keeps a view in its ViewSet, and removes it when destroyed. An empty one
// (default constructed, moved from, or reset) holds nothing. It must be
// destroyed before both the view and the set.
class ViewRegistration final {
 public:
  ViewRegistration() = default;
  ViewRegistration(ViewRegistration&& other);
  ViewRegistration& operator=(ViewRegistration&& other);
  ~ViewRegistration();

  // Removes the view it holds now, if any, and holds nothing.
  void Reset();

 private:
  friend class ViewSet;

  ViewRegistration(ViewSet* set, View* view) : set_(set), view_(view) {}

  ViewSet* set_ = nullptr;
  View* view_ = nullptr;
};

//==============================================================================
// ViewKeys
//==============================================================================

// A view's keys, typed key events (see keyboard.h), each 0 for none: one that
// focuses it, and one that shows or hides it. The view set only holds them, for
// whatever gives the set its keys to run (see ViewSet::FindByFocusKey).
struct ViewKeys {
  uint16_t focus_key = 0;
  uint16_t show_key = 0;
};

//==============================================================================
// ViewSet
//==============================================================================

// The views an app shows, in drawing order (bottom up), where each is placed
// (see ViewPlacement), which are drawn, and which has focus. It must outlive
// every registration it gives.
//
// A view is drawn while it is shown (see SetShown) and enabled (see
// SetEnabled), and it is the main view (ViewArea::kMain), modal, or one of the
// tool views while they are shown (see SetToolViewsShown). The tool views are
// every other view, such as an app's controls around its main view. A tool view
// in the left, right, or bottom is drawn only while its area is shown (see
// SetAreaShown), and its tab is the area's selected tab (see GetSelectedTab).
//
// Focus is on a drawn view, or none. Showing a modal view gives it focus, and
// hiding it gives focus back to what had it before, so the modal views open
// at once are a stack, the focus on the last opened.
//
// Every change to the views, where they are, the areas, or focus changes the
// set's stamp, so a frontend draws again.
class ViewSet final {
 public:
  ViewSet() = default;
  ViewSet(const ViewSet&) = delete;
  ViewSet& operator=(const ViewSet&) = delete;
  ~ViewSet();

  //----------------------------------------------------------------------------
  // Views
  //----------------------------------------------------------------------------

  // Adds `view` on top of the others, hidden, at `placement`. It is removed
  // when the handle is destroyed, which must be before `view` is, and focus
  // moves as if it were hidden. `view` must not be in a set, and its name must
  // not be another's in this one. Only a view in the left, right, or bottom
  // may have a tab. Each of `keys` must not be another view's. `enabler`, if
  // given, is what enables the view when TryEnable asks, such as opening the
  // group it belongs to. It is kept until the view is removed, and must not
  // add or remove views.
  ViewRegistration Add(View* view, ViewPlacement placement, ViewKeys keys = {},
                       absl::AnyInvocable<void()> enabler = nullptr);

  // Places `view`, which must be in the set, again, as Add does.
  void SetPlacement(View* view, ViewPlacement placement);

  // Shows or hides `view`, which must be in the set: whether it is drawn while
  // the rules above allow it. A focused view that is no longer drawn loses
  // focus to the first drawn view in its area that may have focus (see
  // FocusNext), or if there is none, to the next drawn one in FocusNext's
  // order, or to none. So does one that a change to its placement, its area,
  // or its area's tab no longer draws.
  void SetShown(View* view, bool shown);
  bool IsShown(const View* view) const;

  // Shows `view`, which must be in the set, with its area, and selects its
  // tab, so it is drawn while the tool views are shown. A disabled view is
  // only shown, so it is drawn once it is enabled.
  void Reveal(View* view);

  // Enables or disables `view`, which must be in the set, keeping its own
  // shown state: a disabled view isn't drawn, and its tab isn't among its
  // area's, whatever SetShown last set, so it takes no focus. Views are added
  // enabled.
  void SetEnabled(View* view, bool enabled);
  bool IsEnabled(const View* view) const;

  // Runs `view`'s enabler (see Add) if `view`, which must be in the set, is
  // disabled and has one. Returns whether `view` is enabled.
  bool TryEnable(View* view);

  // Shows or hides the tool views, as a group, keeping each view's own shown
  // state. They are hidden at first.
  void SetToolViewsShown(bool shown);
  bool AreToolViewsShown() const { return tool_views_shown_; }

  // Returns whether `view` is drawn.
  bool IsDrawn(const View* view) const;

  // Returns the views, bottom up, each valid while it is in the set.
  std::vector<View*> GetViews() const;

  // Returns where `view`, which must be in the set, is placed.
  const ViewPlacement& GetPlacement(const View* view) const;

  // Returns the keys of `view`, which must be in the set (see Add).
  const ViewKeys& GetKeys(const View* view) const;

  // Returns the view whose focus key, or show key, is `key`, or null if none
  // is (or `key` is 0).
  View* FindByFocusKey(uint16_t key) const;
  View* FindByShowKey(uint16_t key) const;

  //----------------------------------------------------------------------------
  // Areas and tabs
  //----------------------------------------------------------------------------

  // Shows or hides the left, right, or bottom `area`, as a group, keeping each
  // view's own shown state. They are shown at first.
  void SetAreaShown(ViewArea area, bool shown);
  bool IsAreaShown(ViewArea area) const;

  // Sets how the bottom is laid out, which is kFull at first.
  void SetBottomLayout(ViewBottomLayout layout);
  ViewBottomLayout GetBottomLayout() const { return bottom_layout_; }

  // Returns the tabs of the left, right, or bottom `area` that have a shown,
  // enabled view, in order (see ViewPlacement). Each is valid until the set
  // changes.
  std::vector<std::string_view> GetTabs(ViewArea area) const;

  // Selects `tab` in the left, right, or bottom `area`, which may be a tab
  // that has no shown view now, to be selected once it has one.
  void SelectTab(ViewArea area, std::string_view tab);

  // Returns the tab of the left, right, or bottom `area` whose views are drawn
  // while it is shown: the selected tab, or if it has no shown view, the
  // first that does (see GetTabs). Empty if none does. It is valid until the
  // set changes.
  std::string_view GetSelectedTab(ViewArea area) const;

  // Returns the drawn views in `area`, in order (see ViewPlacement).
  std::vector<const View*> GetDrawnIn(ViewArea area) const;

  //----------------------------------------------------------------------------
  // Focus and keys
  //----------------------------------------------------------------------------

  // Gives focus to `view`, which must be drawn, or to none if it is null. A
  // focused view in the left, right, or bottom is given keys whatever it does
  // with them. A focused view elsewhere that doesn't take keys at the moment
  // (see View::TakesKeys) keeps focus, and is given keys once it does. While a
  // modal view has focus, a view that isn't modal is given focus once the modal
  // views are hidden.
  void SetFocus(View* view);
  View* GetFocus() const { return focus_; }

  // Returns the area of the focused view, or none if no view has focus.
  std::optional<ViewArea> GetFocusArea() const;

  // Returns whether `view`, which must be in the set, accepts focus now, as a
  // view that is given keys (see SetFocus): in the left, right, or bottom
  // whatever it does with keys, and elsewhere only while it takes them (see
  // View::TakesKeys). Whether it is drawn doesn't matter.
  bool AcceptsFocus(const View* view) const;

  // Returns the focused view if it is given keys (see SetFocus), which is where
  // keys go and where a frontend shows a focus cursor (see
  // TextCursorMode::kFocus), or null.
  const View* GetKeyFocus() const;

  // Moves focus to the next view that may have focus after the focused one,
  // or before it if `backward`, wrapping around, selecting its tab. A view may
  // have focus if it would be drawn were its tab selected, and it isn't modal:
  // in the left, right, or bottom whatever it does with keys, and elsewhere
  // while it takes keys (see View::TakesKeys). The order is fixed, whichever
  // tabs are selected: the areas in the order their first views were added,
  // and within an area, its tabs in order (see GetTabs), then its views in
  // order (see ViewPlacement). With no focused view, it is the first such view
  // (or the last, if `backward`). Focus is unchanged if there is no other such
  // view, or a modal view has it.
  void FocusNext(bool backward);

  // Gives `key` to the focused view if it is given keys (see SetFocus).
  // Returns whether it took it.
  bool HandleKey(uint16_t key);
  bool HandleKeyChange(const KeyChange& change);

  //----------------------------------------------------------------------------
  // Drawing
  //----------------------------------------------------------------------------

  // Calls every view's Update, bottom up. A view's Update must not add or
  // remove views.
  void Update();

  // Returns the drawn views, bottom up.
  std::vector<const View*> GetDrawn() const;

  // Returns the newest stamp of any view in the set, or of the last change to
  // which views are in it, drawn, or focused. Stamps come from one sequence
  // for the whole set, so a frontend keeps a single number: the newest stamp
  // it drew.
  int64_t GetStamp() const { return stamp_; }

 private:
  friend class View;
  friend class ViewRegistration;

  struct Entry {
    View* view;
    ViewPlacement placement;
    bool shown;
    bool enabled;
    ViewKeys keys;
    absl::AnyInvocable<void()> enabler;
  };

  // The state of a tabbed area (see GetTabbedIndex).
  struct TabbedArea {
    bool shown = true;
    std::string selected_tab;
  };

  // A modal view that is open, and the focus it gives back when it hides.
  struct OpenModal {
    View* view;
    View* focus_before;
  };

  int64_t NextStamp() { return ++stamp_; }
  void Remove(View* view);
  int FindIndex(const View* view) const;  // -1 if it isn't in the set.
  bool IsDrawn(const Entry& entry) const;

  // Returns whether `entry`'s view may be drawn, and its tab is among its
  // area's: it is shown and enabled.
  static bool IsAvailable(const Entry& entry);

  // Returns whether `entry`'s view would be drawn if its tab were selected.
  bool IsDrawnInAnyTab(const Entry& entry) const;

  // Returns whether `entry`'s view is in its area's selected tab, or needs
  // none: it isn't in the left, right, or bottom, or it is modal.
  bool IsInSelectedTab(const Entry& entry) const;

  // Returns whether focus may move to `entry`'s view: it is drawn (or would be
  // if its tab were selected, if `any_tab`), is given keys, and isn't modal.
  bool IsFocusable(const Entry& entry, bool any_tab) const;

  // Returns the focused view if it is given keys, or null.
  View* FindKeyFocus() const;

  // Returns the indexes of entries_ in FocusNext's order.
  std::vector<int> GetFocusOrder() const;

  // Returns the next view after `from` in FocusNext's order, or before it if
  // `backward`, that may have focus (see IsFocusable), or null if there is
  // none. With `from` null, it is the first (or last).
  View* FindNextFocus(const View* from, bool backward, bool any_tab) const;

  // Sets the selected tab of `area` as SelectTab does, without moving focus.
  // Returns whether it changed.
  bool SetSelectedTab(ViewArea area, std::string_view tab);

  // Returns the index of `area` in tabbed_areas_, which it must be in.
  static int GetTabbedIndex(ViewArea area);

  // Returns the first view in `area` that may have focus (see IsFocusable), or
  // null if there is none.
  View* FindFocusIn(ViewArea area) const;

  // Sets focus_ to `view`, telling the views that gain and lose it.
  void ChangeFocus(View* view);

  // Updates focus and the open modal views after a change to which views are
  // drawn.
  void UpdateFocus();

  std::vector<Entry> entries_;
  View* focus_ = nullptr;
  bool tool_views_shown_ = false;

  // The left, right, and bottom.
  std::array<TabbedArea, 3> tabbed_areas_;
  ViewBottomLayout bottom_layout_ = ViewBottomLayout::kFull;

  // The modal views drawn, in the order they were shown.
  std::vector<OpenModal> open_modals_;

  int64_t stamp_ = 0;
  bool updating_ = false;  // In Update, when views can't be added or removed.
};

}  // namespace oz3

#endif  // OZ3_OZZY_UI_VIEW_SET_H_
