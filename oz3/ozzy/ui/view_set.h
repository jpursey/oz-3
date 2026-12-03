// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_UI_VIEW_SET_H_
#define OZ3_OZZY_UI_VIEW_SET_H_

#include <cstdint>
#include <vector>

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
// ViewSet
//==============================================================================

// The views an app shows, in drawing order (bottom up), which are drawn, and
// which has focus. It must outlive every registration it gives.
//
// A view is drawn while it is shown (see SetShown), and it is the main view
// (ViewPlacement::kMain), modal, or one of the tool views while they are shown
// (see SetToolViewsShown). The tool views are every other view, such as an
// app's controls around its main view.
//
// Focus is on a drawn view, or none. Showing a modal view gives it focus, and
// hiding it gives focus back to what had it before, so the modal views open
// at once are a stack, the focus on the last opened.
class ViewSet final {
 public:
  ViewSet() = default;
  ViewSet(const ViewSet&) = delete;
  ViewSet& operator=(const ViewSet&) = delete;
  ~ViewSet();

  //----------------------------------------------------------------------------
  // Views
  //----------------------------------------------------------------------------

  // Adds `view` on top of the others, hidden. It is removed when the handle is
  // destroyed, which must be before `view` is, and focus moves as if it were
  // hidden. `view` must not be in a set, and its name must not be another's in
  // this one.
  ViewRegistration Add(View* view);

  // Shows or hides `view`, which must be in the set: whether it is drawn while
  // the rules above allow it. A focused view that is no longer drawn loses
  // focus to the next view as FocusNext finds it, or to none.
  void SetShown(View* view, bool shown);
  bool IsShown(const View* view) const;

  // Shows or hides the tool views, as a group, keeping each view's own shown
  // state. They are hidden at first.
  void SetToolViewsShown(bool shown);
  bool AreToolViewsShown() const { return tool_views_shown_; }

  // Returns whether `view` is drawn.
  bool IsDrawn(const View* view) const;

  //----------------------------------------------------------------------------
  // Focus and keys
  //----------------------------------------------------------------------------

  // Gives focus to `view`, which must be drawn, or to none if it is null. A
  // focused view that doesn't take keys at the moment (see View::TakesKeys)
  // keeps focus, and is given keys once it does. While a modal view has focus,
  // a view that isn't modal is given focus once the modal views are hidden.
  void SetFocus(View* view);
  View* GetFocus() const { return focus_; }

  // Returns the focused view if it takes keys, which is where keys go and
  // where a frontend shows a focus cursor (see TextCursorMode::kFocus), or
  // null.
  const View* GetKeyFocus() const;

  // Moves focus to the next drawn view that takes keys and isn't modal after
  // the focused one, or before it if `backward`, wrapping around. With no
  // focused view, it is the first such view (or the last, if `backward`).
  // Focus is unchanged if no other view takes keys, or a modal view has it.
  void FocusNext(bool backward);

  // Gives `key` to the focused view if it takes keys. Returns whether it took
  // it.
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
    bool shown;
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
  View* FindNextFocus(const View* from, bool backward) const;

  // Sets focus_ to `view`, telling the views that gain and lose it.
  void ChangeFocus(View* view);

  // Updates focus and the open modal views after a change to which views are
  // drawn.
  void UpdateFocus();

  std::vector<Entry> entries_;
  View* focus_ = nullptr;
  bool tool_views_shown_ = false;

  // The modal views drawn, in the order they were shown.
  std::vector<OpenModal> open_modals_;

  int64_t stamp_ = 0;
  bool updating_ = false;  // In Update, when views can't be added or removed.
};

}  // namespace oz3

#endif  // OZ3_OZZY_UI_VIEW_SET_H_
