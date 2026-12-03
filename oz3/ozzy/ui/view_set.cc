// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/ui/view_set.h"

#include <cstdint>
#include <utility>
#include <vector>

#include "absl/algorithm/container.h"
#include "absl/log/check.h"
#include "oz3/ozzy/ui/keys.h"
#include "oz3/ozzy/ui/view.h"

namespace oz3 {

//==============================================================================
// ViewRegistration
//==============================================================================

ViewRegistration::ViewRegistration(ViewRegistration&& other)
    : set_(std::exchange(other.set_, nullptr)),
      view_(std::exchange(other.view_, nullptr)) {}

ViewRegistration& ViewRegistration::operator=(ViewRegistration&& other) {
  if (this != &other) {
    Reset();
    set_ = std::exchange(other.set_, nullptr);
    view_ = std::exchange(other.view_, nullptr);
  }
  return *this;
}

ViewRegistration::~ViewRegistration() { Reset(); }

void ViewRegistration::Reset() {
  if (view_ != nullptr) {
    set_->Remove(view_);
  }
  set_ = nullptr;
  view_ = nullptr;
}

//==============================================================================
// ViewSet
//==============================================================================

ViewSet::~ViewSet() {
  CHECK(entries_.empty()) << "ViewSet destroyed with views still registered";
}

ViewRegistration ViewSet::Add(View* view) {
  CHECK(!updating_) << "Views can't be added during ViewSet::Update";
  CHECK(view != nullptr);
  CHECK(view->set_ == nullptr)
      << "View \"" << view->GetName() << "\" is already in a ViewSet";
  for (const Entry& entry : entries_) {
    CHECK(entry.view->GetName() != view->GetName())
        << "ViewSet already has a view named \"" << view->GetName() << "\"";
  }
  entries_.push_back({.view = view, .shown = false});
  view->set_ = this;
  view->stamp_ = NextStamp();
  return ViewRegistration(this, view);
}

void ViewSet::Remove(View* view) {
  CHECK(!updating_) << "Views can't be removed during ViewSet::Update";

  // It is hidden first, so focus moves as if it were hidden.
  const int index = FindIndex(view);
  entries_[index].shown = false;
  UpdateFocus();
  for (OpenModal& open_modal : open_modals_) {
    if (open_modal.focus_before == view) {
      open_modal.focus_before = nullptr;
    }
  }
  entries_.erase(entries_.begin() + index);
  view->set_ = nullptr;
  NextStamp();
}

int ViewSet::FindIndex(const View* view) const {
  const int count = static_cast<int>(entries_.size());
  for (int i = 0; i < count; ++i) {
    if (entries_[i].view == view) {
      return i;
    }
  }
  return -1;
}

void ViewSet::SetShown(View* view, bool shown) {
  const int index = FindIndex(view);
  CHECK(index >= 0) << "View is not in this ViewSet";
  Entry& entry = entries_[index];
  if (entry.shown == shown) {
    return;
  }
  entry.shown = shown;
  NextStamp();
  UpdateFocus();
}

bool ViewSet::IsShown(const View* view) const {
  const int index = FindIndex(view);
  return index >= 0 && entries_[index].shown;
}

void ViewSet::SetToolViewsShown(bool shown) {
  if (tool_views_shown_ == shown) {
    return;
  }
  tool_views_shown_ = shown;
  NextStamp();
  UpdateFocus();
}

bool ViewSet::IsDrawn(const Entry& entry) const {
  return entry.shown && (entry.view->GetPlacement() == ViewPlacement::kMain ||
                         entry.view->IsModal() || tool_views_shown_);
}

bool ViewSet::IsDrawn(const View* view) const {
  const int index = FindIndex(view);
  return index >= 0 && IsDrawn(entries_[index]);
}

void ViewSet::UpdateFocus() {
  View* focus = focus_;

  // Modal views no longer drawn close, each giving the focus it would give
  // back to the one opened after it, or to the set if it was the last.
  for (int i = 0; i < static_cast<int>(open_modals_.size());) {
    const OpenModal open_modal = open_modals_[i];
    if (IsDrawn(open_modal.view)) {
      ++i;
      continue;
    }
    if (i + 1 < static_cast<int>(open_modals_.size())) {
      open_modals_[i + 1].focus_before = open_modal.focus_before;
    } else if (focus == open_modal.view) {
      focus = open_modal.focus_before;
    }
    open_modals_.erase(open_modals_.begin() + i);
  }

  // Modal views newly drawn open, taking focus.
  for (const Entry& entry : entries_) {
    if (!entry.view->IsModal() || !IsDrawn(entry) ||
        absl::c_any_of(open_modals_, [&entry](const OpenModal& open_modal) {
          return open_modal.view == entry.view;
        })) {
      continue;
    }
    open_modals_.push_back({.view = entry.view, .focus_before = focus});
    focus = entry.view;
  }

  if (focus != nullptr && !IsDrawn(focus)) {
    focus = FindNextFocus(focus, /*backward=*/false);
  }
  ChangeFocus(focus);
}

void ViewSet::ChangeFocus(View* view) {
  if (focus_ == view) {
    return;
  }
  View* const old_focus = std::exchange(focus_, view);
  NextStamp();
  if (old_focus != nullptr) {
    old_focus->OnFocusChange(false);
  }
  if (view != nullptr) {
    view->OnFocusChange(true);
  }
}

void ViewSet::SetFocus(View* view) {
  if (view != nullptr) {
    CHECK(IsDrawn(view)) << "Focus must be on a drawn view in this ViewSet";
  }

  // While a modal view is open, a view that isn't modal has focus once they
  // are all hidden.
  if (!open_modals_.empty() && (view == nullptr || !view->IsModal())) {
    open_modals_.front().focus_before = view;
    return;
  }
  ChangeFocus(view);
}

const View* ViewSet::GetKeyFocus() const {
  return focus_ != nullptr && focus_->TakesKeys() ? focus_ : nullptr;
}

void ViewSet::FocusNext(bool backward) {
  if (focus_ != nullptr && focus_->IsModal()) {
    return;
  }
  View* next = FindNextFocus(focus_, backward);
  if (next != nullptr) {
    ChangeFocus(next);
  }
}

View* ViewSet::FindNextFocus(const View* from, bool backward) const {
  // Start just outside the views, so the first one looked at is the first (or
  // last, backward), when `from` isn't in the set.
  const int count = static_cast<int>(entries_.size());
  int index = FindIndex(from);
  if (index < 0) {
    index = (backward ? count : -1);
  }
  for (int i = 1; i <= count; ++i) {
    const int next = index + (backward ? -i : i);
    const Entry& entry = entries_[(next + count) % count];
    if (entry.view != from && IsDrawn(entry) && !entry.view->IsModal() &&
        entry.view->TakesKeys()) {
      return entry.view;
    }
  }
  return nullptr;
}

bool ViewSet::HandleKey(uint16_t key) {
  View* const view = focus_;
  return view != nullptr && view->TakesKeys() && view->HandleKey(key);
}

bool ViewSet::HandleKeyChange(const KeyChange& change) {
  View* const view = focus_;
  return view != nullptr && view->TakesKeys() && view->HandleKeyChange(change);
}

void ViewSet::Update() {
  updating_ = true;
  for (const Entry& entry : entries_) {
    entry.view->Update();
  }
  updating_ = false;
}

std::vector<const View*> ViewSet::GetDrawn() const {
  std::vector<const View*> drawn;
  for (const Entry& entry : entries_) {
    if (IsDrawn(entry)) {
      drawn.push_back(entry.view);
    }
  }
  return drawn;
}

}  // namespace oz3
