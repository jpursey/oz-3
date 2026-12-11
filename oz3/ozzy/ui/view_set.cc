// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/ui/view_set.h"

#include <algorithm>
#include <array>
#include <cstdint>
#include <numeric>
#include <optional>
#include <string>
#include <string_view>
#include <tuple>
#include <utility>
#include <vector>

#include "absl/algorithm/container.h"
#include "absl/functional/any_invocable.h"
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

namespace {

// Validates that only a view in a tabbed area has a tab or a title.
void ValidatePlacement(const View& view, const ViewPlacement& placement) {
  CHECK(IsTabbedArea(placement.area) || placement.tab.empty())
      << "View \"" << view.GetName() << "\" has a tab in an area without tabs";
  CHECK(IsTabbedArea(placement.area) || placement.title.empty())
      << "View \"" << view.GetName()
      << "\" has a title in an area without tabs";
}

// The number of areas, for an array indexed by ViewArea, whose last is
// kFloating.
constexpr int kAreaCount = static_cast<int>(ViewArea::kFloating) + 1;

// Returns whether `view`, placed in `area`, is given keys while it has focus:
// it is in a tabbed area, or takes keys now.
bool IsGivenKeysIn(const View& view, ViewArea area) {
  return IsTabbedArea(area) || view.TakesKeys();
}

}  // namespace

ViewSet::~ViewSet() {
  CHECK(entries_.empty()) << "ViewSet destroyed with views still registered";
}

ViewRegistration ViewSet::Add(View* view, ViewPlacement placement,
                              ViewKeys keys,
                              absl::AnyInvocable<void()> enabler) {
  CHECK(!updating_) << "Views can't be added during ViewSet::Update";
  CHECK(view != nullptr);
  ValidatePlacement(*view, placement);
  CHECK(view->set_ == nullptr)
      << "View \"" << view->GetName() << "\" is already in a ViewSet";
  CHECK(keys.focus_key == 0 || keys.focus_key != keys.show_key)
      << "View \"" << view->GetName() << "\" has one key for both";
  for (const Entry& entry : entries_) {
    CHECK(entry.view->GetName() != view->GetName())
        << "ViewSet already has a view named \"" << view->GetName() << "\"";
    for (const uint16_t key : {keys.focus_key, keys.show_key}) {
      CHECK(key == 0 ||
            (key != entry.keys.focus_key && key != entry.keys.show_key))
          << "Key " << GetKeyName(key) << " of view \"" << view->GetName()
          << "\" is view \"" << entry.view->GetName() << "\"'s";
    }
  }
  entries_.push_back({.view = view,
                      .placement = std::move(placement),
                      .shown = false,
                      .enabled = true,
                      .keys = keys,
                      .enabler = std::move(enabler)});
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

void ViewSet::SetPlacement(View* view, ViewPlacement placement) {
  const int index = FindIndex(view);
  CHECK(index >= 0) << "View is not in this ViewSet";
  ValidatePlacement(*view, placement);
  Entry& entry = entries_[index];
  if (entry.placement == placement) {
    return;
  }
  entry.placement = std::move(placement);
  NextStamp();
  UpdateFocus();
}

void ViewSet::Reveal(View* view) {
  const int index = FindIndex(view);
  CHECK(index >= 0) << "View is not in this ViewSet";
  SetShown(view, true);
  const ViewPlacement placement = entries_[index].placement;
  if (entries_[index].enabled && IsTabbedArea(placement.area)) {
    SetAreaShown(placement.area, true);
    SelectTab(placement.area, placement.tab);
  }
}

void ViewSet::SetEnabled(View* view, bool enabled) {
  const int index = FindIndex(view);
  CHECK(index >= 0) << "View is not in this ViewSet";
  Entry& entry = entries_[index];
  if (entry.enabled == enabled) {
    return;
  }
  entry.enabled = enabled;
  NextStamp();
  UpdateFocus();
}

bool ViewSet::IsEnabled(const View* view) const {
  const int index = FindIndex(view);
  return index >= 0 && entries_[index].enabled;
}

bool ViewSet::TryEnable(View* view) {
  const int index = FindIndex(view);
  CHECK(index >= 0) << "View is not in this ViewSet";
  if (!entries_[index].enabled && entries_[index].enabler != nullptr) {
    // The enabler adds and removes no views, so the index stays the view's.
    entries_[index].enabler();
  }
  return entries_[index].enabled;
}

std::vector<View*> ViewSet::GetViews() const {
  std::vector<View*> views;
  views.reserve(entries_.size());
  for (const Entry& entry : entries_) {
    views.push_back(entry.view);
  }
  return views;
}

const ViewPlacement& ViewSet::GetPlacement(const View* view) const {
  const int index = FindIndex(view);
  CHECK(index >= 0) << "View is not in this ViewSet";
  return entries_[index].placement;
}

const ViewKeys& ViewSet::GetKeys(const View* view) const {
  const int index = FindIndex(view);
  CHECK(index >= 0) << "View is not in this ViewSet";
  return entries_[index].keys;
}

View* ViewSet::FindByFocusKey(uint16_t key) const {
  if (key == 0) {
    return nullptr;
  }
  for (const Entry& entry : entries_) {
    if (entry.keys.focus_key == key) {
      return entry.view;
    }
  }
  return nullptr;
}

View* ViewSet::FindByShowKey(uint16_t key) const {
  if (key == 0) {
    return nullptr;
  }
  for (const Entry& entry : entries_) {
    if (entry.keys.show_key == key) {
      return entry.view;
    }
  }
  return nullptr;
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

bool ViewSet::IsAvailable(const Entry& entry) {
  return entry.shown && entry.enabled;
}

bool ViewSet::IsDrawnInAnyTab(const Entry& entry) const {
  if (!IsAvailable(entry)) {
    return false;
  }
  if (entry.placement.area == ViewArea::kMain || entry.view->IsModal()) {
    return true;
  }
  if (!tool_views_shown_) {
    return false;
  }
  const ViewArea area = entry.placement.area;
  return !IsTabbedArea(area) || tabbed_areas_[GetTabbedIndex(area)].shown;
}

bool ViewSet::IsInSelectedTab(const Entry& entry) const {
  const ViewArea area = entry.placement.area;
  return !IsTabbedArea(area) || entry.view->IsModal() ||
         entry.placement.tab == GetSelectedTab(area);
}

bool ViewSet::IsDrawn(const Entry& entry) const {
  return IsDrawnInAnyTab(entry) && IsInSelectedTab(entry);
}

bool ViewSet::IsFocusable(const Entry& entry, bool any_tab) const {
  return IsDrawnInAnyTab(entry) && (any_tab || IsInSelectedTab(entry)) &&
         !entry.view->IsModal() &&
         IsGivenKeysIn(*entry.view, entry.placement.area);
}

bool ViewSet::IsDrawn(const View* view) const {
  const int index = FindIndex(view);
  return index >= 0 && IsDrawn(entries_[index]);
}

bool ViewSet::IsGivenKeys(const View* view) const {
  const int index = FindIndex(view);
  CHECK(index >= 0) << "View is not in this ViewSet";
  return IsGivenKeysIn(*view, entries_[index].placement.area);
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

  // A view no longer drawn gives focus to another in its area, if it can.
  if (focus != nullptr && !IsDrawn(focus)) {
    View* next = FindFocusIn(entries_[FindIndex(focus)].placement.area);
    if (next == nullptr) {
      next = FindNextFocus(focus, /*backward=*/false, /*any_tab=*/false);
    }
    focus = next;
  }
  ChangeFocus(focus);
}

View* ViewSet::FindFocusIn(ViewArea area) const {
  View* found = nullptr;
  int found_order = 0;
  for (const Entry& entry : entries_) {
    if (entry.placement.area != area ||
        !IsFocusable(entry, /*any_tab=*/false)) {
      continue;
    }
    if (found == nullptr || entry.placement.order < found_order) {
      found = entry.view;
      found_order = entry.placement.order;
    }
  }
  return found;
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

std::optional<ViewArea> ViewSet::GetFocusArea() const {
  if (focus_ == nullptr) {
    return std::nullopt;
  }
  return entries_[FindIndex(focus_)].placement.area;
}

const View* ViewSet::GetKeyFocus() const { return FindKeyFocus(); }

View* ViewSet::FindKeyFocus() const {
  const std::optional<ViewArea> area = GetFocusArea();
  if (!area.has_value() || !IsGivenKeysIn(*focus_, *area)) {
    return nullptr;
  }
  return focus_;
}

void ViewSet::FocusNext(bool backward) {
  if (focus_ != nullptr && focus_->IsModal()) {
    return;
  }
  View* const next = FindNextFocus(focus_, backward, /*any_tab=*/true);
  if (next == nullptr) {
    return;
  }

  // Its tab is selected first, so it is drawn once it has focus, without
  // SelectTab, which would first move focus within the area from a focused
  // view in the tab it leaves.
  const ViewPlacement& placement = entries_[FindIndex(next)].placement;
  if (IsTabbedArea(placement.area)) {
    SetSelectedTab(placement.area, placement.tab);
  }
  ChangeFocus(next);
}

std::vector<int> ViewSet::GetFocusOrder() const {
  const int count = static_cast<int>(entries_.size());

  // Each area is ranked by its first view, and each tab by its order among
  // its area's tabs, or after them if it has no shown, enabled view.
  std::array<int, kAreaCount> area_ranks;
  area_ranks.fill(count);
  for (int index = 0; index < count; ++index) {
    int& rank = area_ranks[static_cast<int>(entries_[index].placement.area)];
    rank = std::min(rank, index);
  }
  std::array<std::vector<std::string_view>,
             std::tuple_size_v<decltype(tabbed_areas_)>>
      area_tabs;
  for (ViewArea area : {ViewArea::kLeft, ViewArea::kRight, ViewArea::kBottom}) {
    if (area_ranks[static_cast<int>(area)] < count) {
      area_tabs[GetTabbedIndex(area)] = GetTabs(area);
    }
  }

  struct Key {
    int area_rank;
    int tab_rank;
    int order;
  };
  std::vector<Key> keys;
  keys.reserve(count);
  for (const Entry& entry : entries_) {
    const ViewPlacement& placement = entry.placement;
    int tab_rank = 0;
    if (IsTabbedArea(placement.area)) {
      const std::vector<std::string_view>& tabs =
          area_tabs[GetTabbedIndex(placement.area)];
      tab_rank =
          static_cast<int>(absl::c_find(tabs, placement.tab) - tabs.begin());
    }
    keys.push_back({.area_rank = area_ranks[static_cast<int>(placement.area)],
                    .tab_rank = tab_rank,
                    .order = placement.order});
  }

  // Views of the same rank and order stay in the order they were added.
  std::vector<int> order(count);
  std::iota(order.begin(), order.end(), 0);
  absl::c_stable_sort(order, [&keys](int a, int b) {
    return std::tie(keys[a].area_rank, keys[a].tab_rank, keys[a].order) <
           std::tie(keys[b].area_rank, keys[b].tab_rank, keys[b].order);
  });
  return order;
}

View* ViewSet::FindNextFocus(const View* from, bool backward,
                             bool any_tab) const {
  // Start just outside the views, so the first one looked at is the first (or
  // last, backward), when `from` isn't in the set.
  const std::vector<int> order = GetFocusOrder();
  const int count = static_cast<int>(order.size());
  int position =
      static_cast<int>(absl::c_find(order, FindIndex(from)) - order.begin());
  if (position == count) {
    position = (backward ? count : -1);
  }
  for (int i = 1; i <= count; ++i) {
    const int next = position + (backward ? -i : i);
    const Entry& entry = entries_[order[(next + count) % count]];
    if (entry.view != from && IsFocusable(entry, any_tab)) {
      return entry.view;
    }
  }
  return nullptr;
}

bool ViewSet::HandleKey(uint16_t key) {
  View* const view = FindKeyFocus();
  return view != nullptr && view->HandleKey(key);
}

bool ViewSet::HandleKeyChange(const KeyChange& change) {
  View* const view = FindKeyFocus();
  return view != nullptr && view->HandleKeyChange(change);
}

void ViewSet::Update() {
  updating_ = true;
  for (const Entry& entry : entries_) {
    entry.view->Update();
  }
  updating_ = false;
}

//------------------------------------------------------------------------------
// Areas and tabs
//------------------------------------------------------------------------------

int ViewSet::GetTabbedIndex(ViewArea area) {
  CHECK(IsTabbedArea(area))
      << "Only the left, right, and bottom areas have tabs";
  if (area == ViewArea::kLeft) {
    return 0;
  }
  return area == ViewArea::kRight ? 1 : 2;
}

void ViewSet::SetAreaShown(ViewArea area, bool shown) {
  TabbedArea& tabbed = tabbed_areas_[GetTabbedIndex(area)];
  if (tabbed.shown == shown) {
    return;
  }
  tabbed.shown = shown;
  NextStamp();
  UpdateFocus();
}

bool ViewSet::IsAreaShown(ViewArea area) const {
  return tabbed_areas_[GetTabbedIndex(area)].shown;
}

void ViewSet::SetBottomLayout(ViewBottomLayout layout) {
  if (bottom_layout_ == layout) {
    return;
  }
  bottom_layout_ = layout;
  NextStamp();
}

std::vector<std::string_view> ViewSet::GetTabs(ViewArea area) const {
  CHECK(IsTabbedArea(area));

  // Each tab with its lowest view's order and index, which it is sorted by.
  struct Tab {
    std::string_view name;
    int order;
    int index;
  };
  std::vector<Tab> tabs;
  const int count = static_cast<int>(entries_.size());
  for (int index = 0; index < count; ++index) {
    const Entry& entry = entries_[index];
    if (entry.placement.area != area || !IsAvailable(entry)) {
      continue;
    }
    auto it = absl::c_find_if(tabs, [&entry](const Tab& tab) {
      return tab.name == entry.placement.tab;
    });
    if (it == tabs.end()) {
      tabs.push_back({.name = entry.placement.tab,
                      .order = entry.placement.order,
                      .index = index});
    } else if (entry.placement.order < it->order) {
      it->order = entry.placement.order;
      it->index = index;
    }
  }
  absl::c_sort(tabs, [](const Tab& a, const Tab& b) {
    return a.order != b.order ? a.order < b.order : a.index < b.index;
  });
  std::vector<std::string_view> names;
  names.reserve(tabs.size());
  for (const Tab& tab : tabs) {
    names.push_back(tab.name);
  }
  return names;
}

void ViewSet::SelectTab(ViewArea area, std::string_view tab) {
  if (SetSelectedTab(area, tab)) {
    UpdateFocus();
  }
}

bool ViewSet::SetSelectedTab(ViewArea area, std::string_view tab) {
  TabbedArea& tabbed = tabbed_areas_[GetTabbedIndex(area)];
  if (tabbed.selected_tab == tab) {
    return false;
  }
  tabbed.selected_tab = std::string(tab);
  NextStamp();
  return true;
}

std::string_view ViewSet::GetSelectedTab(ViewArea area) const {
  // The selected tab is found without building the tabs, as IsDrawn asks for
  // each view.
  const std::string& selected =
      tabbed_areas_[GetTabbedIndex(area)].selected_tab;
  for (const Entry& entry : entries_) {
    if (entry.placement.area == area && IsAvailable(entry) &&
        entry.placement.tab == selected) {
      return entry.placement.tab;
    }
  }
  const std::vector<std::string_view> tabs = GetTabs(area);
  if (tabs.empty()) {
    return {};
  }
  return tabs.front();
}

std::vector<const View*> ViewSet::GetDrawnIn(ViewArea area) const {
  std::vector<const Entry*> drawn;
  for (const Entry& entry : entries_) {
    if (entry.placement.area == area && IsDrawn(entry)) {
      drawn.push_back(&entry);
    }
  }
  absl::c_stable_sort(drawn, [](const Entry* a, const Entry* b) {
    return a->placement.order < b->placement.order;
  });
  std::vector<const View*> views;
  views.reserve(drawn.size());
  for (const Entry* entry : drawn) {
    views.push_back(entry->view);
  }
  return views;
}

//------------------------------------------------------------------------------
// Drawing
//------------------------------------------------------------------------------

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
