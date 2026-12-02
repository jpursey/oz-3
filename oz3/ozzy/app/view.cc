// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/view.h"

#include <cstdint>
#include <limits>
#include <optional>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/algorithm/container.h"
#include "absl/log/check.h"
#include "gb/base/unicode.h"

namespace oz3 {

namespace {

// The code point of a byte that isn't valid UTF-8: the replacement character.
constexpr char32_t kReplacementCodePoint = U'\uFFFD';

// The box characters of a frame, for kNormal and kBold.
struct FrameCodePoints {
  char32_t top_left;
  char32_t top_right;
  char32_t bottom_left;
  char32_t bottom_right;
  char32_t horizontal;
  char32_t vertical;
};

// Box drawing light corners (top left, top right, bottom left, bottom right),
// then the light horizontal and vertical lines.
constexpr FrameCodePoints kNormalFrame = {U'\u250C', U'\u2510', U'\u2514',
                                          U'\u2518', U'\u2500', U'\u2502'};

// The same in double lines.
constexpr FrameCodePoints kBoldFrame = {U'\u2554', U'\u2557', U'\u255A',
                                        U'\u255D', U'\u2550', U'\u2551'};

// Removes the first cell's code point from the front of `text`, and returns
// it: the replacement character for a byte that isn't valid UTF-8.
char32_t ConsumeCellCodePoint(std::string_view* text) {
  if (std::optional<char32_t> code_point = gb::ConsumeCodePoint(text);
      code_point.has_value()) {
    return *code_point;
  }
  text->remove_prefix(1);
  return kReplacementCodePoint;
}

// Returns the cell at `position`, or null if it is outside the content.
TextCell* GetCell(TextContent& content, TextPosition position) {
  if (position.column < 0 || position.column >= content.size.columns ||
      position.row < 0 || position.row >= content.size.rows) {
    return nullptr;
  }
  DCHECK_EQ(static_cast<int>(content.cells.size()),
            content.size.columns * content.size.rows);
  return &content.cells[position.row * content.size.columns + position.column];
}

// Sets the cell at `position`, if it is inside the content.
void SetCell(TextContent& content, TextPosition position, char32_t code_point,
             uint8_t attributes) {
  TextCell* cell = GetCell(content, position);
  if (cell != nullptr) {
    *cell = {.code_point = code_point, .attributes = attributes};
  }
}

}  // namespace

//==============================================================================
// Writing text content
//==============================================================================

void ResetTextContent(TextContent& content, TextSize size) {
  CHECK(size.columns >= 0 && size.rows >= 0);
  CHECK_LE(int64_t{size.columns} * size.rows, std::numeric_limits<int>::max());
  content.size = size;
  content.cells.assign(size.columns * size.rows, TextCell());
  content.cursor_mode = TextCursorMode::kNone;
  content.cursor = {};
  content.cursor_style = ScreenCursorStyle::kBlock;
  content.cursor_blinks = true;
}

int GetTextCellCount(std::string_view text) {
  int count = 0;
  while (!text.empty()) {
    ConsumeCellCodePoint(&text);
    ++count;
  }
  return count;
}

std::string_view GetTextCells(std::string_view text, int cells) {
  std::string_view rest = text;
  for (; cells > 0 && !rest.empty(); --cells) {
    ConsumeCellCodePoint(&rest);
  }
  return text.substr(0, text.size() - rest.size());
}

void WriteText(TextContent& content, TextPosition position,
               std::string_view text, uint8_t attributes) {
  if (position.row < 0 || position.row >= content.size.rows) {
    return;
  }
  for (; !text.empty() && position.column < content.size.columns;
       ++position.column) {
    SetCell(content, position, ConsumeCellCodePoint(&text), attributes);
  }
}

void WriteCenteredText(TextContent& content, int row, std::string_view text,
                       uint8_t attributes) {
  const int column = (content.size.columns - GetTextCellCount(text)) / 2;
  WriteText(content, {.column = column, .row = row}, text, attributes);
}

void SetTextAttributes(TextContent& content, int row, uint8_t attributes) {
  if (row < 0 || row >= content.size.rows) {
    return;
  }
  DCHECK_EQ(static_cast<int>(content.cells.size()),
            content.size.columns * content.size.rows);
  const int start = row * content.size.columns;
  for (int column = 0; column < content.size.columns; ++column) {
    content.cells[start + column].attributes = attributes;
  }
}

void WriteTextFrame(TextContent& content, TextPosition position, TextSize size,
                    ViewBorder border) {
  if (border == ViewBorder::kNone) {
    return;
  }
  const FrameCodePoints& frame =
      (border == ViewBorder::kBold ? kBoldFrame : kNormalFrame);
  const int left = position.column - 1;
  const int right = position.column + size.columns;
  const int top = position.row - 1;
  const int bottom = position.row + size.rows;
  SetCell(content, {left, top}, frame.top_left, 0);
  SetCell(content, {right, top}, frame.top_right, 0);
  SetCell(content, {left, bottom}, frame.bottom_left, 0);
  SetCell(content, {right, bottom}, frame.bottom_right, 0);
  for (int column = position.column; column < right; ++column) {
    SetCell(content, {column, top}, frame.horizontal, 0);
    SetCell(content, {column, bottom}, frame.horizontal, 0);
  }
  for (int row = position.row; row < bottom; ++row) {
    SetCell(content, {left, row}, frame.vertical, 0);
    SetCell(content, {right, row}, frame.vertical, 0);
  }
}

//==============================================================================
// View
//==============================================================================

View::View(std::string_view name, ViewPlacement placement, ViewBorder border,
           ViewInput input)
    : name_(name), placement_(placement), border_(border), input_(input) {}

View::~View() {
  CHECK(set_ == nullptr) << "View \"" << name_
                         << "\" destroyed while still in a ViewSet";
}

void View::Update() {}

bool View::TakesKeys() const { return false; }

bool View::HandleKey(uint16_t key) { return false; }

bool View::HandleKeyChange(const KeyChange& change) { return false; }

TextSize View::GetPreferredTextSize(TextSize max) const { return max; }

const ImageContent* View::GetImage() const { return nullptr; }

const TextContent& View::GetText(TextSize size) const {
  if (!text_current_ || text_.size != size) {
    ResetTextContent(text_, size);
    LayOutText(text_);
    DCHECK(text_.size == size &&
           static_cast<int>(text_.cells.size()) == size.columns * size.rows)
        << "LayOutText changed the size of view \"" << name_ << "\"";
    text_current_ = true;
  }
  return text_;
}

void View::Changed() {
  text_current_ = false;
  if (set_ != nullptr) {
    stamp_ = set_->NextStamp();
  }
}

void View::Close() {
  if (set_ != nullptr) {
    set_->SetShown(this, false);
  }
}

void View::OnFocusChange(bool has_focus) {}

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
