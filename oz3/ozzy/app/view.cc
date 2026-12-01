// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/view.h"

#include <optional>
#include <string>
#include <string_view>
#include <utility>

#include "absl/log/check.h"
#include "gb/base/unicode.h"

namespace oz3 {

namespace {

// The text of a byte that isn't valid UTF-8: U+FFFD, the replacement
// character.
constexpr std::string_view kReplacementText = "\xEF\xBF\xBD";

// The box characters of a frame, for kNormal and kBold.
struct FrameText {
  std::string_view top_left;
  std::string_view top_right;
  std::string_view bottom_left;
  std::string_view bottom_right;
  std::string_view horizontal;
  std::string_view vertical;
};
constexpr FrameText kNormalFrame = {"┌", "┐", "└", "┘", "─", "│"};
constexpr FrameText kBoldFrame = {"╔", "╗", "╚", "╝", "═", "║"};

// Removes the first cell's text from the front of `text`, and returns it: one
// code point, or the replacement character for a byte that isn't valid UTF-8.
std::string_view ConsumeCellText(std::string_view* text) {
  const std::string_view start = *text;
  if (gb::ConsumeCodePoint(text).has_value()) {
    return start.substr(0, start.size() - text->size());
  }
  text->remove_prefix(1);
  return kReplacementText;
}

// Returns the number of cells `text` takes.
int GetCellCount(std::string_view text) {
  int count = 0;
  while (!text.empty()) {
    ConsumeCellText(&text);
    ++count;
  }
  return count;
}

// Returns the cell at `position`, or null if it is outside the content.
TextCell* GetCell(TextContent& content, TextPosition position) {
  if (position.column < 0 || position.column >= content.size.columns ||
      position.row < 0 || position.row >= content.size.rows) {
    return nullptr;
  }
  return &content.cells[position.row * content.size.columns + position.column];
}

void SetFrameCell(TextContent& content, TextPosition position,
                  std::string_view text) {
  TextCell* cell = GetCell(content, position);
  if (cell != nullptr) {
    cell->text = text;
    cell->attributes = 0;
  }
}

}  // namespace

//==============================================================================
// Writing text content
//==============================================================================

TextContent MakeTextContent(TextSize size) {
  CHECK(size.columns >= 0 && size.rows >= 0);
  TextContent content;
  content.size = size;
  content.cells.resize(size.columns * size.rows);
  return content;
}

void WriteText(TextContent& content, TextPosition position,
               std::string_view text, uint8_t attributes) {
  if (position.row < 0 || position.row >= content.size.rows) {
    return;
  }
  for (; !text.empty() && position.column < content.size.columns;
       ++position.column) {
    const std::string_view cell_text = ConsumeCellText(&text);
    TextCell* cell = GetCell(content, position);
    if (cell != nullptr) {
      cell->text = cell_text;
      cell->attributes = attributes;
    }
  }
}

void WriteCenteredText(TextContent& content, int row, std::string_view text,
                       uint8_t attributes) {
  const int column = (content.size.columns - GetCellCount(text)) / 2;
  WriteText(content, {.column = column, .row = row}, text, attributes);
}

void SetTextAttributes(TextContent& content, int row, uint8_t attributes) {
  if (row < 0 || row >= content.size.rows) {
    return;
  }
  for (int column = 0; column < content.size.columns; ++column) {
    content.cells[row * content.size.columns + column].attributes = attributes;
  }
}

void WriteTextFrame(TextContent& content, TextPosition position, TextSize size,
                    ViewBorder border) {
  if (border == ViewBorder::kNone) {
    return;
  }
  const FrameText& frame =
      (border == ViewBorder::kBold ? kBoldFrame : kNormalFrame);
  const int left = position.column - 1;
  const int right = position.column + size.columns;
  const int top = position.row - 1;
  const int bottom = position.row + size.rows;
  SetFrameCell(content, {left, top}, frame.top_left);
  SetFrameCell(content, {right, top}, frame.top_right);
  SetFrameCell(content, {left, bottom}, frame.bottom_left);
  SetFrameCell(content, {right, bottom}, frame.bottom_right);
  for (int column = position.column; column < right; ++column) {
    SetFrameCell(content, {column, top}, frame.horizontal);
    SetFrameCell(content, {column, bottom}, frame.horizontal);
  }
  for (int row = position.row; row < bottom; ++row) {
    SetFrameCell(content, {left, row}, frame.vertical);
    SetFrameCell(content, {right, row}, frame.vertical);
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

void View::Changed() {
  if (set_ != nullptr) {
    stamp_ = set_->NextStamp();
  }
}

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
  if (focus_ == view) {
    focus_ = FindNextFocus(view, /*backward=*/false);
  }
  std::erase_if(entries_,
                [view](const Entry& entry) { return entry.view == view; });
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
  if (!shown && focus_ == view) {
    focus_ = FindNextFocus(view, /*backward=*/false);
  }
  NextStamp();
}

void ViewSet::SetFocus(View* view) {
  if (view != nullptr) {
    const int index = FindIndex(view);
    CHECK(index >= 0 && entries_[index].shown)
        << "Focus must be on a shown view in this ViewSet";
  }
  if (focus_ == view) {
    return;
  }
  focus_ = view;
  NextStamp();
}

void ViewSet::FocusNext(bool backward) {
  View* next = FindNextFocus(focus_, backward);
  if (next != nullptr) {
    SetFocus(next);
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
    const Entry& entry = entries_[(next + 2 * count) % count];
    if (entry.view != from && entry.shown && entry.view->TakesKeys()) {
      return entry.view;
    }
  }
  return nullptr;
}

View* ViewSet::GetModalView() const {
  for (auto it = entries_.rbegin(); it != entries_.rend(); ++it) {
    if (it->shown && it->view->IsModal()) {
      return it->view;
    }
  }
  return nullptr;
}

bool ViewSet::HandleKey(uint16_t key) {
  if (View* modal = GetModalView(); modal != nullptr) {
    return modal->HandleKey(key);
  }
  if (focus_ != nullptr && focus_->TakesKeys()) {
    return focus_->HandleKey(key);
  }
  return false;
}

bool ViewSet::HandleKeyChange(const KeyChange& change) {
  if (View* modal = GetModalView(); modal != nullptr) {
    return modal->HandleKeyChange(change);
  }
  if (focus_ != nullptr && focus_->TakesKeys()) {
    return focus_->HandleKeyChange(change);
  }
  return false;
}

void ViewSet::Update() {
  for (const Entry& entry : entries_) {
    entry.view->Update();
  }
}

std::vector<const View*> ViewSet::GetShown() const {
  std::vector<const View*> shown;
  for (const Entry& entry : entries_) {
    if (entry.shown) {
      shown.push_back(entry.view);
    }
  }
  return shown;
}

const View* ViewSet::GetInputView() const {
  if (const View* modal = GetModalView(); modal != nullptr) {
    return modal;
  }
  return focus_;
}

}  // namespace oz3
