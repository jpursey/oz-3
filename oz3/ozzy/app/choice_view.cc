// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/choice_view.h"

#include <algorithm>
#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/status/statusor.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/ui/movement.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"

namespace oz3 {

//==============================================================================
// ChoiceHandle
//==============================================================================

ChoiceHandle::ChoiceHandle(ChoiceHandle&& other) noexcept
    : view_(std::exchange(other.view_, nullptr)), id_(other.id_) {}

ChoiceHandle& ChoiceHandle::operator=(ChoiceHandle&& other) noexcept {
  if (this != &other) {
    Cancel();
    view_ = std::exchange(other.view_, nullptr);
    id_ = other.id_;
  }
  return *this;
}

ChoiceHandle::~ChoiceHandle() { Cancel(); }

void ChoiceHandle::Cancel() {
  if (view_ != nullptr) {
    view_->Cancel(id_);
  }
}

//==============================================================================
// ChoiceView
//==============================================================================

ChoiceView::ChoiceView()
    : View("choice", ViewBorder::kBold, ViewInput::kModal) {}

ChoiceHandle ChoiceView::SetChoice(std::string_view question,
                                   std::vector<std::string> options,
                                   ChoiceCallback on_choose) {
  question_ = question;
  options_ = std::move(options);
  on_choose_ = std::move(on_choose);
  chosen_.reset();
  selected_ = 0;
  top_ = 0;
  Changed();
  return ChoiceHandle(this, ++id_);
}

std::optional<absl::StatusOr<std::string>> ChoiceView::RunChosen() {
  if (!chosen_.has_value()) {
    return std::nullopt;
  }
  const int chosen = *std::exchange(chosen_, std::nullopt);
  ChoiceCallback on_choose = std::exchange(on_choose_, nullptr);
  return on_choose(chosen);
}

void ChoiceView::Cancel(int id) {
  if (id == id_ && on_choose_ != nullptr) {
    DropChoice();
  }
}

void ChoiceView::DropChoice() {
  on_choose_ = nullptr;
  chosen_.reset();
  Close();
}

bool ChoiceView::TakesKeys() const { return true; }

bool ChoiceView::HandleKey(uint16_t key) {
  if (!IsOpen()) {
    return true;
  }
  if (key == kKeyEnter) {
    chosen_ = selected_;
    Close();
    return true;
  }
  if (key == kKeyEscape) {
    DropChoice();
    return true;
  }
  const Movement movement = GetMovement(key);
  if (movement == Movement::kNone) {
    return true;
  }
  const int count = static_cast<int>(options_.size());
  const int rows = GetOptionRows(GetLaidOutSize().rows);
  const int selected = ApplyMovement(selected_, movement, rows, count - 1);
  if (selected != selected_) {
    selected_ = selected;
    top_ = KeepInView(top_, selected_, rows, count);
    Changed();
  }
  return true;
}

TextSize ChoiceView::GetPreferredTextSize(TextSize max) const {
  // The options are indented a cell.
  int columns = GetTextCellCount(question_);
  for (const std::string& option : options_) {
    columns = std::max(columns, GetTextCellCount(option) + 1);
  }
  return {.columns = std::min({columns, kMaxColumns, max.columns}),
          .rows = std::min(static_cast<int>(options_.size()) + 1, max.rows)};
}

int ChoiceView::GetOptionRows(int rows) { return std::max(rows - 1, 1); }

void ChoiceView::LayOutText(TextContent& content) const {
  WriteText(content, {.column = 0, .row = 0}, question_);
  const int count = static_cast<int>(options_.size());
  const int rows = GetOptionRows(content.size.rows);
  const int top = KeepInView(top_, selected_, rows, count);
  for (int row = 1; row < content.size.rows && top + row - 1 < count; ++row) {
    const int option = top + row - 1;
    WriteText(content, {.column = 1, .row = row}, options_[option]);
    if (option == selected_) {
      SetTextAttributes(content, row, kTextInverse);
    }
  }
}

}  // namespace oz3
