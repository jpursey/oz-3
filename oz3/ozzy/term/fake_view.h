// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_TERM_FAKE_VIEW_H_
#define OZ3_OZZY_TERM_FAKE_VIEW_H_

#include <algorithm>
#include <cstdint>
#include <optional>
#include <string_view>

#include "oz3/devices/screen/screen.h"
#include "oz3/ozzy/app/view.h"

namespace oz3 {

// A view for tests, whose text is one character in every cell, and a cursor of
// any mode if one is set, and which prefers the size a test sets. It takes
// every key, and drops it.
class FakeView final : public View {
 public:
  FakeView(std::string_view name, ViewPlacement placement,
           ViewBorder border = ViewBorder::kNone,
           ViewInput input = ViewInput::kFocused)
      : View(name, placement, border, input) {}

  // Sets the character every cell holds, and its attributes.
  void SetFill(char32_t code_point, uint8_t attributes = 0) {
    fill_ = {.code_point = code_point, .attributes = attributes};
    Changed();
  }

  // Sets the size the view prefers, which is cut to the size it is offered.
  // By default it is the size offered.
  void SetPreferredSize(std::optional<TextSize> size) {
    preferred_size_ = size;
  }

  // Sets the cursor, which is none (kNone) if `cursor` is.
  void SetCursor(std::optional<TextPosition> cursor,
                 TextCursorMode mode = TextCursorMode::kFocus,
                 ScreenCursorStyle style = ScreenCursorStyle::kBlock) {
    cursor_ = cursor;
    cursor_mode_ = mode;
    cursor_style_ = style;
    Changed();
  }

  // Returns the size the view was last offered as its preferred size's most.
  TextSize GetOffered() const { return offered_; }

  bool TakesKeys() const override { return true; }
  bool HandleKey(uint16_t key) override { return true; }

  TextSize GetPreferredTextSize(TextSize max) const override {
    offered_ = max;
    if (!preferred_size_.has_value()) {
      return max;
    }
    return {.columns = std::min(preferred_size_->columns, max.columns),
            .rows = std::min(preferred_size_->rows, max.rows)};
  }

 protected:
  void LayOutText(TextContent& content) const override {
    std::fill(content.cells.begin(), content.cells.end(), fill_);
    if (cursor_.has_value()) {
      content.cursor_mode = cursor_mode_;
      content.cursor = *cursor_;
      content.cursor_style = cursor_style_;
    }
  }

 private:
  TextCell fill_ = {.code_point = U'.'};
  std::optional<TextSize> preferred_size_;
  std::optional<TextPosition> cursor_;
  TextCursorMode cursor_mode_ = TextCursorMode::kNone;
  ScreenCursorStyle cursor_style_ = ScreenCursorStyle::kBlock;
  mutable TextSize offered_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_TERM_FAKE_VIEW_H_
