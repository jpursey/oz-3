// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/status_view.h"

#include <algorithm>
#include <string_view>

namespace oz3 {

StatusView::StatusView()
    : View("status", ViewPlacement::kAbove, ViewBorder::kNone) {}

void StatusView::SetText(std::string_view text) {
  if (text != text_) {
    text_ = text;
    Changed();
  }
}

TextSize StatusView::GetPreferredTextSize(TextSize max) const {
  return {.columns = max.columns, .rows = std::min(max.rows, 1)};
}

void StatusView::LayOutText(TextContent& content) const {
  WriteText(content, {}, text_);
  SetTextAttributes(content, 0, kTextInverse);
}

}  // namespace oz3
