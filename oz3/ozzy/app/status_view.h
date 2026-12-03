// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_STATUS_VIEW_H_
#define OZ3_OZZY_APP_STATUS_VIEW_H_

#include <string>
#include <string_view>

#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"

namespace oz3 {

// The status ("status"), above the main view in one row: its text on the
// left, cut at its width, and the whole row in inverse.
class StatusView final : public View {
 public:
  StatusView();

  // Sets the text, which is a change only if it differs.
  void SetText(std::string_view text);

  // One row, as wide as `max`.
  TextSize GetPreferredTextSize(TextSize max) const override;

 protected:
  void LayOutText(TextContent& content) const override;

 private:
  std::string text_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_STATUS_VIEW_H_
