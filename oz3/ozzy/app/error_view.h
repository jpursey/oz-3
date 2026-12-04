// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_ERROR_VIEW_H_
#define OZ3_OZZY_APP_ERROR_VIEW_H_

#include <cstdint>
#include <string>
#include <string_view>

#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"

namespace oz3 {

// The error ("error"), with a bold border while it floats, and modal: a
// message, wrapped at most at kMaxColumns, with each line centered. While
// shown, it takes every key, and Enter or Escape closes it (see View::Close).
class ErrorView final : public View {
 public:
  // The widest the error is.
  static constexpr int kMaxColumns = 60;

  ErrorView();

  // Sets the message, which is a change only if it differs. Lines are split at
  // newlines, and wrapped between words where they can be.
  void SetMessage(std::string_view message);

  bool TakesKeys() const override;
  bool HandleKey(uint16_t key) override;

  // The message's size, wrapped at most at kMaxColumns, within `max`.
  TextSize GetPreferredTextSize(TextSize max) const override;

 protected:
  void LayOutText(TextContent& content) const override;

 private:
  std::string message_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_ERROR_VIEW_H_
