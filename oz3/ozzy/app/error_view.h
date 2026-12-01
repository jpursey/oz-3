// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_ERROR_VIEW_H_
#define OZ3_OZZY_APP_ERROR_VIEW_H_

#include <cstdint>
#include <string>
#include <string_view>

#include "oz3/ozzy/app/view.h"

namespace oz3 {

// The error ("error"), floating with a bold border, and modal: a message,
// wrapped at most at kMaxColumns, with each line centered. While shown, it
// takes every key, and Enter or Escape dismisses it.
class ErrorView final : public View {
 public:
  // The widest the error is.
  static constexpr int kMaxColumns = 60;

  ErrorView();

  // Sets the message, which is a change only if it differs. Lines are split at
  // newlines, and wrapped between words where they can be.
  void SetMessage(std::string_view message);

  // Returns whether Enter or Escape dismissed the error since the last call.
  // The app hides it.
  bool TakeDismissed();

  bool TakesKeys() const override;
  bool HandleKey(uint16_t key) override;

  // The message's size, wrapped at most at kMaxColumns, within `max`.
  TextSize GetPreferredTextSize(TextSize max) const override;

 protected:
  void LayOutText(TextContent& content) const override;

 private:
  std::string message_;
  bool dismissed_ = false;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_ERROR_VIEW_H_
