// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_LOG_VIEW_H_
#define OZ3_OZZY_APP_LOG_VIEW_H_

#include <cstdint>
#include <deque>
#include <string>
#include <string_view>

#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"

namespace oz3 {

// The log ("log"), below the main view with a normal border: what commands say
// and what the app does, the newest lines at the bottom, wrapped at its width.
// While it has focus, Up, Down, PageUp, PageDown, Home, and End scroll it a
// line or a page at a time, or to its oldest or newest line.
class LogView final : public View {
 public:
  // The most lines the log keeps: adding more drops the oldest.
  static constexpr int kMaxLines = 1000;

  LogView();

  // Adds each line of `text` (split at newlines) to the end of the log, which
  // scrolls it to the bottom.
  void AddLines(std::string_view text);

  bool TakesKeys() const override;
  bool HandleKey(uint16_t key) override;

  // A third of the rows of `max`, and at least 3 rows, within `max`.
  TextSize GetPreferredTextSize(TextSize max) const override;

 protected:
  void LayOutText(TextContent& content) const override;

 private:
  // Returns the most lines the log can be scrolled back at `size` with the
  // view still full.
  int GetMaxScroll(TextSize size) const;

  std::deque<std::string> lines_;
  int scroll_ = 0;  // Lines back from the newest one at the bottom.
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_LOG_VIEW_H_
