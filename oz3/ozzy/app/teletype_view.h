// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_TELETYPE_VIEW_H_
#define OZ3_OZZY_APP_TELETYPE_VIEW_H_

#include <cstdint>
#include <deque>
#include <string>
#include <string_view>

#include "oz3/ozzy/app/view.h"

namespace oz3 {

// The lines a teletype printed, laid out at any size: the lines wrap at the
// width, and the line being printed is at the bottom, with the lines before it
// above, as on a teletype's paper.
class TeletypeView final {
 public:
  //----------------------------------------------------------------------------
  // Constants
  //----------------------------------------------------------------------------

  // The most lines kept, the line being printed included. The oldest are
  // dropped past it.
  static constexpr int kMaxLines = 1000;

  // The most columns a line has. At the last, each character prints over the
  // one before, as at a teletype's right margin.
  static constexpr int kMaxColumns = 1000;

  //----------------------------------------------------------------------------
  // Construction / Destruction
  //----------------------------------------------------------------------------

  // Starts with nothing printed, at the start of a line.
  TeletypeView();
  TeletypeView(const TeletypeView&) = delete;
  TeletypeView& operator=(const TeletypeView&) = delete;
  ~TeletypeView() = default;

  //----------------------------------------------------------------------------
  // Operations
  //----------------------------------------------------------------------------

  // Prints the teletype's `output` (see Teletype::TakeOutput) as a teletype
  // does: each printable character where the print position is, over what was
  // there, moving it right, and the control characters a teletype acts on. A
  // carriage return moves to the line's start, a line feed to a new line
  // without changing the column, a backspace one column left, and a tab to the
  // next column that is a multiple of 8. A bell rings (see TakeBell). Other
  // characters are dropped.
  void Print(std::string_view output);

  // Returns the number of characters Print printed that changed the lines or
  // the print position, so a host lays them out again only when they change.
  int64_t GetChangeCount() const { return change_count_; }

  // Returns whether a bell was printed since the last call.
  bool TakeBell();

  // Lays out the lines in `content`, at its size, which ResetTextContent has
  // made all spaces with no cursor. The cells have no attributes. The cursor
  // is a focus cursor (kFocus) at the print position, a blinking block, or
  // none if that is above the content.
  void LayOut(TextContent& content) const;

 private:
  //----------------------------------------------------------------------------
  // Implementation
  //----------------------------------------------------------------------------

  // The lines, oldest first, and the last is the one being printed, so there is
  // always one. Each holds its columns up to the last printed on.
  std::deque<std::string> lines_;
  int column_ = 0;  // The print position in the last line.
  int64_t change_count_ = 0;
  bool bell_ = false;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_TELETYPE_VIEW_H_
