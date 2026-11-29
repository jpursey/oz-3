// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_TERM_TELETYPE_VIEW_H_
#define OZ3_OZZY_TERM_TELETYPE_VIEW_H_

#include <deque>
#include <string>
#include <string_view>

#include "oz3/devices/screen/screen.h"
#include "oz3/ozzy/term/console.h"

namespace oz3 {

// The lines a teletype printed, shown in a console as a view the size of the
// console: the lines wrap at the console's width, and the line being printed
// is at the bottom, with the lines before it above, as on a teletype's paper.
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
  // next column that is a multiple of 8. A bell rings at the next Draw. Other
  // characters are dropped.
  void Print(std::string_view output);

  // Returns the text that draws the view in a console of `size`, as
  // DrawConsoleText does: only the rows that changed since the last Draw, or
  // every row, after clearing the console, the first time and whenever the
  // size changes. The console's cursor is at the print position, unless it is
  // above the view. It is empty if nothing changed, and starts with a bell if
  // one was printed since the last Draw.
  std::string Draw(ConsoleSize size);

 private:
  //----------------------------------------------------------------------------
  // Implementation
  //----------------------------------------------------------------------------

  // Returns the view in a console of `size`, which isn't empty.
  ScreenPicture MakePicture(ConsoleSize size) const;

  // The lines, oldest first, and the last is the one being printed, so there is
  // always one. Each holds its columns up to the last printed on.
  std::deque<std::string> lines_;
  int column_ = 0;  // The print position in the last line.

  // Whether a bell was printed, or anything changed the lines or the print
  // position, since the last Draw.
  bool bell_ = false;
  bool changed_ = false;

  // The view last drawn, which is 0 by 0 before the first, so the first is
  // drawn whole.
  ScreenPicture last_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_TERM_TELETYPE_VIEW_H_
