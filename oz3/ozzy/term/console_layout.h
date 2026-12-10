// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_TERM_CONSOLE_LAYOUT_H_
#define OZ3_OZZY_TERM_CONSOLE_LAYOUT_H_

#include <string_view>
#include <vector>

#include "oz3/ozzy/term/console.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_set.h"

namespace oz3 {

// Where a view is in a console: the cells of its text, and for a floating
// view, the border it draws around them.
struct ConsoleViewPlace {
  bool operator==(const ConsoleViewPlace&) const = default;

  const View* view = nullptr;
  TextPosition position;
  TextSize size;
  ViewBorder border = ViewBorder::kNone;
};

// A line between two of an area's views: its column if they are side by side,
// or else its row, and the title to write in it, which is that of the view
// below it (see ViewPlacement), valid until the set changes. A line between
// views side by side has none.
struct ConsoleSplit {
  bool operator==(const ConsoleSplit&) const = default;

  int at = 0;
  std::string_view title;
};

// The frame of an area, in the cells around its inside (`position` and
// `size`).
struct ConsoleFrame {
  bool operator==(const ConsoleFrame&) const = default;

  ViewArea area = ViewArea::kMain;
  TextPosition position;
  TextSize size;

  // The lines between the area's views, and whether they are side by side.
  bool side_by_side = false;
  std::vector<ConsoleSplit> splits;

  // The area's tabs and the selected one, valid until the set changes.
  std::vector<std::string_view> tabs;
  std::string_view selected_tab;

  // Whether the area has focus, and if so, which part of its inside does: the
  // focused view's, counting the parts its splits make from 0, or -1 for all
  // of it.
  bool focused = false;
  int focus_part = -1;
};

// A console's layout: its areas' frames, and its views' places in drawing
// order.
struct ConsoleLayout {
  bool operator==(const ConsoleLayout&) const = default;

  std::vector<ConsoleFrame> frames;
  std::vector<ConsoleViewPlace> places;
};

// Lays out the drawn views of `views` by their areas in a console of `size`,
// leaving out any view with no room. Only floating views, placed last, overlap
// others.
ConsoleLayout LayOutConsole(const ViewSet& views, ConsoleSize size);

}  // namespace oz3

#endif  // OZ3_OZZY_TERM_CONSOLE_LAYOUT_H_
