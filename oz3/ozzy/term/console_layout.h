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

// Where a view is in a console: the cells its text is laid out in, and for a
// floating view, its own border in the cells around them. The layout frames
// the other areas (see ConsoleFrame).
struct ConsoleViewPlace {
  bool operator==(const ConsoleViewPlace&) const = default;

  const View* view = nullptr;
  TextPosition position;
  TextSize size;
  ViewBorder border = ViewBorder::kNone;
};

// The frame of an area in a console: a line in the cells around its inside
// (`position` and `size`), lines between the views of its split, and its tabs'
// names in its top line. Areas side by side share the line between them.
struct ConsoleFrame {
  bool operator==(const ConsoleFrame&) const = default;

  ViewArea area = ViewArea::kMain;
  TextPosition position;
  TextSize size;

  // Whether the area's views are side by side (in the bottom), or else
  // stacked, and the lines between them, across its inside: the columns of
  // the lines if they are side by side, or else their rows.
  bool side_by_side = false;
  std::vector<int> splits;

  // The names of the area's tabs (see ViewSet::GetTabs), and the selected one,
  // valid until the set changes. The main area has none.
  std::vector<std::string_view> tabs;
  std::string_view selected_tab;

  // Whether the area has focus (see ViewSet::GetFocusArea), so its frame is
  // drawn in double lines.
  bool focused = false;
};

// A console's layout: the frames of its areas, and the places of its views in
// the order they are drawn, the floating views last.
struct ConsoleLayout {
  bool operator==(const ConsoleLayout&) const = default;

  std::vector<ConsoleFrame> frames;
  std::vector<ConsoleViewPlace> places;
};

// Lays out the drawn views of `views` in a console of `size`, by their areas
// (see ViewArea), leaving out a view with no room.
//
// The header's views are stacked from the top row down, and the footer's from
// the bottom row up, each at its preferred height and as wide as the console,
// the footer's first, so in a console too short for them all, the header's get
// fewer rows, or none. While the tool views are hidden (see
// ViewSet::AreToolViewsShown), the main view has the rest of the console,
// unframed.
//
// Otherwise the main view and each of the left, right, and bottom that has
// views to draw are framed in the rows between the header and footer, sharing
// the lines between them. The bottom is across the whole width below the
// others (ViewBottomLayout::kFull), or below the main view only, the left and
// right running from the header to the footer (kBetween). An area wants the
// size its views prefer: the left and right the widest view's width, and the
// bottom the tallest view's height, offered the rows between the header and
// footer, less a frame. Each first gets what it wants, up to a quarter of the
// console's width or height. Whatever the main view doesn't then want of what
// is left goes to the areas that want more, the right before the left. In a
// console too small for the areas' quarters, they get what is left, the right
// before the left, and an area with no room isn't framed. The main view has
// the rest.
//
// The selected tab's views split their area along its length, stacked in the
// left and right and side by side in the bottom, in order, with a line between
// each. Each gets its preferred length, in order while there is room, and
// those that prefer all they are offered share the rest, any odd rows or
// columns going to the first of them. Each is as wide (or as tall, in the
// bottom) as the area.
//
// A floating view is centered at its preferred size, within the console less
// its border.
ConsoleLayout LayOutConsole(const ViewSet& views, ConsoleSize size);

}  // namespace oz3

#endif  // OZ3_OZZY_TERM_CONSOLE_LAYOUT_H_
