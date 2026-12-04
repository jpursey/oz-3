// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_TERM_CONSOLE_LAYOUT_H_
#define OZ3_OZZY_TERM_CONSOLE_LAYOUT_H_

#include <vector>

#include "oz3/ozzy/term/console.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_set.h"

namespace oz3 {

// Where a view is in a console: the area its text is laid out in, with its
// border, if it has one, in the cells around the area.
struct ConsoleViewPlace {
  bool operator==(const ConsoleViewPlace&) const = default;

  const View* view = nullptr;
  TextPosition position;
  TextSize size;
  ViewBorder border = ViewBorder::kNone;
};

// Places the drawn views of `views` in a console of `size`, by their areas
// (see ViewArea). Returns their places in the order they are drawn, the tiled
// views first, leaving out a view with no room.
//
// The views are tiled above and below the main view, each as wide as the
// console, less its border, and each area's views stacked in their order, the
// first at the top. The footer's views take their preferred heights from the
// bottom row up, then the views of the bottom, right, and left, each framed,
// and then the header's views from the top row down, so the views furthest
// from the main view are placed first. Each is offered the rows those placed
// before it left, so in a console too short for them all, those placed last
// get fewer rows, or none. The main view gets the rows left between them. A
// floating view is centered at its preferred size, within the console less
// its border.
std::vector<ConsoleViewPlace> LayOutConsole(const ViewSet& views,
                                            ConsoleSize size);

}  // namespace oz3

#endif  // OZ3_OZZY_TERM_CONSOLE_LAYOUT_H_
