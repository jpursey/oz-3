// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_TERM_CONSOLE_LAYOUT_H_
#define OZ3_OZZY_TERM_CONSOLE_LAYOUT_H_

#include <vector>

#include "absl/types/span.h"
#include "oz3/ozzy/term/console.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"

namespace oz3 {

// Where a view is in a console: the area its text is laid out in, with its
// border, if it has one, in the cells around the area.
struct ConsoleViewPlace {
  bool operator==(const ConsoleViewPlace&) const = default;

  const View* view = nullptr;
  TextPosition position;
  TextSize size;
};

// Places `views`, the shown views bottom up (see ViewSet::GetDrawn), in a
// console of `size`, as a tiling window manager does (see ViewPlacement).
// Returns their places in the same order, leaving out a view with no room.
//
// Each view is as wide as the console, less its border. The views below the
// main view take their preferred heights from the bottom row up, and then
// those above it from the top row down, each starting with the last in
// `views`, which is the furthest from the main view. Each is offered the rows
// those placed before it left, so in a console too short for them all, those
// placed last get fewer rows, or none. The main view gets the rows left
// between them. A floating view is centered at its preferred size, within the
// console less its border.
std::vector<ConsoleViewPlace> LayOutConsole(absl::Span<const View* const> views,
                                            ConsoleSize size);

}  // namespace oz3

#endif  // OZ3_OZZY_TERM_CONSOLE_LAYOUT_H_
