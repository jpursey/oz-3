// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/term/console_layout.h"

#include <algorithm>
#include <vector>

#include "absl/types/span.h"
#include "oz3/ozzy/term/console.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"

namespace oz3 {

namespace {

// Returns the cells `view`'s border takes on each side.
int GetBorderCells(const View& view) {
  return view.GetBorder() == ViewBorder::kNone ? 0 : 1;
}

// Returns the size `view` prefers within `max`, cut to it.
TextSize GetPreferredSize(const View& view, TextSize max) {
  const TextSize preferred = view.GetPreferredTextSize(max);
  return {.columns = std::clamp(preferred.columns, 0, max.columns),
          .rows = std::clamp(preferred.rows, 0, max.rows)};
}

// Returns the place of `view` centered in the area of the console's rows from
// `top` of `rows`, a console's `columns` wide, less its border: at its
// preferred size if `preferred`, or else the whole area. It has no view if
// there is no room.
ConsoleViewPlace PlaceCentered(const View* view, int top, int rows, int columns,
                               bool preferred) {
  const int border = GetBorderCells(*view);
  const TextSize max = {.columns = columns - 2 * border,
                        .rows = rows - 2 * border};
  if (max.columns <= 0 || max.rows <= 0) {
    return {};
  }
  const TextSize area = preferred ? GetPreferredSize(*view, max) : max;
  if (area.columns <= 0 || area.rows <= 0) {
    return {};
  }
  return {.view = view,
          .position = {.column = (max.columns - area.columns) / 2 + border,
                       .row = top + (max.rows - area.rows) / 2 + border},
          .size = area};
}

}  // namespace

std::vector<ConsoleViewPlace> LayOutConsole(absl::Span<const View* const> views,
                                            ConsoleSize size) {
  const int count = static_cast<int>(views.size());
  std::vector<ConsoleViewPlace> places(count);

  // The rows from `top` to `bottom` are those the tiled views left so far.
  int top = 0;
  int bottom = size.rows;
  for (const ViewPlacement placement :
       {ViewPlacement::kBelow, ViewPlacement::kAbove}) {
    for (int index = count - 1; index >= 0; --index) {
      const View* const view = views[index];
      if (view->GetPlacement() != placement) {
        continue;
      }
      const int border = GetBorderCells(*view);
      const TextSize max = {.columns = size.columns - 2 * border,
                            .rows = bottom - top - 2 * border};
      if (max.columns <= 0 || max.rows <= 0) {
        continue;
      }
      const int rows = GetPreferredSize(*view, max).rows;
      if (rows == 0) {
        continue;
      }
      int row = 0;
      if (placement == ViewPlacement::kBelow) {
        bottom -= rows + 2 * border;
        row = bottom + border;
      } else {
        row = top + border;
        top += rows + 2 * border;
      }
      places[index] = {.view = view,
                       .position = {.column = border, .row = row},
                       .size = {.columns = max.columns, .rows = rows}};
    }
  }

  for (int index = 0; index < count; ++index) {
    const View* const view = views[index];
    if (view->GetPlacement() == ViewPlacement::kMain) {
      places[index] =
          PlaceCentered(view, top, bottom - top, size.columns, false);
    } else if (view->GetPlacement() == ViewPlacement::kFloating) {
      places[index] = PlaceCentered(view, 0, size.rows, size.columns, true);
    }
  }

  std::erase_if(places, [](const ConsoleViewPlace& place) {
    return place.view == nullptr;
  });
  return places;
}

}  // namespace oz3
