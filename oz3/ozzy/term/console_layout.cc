// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/term/console_layout.h"

#include <algorithm>
#include <vector>

#include "oz3/ozzy/term/console.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_set.h"

namespace oz3 {

namespace {

// The rows of the console the tiled views haven't taken, from `top` to before
// `bottom`.
struct FreeRows {
  int top = 0;
  int bottom = 0;
};

// Returns the cells `border` takes on each side.
int GetBorderCells(ViewBorder border) {
  return border == ViewBorder::kNone ? 0 : 1;
}

// Returns the size `view` prefers within `max`, cut to it.
TextSize GetPreferredSize(const View& view, TextSize max) {
  const TextSize preferred = view.GetPreferredTextSize(max);
  return {.columns = std::clamp(preferred.columns, 0, max.columns),
          .rows = std::clamp(preferred.rows, 0, max.rows)};
}

// Places `view` in the free rows, inside `border`, at its preferred height,
// below the others if `below` or else above them, a console's `columns` wide.
// Adds its place to `places`, unless there is no room for it.
void PlaceTiled(const View* view, ViewBorder border, bool below, int columns,
                FreeRows& rows, std::vector<ConsoleViewPlace>& places) {
  const int cells = GetBorderCells(border);
  const TextSize max = {.columns = columns - 2 * cells,
                        .rows = rows.bottom - rows.top - 2 * cells};
  if (max.columns <= 0 || max.rows <= 0) {
    return;
  }
  const int height = GetPreferredSize(*view, max).rows;
  if (height == 0) {
    return;
  }
  int row = 0;
  if (below) {
    rows.bottom -= height + 2 * cells;
    row = rows.bottom + cells;
  } else {
    row = rows.top + cells;
    rows.top += height + 2 * cells;
  }
  places.push_back({.view = view,
                    .position = {.column = cells, .row = row},
                    .size = {.columns = max.columns, .rows = height},
                    .border = border});
}

// Places `view` centered in the area of the console's rows from `top` of
// `rows`, a console's `columns` wide, less its border: at its preferred size
// if `preferred`, or else the whole area. Adds its place to `places`, unless
// there is no room for it.
void PlaceCentered(const View* view, ViewBorder border, int top, int rows,
                   int columns, bool preferred,
                   std::vector<ConsoleViewPlace>& places) {
  const int cells = GetBorderCells(border);
  const TextSize max = {.columns = columns - 2 * cells,
                        .rows = rows - 2 * cells};
  if (max.columns <= 0 || max.rows <= 0) {
    return;
  }
  const TextSize area = preferred ? GetPreferredSize(*view, max) : max;
  if (area.columns <= 0 || area.rows <= 0) {
    return;
  }
  places.push_back(
      {.view = view,
       .position = {.column = (max.columns - area.columns) / 2 + cells,
                    .row = top + (max.rows - area.rows) / 2 + cells},
       .size = area,
       .border = border});
}

}  // namespace

std::vector<ConsoleViewPlace> LayOutConsole(const ViewSet& views,
                                            ConsoleSize size) {
  std::vector<ConsoleViewPlace> places;
  FreeRows rows = {.top = 0, .bottom = size.rows};

  // The left, right, and bottom are framed, as the layout frames them, and
  // the header and footer never are.
  for (const ViewArea area : {ViewArea::kFooter, ViewArea::kBottom,
                              ViewArea::kRight, ViewArea::kLeft}) {
    const ViewBorder border =
        IsTabbedArea(area) ? ViewBorder::kNormal : ViewBorder::kNone;
    const std::vector<const View*> drawn = views.GetDrawnIn(area);
    for (auto it = drawn.rbegin(); it != drawn.rend(); ++it) {
      PlaceTiled(*it, border, /*below=*/true, size.columns, rows, places);
    }
  }
  for (const View* view : views.GetDrawnIn(ViewArea::kHeader)) {
    PlaceTiled(view, ViewBorder::kNone, /*below=*/false, size.columns, rows,
               places);
  }
  for (const View* view : views.GetDrawnIn(ViewArea::kMain)) {
    PlaceCentered(view, ViewBorder::kNone, rows.top, rows.bottom - rows.top,
                  size.columns, /*preferred=*/false, places);
  }
  for (const View* view : views.GetDrawnIn(ViewArea::kFloating)) {
    PlaceCentered(view, view->GetBorder(), 0, size.rows, size.columns,
                  /*preferred=*/true, places);
  }
  return places;
}

}  // namespace oz3
