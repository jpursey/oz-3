// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/term/console_layout.h"

#include <algorithm>
#include <optional>
#include <utility>
#include <vector>

#include "absl/types/span.h"
#include "oz3/ozzy/term/console.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_set.h"

namespace oz3 {

namespace {

// The rows of the console the header and footer haven't taken, from `top` to
// before `bottom`.
struct FreeRows {
  int top = 0;
  int bottom = 0;
};

// Returns the size `view` prefers within `max`, cut to it.
TextSize GetPreferredSize(const View& view, TextSize max) {
  const TextSize preferred = view.GetPreferredTextSize(max);
  return {.columns = std::clamp(preferred.columns, 0, max.columns),
          .rows = std::clamp(preferred.rows, 0, max.rows)};
}

// Returns the most columns and the most rows any of `drawn` prefers within
// `max`, or none if `drawn` is empty.
TextSize GetLargestPreferredSize(absl::Span<const View* const> drawn,
                                 TextSize max) {
  TextSize largest;
  for (const View* view : drawn) {
    const TextSize preferred = GetPreferredSize(*view, max);
    largest.columns = std::max(largest.columns, preferred.columns);
    largest.rows = std::max(largest.rows, preferred.rows);
  }
  return largest;
}

// Places `view` in the free rows at its preferred height, below the others if
// `below` or else above them, a console's `columns` wide. Adds its place to
// `places`, unless there is no room for it.
void PlaceStacked(const View* view, bool below, int columns, FreeRows& rows,
                  std::vector<ConsoleViewPlace>& places) {
  const TextSize max = {.columns = columns, .rows = rows.bottom - rows.top};
  if (max.columns <= 0 || max.rows <= 0) {
    return;
  }
  const int height = GetPreferredSize(*view, max).rows;
  if (height == 0) {
    return;
  }
  int row = 0;
  if (below) {
    rows.bottom -= height;
    row = rows.bottom;
  } else {
    row = rows.top;
    rows.top += height;
  }
  places.push_back({.view = view,
                    .position = {.row = row},
                    .size = {.columns = columns, .rows = height}});
}

// Divides `cells`, a console's width or the height between its header and
// footer, between the main view and the areas beside it along them, each
// framed with the lines between them shared. `wanted` is what each area wants
// (0 for an area with no views to draw), with the area that gets more first
// before the other, and `given` is set to what each gets (0 for an area not
// framed). Returns what the main view gets, which is at most 0 if there is no
// room for it inside its frame.
int DivideSpace(int cells, int quarter, int main_preferred,
                absl::Span<const int> wanted, absl::Span<int> given) {
  std::vector<int> framed(wanted.begin(), wanted.end());
  const int count = static_cast<int>(framed.size());
  while (true) {
    // The main view's frame takes two lines, and each area framed beside it
    // one more.
    int space = cells - 2;
    int total = 0;
    for (int index = 0; index < count; ++index) {
      if (framed[index] > 0) {
        --space;
      }
      given[index] = std::min(framed[index], quarter);
      total += given[index];
    }
    const int main_cells = space - total;
    if (main_cells > main_preferred) {
      int extra = main_cells - main_preferred;
      for (int index = 0; index < count; ++index) {
        const int more = std::min(extra, framed[index] - given[index]);
        given[index] += more;
        extra -= more;
      }
    } else if (main_cells < 1) {
      // The main view keeps a cell, taken from the areas that get more last.
      int deficit = std::min(1 - main_cells, total);
      for (int index = count - 1; index >= 0; --index) {
        const int less = std::min(deficit, given[index]);
        given[index] -= less;
        deficit -= less;
      }
    }

    // An area with no room isn't framed, which frees its line.
    bool dropped = false;
    for (int index = 0; index < count; ++index) {
      if (framed[index] > 0 && given[index] <= 0) {
        framed[index] = 0;
        dropped = true;
      }
    }
    if (!dropped) {
      for (const int size : given) {
        space -= size;
      }
      return space;
    }
  }
}

// Returns the length of each of `views` split side by side if `side_by_side`
// or else stacked, in an area of `size`, with a line between each.
std::vector<int> GetSplitLengths(absl::Span<const View* const> views,
                                 TextSize size, bool side_by_side) {
  const int count = static_cast<int>(views.size());
  std::vector<int> lengths(count);
  // Each view is offered the area, less the lines between them.
  TextSize max = size;
  int space = 0;
  if (side_by_side) {
    space = size.columns - (count - 1);
    max.columns = space;
  } else {
    space = size.rows - (count - 1);
    max.rows = space;
  }
  if (space <= 0) {
    return lengths;
  }

  // Each view that doesn't prefer all it is offered gets what it prefers while
  // there is room, and those that do share the rest (marked by -1 here).
  int fixed = 0;
  int fillers = 0;
  for (int index = 0; index < count; ++index) {
    const TextSize preferred = GetPreferredSize(*views[index], max);
    const int length = side_by_side ? preferred.columns : preferred.rows;
    if (length >= space) {
      lengths[index] = -1;
      ++fillers;
    } else {
      lengths[index] = std::min(length, space - fixed);
      fixed += lengths[index];
    }
  }
  const int rest = space - fixed;
  int filler = 0;
  for (int& length : lengths) {
    if (length < 0) {
      length = rest / fillers;
      if (filler < rest % fillers) {
        ++length;
      }
      ++filler;
    }
  }
  return lengths;
}

// Splits `frame`'s inside between `drawn`, views of `views`, side by side or
// stacked as the frame says, adding a place for each that has room to `places`,
// and the lines between them to the frame's splits, with their titles. A view
// with no room has no line either, which goes to the others. If the frame is
// focused, its focused part becomes the focused view's, where it has a place.
void SplitArea(const ViewSet& views, absl::Span<const View* const> drawn,
               ConsoleFrame& frame, std::vector<ConsoleViewPlace>& places) {
  const bool side_by_side = frame.side_by_side;
  std::vector<const View*> split(drawn.begin(), drawn.end());
  std::vector<int> lengths;
  while (!split.empty()) {
    lengths = GetSplitLengths(split, frame.size, side_by_side);
    std::vector<const View*> placed;
    for (int index = 0; index < static_cast<int>(split.size()); ++index) {
      if (lengths[index] > 0) {
        placed.push_back(split[index]);
      }
    }
    if (placed.size() == split.size()) {
      break;
    }
    split = std::move(placed);
  }

  const int count = static_cast<int>(split.size());
  const int begin = side_by_side ? frame.position.column : frame.position.row;
  const int end = begin + (side_by_side ? frame.size.columns : frame.size.rows);
  int at = begin;
  for (int index = 0; index < count; ++index) {
    const int length = lengths[index];
    if (index > 0) {
      frame.splits.push_back(at);
      frame.split_titles.push_back(views.GetPlacement(split[index]).title);
      ++at;
    }
    ConsoleViewPlace place = {
        .view = split[index], .position = frame.position, .size = frame.size};
    if (side_by_side) {
      place.position.column = at;
      place.size.columns = length;
    } else {
      place.position.row = at;
      place.size.rows = length;
    }
    places.push_back(place);
    if (frame.focused && split[index] == views.GetFocus()) {
      // The last view's part runs to the frame, past any room it leaves.
      int part = length;
      if (index + 1 == count) {
        part = end - at;
      }
      frame.focus_position = place.position;
      frame.focus_size = place.size;
      if (side_by_side) {
        frame.focus_size.columns = part;
      } else {
        frame.focus_size.rows = part;
      }
    }
    at += length;
  }
}

// Places `view` centered in a console of `size`, at its preferred size, inside
// its border. Adds its place to `places`, unless there is no room for it.
void PlaceFloating(const View* view, ConsoleSize size,
                   std::vector<ConsoleViewPlace>& places) {
  const ViewBorder border = view->GetBorder();
  const int cells = border == ViewBorder::kNone ? 0 : 1;
  const TextSize max = {.columns = size.columns - 2 * cells,
                        .rows = size.rows - 2 * cells};
  if (max.columns <= 0 || max.rows <= 0) {
    return;
  }
  const TextSize area = GetPreferredSize(*view, max);
  if (area.columns <= 0 || area.rows <= 0) {
    return;
  }
  places.push_back(
      {.view = view,
       .position = {.column = (max.columns - area.columns) / 2 + cells,
                    .row = (max.rows - area.rows) / 2 + cells},
       .size = area,
       .border = border});
}

// Lays out the main view and the left, right, and bottom in the console's
// `rows`, each framed, adding them to `layout`. The frames share the lines
// between them. An area first gets what its views want, up to a quarter of the
// console, and then whatever the main view doesn't want, the right before the
// left.
void LayOutFramed(const ViewSet& views, ConsoleSize size, FreeRows rows,
                  ConsoleLayout& layout) {
  const std::vector<const View*> main = views.GetDrawnIn(ViewArea::kMain);
  const std::vector<const View*> left = views.GetDrawnIn(ViewArea::kLeft);
  const std::vector<const View*> right = views.GetDrawnIn(ViewArea::kRight);
  const std::vector<const View*> bottom = views.GetDrawnIn(ViewArea::kBottom);
  const int height = rows.bottom - rows.top;
  const TextSize offered = {.columns = size.columns - 2, .rows = height - 2};
  if (offered.columns <= 0 || offered.rows <= 0) {
    return;
  }

  // The right gets more before the left.
  const TextSize main_preferred = GetLargestPreferredSize(main, offered);
  const int wanted_columns[] = {GetLargestPreferredSize(right, offered).columns,
                                GetLargestPreferredSize(left, offered).columns};
  int columns[2] = {};
  const int main_columns =
      DivideSpace(size.columns, size.columns / 4, main_preferred.columns,
                  wanted_columns, columns);
  const int wanted_rows[] = {GetLargestPreferredSize(bottom, offered).rows};
  int bottom_rows[1] = {};
  const int main_rows = DivideSpace(height, size.rows / 4, main_preferred.rows,
                                    wanted_rows, bottom_rows);
  if (main_columns <= 0 || main_rows <= 0) {
    return;
  }
  const int right_columns = columns[0];
  const int left_columns = columns[1];
  TextPosition main_position = {.column = 1, .row = rows.top + 1};
  if (left_columns > 0) {
    main_position.column += left_columns + 1;
  }

  // The bottom is across the whole width below the left and right (full), or
  // else below the main view only, the left and right beside it.
  int side_rows = height - 2;
  TextPosition bottom_position = {.column = main_position.column,
                                  .row = rows.top + main_rows + 2};
  TextSize bottom_size = {.columns = main_columns, .rows = bottom_rows[0]};
  if (views.GetBottomLayout() == ViewBottomLayout::kFull) {
    side_rows = main_rows;
    bottom_position.column = 1;
    bottom_size.columns = size.columns - 2;
  }
  const std::optional<ViewArea> focus_area = views.GetFocusArea();

  // Each area framed, in the order of ViewArea.
  struct Framed {
    ViewArea area;
    const std::vector<const View*>* drawn;
    TextPosition position;
    TextSize size;
  };
  const Framed framed[] = {
      {ViewArea::kMain,
       &main,
       main_position,
       {.columns = main_columns, .rows = main_rows}},
      {ViewArea::kLeft,
       &left,
       {.column = 1, .row = rows.top + 1},
       {.columns = left_columns, .rows = side_rows}},
      {ViewArea::kRight,
       &right,
       {.column = main_position.column + main_columns + 1, .row = rows.top + 1},
       {.columns = right_columns, .rows = side_rows}},
      {ViewArea::kBottom, &bottom, bottom_position, bottom_size},
  };
  for (const Framed& area : framed) {
    if (area.size.columns <= 0 || area.size.rows <= 0) {
      continue;
    }
    ConsoleFrame frame = {
        .area = area.area, .position = area.position, .size = area.size};
    if (focus_area == area.area) {
      frame.focused = true;
      frame.focus_position = area.position;
      frame.focus_size = area.size;
    }
    if (IsTabbedArea(area.area)) {
      frame.side_by_side = area.area == ViewArea::kBottom;
      frame.tabs = views.GetTabs(area.area);
      frame.selected_tab = views.GetSelectedTab(area.area);
      SplitArea(views, *area.drawn, frame, layout.places);
    } else {
      for (const View* view : *area.drawn) {
        layout.places.push_back(
            {.view = view, .position = area.position, .size = area.size});
      }
    }
    layout.frames.push_back(std::move(frame));
  }
}

}  // namespace

ConsoleLayout LayOutConsole(const ViewSet& views, ConsoleSize size) {
  ConsoleLayout layout;
  FreeRows rows = {.top = 0, .bottom = size.rows};
  const std::vector<const View*> footer = views.GetDrawnIn(ViewArea::kFooter);
  for (auto it = footer.rbegin(); it != footer.rend(); ++it) {
    PlaceStacked(*it, /*below=*/true, size.columns, rows, layout.places);
  }
  for (const View* view : views.GetDrawnIn(ViewArea::kHeader)) {
    PlaceStacked(view, /*below=*/false, size.columns, rows, layout.places);
  }
  if (views.AreToolViewsShown()) {
    LayOutFramed(views, size, rows, layout);
  } else if (size.columns > 0 && rows.bottom > rows.top) {
    for (const View* view : views.GetDrawnIn(ViewArea::kMain)) {
      layout.places.push_back(
          {.view = view,
           .position = {.row = rows.top},
           .size = {.columns = size.columns, .rows = rows.bottom - rows.top}});
    }
  }
  for (const View* view : views.GetDrawnIn(ViewArea::kFloating)) {
    PlaceFloating(view, size, layout.places);
  }
  return layout;
}

}  // namespace oz3
