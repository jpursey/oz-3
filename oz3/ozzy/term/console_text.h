// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_TERM_CONSOLE_TEXT_H_
#define OZ3_OZZY_TERM_CONSOLE_TEXT_H_

#include <string>

#include "oz3/ozzy/term/console.h"
#include "oz3/ozzy/term/console_layout.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"

namespace oz3 {

// Makes `picture` the console's of `size`, from `layout` (see LayOutConsole).
//
// First the frames: each a single line around its area's inside, double if
// the area has focus, with a single line across its inside between the views
// of its split. Where lines meet, they join (such as at a split's ends, or the
// corners of areas side by side), and a line two areas share is double if
// either has focus. Unicode has no box character whose line changes from
// single to double within a cell, so the line through a cell is double along
// its row if any of its row's lines there are, and along its column likewise.
// Each frame's tabs' names are written in its top line from its left, in
// order, each with a space either side and a line between, cut off at its
// right corner. With more than one tab, the selected tab's name is inverse,
// and one tab's name is written as a plain title.
//
// Then the places, bottom up: each view's text at its place, with its border
// around it, and its custom cursor (kCustom) drawn in its cell, which stops
// blinking: an underline as underline, unless the cell is underlined already,
// and the others by inverting the cell. A cursor outside its view's area isn't
// shown. The picture's cursor is the focus cursor (kFocus) of `key_focus` (see
// ViewSet::GetKeyFocus), if it is placed and has one, and no view placed after
// it covers the cursor; it has no other. The cells' storage is reused, as with
// ResetTextContent.
void ComposeConsoleText(const ConsoleLayout& layout, const View* key_focus,
                        ConsoleSize size, TextContent& picture);

// Returns the text that draws `picture` in a console from its top left, with
// virtual terminal sequences. It redraws only the rows whose cells differ from
// `last`, the picture drawn before, or clears the console and draws every row
// if `last` is null or a different size. It is empty if nothing changed.
//
// Each cell's code point is drawn as UTF-8, with inverse, faint, blink,
// underline, and overline; the other attributes can't be shown as text, so
// they are left out. The console's cursor is put at the picture's focus
// cursor (kFocus), with its shape and whether it blinks, or hidden for any
// other mode. The text expects the console's style (its colors and attributes)
// to be the default, and leaves it so.
std::string DrawConsoleText(const TextContent& picture,
                            const TextContent* last);

}  // namespace oz3

#endif  // OZ3_OZZY_TERM_CONSOLE_TEXT_H_
