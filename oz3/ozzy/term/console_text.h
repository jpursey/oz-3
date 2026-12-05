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

// Makes `picture` the console's of `size` from `layout`: the frames, then each
// view's text, border, and custom cursor. The picture's cursor is the focus
// cursor of `key_focus` (see ViewSet::GetKeyFocus) where it is visible.
// `picture`'s storage is reused.
void ComposeConsoleText(const ConsoleLayout& layout, const View* key_focus,
                        ConsoleSize size, TextContent& picture);

// Returns the virtual terminal text that draws `picture` in a console, and puts
// its cursor at the picture's focus cursor, or hides it. Only the rows that
// differ from `last`, the picture drawn before, are drawn, or every row if it
// is null or a different size. It is empty if nothing changed.
std::string DrawConsoleText(const TextContent& picture,
                            const TextContent* last);

}  // namespace oz3

#endif  // OZ3_OZZY_TERM_CONSOLE_TEXT_H_
