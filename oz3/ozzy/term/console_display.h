// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_TERM_CONSOLE_DISPLAY_H_
#define OZ3_OZZY_TERM_CONSOLE_DISPLAY_H_

#include <cstdint>
#include <optional>

#include "oz3/devices/screen/screen.h"
#include "oz3/devices/teletype/teletype.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/term/console.h"
#include "oz3/ozzy/term/teletype_view.h"

namespace oz3 {

// Shows in `console` that the Ozzy shut down with `exit_code`, and how to quit,
// in place of what the console showed.
void ShowOzzyShutDown(Console& console, int exit_code);

// Shows an Ozzy in a Console, taking the whole console: its screen's picture,
// or without a screen, its teletype's lines in a TeletypeView. With a screen,
// the teletype's output is dropped, as the console shows only one of them.
class ConsoleDisplay final {
 public:
  //----------------------------------------------------------------------------
  // Construction / Destruction
  //----------------------------------------------------------------------------

  // Creates a display of `ozzy` in `console`, which both outlive it. An Ozzy
  // with neither a screen nor a teletype shows nothing, so the console says
  // so.
  ConsoleDisplay(Ozzy* ozzy, Console* console);
  ConsoleDisplay(const ConsoleDisplay&) = delete;
  ConsoleDisplay& operator=(const ConsoleDisplay&) = delete;
  ~ConsoleDisplay() = default;

  //----------------------------------------------------------------------------
  // Operations
  //----------------------------------------------------------------------------

  // Shows what changed since the last call: the screen's picture, if it was
  // refreshed, or the teletype's output. Called between Ozzy::Run calls.
  // Whatever is shown is drawn whole again whenever the console resizes.
  //
  // While the console is smaller than the screen, it shows a message in place
  // of the picture, saying how big the console needs to be. Once the console
  // is big enough, the picture is drawn whole.
  void Update();

 private:
  //----------------------------------------------------------------------------
  // Implementation
  //----------------------------------------------------------------------------

  // Shows the message for a console of `size` too small for `picture`.
  void ShowTooSmall(ConsoleSize size, const ScreenPicture& picture);

  // Shows what changed in the teletype's view, or the screen's picture, in a
  // console of `size`, which is `resized` since the last Update.
  void UpdateTeletype(ConsoleSize size, bool resized);
  void UpdateScreen(ConsoleSize size, bool resized);

  // Draws `picture`, which `count` counts the changes of, whole, or else only
  // where it differs from the last picture drawn.
  void Draw(ScreenPicture picture, int64_t count, bool whole);

  Console* const console_;
  Screen* const screen_;
  Teletype* const teletype_;

  // The teletype's lines, which are shown only without a screen.
  std::optional<TeletypeView> teletype_view_;

  // The count of the picture last drawn: the screen's frame count, which is 0
  // until the first refresh, so nothing is drawn before it, or the view's
  // change count.
  int64_t drawn_count_ = 0;

  // The last picture drawn, which is 0 by 0 before the first, so the first is
  // drawn whole.
  ScreenPicture last_;

  // The console's size at the last Update, which is 0 by 0 before the first.
  ConsoleSize size_;

  // Whether the message is shown in place of the picture.
  bool message_shown_ = false;
};

}  // namespace oz3

#endif  // OZ3_OZZY_TERM_CONSOLE_DISPLAY_H_
