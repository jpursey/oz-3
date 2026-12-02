// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_TERM_CONSOLE_H_
#define OZ3_OZZY_TERM_CONSOLE_H_

#include <cstdint>
#include <memory>
#include <string_view>

#include "absl/status/statusor.h"
#include "oz3/ozzy/app/frontend_keys.h"

namespace oz3 {

// The size of a console's window, in characters.
struct ConsoleSize {
  bool operator==(const ConsoleSize&) const = default;

  int columns = 0;
  int rows = 0;
};

// The host's text console, which the ozzy app runs an Ozzy in: it draws the
// app's views as text, and its key presses are the app's.
//
// Each platform implements this in its own file: win_console.cc for the
// Windows console, and posix_console.cc for a terminal on any other platform.
class Console {
 public:
  //----------------------------------------------------------------------------
  // Construction / Destruction
  //----------------------------------------------------------------------------

  // Takes over the console: virtual terminal output in UTF-8, in the
  // console's alternate screen buffer, and raw key input, so that every key
  // (Ctrl+C too) is a key press. Rows don't wrap, so a row wider than the
  // console is cut off at its edge. Returns an error if the standard input and
  // output aren't a console, or a Console already exists, as there is only
  // one. The console is given back as it was when the Console is destroyed,
  // with its own text back, and nothing written to it left.
  static absl::StatusOr<std::unique_ptr<Console>> Create();

  Console(const Console&) = delete;
  Console& operator=(const Console&) = delete;
  virtual ~Console() = default;

  //----------------------------------------------------------------------------
  // Console interface
  //----------------------------------------------------------------------------

  // Writes `text`, which is UTF-8 and may hold virtual terminal sequences.
  virtual void Write(std::string_view text) = 0;

  // Returns the size of the console's window, which the user may change at any
  // time.
  virtual ConsoleSize GetSize() = 0;

  // Returns the keys since the last call: the typed key events, and each key
  // pressed and released, by where it is. A key held when the console loses
  // focus is released then, as its release goes elsewhere. A terminal sends
  // only what is typed, so there each typed key with a key code is pressed and
  // released at once, as a tap. It doesn't wait for keys.
  virtual FrontendKeys TakeKeys() = 0;

  // Returns whether the user asked to quit, other than with a key the app
  // takes (such as Ctrl+Alt+Q, see IsQuitKey, which is typed as any other):
  // with Ctrl+Break in a Windows console, or by closing the console's window,
  // or the program was asked to end by a signal (such as SIGTERM). Once the
  // window is closing, the program should finish and exit promptly.
  virtual bool IsQuitRequested() const = 0;

 protected:
  Console() = default;
};

}  // namespace oz3

#endif  // OZ3_OZZY_TERM_CONSOLE_H_
