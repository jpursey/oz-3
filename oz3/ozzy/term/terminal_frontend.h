// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_TERM_TERMINAL_FRONTEND_H_
#define OZ3_OZZY_TERM_TERMINAL_FRONTEND_H_

#include <cstdint>
#include <memory>
#include <optional>
#include <string_view>

#include "absl/status/statusor.h"
#include "absl/types/span.h"
#include "gb/cli/cli.h"
#include "gb/cli/cli_command_line.h"
#include "oz3/ozzy/app/frontend.h"
#include "oz3/ozzy/app/frontend_keys.h"
#include "oz3/ozzy/machine/ozzy_settings.h"
#include "oz3/ozzy/term/console.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view_set.h"

namespace oz3 {

//==============================================================================
// TerminalFrontend
//==============================================================================

// Presents an app in a Console, as ozzyterm does: the shown views are placed
// in the console (see LayOutConsole) and drawn as text, and the keys and quit
// are the console's.
class TerminalFrontend final : public Frontend {
 public:
  //----------------------------------------------------------------------------
  // Construction / Destruction
  //----------------------------------------------------------------------------

  // Presents an app in `console`. Destroying the frontend gives the console
  // back.
  explicit TerminalFrontend(std::unique_ptr<Console> console);

  //----------------------------------------------------------------------------
  // Frontend interface
  //----------------------------------------------------------------------------

  FrontendKeys TakeKeys() override;
  bool IsQuitRequested() const override;

  // Draws the rows of the console that changed, whenever a view changed, or
  // the whole console when it resized.
  void Update(const ViewSet& views) override;

  // Rings the console's bell.
  void RingBell() override;

 private:
  //----------------------------------------------------------------------------
  // Implementation
  //----------------------------------------------------------------------------

  const std::unique_ptr<Console> console_;

  // The set's stamp when the console was last drawn, or none before the first.
  std::optional<int64_t> drawn_stamp_;

  // The picture last drawn (at the console's size then), and the one being
  // drawn, kept so their cells' storage is reused.
  TextContent last_picture_;
  TextContent picture_;
};

//==============================================================================
// TerminalFrontendFactory
//==============================================================================

// Creates a TerminalFrontend, taking over the host's console (see
// Console::Create).
class TerminalFrontendFactory final : public FrontendFactory {
 public:
  //----------------------------------------------------------------------------
  // FrontendFactory interface
  //----------------------------------------------------------------------------

  // Takes over the console, or returns why it can't.
  absl::StatusOr<std::unique_ptr<Frontend>> Create() override;
};

//==============================================================================
// TerminalFrontendType
//==============================================================================

// Presents an app in the host's console.
class TerminalFrontendType final : public FrontendType {
 public:
  //----------------------------------------------------------------------------
  // FrontendType interface
  //----------------------------------------------------------------------------

  // The app is `ozzyterm`, and the console has no flags of its own.
  std::string_view GetProgramName() const override;
  std::string_view GetProgramHelp() const override;
  absl::Span<const gb::CliAnyFlag> GetFlags() const override;

  // The console shows the screen's cells as text, so the screen draws no
  // pixels.
  absl::StatusOr<std::unique_ptr<FrontendFactory>> Configure(
      OzzySettings* settings, const gb::CliCommandLine& command_line) override;
};

}  // namespace oz3

#endif  // OZ3_OZZY_TERM_TERMINAL_FRONTEND_H_
