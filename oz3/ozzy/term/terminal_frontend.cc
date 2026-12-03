// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/term/terminal_frontend.h"

#include <memory>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/log/check.h"
#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "absl/strings/str_cat.h"
#include "absl/types/span.h"
#include "gb/cli/cli.h"
#include "gb/cli/cli_command_line.h"
#include "oz3/ozzy/app/frontend_keys.h"
#include "oz3/ozzy/machine/ozzy_settings.h"
#include "oz3/ozzy/term/console.h"
#include "oz3/ozzy/term/console_layout.h"
#include "oz3/ozzy/term/console_text.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_set.h"

namespace oz3 {

//==============================================================================
// TerminalFrontend
//==============================================================================

TerminalFrontend::TerminalFrontend(std::unique_ptr<Console> console)
    : console_(std::move(console)) {
  CHECK(console_ != nullptr);
}

FrontendKeys TerminalFrontend::TakeKeys() { return console_->TakeKeys(); }

bool TerminalFrontend::IsQuitRequested() const {
  return console_->IsQuitRequested();
}

void TerminalFrontend::Update(const ViewSet& views) {
  // Everything is drawn whole again when the console resizes, as the console
  // may lose or move what was drawn.
  const ConsoleSize size = console_->GetSize();
  const bool resized = last_picture_.size !=
                       TextSize{.columns = size.columns, .rows = size.rows};
  if (!resized && drawn_stamp_ == views.GetStamp()) {
    return;
  }
  const std::vector<const View*> shown = views.GetDrawn();
  ComposeConsoleText(LayOutConsole(shown, size), views.GetKeyFocus(), size,
                     picture_);
  console_->Write(DrawConsoleText(
      picture_, drawn_stamp_.has_value() ? &last_picture_ : nullptr));
  std::swap(picture_, last_picture_);
  drawn_stamp_ = views.GetStamp();
}

void TerminalFrontend::RingBell() { console_->Write("\a"); }

//==============================================================================
// TerminalFrontendFactory
//==============================================================================

absl::StatusOr<std::unique_ptr<Frontend>> TerminalFrontendFactory::Create() {
  absl::StatusOr<std::unique_ptr<Console>> console = Console::Create();
  if (!console.ok()) {
    return absl::Status(console.status().code(),
                        absl::StrCat("Failed to take over the console: ",
                                     console.status().message()));
  }
  return std::make_unique<TerminalFrontend>(*std::move(console));
}

//==============================================================================
// TerminalFrontendType
//==============================================================================

std::string_view TerminalFrontendType::GetProgramName() const {
  return "ozzyterm";
}

std::string_view TerminalFrontendType::GetProgramHelp() const {
  return "Runs an Ozzy computer in the console, until Ctrl+Alt+Q or "
         "Ctrl+Break, or the console's window is closed. Ctrl+Alt+P opens and "
         "closes its panel, whose commands power the Ozzy on and off, change "
         "its disks, and quit (help lists them). A program on it can restart "
         "it, or shut it down, which leaves it off with the panel open. Its "
         "drives have the disks the config gives them until the panel changes "
         "them, and write back what they hold when it quits or the Ozzy powers "
         "off. Paths are written "
         "the operating system's way, absolute or relative to the current "
         "directory, or with a protocol, and a config's disk images relative "
         "to its folder, which "
         "is also config:/ (the current directory without a config).";
}

absl::Span<const gb::CliAnyFlag> TerminalFrontendType::GetFlags() const {
  return {};
}

absl::StatusOr<std::unique_ptr<FrontendFactory>>
TerminalFrontendType::Configure(OzzySettings* settings,
                                const gb::CliCommandLine& command_line) {
  if (settings->screen.has_value()) {
    settings->screen->draw_pixels = false;
  }
  return std::make_unique<TerminalFrontendFactory>();
}

}  // namespace oz3
