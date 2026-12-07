// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_PANEL_H_
#define OZ3_OZZY_APP_PANEL_H_

#include <cstdint>
#include <string>
#include <string_view>
#include <vector>

#include "absl/status/statusor.h"
#include "gb/parse/parse_result.h"
#include "oz3/ozzy/app/error_view.h"
#include "oz3/ozzy/app/frontend_keys.h"
#include "oz3/ozzy/app/log_view.h"
#include "oz3/ozzy/app/prompt_view.h"
#include "oz3/ozzy/app/status_view.h"
#include "oz3/ozzy/ui/command_registry.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_set.h"

namespace oz3 {

// The host's controls around an app's main view, which the panel key (see
// IsPanelKey) opens and closes: the views in the areas of its layout (see
// ViewArea), a status in the header, a log in the bottom, a command prompt in
// the footer, and an error over them all until it is dismissed, and the
// commands typed at the prompt or run by their hot keys.
//
// It has commands of its own, which show and hide views and areas, lay out the
// bottom, list the commands, and quit. Others add their own views to its
// ViewSet, register their own commands in its CommandRegistry, and write to
// its log, each through a handle that removes what it added as it is
// destroyed. While the panel is closed, only the main view is drawn.
class Panel final {
 public:
  //----------------------------------------------------------------------------
  // Construction / Destruction
  //----------------------------------------------------------------------------

  // Creates the panel, closed, around `main_view`, which has focus.
  // `main_view` must outlive the panel.
  explicit Panel(View* main_view);
  Panel(const Panel&) = delete;
  Panel& operator=(const Panel&) = delete;
  ~Panel();

  //----------------------------------------------------------------------------
  // Views and commands
  //----------------------------------------------------------------------------

  // The views, which a frontend shows. Views added to it outside the main area
  // are the panel's, shown while it is open (see ViewSet).
  ViewSet* GetViews() { return &views_; }

  // The commands, which the prompt and the hot keys run.
  CommandRegistry* GetCommands() { return &commands_; }

  // The status, whose text whatever owns the panel writes.
  StatusView* GetStatus() { return &status_view_; }

  // The log, which commands' results and errors are added to.
  LogView* GetLog() { return &log_view_; }

  //----------------------------------------------------------------------------
  // Keys
  //----------------------------------------------------------------------------

  // Gives `keys` to the first that takes each: the quit key, the panel key, a
  // shown modal view, the panel's hot keys while it is open (its commands',
  // and those that move focus and select tabs), then the focused view. Key
  // changes go to the focused view, unless the typed keys moved focus to
  // another view. A line entered at the prompt is run, and added to the log.
  void HandleKeys(const FrontendKeys& keys);

  // Returns whether the quit key or the quit command asked to quit, which
  // drops the rest of that frame's keys.
  bool IsQuitRequested() const { return quit_; }

  //----------------------------------------------------------------------------
  // Messages
  //----------------------------------------------------------------------------

  // Shows `message` in the error, and adds it to the log.
  void ShowError(std::string_view message);

  //----------------------------------------------------------------------------
  // Opening and closing
  //----------------------------------------------------------------------------

  // Opens or closes the panel, its views being the set's tool views (see
  // ViewSet::SetToolViewsShown), focusing the prompt or the main view.
  void SetOpen(bool open);
  bool IsOpen() const { return views_.AreToolViewsShown(); }

 private:
  //----------------------------------------------------------------------------
  // Implementation
  //----------------------------------------------------------------------------

  void HandleKey(uint16_t key);

  // Runs the panel's hot key `key`, if it is one and the panel is open.
  // Returns whether it ran.
  bool RunHotKey(uint16_t key);

  // Runs the line entered at the prompt, adding it to the log.
  void RunLine(std::string_view line);

  // Adds what a command said to the log, or shows its error.
  void ShowResult(absl::StatusOr<std::string> result);

  //----------------------------------------------------------------------------
  // Commands
  //----------------------------------------------------------------------------

  // Registers the panel's commands.
  void RegisterCommands();

  // Registers `def`, keeping its registration while the panel lives.
  void AddCommand(CommandDef def);

  // The handlers of the commands, which return what each says.
  absl::StatusOr<std::string> RunView(const gb::ParsedItem& args);
  absl::StatusOr<std::string> RunArea(const gb::ParsedItem& args);
  absl::StatusOr<std::string> RunLayout(const gb::ParsedItem& args);
  absl::StatusOr<std::string> RunHelp(const gb::ParsedItem& args);
  absl::StatusOr<std::string> RunQuit(const gb::ParsedItem& args);

  View* const main_view_;

  // The views, each registered in the set while the panel lives, in drawing
  // order, so the log is between the main view and the prompt.
  ViewSet views_;
  StatusView status_view_;
  LogView log_view_;
  PromptView prompt_view_;
  ErrorView error_view_;
  std::vector<ViewRegistration> view_registrations_;

  // The panel's commands, registered while the panel lives.
  CommandRegistry commands_;
  std::vector<CommandRegistration> command_registrations_;

  // Set by the quit key and the quit command, which end the app once the
  // frame's keys are handled.
  bool quit_ = false;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_PANEL_H_
