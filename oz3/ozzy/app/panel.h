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
#include "absl/types/span.h"
#include "oz3/ozzy/app/error_view.h"
#include "oz3/ozzy/app/frontend_keys.h"
#include "oz3/ozzy/app/log_view.h"
#include "oz3/ozzy/app/prompt_view.h"
#include "oz3/ozzy/app/status_view.h"
#include "oz3/ozzy/ui/command_registry.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_set.h"

namespace oz3 {

// The keys of a view the panel's commands name: one that focuses it, showing
// it if it is hidden (`focus`), and one that shows or hides it (`view`), each 0
// for none.
struct ViewKeys {
  std::string_view view;  // The view's name.
  uint16_t focus_key = 0;
  uint16_t view_key = 0;
};

// Adds the keys of `views` as hot keys of the panel's `focus` and `view`
// commands in `commands`, kept while the returned registrations are. Each
// key, as a hot key, is the panel's while it is open or the Ozzy takes no keys
// (see Panel::HandleKeys).
[[nodiscard]] std::vector<HotKeyRegistration> AddViewKeys(
    CommandRegistry* commands, absl::Span<const ViewKeys> views);

// The host's controls around an app's main view, which the panel key (see
// IsPanelKey) opens and closes: the views in the areas of its layout (see
// ViewArea), a status in the header, a log in the bottom, a command prompt in
// the footer, and an error over them all until it is dismissed, and the
// commands typed at the prompt or run by their hot keys.
//
// It has commands of its own, which show, hide, and focus views, show and hide
// areas, lay out the bottom, list the commands, and quit. Others add their own
// views to its ViewSet, register their own commands in its CommandRegistry, and
// write to its log, each through a handle that removes what it added as it is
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
  // shown modal view, the panel's hot keys (its commands', and those that move
  // focus and select tabs), then the focused view. Hot keys are the panel's
  // while it is open or the main view takes no keys; while the main view has
  // the keys, only those marked `always` are (see CommandHotKey). Key changes
  // go to the focused view, unless the typed keys moved focus to another view,
  // or, but for releases, ran a hot key the main view would have had. A line
  // entered at the prompt is run, and added to the log.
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

  // Opens the panel if it is closed, as a stop does, and gives `view`, a tool
  // view in a tab, focus, or the prompt if `view` isn't drawn, where the Ozzy
  // had the keys: the panel was closed or the main view had focus. Focus
  // anywhere else stays.
  void OpenForStop(View* view);

  // Asks for the main view to have focus once it takes keys, as when the app
  // runs on from a stop: as the next frame's keys are handled, before any is
  // given to a view, the main view gets focus if the panel is open and the main
  // view takes keys then. Otherwise focus stays where it is.
  // CancelFocusMainView drops the request.
  void FocusMainViewOnceItTakesKeys() { focus_main_view_ = true; }
  void CancelFocusMainView() { focus_main_view_ = false; }

 private:
  //----------------------------------------------------------------------------
  // Implementation
  //----------------------------------------------------------------------------

  // Handles one typed key (see HandleKeys). Returns whether it ran a hot key
  // that the main view would have had.
  bool HandleKey(uint16_t key);

  // Returns whether the main view has the keys: the panel is closed, and the
  // main view takes them.
  bool MainViewHasKeys() const;

  // Runs the panel's hot key `key`, if it is one and is the panel's now (see
  // HandleKeys). Returns whether it ran.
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
  absl::StatusOr<std::string> RunView(const CommandArgs& args);
  absl::StatusOr<std::string> RunFocus(const CommandArgs& args);
  absl::StatusOr<std::string> RunArea(const CommandArgs& args);
  absl::StatusOr<std::string> RunLayout(const CommandArgs& args);
  absl::StatusOr<std::string> RunHelp(const CommandArgs& args);
  absl::StatusOr<std::string> RunQuit(const CommandArgs& args);

  // Hides `view` if it is drawn, giving focus to the prompt if `view` had it,
  // or else shows it (see ViewSet::Reveal), and returns what `view` says. A
  // disabled view is only shown or hidden, for when it is enabled.
  std::string ToggleView(View* view);

  // Returns the view named `name` that `focus` names if `focus` (the prompt,
  // or one in the left, right, or bottom), or else that `view` names (see
  // CanBeNamed). Returns null if there is none, adding the names of those
  // there are to `names`.
  View* FindNamedView(std::string_view name, bool focus,
                      std::vector<std::string_view>* names) const;

  // Enables `view` if it can be (see ViewSet::TryEnable), opens the panel,
  // shows `view` (see ViewSet::Reveal), and gives it focus, as `focus` does.
  absl::StatusOr<std::string> FocusView(View* view);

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

  // The keys of the panel's own views, removed before its commands are.
  std::vector<HotKeyRegistration> view_key_registrations_;

  // Set by the quit key and the quit command, which end the app once the
  // frame's keys are handled.
  bool quit_ = false;

  // Whether FocusMainViewOnceItTakesKeys asked for focus, which the next
  // HandleKeys settles.
  bool focus_main_view_ = false;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_PANEL_H_
