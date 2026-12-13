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
#include "oz3/ozzy/app/choice_view.h"
#include "oz3/ozzy/app/error_view.h"
#include "oz3/ozzy/app/frontend_keys.h"
#include "oz3/ozzy/app/log_view.h"
#include "oz3/ozzy/app/prompt_view.h"
#include "oz3/ozzy/app/status_view.h"
#include "oz3/ozzy/ui/command_registry.h"
#include "oz3/ozzy/ui/completer.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_set.h"

namespace oz3 {

// The host's controls around an app's main view, which the panel key (see
// IsPanelKey) opens and closes: the views in the areas of its layout (see
// ViewArea), a status in the header, a log in the bottom, a command prompt in
// the footer, and over them all, a choice until it is made or canceled, and an
// error until it is dismissed, and the commands typed at the prompt or run by
// their hot keys.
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
  // shown modal view (the choice or the error), the panel's hot keys (its
  // commands', those that move focus and select tabs, and its views' keys,
  // which focus a view or show or hide it as `focus` and `view` do, see
  // ViewKeys), then the focused view. Hot keys are the panel's while it is open
  // or the main view takes no keys; while the main view has the keys, only
  // those marked `always` are (see CommandHotKey). Key changes go to the
  // focused view, unless the typed keys moved focus to another view, or, but
  // for releases, ran a hot key while it had focus. A line entered at the
  // prompt is run, and added to the log.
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
  // Choices
  //----------------------------------------------------------------------------

  // Asks the user to choose one of `options`, which must not be empty, in the
  // choice (see ChoiceView), in place of any choice still open. Once one is
  // chosen, the choice closes and `on_choose` runs with it. Canceling it, or
  // destroying the handle first, which must not outlive the panel, runs
  // nothing.
  [[nodiscard]] ChoiceHandle Choose(std::string_view question,
                                    std::vector<std::string> options,
                                    ChoiceCallback on_choose);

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
  // while the main view had focus.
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
  // or else shows it (see ViewSet::Reveal), opening the panel if it is closed,
  // and returns what `view` says. A disabled view is only shown or hidden, for
  // when it is enabled.
  std::string ToggleView(View* view);

  // The commands that name views, and so which views each names.
  enum class ViewCommand {
    kView,   // A view in the header, left, right, or bottom.
    kFocus,  // The main view, the prompt, or one in the left, right, or bottom.
  };

  // Returns whether `command` names `view`.
  bool IsNamedBy(const View* view, ViewCommand command) const;

  // Returns the view named `name` that `command` names, or null if none.
  View* FindNamedView(std::string_view name, ViewCommand command) const;

  // Returns what `command` says when given `name`, which names no view of
  // its: the views it names, each with its keys, if `name` is empty, or else
  // an error that lists them.
  absl::StatusOr<std::string> ListViews(std::string_view name,
                                        ViewCommand command) const;

  // Enables `view` if it can be (see ViewSet::TryEnable), opens the panel,
  // shows `view` (see ViewSet::Reveal), and gives it focus, as `focus` does.
  // It fails, changing nothing, for a view that doesn't accept focus (see
  // ViewSet::AcceptsFocus), as the main view doesn't while it takes no keys.
  absl::StatusOr<std::string> FocusView(View* view);

  // Returns the views `command` names, in the set's order.
  std::vector<const View*> GetNamedViews(ViewCommand command) const;

  // Returns the names of the views `command` names, in the set's order.
  std::vector<std::string> GetViewNames(ViewCommand command) const;

  View* const main_view_;

  // The commands, which the prompt completes words from, so it is declared
  // before it.
  CommandRegistry commands_;

  // The views, each registered in the set while the panel lives, in drawing
  // order, so the log is between the main view and the prompt, and the error
  // is over the choice.
  ViewSet views_;
  StatusView status_view_;
  LogView log_view_;
  PromptView prompt_view_;
  ChoiceView choice_view_;
  ErrorView error_view_;
  std::vector<ViewRegistration> view_registrations_;

  // What the panel's commands complete their argument with: the views each of
  // view and focus names, read as they change, and the areas and layouts.
  WordCompleter view_names_{
      [this] { return GetViewNames(ViewCommand::kView); }};
  WordCompleter focus_names_{
      [this] { return GetViewNames(ViewCommand::kFocus); }};
  WordCompleter area_names_;
  WordCompleter layout_names_;

  // The panel's commands, registered while the panel lives.
  std::vector<CommandRegistration> command_registrations_;

  // Set by the quit key and the quit command, which end the app once the
  // frame's keys are handled.
  bool quit_ = false;

  // Whether FocusMainViewOnceItTakesKeys asked for focus, which the next
  // HandleKeys settles.
  bool focus_main_view_ = false;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_PANEL_H_
