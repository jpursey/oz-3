// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/panel.h"

#include <cstdint>
#include <functional>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "absl/strings/str_cat.h"
#include "absl/strings/str_format.h"
#include "absl/strings/str_join.h"
#include "absl/types/span.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/ui/keys.h"

namespace oz3 {

namespace {

// The panel's hot keys of its own, which move focus to the next or previous
// view that may have focus, selecting its tab (see ViewSet::FocusNext).
constexpr uint16_t kFocusNextKey = kKeyF6;
constexpr uint16_t kFocusPreviousKey = kKeyF6 | kKeyShift;

// The keys of the panel's own views, and the main view's (see ViewKeys).
constexpr uint16_t kMainFocusKey = CtrlKey('O');
constexpr uint16_t kLogFocusKey = CtrlKey('L');
constexpr uint16_t kLogShowKey = CtrlKey('L') | kKeyAlt;
constexpr uint16_t kPromptFocusKey = CtrlKey('P');

// The hot keys of the commands.
constexpr uint16_t kHelpKey = CtrlKey('H');
constexpr uint16_t kLeftAreaKey = kKeyLeft | kKeyCtrl | kKeyAlt;
constexpr uint16_t kRightAreaKey = kKeyRight | kKeyCtrl | kKeyAlt;
constexpr uint16_t kBottomAreaKey = kKeyDown | kKeyCtrl | kKeyAlt;
constexpr uint16_t kLayoutKey = kKeyUp | kKeyCtrl | kKeyAlt;

// The areas `area` names, by their names.
struct AreaName {
  std::string_view name;
  ViewArea area;
};
constexpr AreaName kAreaNames[] = {
    {"left", ViewArea::kLeft},
    {"right", ViewArea::kRight},
    {"bottom", ViewArea::kBottom},
};

// The layouts `layout` names, by their names.
struct LayoutName {
  std::string_view name;
  ViewBottomLayout layout;
};
constexpr LayoutName kLayoutNames[] = {
    {"full", ViewBottomLayout::kFull},
    {"between", ViewBottomLayout::kBetween},
};

// Returns `names` as a list for the user ("a, b, and c", or "a and b").
std::string JoinNames(absl::Span<const std::string> names) {
  if (names.size() < 3) {
    return absl::StrJoin(names, " and ");
  }
  return absl::StrCat(absl::StrJoin(names.first(names.size() - 1), ", "),
                      ", and ", names.back());
}

// Appends `keys`, those that aren't 0, to `text`, in parentheses, if any are.
void AppendKeys(const ViewKeys& keys, std::string* text) {
  if (keys.focus_key == 0 && keys.show_key == 0) {
    return;
  }
  absl::StrAppend(text, " (");
  if (keys.focus_key != 0) {
    absl::StrAppend(text, GetKeyName(keys.focus_key));
  }
  if (keys.focus_key != 0 && keys.show_key != 0) {
    absl::StrAppend(text, ", ");
  }
  if (keys.show_key != 0) {
    absl::StrAppend(text, GetKeyName(keys.show_key));
  }
  absl::StrAppend(text, ")");
}

// The error a command returns for the user.
absl::Status CommandError(std::string_view message) {
  return absl::FailedPreconditionError(message);
}

// Returns the names of a table of names (`kAreaNames` or `kLayoutNames`), in
// order.
template <typename Table>
std::vector<std::string> GetNames(const Table& table) {
  std::vector<std::string> names;
  for (const auto& entry : table) {
    names.emplace_back(entry.name);
  }
  return names;
}

// A command's completion (see CommandDef) that asks `completer` to complete
// its first argument, and nothing after it.
CompletionRequest CompleteFirstArgument(const Completer* completer,
                                        absl::Span<const std::string_view> args,
                                        std::string_view word) {
  if (!args.empty()) {
    return {};
  }
  return {.completer = completer, .prefix = word};
}

}  // namespace

Panel::Panel(View* main_view)
    : main_view_(main_view),
      prompt_view_(&commands_),
      area_names_(GetNames(kAreaNames)),
      layout_names_(GetNames(kLayoutNames)) {
  view_registrations_.push_back(views_.Add(
      main_view_, {.area = ViewArea::kMain}, {.focus_key = kMainFocusKey}));
  view_registrations_.push_back(
      views_.Add(&status_view_, {.area = ViewArea::kHeader}));
  view_registrations_.push_back(
      views_.Add(&log_view_, {.area = ViewArea::kBottom, .tab = "Log"},
                 {.focus_key = kLogFocusKey, .show_key = kLogShowKey}));
  view_registrations_.push_back(views_.Add(&prompt_view_,
                                           {.area = ViewArea::kFooter},
                                           {.focus_key = kPromptFocusKey}));
  view_registrations_.push_back(
      views_.Add(&choice_view_, {.area = ViewArea::kFloating}));
  view_registrations_.push_back(
      views_.Add(&error_view_, {.area = ViewArea::kFloating}));

  // The panel's views are the tool views, so they are drawn while it is open.
  // The log is shown once something asks for it, and the error while it has a
  // message.
  views_.SetShown(main_view_, true);
  views_.SetShown(&status_view_, true);
  views_.SetShown(&prompt_view_, true);
  views_.SetFocus(main_view_);
  RegisterCommands();
}

Panel::~Panel() = default;

//------------------------------------------------------------------------------
// Keys
//------------------------------------------------------------------------------

void Panel::HandleKeys(const FrontendKeys& keys) {
  const View* const focus = views_.GetFocus();
  if (focus_main_view_) {
    focus_main_view_ = false;
    if (IsOpen() && main_view_->TakesKeys()) {
      views_.SetFocus(main_view_);
    }
  }
  bool took_main_view_key = false;
  for (const uint16_t key : keys.typed) {
    if (HandleKey(key)) {
      took_main_view_key = true;
    }
    if (quit_) {
      return;
    }
  }

  // A main view left with focus while it takes no keys, as when a modal view
  // closed gives focus back to it, gives it to the prompt while the panel is
  // open.
  if (IsOpen() && views_.GetFocus() == main_view_ && !main_view_->TakesKeys()) {
    views_.SetFocus(&prompt_view_);
  }

  // In a frame where focus moved to another view, key changes are dropped, so
  // the keys that moved it (such as the panel key's tap, or the hot key that
  // asked for the main view's focus) don't reach that view. In a frame where
  // they ran a hot key the main view would have had, its presses are dropped,
  // so it never sees that key, but its releases still reach it, so no key it
  // holds stays held.
  if (views_.GetFocus() != focus) {
    return;
  }
  for (const KeyChange& change : keys.changes) {
    if (took_main_view_key && change.held) {
      continue;
    }
    views_.HandleKeyChange(change);
  }
}

bool Panel::HandleKey(uint16_t key) {
  if (IsQuitKey(key)) {
    quit_ = true;
    return false;
  }
  if (IsPanelKey(key)) {
    SetOpen(!views_.AreToolViewsShown());
    return false;
  }

  // A modal view takes every key, ahead of the panel's hot keys.
  const View* const focus = views_.GetFocus();
  if (focus != nullptr && focus->IsModal()) {
    views_.HandleKey(key);
    return false;
  }
  // A hot key run while the main view has focus, open panel or not, is one
  // the main view would have had.
  const bool main_view_focused = focus == main_view_;
  if (RunHotKey(key)) {
    return main_view_focused;
  }
  views_.HandleKey(key);
  if (std::optional<std::string> line = prompt_view_.TakeLine();
      line.has_value()) {
    RunLine(*line);
  }
  if (const std::vector<std::string> words = prompt_view_.TakeListedWords();
      !words.empty()) {
    log_view_.AddLines(absl::StrJoin(words, "  "));
    views_.Reveal(&log_view_);
  }
  return false;
}

bool Panel::MainViewHasKeys() const {
  return !views_.AreToolViewsShown() && main_view_->TakesKeys();
}

bool Panel::RunHotKey(uint16_t key) {
  // While the main view has the keys, only a command's hot key marked always
  // is the panel's, not those that move focus.
  const bool main_view_has_keys = MainViewHasKeys();
  if (main_view_has_keys && !commands_.IsAlwaysHotKey(key)) {
    return false;
  }
  if (main_view_has_keys) {
    ShowResult(*commands_.RunHotKey(key));
    return true;
  }
  if (key == kFocusNextKey || key == kFocusPreviousKey) {
    views_.FocusNext(/*backward=*/key == kFocusPreviousKey);
    return true;
  }
  std::optional<absl::StatusOr<std::string>> result = commands_.RunHotKey(key);
  if (result.has_value()) {
    ShowResult(*std::move(result));
    return true;
  }

  // A view's keys, after the commands' hot keys, run as `focus` and `view`.
  View* view = views_.FindByFocusKey(key);
  if (view != nullptr) {
    ShowResult(FocusView(view));
    return true;
  }
  view = views_.FindByShowKey(key);
  if (view != nullptr) {
    ShowResult(ToggleView(view));
    return true;
  }
  return false;
}

void Panel::RunLine(std::string_view line) {
  log_view_.AddLines(absl::StrCat("> ", line));
  ShowResult(commands_.Run(line));
}

void Panel::ShowResult(absl::StatusOr<std::string> result) {
  if (!result.ok()) {
    ShowError(result.status().message());
  } else if (!result->empty()) {
    log_view_.AddLines(*result);
  }
}

//------------------------------------------------------------------------------
// Messages
//------------------------------------------------------------------------------

void Panel::ShowError(std::string_view message) {
  error_view_.SetMessage(message);
  log_view_.AddLines(message);
  views_.SetShown(&error_view_, true);
}

//------------------------------------------------------------------------------
// Choices
//------------------------------------------------------------------------------

ChoiceHandle Panel::Choose(std::string_view question,
                           std::vector<std::string> options,
                           ChoiceCallback on_choose) {
  ChoiceHandle handle = choice_view_.SetChoice(question, std::move(options),
                                               std::move(on_choose));
  views_.SetShown(&choice_view_, true);
  return handle;
}

//------------------------------------------------------------------------------
// Opening and closing
//------------------------------------------------------------------------------

void Panel::SetOpen(bool open) {
  // Opening an open panel still focuses the prompt, as the main view may have
  // focus.
  views_.SetToolViewsShown(open);
  views_.SetFocus(open ? &prompt_view_ : main_view_);
}

void Panel::OpenForStop(View* view) {
  const bool ozzy_had_keys = !IsOpen() || views_.GetFocus() == main_view_;

  // Opening an open panel would move its focus.
  if (!IsOpen()) {
    SetOpen(true);
  }
  if (!ozzy_had_keys) {
    return;
  }

  // The view is a tool view, in a tab, which the view set always gives keys.
  if (views_.IsDrawn(view)) {
    views_.SetFocus(view);
  } else {
    views_.SetFocus(&prompt_view_);
  }
}

//------------------------------------------------------------------------------
// Commands
//------------------------------------------------------------------------------

void Panel::RegisterCommands() {
  AddCommand(
      {.name = "view",
       .args = "[$view=%ident]",
       .usage = "view [<name>]",
       .summary = "Shows or hides a view, or lists the views.",
       .description =
           "A view that isn't available now is shown or hidden once "
           "it is. Hiding the view that has focus focuses the prompt. "
           "Most views have a key that shows or hides them (Ctrl+Alt "
           "with a letter), which view with no name lists. While the log "
           "has focus, Up, Down, PageUp, PageDown, Home, and End "
           "scroll it.",
       .run = std::bind_front(&Panel::RunView, this),
       .complete = std::bind_front(&CompleteFirstArgument, &view_names_)});
  AddCommand(
      {.name = "focus",
       .args = "[$view=%ident]",
       .usage = "focus [<name>]",
       .summary = "Focuses a view, showing it, or lists the views.",
       .description =
           "It opens the panel, and shows the view's area and selects "
           "its tab too. A view that isn't available now is made "
           "available where it can be, as the debugger's are by "
           "opening the debugger. Each view has a key that focuses it "
           "(Ctrl with a letter), which focus with no name lists.",
       .run = std::bind_front(&Panel::RunFocus, this),
       .complete = std::bind_front(&CompleteFirstArgument, &focus_names_)});
  AddCommand(
      {.name = "area",
       .args = "$area=%ident",
       .usage = "area left | right | bottom",
       .summary = "Shows or hides an area of the panel.",
       .description = "Each area keeps what it was set to while the panel "
                      "is closed.",
       .hot_keys = {{kLeftAreaKey, "left"},
                    {kRightAreaKey, "right"},
                    {kBottomAreaKey, "bottom"}},
       .run = std::bind_front(&Panel::RunArea, this),
       .complete = std::bind_front(&CompleteFirstArgument, &area_names_)});
  AddCommand(
      {.name = "layout",
       .args = "[$layout=%ident]",
       .usage = "layout [full | between]",
       .summary = "Lays out the bottom area, or switches its layout.",
       .description = "The bottom area is full across the whole width, or "
                      "between the left and right areas.",
       .hot_keys = {{kLayoutKey}},
       .run = std::bind_front(&Panel::RunLayout, this),
       .complete = std::bind_front(&CompleteFirstArgument, &layout_names_)});
  AddCommand(
      {.name = "help",
       .args = "[$command=%ident]",
       .usage = "help [<command>]",
       .summary = "Lists the commands, or describes one.",
       .description =
           "Ctrl+Alt+P closes the panel, and F6 and Shift+F6 move focus to "
           "the next and previous view, in every tab, always in the same "
           "order, showing the tab of the view they move to. At the prompt, "
           "Left, Right, Home, and End move the cursor, Ctrl+Left and "
           "Ctrl+Right move it by word, Backspace and Delete take off the "
           "character before and after it, and Up and Down go back and forth "
           "through the lines entered before. Tab completes the word before "
           "the cursor: a command's name, or some commands' arguments, "
           "listing the words it may be in the log where it can't complete "
           "further.",
       .hot_keys = {{kHelpKey}, {kKeyF1}},
       .run = std::bind_front(&Panel::RunHelp, this),
       .complete = std::bind_front(&CompleteFirstArgument,
                                   commands_.GetNameCompleter())});
  AddCommand({.name = "quit",
              .usage = "quit",
              .summary = "Powers the Ozzy off, and quits.",
              .run = std::bind_front(&Panel::RunQuit, this)});
}

void Panel::AddCommand(CommandDef def) {
  command_registrations_.push_back(
      commands_.Register(std::make_unique<CommandDef>(std::move(def))));
}

absl::StatusOr<std::string> Panel::RunView(const CommandArgs& args) {
  const std::string_view name = args.GetString("view");
  View* const view = FindNamedView(name, ViewCommand::kView);
  if (view == nullptr) {
    return ListViews(name, ViewCommand::kView);
  }
  return ToggleView(view);
}

bool Panel::IsNamedBy(const View* view, ViewCommand command) const {
  const ViewArea area = views_.GetPlacement(view).area;
  if (command == ViewCommand::kFocus) {
    return view == main_view_ || view == &prompt_view_ || IsTabbedArea(area);
  }
  return area == ViewArea::kHeader || IsTabbedArea(area);
}

View* Panel::FindNamedView(std::string_view name, ViewCommand command) const {
  for (View* const view : views_.GetViews()) {
    if (view->GetName() == name && IsNamedBy(view, command)) {
      return view;
    }
  }
  return nullptr;
}

absl::StatusOr<std::string> Panel::ListViews(std::string_view name,
                                             ViewCommand command) const {
  // With no name, each view is listed with its keys.
  std::vector<std::string> names;
  for (const View* const view : GetNamedViews(command)) {
    std::string entry(view->GetName());
    if (name.empty()) {
      AppendKeys(views_.GetKeys(view), &entry);
    }
    names.push_back(std::move(entry));
  }
  if (name.empty()) {
    return absl::StrCat("The views are ", JoinNames(names), ".");
  }
  return CommandError(absl::StrFormat("\"%s\" isn't a view. The views are %s.",
                                      name, JoinNames(names)));
}

std::string Panel::ToggleView(View* view) {
  if (!views_.IsEnabled(view)) {
    const bool shown = !views_.IsShown(view);
    views_.SetShown(view, shown);
    const std::string_view will_be = shown ? "shown" : "hidden";
    return absl::StrFormat("The %s view will be %s when it is available.",
                           view->GetName(), will_be);
  }
  // While the panel is closed, none of its views is in sight, so it opens and
  // shows the view, focusing the prompt.
  if (!IsOpen()) {
    SetOpen(true);
    views_.Reveal(view);
    return std::string();
  }
  if (views_.IsDrawn(view)) {
    // The prompt is drawn while `view` is, as both are tool views. It takes
    // focus first, so focus moves once.
    if (views_.GetFocus() == view) {
      views_.SetFocus(&prompt_view_);
    }
    views_.SetShown(view, false);
  } else {
    views_.Reveal(view);
  }
  return std::string();
}

absl::StatusOr<std::string> Panel::RunFocus(const CommandArgs& args) {
  const std::string_view name = args.GetString("view");
  View* const view = FindNamedView(name, ViewCommand::kFocus);
  if (view == nullptr) {
    return ListViews(name, ViewCommand::kFocus);
  }
  return FocusView(view);
}

absl::StatusOr<std::string> Panel::FocusView(View* view) {
  // It fails before enabling, so a failure changes nothing.
  if (!views_.AcceptsFocus(view)) {
    return CommandError(
        absl::StrFormat("The %s view takes no keys now.", view->GetName()));
  }
  if (!views_.TryEnable(view)) {
    return CommandError(
        absl::StrFormat("The %s view isn't available now.", view->GetName()));
  }

  // Opening an open panel would move its focus.
  if (!IsOpen()) {
    SetOpen(true);
  }
  views_.Reveal(view);
  views_.SetFocus(view);
  return std::string();
}

std::vector<const View*> Panel::GetNamedViews(ViewCommand command) const {
  std::vector<const View*> views;
  for (const View* const view : views_.GetViews()) {
    if (IsNamedBy(view, command)) {
      views.push_back(view);
    }
  }
  return views;
}

std::vector<std::string> Panel::GetViewNames(ViewCommand command) const {
  std::vector<std::string> names;
  for (const View* const view : GetNamedViews(command)) {
    names.emplace_back(view->GetName());
  }
  return names;
}

absl::StatusOr<std::string> Panel::RunArea(const CommandArgs& args) {
  const std::string_view name = args.GetString("area");
  for (const AreaName& area : kAreaNames) {
    if (area.name == name) {
      views_.SetAreaShown(area.area, !views_.IsAreaShown(area.area));
      return std::string();
    }
  }
  return CommandError(absl::StrFormat("\"%s\" isn't an area. The areas are %s.",
                                      name, JoinNames(GetNames(kAreaNames))));
}

absl::StatusOr<std::string> Panel::RunLayout(const CommandArgs& args) {
  const std::string_view name = args.GetString("layout");
  if (name.empty()) {
    views_.SetBottomLayout(views_.GetBottomLayout() == ViewBottomLayout::kFull
                               ? ViewBottomLayout::kBetween
                               : ViewBottomLayout::kFull);
    return std::string();
  }
  for (const LayoutName& layout : kLayoutNames) {
    if (layout.name == name) {
      views_.SetBottomLayout(layout.layout);
      return std::string();
    }
  }
  return CommandError(
      absl::StrFormat("\"%s\" isn't a layout. The layouts are %s.", name,
                      JoinNames(GetNames(kLayoutNames))));
}

absl::StatusOr<std::string> Panel::RunHelp(const CommandArgs& args) {
  const std::string_view name = args.GetString("command");
  absl::StatusOr<std::string> help;
  if (name.empty()) {
    help = commands_.GetHelp();
  } else {
    help = commands_.GetHelp(name);
  }
  if (help.ok()) {
    views_.Reveal(&log_view_);
  }
  return help;
}

absl::StatusOr<std::string> Panel::RunQuit(const CommandArgs&) {
  quit_ = true;
  return std::string();
}

}  // namespace oz3
