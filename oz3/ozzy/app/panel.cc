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
// shown view that takes keys.
constexpr uint16_t kFocusNextKey = kKeyF6;
constexpr uint16_t kFocusPreviousKey = kKeyF6 | kKeyShift;

// The panel's hot keys of its own, which select the previous or next tab of
// the area that has focus.
constexpr uint16_t kPreviousTabKey = kKeyPageUp | kKeyCtrl;
constexpr uint16_t kNextTabKey = kKeyPageDown | kKeyCtrl;

// The keys of the panel's own views (see ViewKeys).
constexpr uint16_t kLogFocusKey = CtrlKey('L');
constexpr uint16_t kLogViewKey = CtrlKey('L') | kKeyAlt;
constexpr uint16_t kPromptFocusKey = CtrlKey('P');
constexpr ViewKeys kPanelViewKeys[] = {
    {.view = "log", .focus_key = kLogFocusKey, .view_key = kLogViewKey},
    {.view = "prompt", .focus_key = kPromptFocusKey},
};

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

// Returns whether `view` can name a view in `area`: the header's, the left's,
// the right's, and the bottom's, and not the main view, the prompt in the
// footer, or a floating view, such as the error.
bool CanBeNamed(ViewArea area) {
  return area == ViewArea::kHeader || IsTabbedArea(area);
}

// Returns `names` as a list for the user ("a, b, and c", or "a and b").
std::string JoinNames(absl::Span<const std::string_view> names) {
  if (names.size() < 3) {
    return absl::StrJoin(names, " and ");
  }
  return absl::StrCat(absl::StrJoin(names.first(names.size() - 1), ", "),
                      ", and ", names.back());
}

// The error a command returns for the user.
absl::Status CommandError(std::string_view message) {
  return absl::FailedPreconditionError(message);
}

// Returns what `view` or `focus` says when `name` named none of `names`, the
// views it can name: the views if `name` is empty, or else its error.
absl::StatusOr<std::string> ListViews(
    std::string_view name, absl::Span<const std::string_view> names) {
  if (name.empty()) {
    return absl::StrCat("The views are ", JoinNames(names), ".");
  }
  return CommandError(absl::StrFormat("\"%s\" isn't a view. The views are %s.",
                                      name, JoinNames(names)));
}

}  // namespace

std::vector<HotKeyRegistration> AddViewKeys(CommandRegistry* commands,
                                            absl::Span<const ViewKeys> views) {
  std::vector<CommandHotKey> focus_keys;
  std::vector<CommandHotKey> view_keys;
  focus_keys.reserve(views.size());
  view_keys.reserve(views.size());
  for (const ViewKeys& view : views) {
    if (view.focus_key != 0) {
      focus_keys.push_back(
          {.key = view.focus_key, .args = std::string(view.view)});
    }
    if (view.view_key != 0) {
      view_keys.push_back(
          {.key = view.view_key, .args = std::string(view.view)});
    }
  }
  std::vector<HotKeyRegistration> registrations;
  registrations.reserve(2);
  registrations.push_back(commands->AddHotKeys("focus", std::move(focus_keys)));
  registrations.push_back(commands->AddHotKeys("view", std::move(view_keys)));
  return registrations;
}

Panel::Panel(View* main_view) : main_view_(main_view) {
  view_registrations_.push_back(
      views_.Add(main_view_, {.area = ViewArea::kMain}));
  view_registrations_.push_back(
      views_.Add(&status_view_, {.area = ViewArea::kHeader}));
  view_registrations_.push_back(
      views_.Add(&log_view_, {.area = ViewArea::kBottom, .tab = "Log"}));
  view_registrations_.push_back(
      views_.Add(&prompt_view_, {.area = ViewArea::kFooter}));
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
  return false;
}

bool Panel::MainViewHasKeys() const {
  return !views_.AreToolViewsShown() && main_view_->TakesKeys();
}

bool Panel::RunHotKey(uint16_t key) {
  // While the main view has the keys, only a command's hot key marked always
  // is the panel's, not those that move focus or select tabs.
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
  if (key == kNextTabKey || key == kPreviousTabKey) {
    const std::optional<ViewArea> area = views_.GetFocusArea();
    if (area.has_value() && IsTabbedArea(*area)) {
      views_.SelectNextTab(*area, /*backward=*/key == kPreviousTabKey);
      return true;
    }
  }
  std::optional<absl::StatusOr<std::string>> result = commands_.RunHotKey(key);
  if (!result.has_value()) {
    return false;
  }
  ShowResult(*std::move(result));
  return true;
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
  AddCommand({.name = "view",
              .args = "[$view=%ident]",
              .usage = "view [<name>]",
              .summary = "Shows or hides a view, or lists the views.",
              .description =
                  "A view that isn't available now is shown or hidden once "
                  "it is. Hiding the view that has focus focuses the prompt. "
                  "While the log has focus, Up, Down, PageUp, PageDown, "
                  "Home, and End scroll it.",
              .run = std::bind_front(&Panel::RunView, this)});
  AddCommand({.name = "focus",
              .args = "[$view=%ident]",
              .usage = "focus [<name>]",
              .summary = "Focuses a view, showing it, or lists the views.",
              .description =
                  "It opens the panel, and shows the view's area and selects "
                  "its tab too. A view that isn't available now is made "
                  "available where it can be, as the debugger's are by "
                  "opening the debugger.",
              .run = std::bind_front(&Panel::RunFocus, this)});
  AddCommand({.name = "area",
              .args = "$area=%ident",
              .usage = "area left | right | bottom",
              .summary = "Shows or hides an area of the panel.",
              .description =
                  "Each area keeps what it was set to while the panel "
                  "is closed.",
              .hot_keys = {{kLeftAreaKey, "left"},
                           {kRightAreaKey, "right"},
                           {kBottomAreaKey, "bottom"}},
              .run = std::bind_front(&Panel::RunArea, this)});
  AddCommand({.name = "layout",
              .args = "[$layout=%ident]",
              .usage = "layout [full | between]",
              .summary = "Lays out the bottom area, or switches its layout.",
              .description =
                  "The bottom area is full across the whole width, or "
                  "between the left and right areas.",
              .hot_keys = {{kLayoutKey}},
              .run = std::bind_front(&Panel::RunLayout, this)});
  AddCommand(
      {.name = "help",
       .args = "[$command=%ident]",
       .usage = "help [<command>]",
       .summary = "Lists the commands, or describes one.",
       .description =
           "Ctrl+Alt+P closes the panel, F6 and Shift+F6 move focus between "
           "the machine and the views, and Ctrl+PageUp and "
           "Ctrl+PageDown select the previous and next tab of the area that "
           "has focus.",
       .hot_keys = {{kHelpKey}, {kKeyF1}},
       .run = std::bind_front(&Panel::RunHelp, this)});
  AddCommand({.name = "quit",
              .usage = "quit",
              .summary = "Powers the Ozzy off, and quits.",
              .run = std::bind_front(&Panel::RunQuit, this)});
  view_key_registrations_ = AddViewKeys(&commands_, kPanelViewKeys);
}

void Panel::AddCommand(CommandDef def) {
  command_registrations_.push_back(
      commands_.Register(std::make_unique<CommandDef>(std::move(def))));
}

absl::StatusOr<std::string> Panel::RunView(const CommandArgs& args) {
  const std::string_view name = args.GetString("view");
  std::vector<std::string_view> names;
  View* const view = FindNamedView(name, /*focus=*/false, &names);
  if (view != nullptr) {
    return ToggleView(view);
  }
  return ListViews(name, names);
}

View* Panel::FindNamedView(std::string_view name, bool focus,
                           std::vector<std::string_view>* names) const {
  for (View* const view : views_.GetViews()) {
    const ViewArea area = views_.GetPlacement(view).area;
    if (focus && view != &prompt_view_ && !IsTabbedArea(area)) {
      continue;
    }
    if (!focus && !CanBeNamed(area)) {
      continue;
    }
    if (view->GetName() == name) {
      return view;
    }
    names->push_back(view->GetName());
  }
  return nullptr;
}

std::string Panel::ToggleView(View* view) {
  if (!views_.IsEnabled(view)) {
    const bool shown = !views_.IsShown(view);
    views_.SetShown(view, shown);
    const std::string_view will_be = shown ? "shown" : "hidden";
    return absl::StrFormat("The %s view will be %s when it is available.",
                           view->GetName(), will_be);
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
  std::vector<std::string_view> names;
  View* const view = FindNamedView(name, /*focus=*/true, &names);
  if (view != nullptr) {
    return FocusView(view);
  }
  return ListViews(name, names);
}

absl::StatusOr<std::string> Panel::FocusView(View* view) {
  if (!views_.TryEnable(view)) {
    return CommandError(
        absl::StrFormat("The %s view isn't available now.", view->GetName()));
  }

  SetOpen(true);
  views_.Reveal(view);
  views_.SetFocus(view);
  return std::string();
}

absl::StatusOr<std::string> Panel::RunArea(const CommandArgs& args) {
  const std::string_view name = args.GetString("area");
  for (const AreaName& area : kAreaNames) {
    if (area.name == name) {
      views_.SetAreaShown(area.area, !views_.IsAreaShown(area.area));
      return std::string();
    }
  }
  return CommandError(absl::StrFormat(
      "\"%s\" isn't an area. The areas are left, right, and bottom.", name));
}

absl::StatusOr<std::string> Panel::RunLayout(const CommandArgs& args) {
  const std::string_view name = args.GetString("layout");
  ViewBottomLayout layout = ViewBottomLayout::kFull;
  if (name.empty()) {
    if (views_.GetBottomLayout() == ViewBottomLayout::kFull) {
      layout = ViewBottomLayout::kBetween;
    }
  } else if (name == "between") {
    layout = ViewBottomLayout::kBetween;
  } else if (name != "full") {
    return CommandError(absl::StrFormat(
        "\"%s\" isn't a layout. The layouts are full and between.", name));
  }
  views_.SetBottomLayout(layout);
  return std::string();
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
