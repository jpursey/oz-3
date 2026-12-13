// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/panel.h"

#include <cstdint>
#include <memory>
#include <string>
#include <string_view>
#include <tuple>
#include <utility>
#include <vector>

#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "absl/strings/ascii.h"
#include "absl/strings/str_cat.h"
#include "absl/strings/str_join.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/app/choice_view.h"
#include "oz3/ozzy/app/frontend_keys.h"
#include "oz3/ozzy/ui/command_registry.h"
#include "oz3/ozzy/ui/fake_view.h"
#include "oz3/ozzy/ui/keys.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_set.h"
#include "oz3/ozzy/ui/view_testing.h"

namespace oz3 {
namespace {

using ::testing::AllOf;
using ::testing::Contains;
using ::testing::ElementsAre;
using ::testing::HasSubstr;
using ::testing::IsEmpty;
using ::testing::Not;

// The keys of the panel.
constexpr uint16_t kQuitKey = CtrlKey('Q') | kKeyAlt;
constexpr uint16_t kPanelKey = CtrlKey('P') | kKeyAlt;
constexpr uint16_t kMainFocusKey = CtrlKey('O');
constexpr uint16_t kLogFocusKey = CtrlKey('L');
constexpr uint16_t kLogViewKey = CtrlKey('L') | kKeyAlt;
constexpr uint16_t kPromptFocusKey = CtrlKey('P');
constexpr uint16_t kHelpKey = CtrlKey('H');
constexpr uint16_t kLeftAreaKey = kKeyLeft | kKeyCtrl | kKeyAlt;
constexpr uint16_t kRightAreaKey = kKeyRight | kKeyCtrl | kKeyAlt;
constexpr uint16_t kBottomAreaKey = kKeyDown | kKeyCtrl | kKeyAlt;
constexpr uint16_t kLayoutKey = kKeyUp | kKeyCtrl | kKeyAlt;

// A key no view or command of the panel takes.
constexpr uint16_t kPlainKey = 'x';

// A view, the main view by default, that takes every key while `takes_keys`,
// and keeps them.
class KeyView final : public View {
 public:
  explicit KeyView(std::string_view name = "main") : View(name) {}

  bool takes_keys = true;
  std::vector<uint16_t> keys;
  std::vector<KeyChange> changes;

  bool TakesKeys() const override { return takes_keys; }
  bool HandleKey(uint16_t key) override {
    keys.push_back(key);
    return true;
  }
  bool HandleKeyChange(const KeyChange& change) override {
    changes.push_back(change);
    return true;
  }

 protected:
  void LayOutText(TextContent&) const override {}
};

class PanelTest : public ::testing::Test {
 protected:
  // Gives the panel `typed` keys, and `changes`, in one frame.
  void Press(std::vector<uint16_t> typed, std::vector<KeyChange> changes = {}) {
    panel_.HandleKeys(
        {.typed = std::move(typed), .changes = std::move(changes)});
  }

  // Types `line` at the prompt, and enters it, in one frame.
  void Enter(std::string_view line) {
    std::vector<uint16_t> typed(line.begin(), line.end());
    typed.push_back(kKeyEnter);
    Press(std::move(typed));
  }

  // Returns the log's lines, oldest first.
  std::vector<std::string> GetLog() {
    std::vector<std::string> lines;
    for (const std::string& row :
         GetRows(panel_.GetLog()->GetText({.columns = 80, .rows = 30}))) {
      const std::string_view line = absl::StripTrailingAsciiWhitespace(row);
      if (!line.empty()) {
        lines.emplace_back(line);
      }
    }
    return lines;
  }

  // Returns whether the panel's view named `name` is drawn.
  bool IsDrawn(std::string_view name) {
    for (const View* const view : panel_.GetViews()->GetDrawn()) {
      if (view->GetName() == name) {
        return true;
      }
    }
    return false;
  }

  // Returns the name of the view that has focus, or empty if none has.
  std::string_view GetFocusName() {
    const View* const focus = panel_.GetViews()->GetFocus();
    return focus == nullptr ? std::string_view() : focus->GetName();
  }

  // Registers a command, `name`, with `hot_keys`, that returns `result`.
  CommandRegistration RegisterCommand(
      std::string_view name, absl::StatusOr<std::string> result,
      std::vector<CommandHotKey> hot_keys = {}) {
    return panel_.GetCommands()->Register(std::make_unique<CommandDef>(
        CommandDef{.name = std::string(name),
                   .usage = std::string(name),
                   .summary = "A test command.",
                   .hot_keys = std::move(hot_keys),
                   .run = [result](const CommandArgs&) { return result; }}));
  }

  KeyView main_view_;
  Panel panel_{&main_view_};
};

//------------------------------------------------------------------------------
// Opening and closing
//------------------------------------------------------------------------------

TEST_F(PanelTest, StartsClosedWithTheMainViewFocused) {
  EXPECT_FALSE(panel_.IsOpen());
  EXPECT_FALSE(panel_.IsQuitRequested());
  EXPECT_EQ(GetFocusName(), "main");
  EXPECT_TRUE(IsDrawn("main"));
  EXPECT_FALSE(IsDrawn("status"));
  EXPECT_FALSE(IsDrawn("prompt"));
  EXPECT_FALSE(IsDrawn("log"));
  EXPECT_FALSE(IsDrawn("error"));
}

TEST_F(PanelTest, OpenShowsTheStatusAndPromptWithFocus) {
  panel_.SetOpen(true);
  EXPECT_TRUE(panel_.IsOpen());
  EXPECT_EQ(GetFocusName(), "prompt");
  EXPECT_TRUE(IsDrawn("main"));
  EXPECT_TRUE(IsDrawn("status"));
  EXPECT_TRUE(IsDrawn("prompt"));
  EXPECT_FALSE(IsDrawn("log"));

  panel_.SetOpen(false);
  EXPECT_FALSE(panel_.IsOpen());
  EXPECT_EQ(GetFocusName(), "main");
  EXPECT_FALSE(IsDrawn("status"));
}

TEST_F(PanelTest, FocusMainViewOnceItTakesKeys) {
  // While the panel is open and the main view takes keys, the next frame's keys
  // go to it.
  panel_.SetOpen(true);
  panel_.FocusMainViewOnceItTakesKeys();
  EXPECT_EQ(GetFocusName(), "prompt");
  Press({kPlainKey});
  EXPECT_EQ(GetFocusName(), "main");
  EXPECT_TRUE(panel_.IsOpen());
  EXPECT_THAT(main_view_.keys, ElementsAre(kPlainKey));

  // While it takes none, focus stays, and the request is dropped.
  panel_.SetOpen(true);
  main_view_.takes_keys = false;
  panel_.FocusMainViewOnceItTakesKeys();
  Press({});
  EXPECT_EQ(GetFocusName(), "prompt");
  main_view_.takes_keys = true;
  Press({});
  EXPECT_EQ(GetFocusName(), "prompt");

  // While the panel is closed, nothing changes.
  panel_.SetOpen(false);
  panel_.FocusMainViewOnceItTakesKeys();
  Press({});
  EXPECT_FALSE(panel_.IsOpen());
}

TEST_F(PanelTest, FocusMovedToTheMainViewDropsTheFramesKeyChanges) {
  panel_.SetOpen(true);
  panel_.FocusMainViewOnceItTakesKeys();
  Press({}, {{.key = kPlainKey, .held = false}});
  EXPECT_EQ(GetFocusName(), "main");
  EXPECT_THAT(main_view_.changes, IsEmpty());
}

TEST_F(PanelTest, CancelFocusMainView) {
  panel_.SetOpen(true);
  panel_.FocusMainViewOnceItTakesKeys();
  panel_.CancelFocusMainView();
  Press({});
  EXPECT_EQ(GetFocusName(), "prompt");
}

TEST_F(PanelTest, MainViewTakingNoKeysLosesFocusToThePrompt) {
  // Given back by a modal view as it closes.
  FakeView modal("modal", ViewBorder::kNone, ViewInput::kModal);
  ViewRegistration registration =
      panel_.GetViews()->Add(&modal, {.area = ViewArea::kFloating});
  panel_.SetOpen(true);
  panel_.GetViews()->SetFocus(&main_view_);
  panel_.GetViews()->SetShown(&modal, true);
  main_view_.takes_keys = false;
  panel_.GetViews()->SetShown(&modal, false);
  ASSERT_EQ(GetFocusName(), "main");
  Press({});
  EXPECT_EQ(GetFocusName(), "prompt");

  // With the panel closed, the main view keeps it.
  panel_.SetOpen(false);
  Press({});
  EXPECT_EQ(GetFocusName(), "main");
}

TEST_F(PanelTest, OpenForStopFocusesTheViewWhereTheOzzyHadTheKeys) {
  FakeView code("code");
  ViewSet* const views = panel_.GetViews();
  ViewRegistration code_registration =
      views->Add(&code, {.area = ViewArea::kRight});
  views->SetShown(&code, true);
  views->SetAreaShown(ViewArea::kRight, true);

  // A closed panel opens, with the view focused.
  panel_.OpenForStop(&code);
  EXPECT_TRUE(panel_.IsOpen());
  EXPECT_EQ(GetFocusName(), "code");

  // In an open panel, the view takes focus from the main view.
  views->SetFocus(&main_view_);
  panel_.OpenForStop(&code);
  EXPECT_TRUE(panel_.IsOpen());
  EXPECT_EQ(GetFocusName(), "code");

  // Focus on another view stays.
  views->Reveal(panel_.GetLog());
  views->SetFocus(panel_.GetLog());
  panel_.OpenForStop(&code);
  EXPECT_EQ(GetFocusName(), "log");
  panel_.SetOpen(true);  // Focuses the prompt.
  panel_.OpenForStop(&code);
  EXPECT_EQ(GetFocusName(), "prompt");

  // A view that isn't drawn leaves the prompt focused instead.
  views->SetShown(&code, false);
  views->SetFocus(&main_view_);
  panel_.OpenForStop(&code);
  EXPECT_EQ(GetFocusName(), "prompt");
}

TEST_F(PanelTest, OpenForStopFocusesAViewInATabThatTakesNoKeys) {
  // A tool view in a tab is given keys whatever it says of them, so a stop
  // gives it focus.
  KeyView code("code");
  code.takes_keys = false;
  ViewSet* const views = panel_.GetViews();
  ViewRegistration code_registration =
      views->Add(&code, {.area = ViewArea::kRight, .tab = "Debug"});
  views->SetShown(&code, true);
  views->SetAreaShown(ViewArea::kRight, true);
  panel_.OpenForStop(&code);
  EXPECT_EQ(views->GetFocus(), &code);
}

TEST_F(PanelTest, OpeningAnOpenPanelFocusesThePrompt) {
  panel_.SetOpen(true);
  panel_.GetViews()->SetFocus(&main_view_);
  panel_.SetOpen(true);
  EXPECT_EQ(GetFocusName(), "prompt");
}

//------------------------------------------------------------------------------
// Keys
//------------------------------------------------------------------------------

TEST_F(PanelTest, KeysGoToTheMainViewWhileClosed) {
  const KeyChange change = {.key = kPlainKey, .held = true};
  Press({kPlainKey}, {change});
  EXPECT_THAT(main_view_.keys, ElementsAre(kPlainKey));
  EXPECT_THAT(main_view_.changes, ElementsAre(change));
}

TEST_F(PanelTest, QuitKeyQuitsAndTakesNoMoreKeys) {
  Press({kQuitKey, kPlainKey}, {{.key = kPlainKey, .held = true}});
  EXPECT_TRUE(panel_.IsQuitRequested());
  EXPECT_THAT(main_view_.keys, IsEmpty());
  EXPECT_THAT(main_view_.changes, IsEmpty());
}

TEST_F(PanelTest, PanelKeyOpensAndCloses) {
  Press({kPanelKey});
  EXPECT_TRUE(panel_.IsOpen());
  EXPECT_EQ(GetFocusName(), "prompt");
  Press({kPanelKey});
  EXPECT_FALSE(panel_.IsOpen());
  EXPECT_EQ(GetFocusName(), "main");
  EXPECT_THAT(main_view_.keys, IsEmpty());
}

TEST_F(PanelTest, KeyChangesAreDroppedWhenFocusMoves) {
  Press({kPanelKey, kPanelKey}, {{.key = 'P', .held = true}});
  EXPECT_THAT(main_view_.changes, ElementsAre(KeyChange{'P', true}));

  Press({kPanelKey}, {{.key = 'P', .held = false}});
  EXPECT_THAT(main_view_.changes, ElementsAre(KeyChange{'P', true}));
}

TEST_F(PanelTest, HotKeysAreTheMainViewsWhileItHasTheKeys) {
  Press({kLogViewKey, kKeyF6, kLogFocusKey, kPromptFocusKey, kMainFocusKey});
  EXPECT_THAT(main_view_.keys, ElementsAre(kLogViewKey, kKeyF6, kLogFocusKey,
                                           kPromptFocusKey, kMainFocusKey));
  EXPECT_FALSE(panel_.IsOpen());
  EXPECT_FALSE(panel_.GetViews()->IsShown(panel_.GetLog()));
  EXPECT_EQ(GetFocusName(), "main");
  main_view_.keys.clear();

  panel_.SetOpen(true);
  Press({kLogViewKey});
  EXPECT_TRUE(IsDrawn("log"));
  EXPECT_THAT(main_view_.keys, IsEmpty());
}

TEST_F(PanelTest, AlwaysHotKeyRunsWhileTheMainViewHasTheKeys) {
  CommandRegistration stop =
      RegisterCommand("stop", "Stopped.", {{.key = kKeyF5, .always = true}});
  CommandRegistration other = RegisterCommand("other", "Other.", {{kKeyF7}});

  // The always hot key runs, and its frame's presses are dropped, so the main
  // view sees none of the keys that typed it, while a release still reaches
  // it. Other hot keys are the main view's.
  Press({kKeyF5, kKeyF7},
        {{.key = kPlainKey, .held = true}, {.key = 'Y', .held = false}});
  EXPECT_THAT(GetLog(), ElementsAre("Stopped."));
  EXPECT_THAT(main_view_.keys, ElementsAre(kKeyF7));
  EXPECT_THAT(main_view_.changes,
              ElementsAre(KeyChange{.key = 'Y', .held = false}));

  // A frame without it keeps every key change.
  Press({kKeyF7}, {{.key = kPlainKey, .held = true}});
  EXPECT_THAT(main_view_.changes,
              ElementsAre(KeyChange{.key = 'Y', .held = false},
                          KeyChange{.key = kPlainKey, .held = true}));
}

TEST_F(PanelTest, AlwaysHotKeyOnAFocusKeyRunsItsCommand) {
  CommandRegistration run =
      RegisterCommand("run", "Ran.", {{.key = kKeyF6, .always = true}});

  // While the main view has the keys, F6 runs the command rather than moving
  // focus. With the panel open, F6 moves focus, as the panel's own hot key.
  Press({kKeyF6});
  EXPECT_THAT(GetLog(), ElementsAre("Ran."));
  EXPECT_EQ(GetFocusName(), "main");
  panel_.SetOpen(true);
  Press({kKeyF6});
  EXPECT_THAT(GetLog(), ElementsAre("Ran."));
  EXPECT_NE(GetFocusName(), "prompt");
}

TEST_F(PanelTest, HotKeyPressesDontReachTheFocusedMainViewWhileOpen) {
  panel_.SetOpen(true);
  panel_.GetViews()->SetFocus(&main_view_);
  Press({kLogViewKey}, {{.key = 'L', .held = true}});
  EXPECT_TRUE(IsDrawn("log"));
  EXPECT_EQ(GetFocusName(), "main");
  EXPECT_THAT(main_view_.keys, IsEmpty());
  EXPECT_THAT(main_view_.changes, IsEmpty());

  // Its releases still reach it.
  Press({kLogViewKey}, {{.key = 'L', .held = false}});
  EXPECT_THAT(main_view_.changes, ElementsAre(KeyChange{'L', false}));
}

TEST_F(PanelTest, HotKeysRunWhileTheMainViewTakesNoKeys) {
  CommandRegistration other = RegisterCommand("other", "Other.", {{kKeyF7}});
  main_view_.takes_keys = false;

  Press({kKeyF7});
  EXPECT_FALSE(panel_.IsOpen());
  EXPECT_THAT(GetLog(), ElementsAre("Other."));
  Press({kLogViewKey});
  EXPECT_TRUE(IsDrawn("log"));
  EXPECT_THAT(main_view_.keys, IsEmpty());
}

TEST_F(PanelTest, AModalViewTakesKeysAheadOfHotKeys) {
  FakeView modal("modal", ViewBorder::kNone, ViewInput::kModal);
  ViewRegistration registration =
      panel_.GetViews()->Add(&modal, {.area = ViewArea::kFloating});
  panel_.SetOpen(true);
  panel_.GetViews()->SetShown(&modal, true);
  ASSERT_EQ(GetFocusName(), "modal");

  Press({kLogViewKey, kKeyF6});
  EXPECT_FALSE(IsDrawn("log"));
  EXPECT_EQ(GetFocusName(), "modal");

  // The quit and panel keys still work.
  Press({kPanelKey});
  EXPECT_FALSE(panel_.IsOpen());
  Press({kQuitKey});
  EXPECT_TRUE(panel_.IsQuitRequested());
}

TEST_F(PanelTest, FocusKeysMoveFocusWhileOpen) {
  panel_.SetOpen(true);
  Press({kLogViewKey});
  ASSERT_EQ(GetFocusName(), "prompt");

  // The views that take keys, in order, are the main view, the log, and the
  // prompt.
  Press({kKeyF6});
  EXPECT_EQ(GetFocusName(), "main");
  Press({kKeyF6});
  EXPECT_EQ(GetFocusName(), "log");
  Press({kKeyF6 | kKeyShift});
  EXPECT_EQ(GetFocusName(), "main");
  EXPECT_THAT(main_view_.keys, IsEmpty());
}

TEST_F(PanelTest, FocusKeysVisitTheViewsOfEveryTab) {
  // A view in a tab beside the log's, as the debugger's memory view is.
  KeyView memory("memory");
  ViewSet* const views = panel_.GetViews();
  ViewRegistration registration =
      views->Add(&memory, {.area = ViewArea::kBottom, .tab = "Memory"});
  views->SetShown(&memory, true);
  panel_.SetOpen(true);
  Press({kLogViewKey});
  views->SelectTab(ViewArea::kBottom, "Log");
  views->SetFocus(panel_.GetLog());
  ASSERT_FALSE(IsDrawn("memory"));

  // F6 from the log reaches the memory view, showing its tab, which stays
  // selected as focus moves on, and Shift+F6 goes back.
  Press({kKeyF6});
  EXPECT_EQ(GetFocusName(), "memory");
  EXPECT_EQ(views->GetSelectedTab(ViewArea::kBottom), "Memory");
  EXPECT_TRUE(IsDrawn("memory"));
  EXPECT_FALSE(IsDrawn("log"));
  Press({kKeyF6});
  EXPECT_EQ(GetFocusName(), "prompt");
  EXPECT_TRUE(IsDrawn("memory"));
  Press({kKeyF6 | kKeyShift});
  EXPECT_EQ(GetFocusName(), "memory");
  Press({kKeyF6 | kKeyShift});
  EXPECT_EQ(GetFocusName(), "log");
  EXPECT_EQ(views->GetSelectedTab(ViewArea::kBottom), "Log");
  EXPECT_TRUE(IsDrawn("log"));
  EXPECT_FALSE(IsDrawn("memory"));
  EXPECT_THAT(memory.keys, IsEmpty());
}

TEST_F(PanelTest, CtrlPageUpAndPageDownGoToTheFocusedView) {
  KeyView memory("memory");
  ViewSet* const views = panel_.GetViews();
  ViewRegistration registration =
      views->Add(&memory, {.area = ViewArea::kBottom, .tab = "Memory"});
  views->SetShown(&memory, true);
  panel_.SetOpen(true);
  Press({kLogViewKey});
  views->SelectTab(ViewArea::kBottom, "Memory");
  views->SetFocus(&memory);

  // The keys select no tab: the focused view is given them.
  Press({kKeyPageUp | kKeyCtrl, kKeyPageDown | kKeyCtrl});
  EXPECT_EQ(views->GetSelectedTab(ViewArea::kBottom), "Memory");
  EXPECT_EQ(GetFocusName(), "memory");
  EXPECT_THAT(memory.keys,
              ElementsAre(kKeyPageUp | kKeyCtrl, kKeyPageDown | kKeyCtrl));
}

TEST_F(PanelTest, KeysGoToTheFocusedViewWhileOpen) {
  panel_.SetOpen(true);
  panel_.GetViews()->SetFocus(&main_view_);
  Press({kPlainKey});
  EXPECT_THAT(main_view_.keys, ElementsAre(kPlainKey));
}

//------------------------------------------------------------------------------
// Lines, results, and errors
//------------------------------------------------------------------------------

TEST_F(PanelTest, LineIsRunAndLogged) {
  CommandRegistration said = RegisterCommand("said", "It said.");
  CommandRegistration quiet = RegisterCommand("quiet", "");
  panel_.SetOpen(true);
  Enter("said");
  Enter("quiet");
  EXPECT_THAT(GetLog(), ElementsAre("> said", "It said.", "> quiet"));
  EXPECT_FALSE(IsDrawn("log"));
  EXPECT_FALSE(IsDrawn("error"));
}

TEST_F(PanelTest, TabCompletesAtThePrompt) {
  panel_.SetOpen(true);
  Press({'l', kKeyTab, 'b', kKeyTab, kKeyEnter});
  EXPECT_THAT(GetLog(), ElementsAre("> layout between"));
  EXPECT_FALSE(IsDrawn("log"));
}

TEST_F(PanelTest, TabListsWordsInTheLogAndShowsIt) {
  CommandRegistration said = RegisterCommand("said", "It said.");
  panel_.SetOpen(true);
  Press({kKeyTab});
  EXPECT_THAT(GetLog(),
              ElementsAre("area  focus  help  layout  quit  said  view"));
  EXPECT_TRUE(IsDrawn("log"));
  EXPECT_EQ(GetFocusName(), "prompt");
}

TEST_F(PanelTest, CommandsCompleteTheirArguments) {
  ViewSet* const views = panel_.GetViews();
  FakeView left("left");
  FakeView footer("footer");
  ViewRegistration left_reg = views->Add(&left, {.area = ViewArea::kLeft});
  ViewRegistration footer_reg =
      views->Add(&footer, {.area = ViewArea::kFooter});
  CommandRegistry* const commands = panel_.GetCommands();
  EXPECT_THAT(commands->Complete("view ").words,
              ElementsAre("status", "log", "left"));
  EXPECT_THAT(commands->Complete("focus ").words,
              ElementsAre("main", "log", "prompt", "left"));
  EXPECT_THAT(commands->Complete("view log ").words, IsEmpty());
  EXPECT_THAT(commands->Complete("area ").words,
              ElementsAre("left", "right", "bottom"));
  EXPECT_THAT(commands->Complete("area left ").words, IsEmpty());
  EXPECT_THAT(commands->Complete("layout ").words,
              ElementsAre("full", "between"));
  EXPECT_THAT(commands->Complete("help l").words, ElementsAre("layout"));
  EXPECT_THAT(commands->Complete("help layout ").words, IsEmpty());
  EXPECT_THAT(commands->Complete("quit ").words, IsEmpty());
}

TEST_F(PanelTest, CommandErrorIsShownAndLogged) {
  CommandRegistration fails =
      RegisterCommand("fails", absl::FailedPreconditionError("It failed."));
  panel_.SetOpen(true);
  Enter("fails");
  EXPECT_THAT(GetLog(), ElementsAre("> fails", "It failed."));
  EXPECT_TRUE(IsDrawn("error"));
  EXPECT_EQ(GetFocusName(), "error");

  // Enter dismisses the error, giving focus back to the prompt.
  Press({kKeyEnter});
  EXPECT_FALSE(IsDrawn("error"));
  EXPECT_EQ(GetFocusName(), "prompt");

  Enter("bogus");
  EXPECT_THAT(GetLog(), Contains(HasSubstr("Unknown command \"bogus\".")));
  EXPECT_TRUE(IsDrawn("error"));
}

TEST_F(PanelTest, HotKeyErrorIsShown) {
  CommandRegistration fails = RegisterCommand(
      "fails", absl::FailedPreconditionError("It failed."), {{kKeyF2}});
  panel_.SetOpen(true);
  Press({kKeyF2});
  EXPECT_THAT(GetLog(), ElementsAre("It failed."));
  EXPECT_TRUE(IsDrawn("error"));
}

TEST_F(PanelTest, ShowErrorShowsAndLogsWhileClosed) {
  panel_.ShowError("Something failed.");
  EXPECT_THAT(GetLog(), ElementsAre("Something failed."));
  EXPECT_TRUE(IsDrawn("error"));
  EXPECT_FALSE(panel_.IsOpen());
}

//------------------------------------------------------------------------------
// Choices
//------------------------------------------------------------------------------

TEST_F(PanelTest, ChoiceRunsTheChosenOption) {
  panel_.SetOpen(true);
  std::vector<std::string> chosen;
  ChoiceHandle handle = panel_.Choose(
      "Which?", {"one", "two"}, [&chosen](int index, std::string_view option) {
        chosen.push_back(absl::StrCat(index, " ", option));
      });
  EXPECT_TRUE(IsDrawn("choice"));
  EXPECT_EQ(GetFocusName(), "choice");

  // It takes every key, the panel's hot keys included, and logs nothing.
  Press({kLogFocusKey, kKeyDown, kKeyEnter});
  EXPECT_FALSE(IsDrawn("choice"));
  EXPECT_EQ(GetFocusName(), "prompt");
  EXPECT_THAT(chosen, ElementsAre("1 two"));
  EXPECT_THAT(GetLog(), IsEmpty());
}

TEST_F(PanelTest, ChoiceMayShowAnError) {
  panel_.SetOpen(true);
  ChoiceHandle handle = panel_.Choose(
      "Which?", {"one"},
      [this](int, std::string_view) { panel_.ShowError("It failed."); });
  Press({kKeyEnter});
  EXPECT_FALSE(IsDrawn("choice"));
  EXPECT_TRUE(IsDrawn("error"));
  EXPECT_EQ(GetFocusName(), "error");
  Press({kKeyEnter});
  EXPECT_EQ(GetFocusName(), "prompt");
}

TEST_F(PanelTest, ChoiceCanceledRunsNothing) {
  panel_.SetOpen(true);
  bool ran = false;
  auto choose = [this, &ran] {
    return panel_.Choose("Which?", {"one"},
                         [&ran](int, std::string_view) { ran = true; });
  };
  ChoiceHandle handle = choose();
  Press({kKeyEscape});
  EXPECT_FALSE(IsDrawn("choice"));
  EXPECT_EQ(GetFocusName(), "prompt");

  // Nor does one whose handle is gone.
  handle = choose();
  handle = ChoiceHandle();
  EXPECT_FALSE(IsDrawn("choice"));
  EXPECT_EQ(GetFocusName(), "prompt");
  Press({kKeyEnter});
  EXPECT_FALSE(ran);
}

TEST_F(PanelTest, ErrorIsOverTheChoice) {
  panel_.SetOpen(true);
  bool ran = false;
  ChoiceHandle handle = panel_.Choose(
      "Which?", {"one"}, [&ran](int, std::string_view) { ran = true; });
  panel_.ShowError("Something failed.");
  EXPECT_EQ(GetFocusName(), "error");
  Press({kKeyEnter});
  EXPECT_EQ(GetFocusName(), "choice");
  EXPECT_FALSE(ran);
  Press({kKeyEnter});
  EXPECT_TRUE(ran);
}

//------------------------------------------------------------------------------
// Commands
//------------------------------------------------------------------------------

TEST_F(PanelTest, ViewShowsAndHidesTheStatusAndLog) {
  panel_.SetOpen(true);
  Enter("view log");
  EXPECT_TRUE(IsDrawn("log"));
  Enter("view log");
  EXPECT_FALSE(IsDrawn("log"));
  Press({kLogViewKey});
  EXPECT_TRUE(IsDrawn("log"));

  Enter("view status");
  EXPECT_FALSE(IsDrawn("status"));
  Enter("view status");
  EXPECT_TRUE(IsDrawn("status"));

  Enter("view bogus");
  EXPECT_THAT(GetLog(),
              Contains("\"bogus\" isn't a view. The views are status and "
                       "log."));
  EXPECT_TRUE(IsDrawn("error"));
}

TEST_F(PanelTest, ViewNamesTheViewsInTheHeaderAndTabbedAreas) {
  ViewSet* const views = panel_.GetViews();
  FakeView left("left");
  FakeView right("right");
  FakeView footer("footer");
  FakeView floating("floating");
  ViewRegistration left_reg = views->Add(&left, {.area = ViewArea::kLeft});
  ViewRegistration right_reg = views->Add(&right, {.area = ViewArea::kRight});
  ViewRegistration footer_reg =
      views->Add(&footer, {.area = ViewArea::kFooter});
  ViewRegistration floating_reg =
      views->Add(&floating, {.area = ViewArea::kFloating});
  panel_.SetOpen(true);
  Enter("view right");
  EXPECT_TRUE(IsDrawn("right"));
  for (const std::string_view name : {"main", "prompt", "footer", "floating"}) {
    Enter(absl::StrCat("view ", name));
    Press({kKeyEscape});
  }
  EXPECT_FALSE(IsDrawn("footer"));
  EXPECT_FALSE(IsDrawn("floating"));
  Enter("view");
  EXPECT_THAT(GetLog(),
              AllOf(Contains("\"main\" isn't a view. The views are status, "
                             "log, left, and right."),
                    Contains("\"prompt\" isn't a view. The views are "
                             "status, log, left, and right."),
                    Contains("The views are status, log (Ctrl+L, Ctrl+Alt+L), "
                             "left, and right.")));
}

TEST_F(PanelTest, ViewSetsADisabledViewForWhenItIsEnabled) {
  ViewSet* const views = panel_.GetViews();
  FakeView right("right");
  ViewRegistration right_reg =
      views->Add(&right, {.area = ViewArea::kRight, .tab = "Right"});
  views->SetEnabled(&right, false);
  views->SetAreaShown(ViewArea::kRight, false);
  panel_.SetOpen(true);
  Enter("view right");
  Enter("view right");
  Enter("view right");
  EXPECT_THAT(GetLog(),
              AllOf(Contains("The right view will be shown when it is "
                             "available."),
                    Contains("The right view will be hidden when it is "
                             "available.")));
  EXPECT_TRUE(views->IsShown(&right));
  EXPECT_FALSE(IsDrawn("right"));
  EXPECT_FALSE(views->IsAreaShown(ViewArea::kRight));
  EXPECT_EQ(GetFocusName(), "prompt");

  // Enabled, it is drawn once its area is shown.
  views->SetEnabled(&right, true);
  views->SetAreaShown(ViewArea::kRight, true);
  EXPECT_TRUE(IsDrawn("right"));
  EXPECT_EQ(GetFocusName(), "prompt");
}

TEST_F(PanelTest, ViewRevealsTheLogWithItsArea) {
  panel_.SetOpen(true);
  panel_.GetViews()->SetAreaShown(ViewArea::kBottom, false);
  Enter("view log");
  EXPECT_TRUE(panel_.GetViews()->IsAreaShown(ViewArea::kBottom));
  EXPECT_TRUE(IsDrawn("log"));
}

TEST_F(PanelTest, AreaShowsAndHidesAnArea) {
  ViewSet* const views = panel_.GetViews();
  panel_.SetOpen(true);
  for (const auto& [name, area, key] :
       {std::tuple{"left", ViewArea::kLeft, kLeftAreaKey},
        std::tuple{"right", ViewArea::kRight, kRightAreaKey},
        std::tuple{"bottom", ViewArea::kBottom, kBottomAreaKey}}) {
    SCOPED_TRACE(name);
    const bool shown = views->IsAreaShown(area);
    Enter(absl::StrCat("area ", name));
    EXPECT_EQ(views->IsAreaShown(area), !shown);
    Press({key});
    EXPECT_EQ(views->IsAreaShown(area), shown);
  }

  Enter("area top");
  EXPECT_THAT(GetLog(), Contains("\"top\" isn't an area. The areas are left, "
                                 "right, and bottom."));
}

TEST_F(PanelTest, LayoutSwitchesOrSetsTheBottomsLayout) {
  ViewSet* const views = panel_.GetViews();
  panel_.SetOpen(true);
  ASSERT_EQ(views->GetBottomLayout(), ViewBottomLayout::kFull);
  Enter("layout");
  EXPECT_EQ(views->GetBottomLayout(), ViewBottomLayout::kBetween);
  Press({kLayoutKey});
  EXPECT_EQ(views->GetBottomLayout(), ViewBottomLayout::kFull);
  Enter("layout between");
  EXPECT_EQ(views->GetBottomLayout(), ViewBottomLayout::kBetween);
  Enter("layout between");
  EXPECT_EQ(views->GetBottomLayout(), ViewBottomLayout::kBetween);
  Enter("layout full");
  EXPECT_EQ(views->GetBottomLayout(), ViewBottomLayout::kFull);

  Enter("layout bogus");
  EXPECT_EQ(views->GetBottomLayout(), ViewBottomLayout::kFull);
  EXPECT_THAT(GetLog(), Contains("\"bogus\" isn't a layout. The layouts are "
                                 "full and between."));
}

TEST_F(PanelTest, HelpListsTheCommandsAndShowsTheLog) {
  CommandRegistration said = RegisterCommand("said", "It said.");
  panel_.SetOpen(true);
  Press({kHelpKey});
  EXPECT_TRUE(IsDrawn("log"));
  EXPECT_THAT(GetLog(), AllOf(Contains(HasSubstr("view [<name>]")),
                              Contains(HasSubstr("help [<command>]")),
                              Contains(HasSubstr("quit")),
                              Contains(HasSubstr("A test command."))));

  Enter("view log");
  ASSERT_FALSE(IsDrawn("log"));
  Press({kKeyF1});
  EXPECT_TRUE(IsDrawn("log"));
}

TEST_F(PanelTest, HelpDescribesACommand) {
  panel_.SetOpen(true);
  Enter("help layout");
  EXPECT_TRUE(IsDrawn("log"));
  EXPECT_THAT(GetLog(), Contains(HasSubstr("between the left and right")));
}

TEST_F(PanelTest, HelpForAnUnknownCommandDoesNotShowTheLog) {
  panel_.SetOpen(true);
  Enter("help bogus");
  EXPECT_FALSE(IsDrawn("log"));
  EXPECT_TRUE(IsDrawn("error"));
  EXPECT_THAT(GetLog(), Not(IsEmpty()));
}

TEST_F(PanelTest, FocusShowsAndFocusesTheLogWhereverItIs) {
  ViewSet* const views = panel_.GetViews();
  FakeView other("other");
  ViewRegistration other_reg =
      views->Add(&other, {.area = ViewArea::kBottom, .tab = "Other"});
  views->SetShown(&other, true);
  panel_.SetOpen(true);

  // Hidden.
  Press({kLogFocusKey});
  EXPECT_TRUE(IsDrawn("log"));
  EXPECT_EQ(GetFocusName(), "log");

  // Shown, with the prompt focused.
  Press({kPromptFocusKey});
  EXPECT_EQ(GetFocusName(), "prompt");
  Press({kLogFocusKey});
  EXPECT_EQ(GetFocusName(), "log");

  // Another tab selected.
  views->SelectTab(ViewArea::kBottom, "Other");
  EXPECT_EQ(GetFocusName(), "other");
  Press({kLogFocusKey});
  EXPECT_EQ(views->GetSelectedTab(ViewArea::kBottom), "Log");
  EXPECT_EQ(GetFocusName(), "log");

  // Its area hidden.
  views->SetAreaShown(ViewArea::kBottom, false);
  EXPECT_EQ(GetFocusName(), "prompt");
  Enter("focus log");
  EXPECT_TRUE(views->IsAreaShown(ViewArea::kBottom));
  EXPECT_EQ(GetFocusName(), "log");
  EXPECT_THAT(GetLog(), ElementsAre("> focus log"));
}

TEST_F(PanelTest, FocusOpensThePanelWhileTheMainViewTakesNoKeys) {
  main_view_.takes_keys = false;
  Press({kLogFocusKey});
  EXPECT_TRUE(panel_.IsOpen());
  EXPECT_EQ(GetFocusName(), "log");

  panel_.SetOpen(false);
  Press({kPromptFocusKey});
  EXPECT_TRUE(panel_.IsOpen());
  EXPECT_EQ(GetFocusName(), "prompt");
  EXPECT_THAT(main_view_.keys, IsEmpty());
}

TEST_F(PanelTest, FocusNamesTheMainViewThePromptAndTheViewsInTabbedAreas) {
  ViewSet* const views = panel_.GetViews();
  FakeView right("right");
  ViewRegistration right_reg = views->Add(&right, {.area = ViewArea::kRight});
  panel_.SetOpen(true);
  Enter("focus");
  Enter("focus status");
  Press({kKeyEscape});
  // The log wraps its lines, so they are read joined.
  EXPECT_THAT(
      absl::StrJoin(GetLog(), ""),
      AllOf(HasSubstr("The views are main (Ctrl+O), log (Ctrl+L, Ctrl+Alt+L), "
                      "prompt (Ctrl+P), and right."),
            HasSubstr("\"status\" isn't a view. The views are main, log, "
                      "prompt, and right.")));
  Enter("focus right");
  EXPECT_EQ(GetFocusName(), "right");
  Press({kPromptFocusKey});
  Enter("focus main");
  EXPECT_EQ(GetFocusName(), "main");
}

TEST_F(PanelTest, MainFocusKeyFocusesTheMainViewWhileOpen) {
  panel_.SetOpen(true);
  Press({kMainFocusKey});
  EXPECT_TRUE(panel_.IsOpen());
  EXPECT_EQ(GetFocusName(), "main");
  EXPECT_THAT(main_view_.keys, IsEmpty());
}

TEST_F(PanelTest, FocusingTheMainViewFailsWhileItTakesNoKeys) {
  // With the panel closed, it stays closed.
  main_view_.takes_keys = false;
  Press({kMainFocusKey});
  EXPECT_FALSE(panel_.IsOpen());
  EXPECT_THAT(GetLog(), ElementsAre("The main view takes no keys now."));
  EXPECT_TRUE(IsDrawn("error"));
  Press({kKeyEscape});

  panel_.SetOpen(true);
  Enter("focus main");
  EXPECT_THAT(GetLog(), Contains("The main view takes no keys now."));
  Press({kKeyEscape});
  EXPECT_EQ(GetFocusName(), "prompt");
}

TEST_F(PanelTest, FocusEnablesADisabledViewByItsEnabler) {
  ViewSet* const views = panel_.GetViews();
  FakeView right("right");
  FakeView left("left");
  ViewRegistration right_reg =
      views->Add(&right, {.area = ViewArea::kRight, .tab = "Right"}, {},
                 [views, &right] { views->SetEnabled(&right, true); });
  ViewRegistration left_reg = views->Add(&left, {.area = ViewArea::kLeft});
  views->SetEnabled(&right, false);
  views->SetEnabled(&left, false);
  panel_.SetOpen(true);

  // Without an enabler, it stays disabled.
  Enter("focus left");
  EXPECT_THAT(GetLog(), Contains("The left view isn't available now."));
  EXPECT_FALSE(views->IsShown(&left));
  Press({kKeyEscape});
  EXPECT_EQ(GetFocusName(), "prompt");

  Enter("focus right");
  EXPECT_TRUE(IsDrawn("right"));
  EXPECT_EQ(GetFocusName(), "right");
}

TEST_F(PanelTest, ViewKeyHidingTheFocusedViewFocusesThePrompt) {
  // Another view in the log's tab, which the view set would focus.
  ViewSet* const views = panel_.GetViews();
  FakeView other("other");
  ViewRegistration other_reg =
      views->Add(&other, {.area = ViewArea::kBottom, .tab = "Log", .order = 1});
  views->SetShown(&other, true);
  panel_.SetOpen(true);
  Press({kLogFocusKey});
  ASSERT_EQ(GetFocusName(), "log");
  Press({kLogViewKey});
  EXPECT_FALSE(IsDrawn("log"));
  EXPECT_TRUE(IsDrawn("other"));
  EXPECT_EQ(GetFocusName(), "prompt");
}

TEST_F(PanelTest, ViewKeyLeavesFocusWhereItIsOtherwise) {
  ViewSet* const views = panel_.GetViews();
  FakeView right("right");
  ViewRegistration right_reg = views->Add(&right, {.area = ViewArea::kRight});
  views->SetShown(&right, true);
  panel_.SetOpen(true);
  views->SetFocus(&right);
  Press({kLogViewKey});
  EXPECT_TRUE(IsDrawn("log"));
  EXPECT_EQ(GetFocusName(), "right");
  Press({kLogViewKey});
  EXPECT_FALSE(IsDrawn("log"));
  EXPECT_EQ(GetFocusName(), "right");
}

TEST_F(PanelTest, ShowKeyWhileClosedOpensThePanelAndShowsTheView) {
  main_view_.takes_keys = false;
  ViewSet* const views = panel_.GetViews();
  views->Reveal(panel_.GetLog());
  views->SetAreaShown(ViewArea::kBottom, false);
  Press({kLogViewKey});
  EXPECT_TRUE(panel_.IsOpen());
  EXPECT_TRUE(IsDrawn("log"));
  EXPECT_EQ(GetFocusName(), "prompt");

  // With the panel open, it hides the view.
  Press({kLogViewKey});
  EXPECT_TRUE(panel_.IsOpen());
  EXPECT_FALSE(IsDrawn("log"));
}

TEST_F(PanelTest, AViewsKeysFocusAndShowIt) {
  constexpr uint16_t kFocusKey = CtrlKey('G');
  constexpr uint16_t kShowKey = CtrlKey('G') | kKeyAlt;
  ViewSet* const views = panel_.GetViews();
  FakeView right("right");
  ViewRegistration right_reg =
      views->Add(&right, {.area = ViewArea::kRight},
                 {.focus_key = kFocusKey, .show_key = kShowKey});
  panel_.SetOpen(true);
  Press({kShowKey});
  EXPECT_TRUE(IsDrawn("right"));
  EXPECT_EQ(GetFocusName(), "prompt");
  Press({kShowKey});
  EXPECT_FALSE(IsDrawn("right"));
  Press({kFocusKey});
  EXPECT_TRUE(IsDrawn("right"));
  EXPECT_EQ(GetFocusName(), "right");

  // Removed, its keys are no keys.
  right_reg.Reset();
  Press({kPromptFocusKey, kFocusKey});
  EXPECT_EQ(GetFocusName(), "prompt");
}

TEST_F(PanelTest, ACommandsHotKeyComesBeforeAViewsKey) {
  ViewSet* const views = panel_.GetViews();
  FakeView right("right");
  ViewRegistration right_reg = views->Add(&right, {.area = ViewArea::kRight},
                                          {.focus_key = CtrlKey('G')});
  CommandRegistration other =
      RegisterCommand("other", "Other.", {{CtrlKey('G')}});
  panel_.SetOpen(true);
  Press({CtrlKey('G')});
  EXPECT_THAT(GetLog(), ElementsAre("Other."));
  EXPECT_EQ(GetFocusName(), "prompt");
}

TEST_F(PanelTest, AltGrCharactersReachThePrompt) {
  // A frontend gives a character AltGr types, which is Ctrl+Alt, as that
  // character with both held, so none is a hot key.
  panel_.SetOpen(true);
  std::vector<uint16_t> typed;
  for (const char c : std::string_view("@lumdrp{}")) {
    typed.push_back(static_cast<uint16_t>(c | kKeyCtrl | kKeyAlt));
  }
  Press(std::move(typed));
  EXPECT_EQ(GetFocusName(), "prompt");
  EXPECT_FALSE(IsDrawn("log"));
  Press({kKeyEnter});
  EXPECT_THAT(GetLog(), Contains("> @lumdrp{}"));
}

TEST_F(PanelTest, QuitCommandQuits) {
  panel_.SetOpen(true);
  Enter("quit");
  EXPECT_TRUE(panel_.IsQuitRequested());
}

}  // namespace
}  // namespace oz3
