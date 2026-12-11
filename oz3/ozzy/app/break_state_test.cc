// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/break_state.h"

#include <cstdint>
#include <string>
#include <string_view>
#include <vector>

#include "absl/time/time.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/devices/screen/screen.h"
#include "oz3/ozzy/app/app_state_testing.h"
#include "oz3/ozzy/app/frontend_keys.h"
#include "oz3/ozzy/app/off_state.h"
#include "oz3/ozzy/app/on_state.h"
#include "oz3/ozzy/app/run_state.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/machine/ozzy_testing.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_set.h"
#include "oz3/ozzy/ui/view_testing.h"

namespace oz3 {
namespace {

using ::testing::Each;
using ::testing::ElementsAre;
using ::testing::HasSubstr;
using ::testing::IsEmpty;
using ::testing::StartsWith;
using ::testing::UnorderedElementsAreArray;

// The time of an update, at about 60 frames a second.
constexpr absl::Duration kFrameTime = absl::Microseconds(16667);

// Loops, never stopping by itself.
constexpr std::string_view kLoop = R"---(
    .STACK 0
    loop:
        JP loop
)---";

class BreakStateTest : public AppStateTest {
 protected:
  // Loads `program` on core 0 at the first power on, leaving the Ozzys of later
  // ones to boot as they would.
  void LoadAtFirstPowerOn(std::string_view program) {
    on_power_on_ = [this, program](Ozzy& ozzy) {
      if (power_on_count_ == 1) {
        EXPECT_TRUE(LoadOnCore0(ozzy, program));
      }
    };
  }

  // Powers on with `program` on core 0, and runs it to its first stop.
  void StopAtFirstBreak(std::string_view program = kStateTestBreakThenCall) {
    LoadAtFirstPowerOn(program);
    Enter<OnState>();
    states_->Update(kFrameTime);
    ASSERT_TRUE(IsActive<BreakState>());
  }

  // Returns the drawn view named `name`, or null if none is drawn.
  const View* FindDrawnView(std::string_view name) {
    for (const View* const view : panel_.GetViews()->GetDrawn()) {
      if (view->GetName() == name) {
        return view;
      }
    }
    return nullptr;
  }

  // Returns the names of the views that are shown.
  std::vector<std::string> GetShownNames() {
    std::vector<std::string> names;
    for (const View* const view : panel_.GetViews()->GetViews()) {
      if (panel_.GetViews()->IsShown(view)) {
        names.emplace_back(view->GetName());
      }
    }
    return names;
  }

  // Returns the name of the view that has focus.
  std::string_view GetFocus() {
    return panel_.GetViews()->GetFocus()->GetName();
  }

  // Shows the log, and gives it focus.
  void RevealLogWithFocus() {
    panel_.GetViews()->Reveal(panel_.GetLog());
    panel_.GetViews()->SetFocus(panel_.GetLog());
  }

  // Returns the characters of the first two cells of the screen's top row, as
  // the machine view shows them.
  std::u32string GetScreenTopLeft() {
    const ScreenPicture& picture = host_->GetOzzy()->GetScreen()->GetPicture();
    const TextContent& text = machine_view_.GetText(
        {.columns = picture.columns, .rows = picture.rows});
    return {text.cells[0].code_point, text.cells[1].code_point};
  }

  // Returns the addresses the log says core 0 is at, in order.
  std::vector<std::string> GetCore0Places() {
    constexpr std::string_view kPrefix = "Core 0 is at ";
    std::vector<std::string> places;
    for (const std::string& line : GetLog()) {
      if (line.starts_with(kPrefix)) {
        places.push_back(line.substr(kPrefix.size()));
      }
    }
    return places;
  }
};

TEST_F(BreakStateTest, StopEntersBreakState) {
  CreateStates();
  StopAtFirstBreak();

  // The stop is in the log, which isn't shown, and is the status's part. The
  // panel opens, and the Ozzy gets no keys.
  EXPECT_THAT(GetLog(), ElementsAre("Stopped: core 0 at a break",
                                    "Core 0 is at 0:100B."));
  EXPECT_FALSE(panel_.GetViews()->IsDrawn(panel_.GetLog()));
  EXPECT_EQ(status_part_.GetText(), ", stopped: core 0 at a break");
  EXPECT_TRUE(panel_.IsOpen());
  EXPECT_FALSE(machine_view_.TakesKeys());
  for (const std::string_view name :
       {"continue", "step", "over", "out", "core"}) {
    EXPECT_TRUE(HasCommand(name)) << name;
  }

  // Updates don't run the Ozzy while it is stopped.
  const int64_t frames = stats_.frames;
  states_->Update(kFrameTime);
  EXPECT_EQ(stats_.frames, frames);
  EXPECT_TRUE(IsActive<BreakState>());
}

TEST_F(BreakStateTest, ContinueRunsAndLeavesThePanelTheStopOpened) {
  CreateStates();
  StopAtFirstBreak();
  EXPECT_EQ(Run("continue"), "");
  states_->Update(kFrameTime);
  EXPECT_TRUE(IsActive<RunState>());
  EXPECT_TRUE(machine_view_.TakesKeys());

  // The panel stays open, and the machine view has focus by the next frame's
  // keys.
  panel_.HandleKeys({});
  EXPECT_TRUE(panel_.IsOpen());
  EXPECT_EQ(GetFocus(), "machine");
  EXPECT_FALSE(HasCommand("continue"));
  EXPECT_EQ(status_part_.GetText(), "");
}

TEST_F(BreakStateTest, ContinueKeepsAPanelThatWasOpen) {
  CreateStates();
  panel_.SetOpen(true);
  RevealLogWithFocus();
  StopAtFirstBreak();

  // The stop leaves the panel and its focus as they were.
  EXPECT_EQ(GetFocus(), "log");
  Run("continue");
  states_->Update(kFrameTime);
  EXPECT_TRUE(IsActive<RunState>());
  EXPECT_TRUE(panel_.IsOpen());

  // The Ozzy runs on, so the machine view has focus by the next frame's keys.
  panel_.HandleKeys({});
  EXPECT_EQ(GetFocus(), "machine");
}

TEST_F(BreakStateTest, StopTakesFocusFromTheMachineView) {
  CreateStates();
  panel_.SetOpen(true);
  panel_.GetViews()->SetFocus(&machine_view_);
  StopAtFirstBreak();
  EXPECT_EQ(GetFocus(), "code");
}

TEST_F(BreakStateTest, StopThatOpensThePanelGivesTheCodeViewFocus) {
  CreateStates();
  StopAtFirstBreak();
  EXPECT_TRUE(panel_.IsOpen());
  EXPECT_EQ(GetFocus(), "code");
  EXPECT_NE(FindDrawnView("code"), nullptr);
}

TEST_F(BreakStateTest, StopLeavesFocusOnThePrompt) {
  CreateStates();
  panel_.SetOpen(true);
  ASSERT_EQ(GetFocus(), "prompt");
  StopAtFirstBreak();
  EXPECT_EQ(GetFocus(), "prompt");
  EXPECT_NE(FindDrawnView("code"), nullptr);
}

TEST_F(BreakStateTest, StopShowsTheCodeViewAndNothingElse) {
  CreateStates();
  panel_.SetOpen(true);
  ViewSet* const views = panel_.GetViews();
  View* const code = FindView("code");
  views->SetShown(code, false);
  std::vector<std::string> shown = GetShownNames();
  shown.push_back("code");
  StopAtFirstBreak();

  // The code view a stop shows is drawn, and every other view is shown or
  // hidden as it was.
  EXPECT_EQ(FindDrawnView("code"), code);
  EXPECT_THAT(GetShownNames(), UnorderedElementsAreArray(shown));
  EXPECT_FALSE(views->IsDrawn(panel_.GetLog()));
}

TEST_F(BreakStateTest, CodeViewShowsTheBootRomsSource) {
  // With no program loaded, the boot ROM waits for a disk, and the host has
  // its source, though no file or map names it.
  CreateStates();
  Enter<OnState>();
  states_->Update(kFrameTime);
  Run("break");
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<BreakState>());
  panel_.GetViews()->Update();
  const TextContent& text =
      FindView("code")->GetText({.columns = 26, .rows = 1});
  EXPECT_EQ(GetRowText(text, 0), "\"<BOOTROM>\" <boot_rom.oza>");
}

TEST_F(BreakStateTest, CodeViewHasNoStopAfterARestartOrPowerOff) {
  CreateStates();
  StopAtFirstBreak();
  View* const code = FindView("code");
  Run("restart");
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<RunState>());
  panel_.GetViews()->Update();
  EXPECT_EQ(GetRowText(code->GetText({.columns = 23, .rows = 1}), 0),
            "The Ozzy isn't stopped.");
  EXPECT_FALSE(code->HandleKey(kKeyDown));

  Run("break");
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<BreakState>());
  Run("off");
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<OffState>());
  panel_.GetViews()->Update();
  EXPECT_EQ(GetRowText(code->GetText({.columns = 23, .rows = 1}), 0),
            "The Ozzy isn't stopped.");
  EXPECT_FALSE(code->HandleKey(kKeyDown));
}

TEST_F(BreakStateTest, StepsLeaveThePanelAsItIs) {
  CreateStates();
  StopAtFirstBreak();

  // A step that stops again leaves the panel the stop opened, and its focus, as
  // they are, at the code view the stop gave it or another view.
  Run("step");
  states_->Update(kFrameTime);
  panel_.HandleKeys({});
  ASSERT_TRUE(IsActive<BreakState>());
  EXPECT_TRUE(panel_.IsOpen());
  EXPECT_EQ(GetFocus(), "code");
  RevealLogWithFocus();
  Run("step");
  states_->Update(kFrameTime);
  panel_.HandleKeys({});
  EXPECT_EQ(GetFocus(), "log");
}

TEST_F(BreakStateTest, StepThatRunsOnKeepsThePanelOpen) {
  OzzySettings settings;
  settings.cores = 2;
  CreateStates(std::move(settings));
  StopAtFirstBreak();

  // A step on idle core 1 runs on, with the panel open, and the machine view
  // has focus by the next frame's keys. The next stop gives the code view
  // focus, and changes nothing else in the panel.
  Run("core 1");
  Run("step");
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<RunState>());
  panel_.HandleKeys({});
  EXPECT_TRUE(panel_.IsOpen());
  EXPECT_EQ(GetFocus(), "machine");
  Run("break");
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<BreakState>());
  EXPECT_TRUE(panel_.IsOpen());
  EXPECT_EQ(GetFocus(), "code");
}

TEST_F(BreakStateTest, FocusMovedWhileRunningStaysAtTheNextStop) {
  CreateStates();
  panel_.SetOpen(true);
  LoadAtFirstPowerOn(kLoop);
  Enter<OnState>();
  states_->Update(kFrameTime);
  Run("break");
  states_->Update(kFrameTime);
  Run("continue");
  states_->Update(kFrameTime);
  panel_.HandleKeys({});
  ASSERT_EQ(GetFocus(), "machine");
  RevealLogWithFocus();
  Run("break");
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<BreakState>());
  EXPECT_EQ(GetFocus(), "log");
}

TEST_F(BreakStateTest, PowerChangesMoveNoFocus) {
  CreateStates();
  panel_.SetOpen(true);
  LoadAtFirstPowerOn(kLoop);
  Enter<OnState>();
  states_->Update(kFrameTime);
  panel_.HandleKeys({});
  ASSERT_EQ(GetFocus(), "prompt");

  // A restart, while running or while stopped.
  Run("restart");
  states_->Update(kFrameTime);
  panel_.HandleKeys({});
  EXPECT_EQ(GetFocus(), "prompt");
  Run("break");
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<BreakState>());
  Run("restart");
  states_->Update(kFrameTime);
  panel_.HandleKeys({});
  EXPECT_TRUE(IsActive<RunState>());
  EXPECT_EQ(GetFocus(), "prompt");

  // A resume that a restart in the same frame overtakes.
  Run("break");
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<BreakState>());
  Run("step");
  Run("restart");
  states_->Update(kFrameTime);
  panel_.HandleKeys({});
  EXPECT_TRUE(IsActive<RunState>());
  EXPECT_EQ(GetFocus(), "prompt");

  // Off and on.
  Run("off");
  states_->Update(kFrameTime);
  Run("on");
  states_->Update(kFrameTime);
  panel_.HandleKeys({});
  EXPECT_TRUE(IsActive<RunState>());
  EXPECT_EQ(GetFocus(), "prompt");
}

TEST_F(BreakStateTest, StepsStopAgainInTheSameUpdate) {
  CreateStates();
  StopAtFirstBreak();
  for (const std::string_view line :
       {"step", "step", "step", "over", "continue"}) {
    Run(line);
    states_->Update(kFrameTime);
  }
  EXPECT_TRUE(IsActive<RunState>());
  Run("break");
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<BreakState>());
  EXPECT_THAT(GetCore0Places(), ElementsAre("0:100B.", "0:100D.", "0:100F.",
                                            "0:1010.", "0:1012.", "0:1013."));
}

TEST_F(BreakStateTest, StepIntoAndOut) {
  CreateStates();
  StopAtFirstBreak();
  for (const std::string_view line :
       {"step", "step", "step", "step", "step", "out"}) {
    Run(line);
    states_->Update(kFrameTime);
    ASSERT_TRUE(IsActive<BreakState>()) << line;
    EXPECT_TRUE(panel_.IsOpen()) << line;
  }
  EXPECT_THAT(GetCore0Places(),
              ElementsAre("0:100B.", "0:100D.", "0:100F.", "0:1010.", "0:1015.",
                          "0:1016.", "0:1012."));
}

TEST_F(BreakStateTest, CoreMakesACoreCurrent) {
  OzzySettings settings;
  settings.cores = 4;
  CreateStates(std::move(settings));
  StopAtFirstBreak();
  EXPECT_EQ(Run("core 1"), "Core 1 is the current core, idle.");
  EXPECT_EQ(Run("core 0"), "Core 0 is the current core, at 0:100B.");
  EXPECT_EQ(RunError("core 4"), "4 isn't a core. The Ozzy's cores are 0 to 3.");

  // A step on idle core 1 doesn't stop, so the Ozzy runs on.
  Run("core 1");
  Run("step");
  states_->Update(kFrameTime);
  EXPECT_TRUE(IsActive<RunState>());
}

TEST_F(BreakStateTest, DebuggerViewsShowTheStopAndStayAsItRunsOn) {
  OzzySettings settings;
  settings.cores = 2;
  CreateStates(std::move(settings));
  StopAtFirstBreak();

  // The registers are drawn, without focus, and follow the current core.
  const View* const registers = FindDrawnView("registers");
  ASSERT_NE(registers, nullptr);
  ASSERT_NE(panel_.GetViews()->GetFocus(), nullptr);
  EXPECT_EQ(panel_.GetViews()->GetFocus()->GetName(), "code");
  panel_.GetViews()->Update();
  EXPECT_EQ(GetRowText(registers->GetText({.columns = 17, .rows = 1}), 0),
            "Core 0: at 0:100B");
  Run("core 1");
  panel_.GetViews()->Update();
  EXPECT_EQ(GetRowText(registers->GetText({.columns = 17, .rows = 1}), 0),
            "Core 1: idle     ");

  // Running on, they stay, keeping the stop, faint, and the panel's focus,
  // areas, and tabs are as they were.
  ViewSet* const views = panel_.GetViews();
  const std::string_view right_tab = views->GetSelectedTab(ViewArea::kRight);
  Run("core 0");
  views->Update();
  Run("continue");
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<RunState>());
  panel_.SetOpen(true);
  views->Update();
  EXPECT_EQ(FindDrawnView("registers"), registers);
  const TextContent& text = registers->GetText({.columns = 17, .rows = 1});
  EXPECT_EQ(GetRowText(text, 0), "Core 0: at 0:100B");
  EXPECT_THAT(GetRowAttributes(text, 0), Each(kTextFaint));
  EXPECT_EQ(views->GetFocus()->GetName(), "prompt");
  EXPECT_EQ(views->GetSelectedTab(ViewArea::kRight), right_tab);
  EXPECT_FALSE(views->IsDrawn(panel_.GetLog()));
}

// Asks the debug port to break core 0, which stops in the wait loop three
// steps before the program writes "AB" to the top left of the screen, a letter
// every two steps, and loops.
constexpr std::string_view kBreakThenWriteScreen = R"---(
    .STACK 16
        MVQ R1, 0
        MOV BE, 0F000h      ; The screen's page, in EXTRA
    start:
        OUTS.ID 5, 00010003h
        JC NS, start
    core:
        OUTS.IW 5, R1
        JC NS, core
    wait:
        TSTP.I 5
        JC S, wait
        MOV R0, 41h         ; 'A'
        MOV E(0), R0
        MOV R0, 42h         ; 'B'
        MOV E(1), R0
    loop:
        JP loop
)---";

TEST_F(BreakStateTest, MachineViewShowsTheScreenAsItIsAtEachStop) {
  CreateStates();
  StopAtFirstBreak(kBreakThenWriteScreen);
  const Screen* const screen = host_->GetOzzy()->GetScreen();
  ASSERT_NE(screen, nullptr);
  ASSERT_EQ(screen->GetFrameCount(), 0);
  machine_view_.Update();
  const std::u32string before = GetScreenTopLeft();
  ASSERT_EQ(before.size(), 2);

  // Each step shows what it wrote, with no refresh between.
  const std::u32string a = {U'A', before[1]};
  for (const std::u32string& shown :
       {before, before, before, a, a, std::u32string(U"AB")}) {
    Run("step");
    states_->Update(kFrameTime);
    ASSERT_TRUE(IsActive<BreakState>());
    machine_view_.Update();
    EXPECT_EQ(GetScreenTopLeft(), shown);
  }
  EXPECT_EQ(screen->GetFrameCount(), 0);

  // A frame at the same stop takes no picture, so the view doesn't change.
  const int64_t stamp = machine_view_.GetStamp();
  machine_view_.Update();
  EXPECT_EQ(machine_view_.GetStamp(), stamp);
}

TEST_F(BreakStateTest, FocusMovesThroughTheDebuggerAtAStop) {
  // With the log hidden, the memory's is the bottom's only tab. The stopped
  // Ozzy takes no keys, so it is passed over.
  CreateStates();
  StopAtFirstBreak();
  ASSERT_EQ(GetFocus(), "code");
  ViewSet* const views = panel_.GetViews();
  std::vector<std::string> forward;
  for (int i = 0; i < 5; ++i) {
    views->FocusNext(/*backward=*/false);
    forward.emplace_back(GetFocus());
  }
  EXPECT_THAT(forward,
              ElementsAre("registers", "memory", "prompt", "modules", "code"));
  std::vector<std::string> backward;
  for (int i = 0; i < 5; ++i) {
    views->FocusNext(/*backward=*/true);
    backward.emplace_back(GetFocus());
  }
  EXPECT_THAT(backward,
              ElementsAre("modules", "prompt", "memory", "registers", "code"));

  // With the log shown, in the bottom's first tab, the log is before the
  // memory, and each one's tab is selected as it takes focus, whichever was
  // selected before.
  views->SetShown(panel_.GetLog(), true);
  views->SelectTab(ViewArea::kBottom, "Memory");
  forward.clear();
  for (int i = 0; i < 6; ++i) {
    views->FocusNext(/*backward=*/false);
    forward.emplace_back(GetFocus());
  }
  EXPECT_THAT(forward, ElementsAre("registers", "log", "memory", "prompt",
                                   "modules", "code"));
  views->FocusNext(/*backward=*/false);
  views->FocusNext(/*backward=*/false);
  ASSERT_EQ(GetFocus(), "log");
  EXPECT_EQ(views->GetSelectedTab(ViewArea::kBottom), "Log");
  views->FocusNext(/*backward=*/false);
  EXPECT_EQ(views->GetSelectedTab(ViewArea::kBottom), "Memory");
  EXPECT_NE(FindDrawnView("memory"), nullptr);
}

TEST_F(BreakStateTest, RegistersChangeCoreOnlyAtAStop) {
  OzzySettings settings;
  settings.cores = 2;
  CreateStates(std::move(settings));
  StopAtFirstBreak();
  ViewSet* const views = panel_.GetViews();
  View* const registers = FindView("registers");
  views->SetFocus(registers);
  ASSERT_EQ(GetFocus(), "registers");

  // Ctrl+Right shows core 1 there, leaving core 0 the current core, so a step
  // runs core 0, and the stop after it keeps the view on core 1, and its
  // focus.
  EXPECT_TRUE(views->HandleKey(kKeyRight | kKeyCtrl));
  EXPECT_EQ(GetRowText(registers->GetText({.columns = 12, .rows = 1}), 0),
            "Core 1: idle");
  Run("step");
  states_->Update(kFrameTime);
  panel_.HandleKeys({});
  ASSERT_TRUE(IsActive<BreakState>());
  EXPECT_EQ(GetFocus(), "registers");
  views->Update();
  EXPECT_EQ(GetRowText(registers->GetText({.columns = 12, .rows = 1}), 0),
            "Core 1: idle");

  // Running on, it keeps focus, with no core to change to, and F6 reaches it
  // as at a stop.
  Run("continue");
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<RunState>());
  EXPECT_EQ(GetFocus(), "registers");
  EXPECT_FALSE(views->HandleKey(kKeyLeft | kKeyCtrl));
  views->FocusNext(/*backward=*/true);
  EXPECT_EQ(GetFocus(), "code");
  views->FocusNext(/*backward=*/false);
  EXPECT_EQ(GetFocus(), "registers");
}

TEST_F(BreakStateTest, BreakStopsEveryCore) {
  CreateStates();
  LoadAtFirstPowerOn(kLoop);
  Enter<OnState>();
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<RunState>());
  EXPECT_EQ(Run("break"), "");
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<BreakState>());
  EXPECT_EQ(status_part_.GetText(), ", stopped: core 0 at a break");
  EXPECT_EQ(RunError("break"), "The Ozzy is stopped already.");
}

TEST_F(BreakStateTest, RestartRunsTheNewOzzyAndKeepsThePanel) {
  CreateStates();
  StopAtFirstBreak();
  EXPECT_EQ(Run("restart"), "The Ozzy restarted.");

  // The restart took the stop back from the debugger's views, so they read
  // nothing of the old Ozzy, even before the state leaves, and stay open,
  // showing the new Ozzy running.
  panel_.GetViews()->Update();
  const View* const registers = FindDrawnView("registers");
  ASSERT_NE(registers, nullptr);
  EXPECT_EQ(GetRowText(registers->GetText({.columns = 15, .rows = 1}), 0),
            "Core 0: running");
  states_->Update(kFrameTime);
  EXPECT_TRUE(IsActive<RunState>());
  EXPECT_TRUE(panel_.IsOpen());
  EXPECT_EQ(FindDrawnView("registers"), registers);
  EXPECT_FALSE(HasCommand("continue"));
  EXPECT_EQ(status_part_.GetText(), "");
  EXPECT_GT(stats_.cycles, 0);
}

TEST_F(BreakStateTest, CommandsRefuseOnceTheOzzyIsntStopped) {
  CreateStates();
  StopAtFirstBreak();

  // A restart replaces the Ozzy, and the state leaves only at its next update,
  // so its commands refuse until then, leaving the panel as it is.
  Run("restart");
  for (const std::string_view line :
       {"continue", "step", "over", "out", "core 0"}) {
    EXPECT_EQ(RunError(line), "The Ozzy isn't stopped.") << line;
  }
  EXPECT_TRUE(panel_.IsOpen());
  states_->Update(kFrameTime);
  EXPECT_TRUE(IsActive<RunState>());
}

TEST_F(BreakStateTest, OffLeavesBreakState) {
  CreateStates();
  StopAtFirstBreak();
  EXPECT_EQ(Run("off"), "The Ozzy is off.");
  states_->Update(kFrameTime);
  EXPECT_TRUE(IsActive<OffState>());
  EXPECT_FALSE(HasCommand("continue"));
  EXPECT_FALSE(HasCommand("break"));
  EXPECT_THAT(status_part_.GetText(), IsEmpty());
}

//------------------------------------------------------------------------------
// The memory view
//------------------------------------------------------------------------------

TEST_F(BreakStateTest, StopDrawsTheMemoryTakingNoFocus) {
  // With the log hidden, the memory's is the bottom's only tab.
  CreateStates();
  StopAtFirstBreak();
  EXPECT_NE(FindDrawnView("memory"), nullptr);
  EXPECT_EQ(GetFocus(), "code");
}

TEST_F(BreakStateTest, MemoryIsFaintAndItsKeysDoNothingWhileTheOzzyRuns) {
  CreateStates();
  StopAtFirstBreak();
  Run("mem 0:1000");
  ViewSet* const views = panel_.GetViews();
  const View* const memory = FindDrawnView("memory");
  ASSERT_NE(memory, nullptr);
  views->Update();
  const std::string row =
      GetRowText(memory->GetText({.columns = 8, .rows = 1}), 0);
  Run("continue");
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<RunState>());
  panel_.SetOpen(true);
  views->Update();
  ASSERT_EQ(FindDrawnView("memory"), memory);
  const TextContent& text = memory->GetText({.columns = 8, .rows = 1});
  EXPECT_EQ(GetRowText(text, 0), row);
  EXPECT_THAT(GetRowAttributes(text, 0), Each(kTextFaint));

  // F6 reaches it, as it does every view in the bottom, and its keys do
  // nothing. The Ozzy running on has focus, from the stop, and the bottom,
  // the memory's area, is next after it.
  panel_.HandleKeys({});
  EXPECT_EQ(views->GetFocusArea(), ViewArea::kMain);
  panel_.HandleKeys({.typed = {kKeyF6}});
  EXPECT_EQ(GetFocus(), "memory");
  panel_.HandleKeys({.typed = {kKeyDown}});
  views->Update();
  EXPECT_EQ(GetRowText(memory->GetText({.columns = 8, .rows = 1}), 0), row);

  // With the log's tab shown too, Shift+F6 goes back to the log, selecting
  // its tab, and F6 to the memory again.
  views->SetShown(panel_.GetLog(), true);
  ASSERT_EQ(GetFocus(), "memory");
  panel_.HandleKeys({.typed = {kKeyF6 | kKeyShift}});
  EXPECT_EQ(GetFocus(), "log");
  EXPECT_EQ(views->GetSelectedTab(ViewArea::kBottom), "Log");
  panel_.HandleKeys({.typed = {kKeyF6}});
  EXPECT_EQ(GetFocus(), "memory");
  EXPECT_EQ(views->GetSelectedTab(ViewArea::kBottom), "Memory");
}

TEST_F(BreakStateTest, CtrlPageKeysMoveTheMemoryToPageBoundaries) {
  CreateStates();
  StopAtFirstBreak();
  Run("mem 0:1123");
  ViewSet* const views = panel_.GetViews();
  const View* const memory = FindDrawnView("memory");
  ASSERT_NE(memory, nullptr);
  panel_.HandleKeys({.typed = {kKeyF6}});
  panel_.HandleKeys({.typed = {kKeyF6}});
  ASSERT_EQ(GetFocus(), "memory");

  // The panel gives the keys to the view, which shows the address.
  panel_.HandleKeys({.typed = {kKeyPageDown | kKeyCtrl}});
  views->Update();
  EXPECT_THAT(GetRowText(memory->GetText({.columns = 6, .rows = 1}), 0),
              StartsWith("0:2000"));
  panel_.HandleKeys({.typed = {kKeyPageUp | kKeyCtrl}});
  views->Update();
  EXPECT_THAT(GetRowText(memory->GetText({.columns = 6, .rows = 1}), 0),
              StartsWith("0:1000"));
  EXPECT_EQ(GetFocus(), "memory");
}

TEST_F(BreakStateTest, MemorySaysThereIsNoStopAfterARestart) {
  CreateStates();
  StopAtFirstBreak();
  Run("mem 0:1000");
  Run("restart");
  states_->Update(kFrameTime);
  const View* const memory = FindDrawnView("memory");
  ASSERT_NE(memory, nullptr);
  panel_.GetViews()->Update();
  EXPECT_EQ(GetRowText(memory->GetText({.columns = 23, .rows = 1}), 0),
            "The Ozzy isn't stopped.");
}

TEST_F(BreakStateTest, MemoryHiddenByViewStaysHiddenThroughStopsAndDebug) {
  // `view` hides it while the debugger is closed, for when it opens.
  CreateStates();
  LoadAtFirstPowerOn(kStateTestBreakThenCall);
  Enter<OnState>();
  panel_.SetOpen(true);
  Run("view memory");
  EXPECT_FALSE(panel_.GetViews()->IsShown(FindView("memory")));
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<BreakState>());
  EXPECT_EQ(FindDrawnView("memory"), nullptr);

  // It stays hidden through closing and opening the debugger, and later stops.
  Run("debug");
  Run("debug");
  Run("step");
  states_->Update(kFrameTime);
  ASSERT_TRUE(IsActive<BreakState>());
  EXPECT_EQ(FindDrawnView("memory"), nullptr);

  // `view` shows it again, at a stop.
  Run("view memory");
  EXPECT_NE(FindDrawnView("memory"), nullptr);

  // Shown while the log's tab is selected, it is in its own tab, so it isn't
  // drawn until that is selected.
  Run("view memory");
  Run("view log");
  Run("debug");
  Run("view memory");
  Run("debug");
  EXPECT_TRUE(panel_.GetViews()->IsShown(FindView("memory")));
  EXPECT_EQ(FindDrawnView("memory"), nullptr);
  EXPECT_NE(FindDrawnView("log"), nullptr);
}

}  // namespace
}  // namespace oz3
