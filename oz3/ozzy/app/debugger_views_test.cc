// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/debugger_views.h"

#include <cstdint>
#include <initializer_list>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/status/statusor.h"
#include "absl/strings/str_cat.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/core/core_types.h"
#include "oz3/debugger/debug_files.h"
#include "oz3/debugger/debug_location.h"
#include "oz3/debugger/debug_text.h"
#include "oz3/debugger/debugger.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/app/modules_view.h"
#include "oz3/ozzy/machine/boot_rom.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/machine/ozzy_settings.h"
#include "oz3/ozzy/machine/ozzy_testing.h"
#include "oz3/ozzy/ui/command_registry.h"
#include "oz3/ozzy/ui/fake_view.h"
#include "oz3/ozzy/ui/keys.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_set.h"
#include "oz3/ozzy/ui/view_testing.h"
#include "oz3/program/program_map.h"

namespace oz3 {
namespace {

using ::testing::Each;
using ::testing::ElementsAre;
using ::testing::HasSubstr;

// A view the set's focus is on.
class FocusView final : public View {
 public:
  FocusView() : View("focus") {}

 protected:
  void LayOutText(TextContent&) const override {}
};

class DebuggerViewsTest : public ::testing::Test {
 protected:
  DebuggerViewsTest() {
    OzzySettings settings;
    settings.cores = 2;
    ozzy_ = CreateTestOzzy(settings);
    debugger_.Attach(ozzy_->GetProcessor(),
                     {{.cores = kAllCores, .syntax = &GetDefaultSyntax()}});
    focus_registration_ =
        views_.Add(&focus_, {.area = ViewArea::kBottom, .tab = "Log"});
    views_.SetToolViewsShown(true);
    views_.SetShown(&focus_, true);
    views_.SetFocus(&focus_);
  }

  // Returns the view named `name`, or null if it isn't in the set.
  View* FindView(std::string_view name) {
    for (View* const view : views_.GetViews()) {
      if (view->GetName() == name) {
        return view;
      }
    }
    return nullptr;
  }

  // Returns the registers view, or null if it isn't in the set.
  View* GetRegisters() { return FindView("registers"); }

  // Returns the code view, or null if it isn't in the set.
  View* GetCode() { return FindView("code"); }

  // Returns the memory view, or null if it isn't in the set.
  View* GetMemory() { return FindView("memory"); }

  // Adds "ROM", module 0, of the boot ROM's map, and its one source file to
  // `source_files`. Only the map matters, so its segments are anywhere, a page
  // each.
  void AddRomModule(SourceFiles* source_files) {
    source_files->AddFile(kBootRomFile, GetBootRomSource());
    DebugModule module = {
        .name = "ROM",
        .map = std::make_shared<ProgramMap>(GetBootRom().GetMap())};
    const int segments = static_cast<int>(module.map->GetSegments().size());
    for (int segment = 0; segment < segments; ++segment) {
      module.segments.push_back(
          {.bank = 1,
           .address = static_cast<uint16_t>(segment * kMemoryBankPageSize),
           .size = kMemoryBankPageSize});
    }
    ASSERT_TRUE(debugger_.AddModule(0, std::move(module)).ok());
  }

  // Returns the modules view, or null if it isn't in the set.
  View* GetModules() { return FindView("modules"); }

  // Returns the first row of the registers view's text, without trailing
  // spaces, once the views have read what they show.
  std::string GetFirstRow() {
    views_.Update();
    std::string row = GetRowText(GetRegisters()->GetText(kFirstRowSize), 0);
    row.erase(row.find_last_not_of(' ') + 1);
    return row;
  }

  // Returns whether the first row of the registers view's text is faint.
  bool IsFirstRowFaint() {
    for (const uint8_t attributes :
         GetRowAttributes(GetRegisters()->GetText(kFirstRowSize), 0)) {
      if (attributes != kTextFaint) {
        return false;
      }
    }
    return true;
  }

  // The size GetFirstRow reads.
  static constexpr TextSize kFirstRowSize = {.columns = 20, .rows = 1};

  Debugger debugger_;
  std::unique_ptr<Ozzy> ozzy_;
  ViewSet views_;
  FocusView focus_;
  ViewRegistration focus_registration_;
  CommandRegistry commands_;
};

TEST_F(DebuggerViewsTest, ClosedAtFirst) {
  {
    DebuggerViews debugger_views(&views_, &commands_, &debugger_, nullptr);
    View* const registers = GetRegisters();
    ASSERT_NE(registers, nullptr);
    EXPECT_FALSE(debugger_views.IsOpen());
    EXPECT_EQ(
        views_.GetPlacement(registers),
        (ViewPlacement{.area = ViewArea::kRight, .tab = "Debug", .order = 1}));
    EXPECT_TRUE(views_.IsShown(registers));
    EXPECT_FALSE(views_.IsEnabled(registers));
    EXPECT_THAT(views_.GetDrawn(), ElementsAre(&focus_));
    EXPECT_TRUE(commands_.GetHelp("debug").ok());
  }
  EXPECT_EQ(GetRegisters(), nullptr);
  EXPECT_FALSE(commands_.GetHelp("debug").ok());
}

TEST_F(DebuggerViewsTest, ViewsKeysAreTheFocusAndViewCommandsHotKeys) {
  {
    DebuggerViews debugger_views(&views_, &commands_, &debugger_, nullptr);

    // They are no keys until the commands are registered.
    EXPECT_EQ(commands_.RunHotKey(CtrlKey('D')), std::nullopt);
    std::vector<std::string> ran;
    std::vector<CommandRegistration> registrations;
    for (const std::string_view name : {"focus", "view"}) {
      registrations.push_back(commands_.Register(std::make_unique<CommandDef>(
          CommandDef{.name = std::string(name),
                     .args = "[$view=%ident]",
                     .run = [&ran, name](const CommandArgs& args)
                         -> absl::StatusOr<std::string> {
                       ran.push_back(
                           absl::StrCat(name, " ", args.GetString("view")));
                       return std::string();
                     }})));
    }
    for (const uint16_t key : std::initializer_list<uint16_t>{
             CtrlKey('U'), CtrlKey('D') | kKeyAlt, CtrlKey('R'),
             CtrlKey('E') | kKeyAlt}) {
      EXPECT_TRUE(commands_.RunHotKey(key).has_value());
    }
    EXPECT_THAT(ran, ElementsAre("focus modules", "view code",
                                 "focus registers", "view memory"));
    EXPECT_THAT(*commands_.GetHelp("focus"),
                HasSubstr("Hot keys: Ctrl+U: focus modules, Ctrl+D: focus "
                          "code, Ctrl+R: focus registers, Ctrl+E: focus "
                          "memory"));
    EXPECT_THAT(*commands_.GetHelp("view"),
                HasSubstr("Hot keys: Ctrl+Alt+U: view modules, Ctrl+Alt+D: "
                          "view code, Ctrl+Alt+R: view registers, "
                          "Ctrl+Alt+E: view memory"));
  }
  EXPECT_EQ(commands_.RunHotKey(CtrlKey('D')), std::nullopt);
}

TEST_F(DebuggerViewsTest, EnablingAViewOpensTheGroup) {
  DebuggerViews debugger_views(&views_, &commands_, &debugger_, nullptr);
  View* const memory = GetMemory();
  EXPECT_TRUE(views_.TryEnable(memory));
  EXPECT_TRUE(debugger_views.IsOpen());
  EXPECT_THAT(views_.GetDrawn(),
              ElementsAre(&focus_, GetModules(), GetCode(), GetRegisters()));
}

TEST_F(DebuggerViewsTest, DebugOpensAndCloses) {
  DebuggerViews debugger_views(&views_, &commands_, &debugger_, nullptr);
  View* const registers = GetRegisters();
  EXPECT_TRUE(commands_.Run("debug").ok());
  EXPECT_TRUE(debugger_views.IsOpen());
  EXPECT_THAT(views_.GetDrawn(),
              ElementsAre(&focus_, GetModules(), GetCode(), registers));
  EXPECT_EQ(views_.GetFocus(), &focus_);
  EXPECT_EQ(GetFirstRow(), "Core 0: off");

  // A view `view` hid stays hidden through opening and closing.
  EXPECT_TRUE(commands_.Run("debug").ok());
  EXPECT_FALSE(debugger_views.IsOpen());
  EXPECT_THAT(views_.GetDrawn(), ElementsAre(&focus_));
  views_.SetShown(registers, false);
  debugger_views.SetOpen(true);
  EXPECT_THAT(views_.GetDrawn(), ElementsAre(&focus_, GetModules(), GetCode()));
  EXPECT_FALSE(views_.IsShown(registers));
}

TEST_F(DebuggerViewsTest, StopOpensAndStaysThroughRunningOnAndTheOzzyGoing) {
  DebuggerViews debugger_views(&views_, &commands_, &debugger_, nullptr);
  View* const registers = GetRegisters();
  debugger_views.SetRunning();
  EXPECT_EQ(GetFirstRow(), "Core 0: running");
  debugger_views.Show(&debugger_, ozzy_->GetProcessor(), 0);
  EXPECT_TRUE(debugger_views.IsOpen());
  EXPECT_THAT(views_.GetDrawn(),
              ElementsAre(&focus_, GetModules(), GetCode(), registers));
  EXPECT_EQ(views_.GetFocus(), &focus_);
  EXPECT_EQ(GetFirstRow(), "Core 0: at 0:0000");
  EXPECT_FALSE(IsFirstRowFaint());
  debugger_views.SetCore(1);
  EXPECT_EQ(GetFirstRow(), "Core 1: idle");

  // Running on, the views keep the stop, faint.
  debugger_views.EndStop();
  EXPECT_TRUE(debugger_views.IsOpen());
  EXPECT_EQ(GetFirstRow(), "Core 1: idle");
  EXPECT_TRUE(IsFirstRowFaint());

  // Off, they drop it, and a stop that ends after doesn't bring it back.
  debugger_views.SetOff();
  debugger_views.EndStop();
  EXPECT_TRUE(debugger_views.IsOpen());
  EXPECT_EQ(GetFirstRow(), "Core 0: off");

  // A stop opens the views again once they are closed.
  debugger_views.SetOpen(false);
  debugger_views.Show(&debugger_, ozzy_->GetProcessor(), 0);
  EXPECT_TRUE(debugger_views.IsOpen());
  EXPECT_THAT(views_.GetDrawn(),
              ElementsAre(&focus_, GetModules(), GetCode(), registers));
}

TEST_F(DebuggerViewsTest, StopShowsTheCodeViewAndSelectsItsTab) {
  DebuggerViews debugger_views(&views_, &commands_, &debugger_, nullptr);
  View* const code = GetCode();
  FakeView other("other");
  ViewRegistration other_registration =
      views_.Add(&other, {.area = ViewArea::kRight, .tab = "Other"});
  views_.SetShown(&other, true);
  views_.SelectTab(ViewArea::kRight, "Other");
  views_.SetShown(code, false);
  EXPECT_EQ(debugger_views.Show(&debugger_, ozzy_->GetProcessor(), 0), code);
  EXPECT_TRUE(views_.IsShown(code));
  EXPECT_EQ(views_.GetSelectedTab(ViewArea::kRight), "Debug");
  EXPECT_TRUE(views_.IsDrawn(code));
  EXPECT_EQ(views_.GetFocus(), &focus_);
}

TEST_F(DebuggerViewsTest, MemoryOnTheBottomShownAtFirst) {
  DebuggerViews debugger_views(&views_, &commands_, &debugger_, nullptr);
  View* const memory = GetMemory();
  ASSERT_NE(memory, nullptr);
  EXPECT_EQ(views_.GetPlacement(memory),
            (ViewPlacement{.area = ViewArea::kBottom, .tab = "Memory"}));
  EXPECT_TRUE(views_.IsShown(memory));
  EXPECT_FALSE(views_.IsEnabled(memory));

  // Opened, it is in its own tab, which isn't selected, so it isn't drawn.
  debugger_views.Show(&debugger_, ozzy_->GetProcessor(), 0);
  EXPECT_TRUE(views_.IsEnabled(memory));
  EXPECT_THAT(views_.GetDrawn(),
              ElementsAre(&focus_, GetModules(), GetCode(), GetRegisters()));

  // Hidden, it stays hidden through closing, opening, and stops.
  views_.SetShown(memory, false);
  debugger_views.SetOpen(false);
  debugger_views.SetOpen(true);
  debugger_views.EndStop();
  debugger_views.Show(&debugger_, ozzy_->GetProcessor(), 0);
  EXPECT_FALSE(views_.IsShown(memory));
}

TEST_F(DebuggerViewsTest, ShowMemoryNeedsAStop) {
  DebuggerViews debugger_views(&views_, &commands_, &debugger_, nullptr);
  View* const memory = GetMemory();
  EXPECT_EQ(debugger_views.ShowMemory({.bank = 0, .address = 0x1000}).message(),
            "The memory view needs a stop: the Ozzy isn't stopped.");
  debugger_views.Show(&debugger_, ozzy_->GetProcessor(), 0);
  debugger_views.EndStop();
  EXPECT_FALSE(debugger_views.ShowMemory({.bank = 0, .address = 0x1000}).ok());
  EXPECT_FALSE(memory->HandleKey(kKeyDown));
}

TEST_F(DebuggerViewsTest, ShowMemoryOpensAndShowsItsTab) {
  DebuggerViews debugger_views(&views_, &commands_, &debugger_, nullptr);
  View* const memory = GetMemory();
  debugger_views.Show(&debugger_, ozzy_->GetProcessor(), 0);
  debugger_views.SetOpen(false);
  EXPECT_TRUE(debugger_views.ShowMemory({.bank = 0, .address = 0x1000}).ok());
  EXPECT_TRUE(debugger_views.IsOpen());
  EXPECT_EQ(views_.GetSelectedTab(ViewArea::kBottom), "Memory");
  EXPECT_THAT(views_.GetDrawn(),
              ElementsAre(GetModules(), GetCode(), GetRegisters(), memory));
  EXPECT_EQ(views_.GetFocus(), memory);
  views_.Update();
  EXPECT_EQ(GetRowText(memory->GetText({.columns = 8, .rows = 1}), 0),
            "0:1000  ");

  // In the between layout too, it is in its own tab.
  views_.SetBottomLayout(ViewBottomLayout::kBetween);
  EXPECT_THAT(views_.GetDrawnIn(ViewArea::kBottom), ElementsAre(memory));
  EXPECT_THAT(views_.GetTabs(ViewArea::kBottom), ElementsAre("Log", "Memory"));
}

TEST_F(DebuggerViewsTest, ModulesOnTheLeftShownAtFirst) {
  DebuggerViews debugger_views(&views_, &commands_, &debugger_, nullptr);
  View* const modules = GetModules();
  ASSERT_NE(modules, nullptr);
  EXPECT_EQ(views_.GetPlacement(modules),
            (ViewPlacement{.area = ViewArea::kLeft, .tab = "Modules"}));
  EXPECT_TRUE(views_.IsShown(modules));
  EXPECT_FALSE(views_.IsEnabled(modules));

  // Opened, it is drawn, and a stop neither shows it nor gives it focus.
  debugger_views.SetOpen(true);
  EXPECT_TRUE(views_.IsDrawn(modules));
  debugger_views.Show(&debugger_, ozzy_->GetProcessor(), 0);
  EXPECT_TRUE(views_.IsDrawn(modules));
  EXPECT_EQ(views_.GetFocus(), &focus_);

  // Hidden, it stays hidden through a stop.
  views_.SetShown(modules, false);
  debugger_views.Show(&debugger_, ozzy_->GetProcessor(), 0);
  EXPECT_FALSE(views_.IsShown(modules));
}

TEST_F(DebuggerViewsTest, ShowFileShowsTheCodeViewAndItsTab) {
  SourceFiles source_files(nullptr, {});
  AddRomModule(&source_files);
  DebuggerViews debugger_views(&views_, &commands_, &debugger_, &source_files);
  View* const code = GetCode();
  FakeView other("other");
  ViewRegistration other_registration =
      views_.Add(&other, {.area = ViewArea::kRight, .tab = "Other"});
  views_.SetShown(&other, true);
  views_.SelectTab(ViewArea::kRight, "Other");
  views_.SetShown(code, false);

  // While the group is closed, or for a file the module doesn't have, it shows
  // nothing.
  debugger_views.ShowFile(0, 0);
  EXPECT_FALSE(views_.IsShown(code));
  debugger_views.SetOpen(true);
  views_.SetFocus(GetModules());
  debugger_views.ShowFile(0, 1);
  EXPECT_FALSE(views_.IsShown(code));
  EXPECT_EQ(views_.GetFocus(), GetModules());

  // Its file is shown from its start, with the view and its tab, which gets
  // focus.
  debugger_views.ShowFile(0, 0);
  EXPECT_TRUE(views_.IsDrawn(code));
  EXPECT_EQ(views_.GetSelectedTab(ViewArea::kRight), "Debug");
  EXPECT_EQ(views_.GetFocus(), code);
  const absl::StatusOr<DebugLocation> location =
      debugger_views.GetSelectedCode();
  ASSERT_TRUE(location.ok()) << location.status();
  EXPECT_EQ(FormatLocation(*location),
            absl::StrCat("\"ROM\"[\"", kBootRomFile, "\":1]"));

  // It shows the file as before through a restart, once the Ozzy runs again.
  debugger_views.SetOff();
  debugger_views.SetRunning();
  views_.SetShown(code, false);
  debugger_views.ShowFile(0, 0);
  EXPECT_TRUE(views_.IsDrawn(code));
  EXPECT_TRUE(debugger_views.GetSelectedCode().ok());
}

TEST_F(DebuggerViewsTest, OffDropsTheStopBeforeTheNextUpdate) {
  // A restart powers the Ozzy off and on again before the views next update,
  // so going off updates them.
  DebuggerViews debugger_views(&views_, &commands_, &debugger_, nullptr);
  debugger_views.Show(&debugger_, ozzy_->GetProcessor(), 0);
  EXPECT_EQ(GetFirstRow(), "Core 0: at 0:0000");
  EXPECT_NE(GetRowText(GetCode()->GetText({.columns = 23, .rows = 1}), 0),
            "The Ozzy isn't stopped.");
  debugger_views.EndStop();
  debugger_views.SetOff();
  debugger_views.SetRunning();
  EXPECT_EQ(GetFirstRow(), "Core 0: running");

  // The code view keeps nothing of the old stop.
  EXPECT_EQ(GetRowText(GetCode()->GetText({.columns = 23, .rows = 1}), 0),
            "The Ozzy isn't stopped.");

  // The memory view too, though `mem` had moved it.
  debugger_views.Show(&debugger_, ozzy_->GetProcessor(), 0);
  ASSERT_TRUE(debugger_views.ShowMemory({.bank = 0, .address = 0x1000}).ok());
  debugger_views.EndStop();
  debugger_views.SetOff();
  debugger_views.SetRunning();
  EXPECT_EQ(GetRowText(GetMemory()->GetText({.columns = 23, .rows = 1}), 0),
            "The Ozzy isn't stopped.");
  debugger_views.Show(&debugger_, ozzy_->GetProcessor(), 0);
  views_.Update();
  EXPECT_EQ(GetRowText(GetMemory()->GetText({.columns = 8, .rows = 1}), 0),
            "0:0000  ");

  // The modules view lists none of the old Ozzy's modules, though the
  // debugger still has them as the target goes off.
  DebugModule module = {.name = "DATA"};
  module.segments.push_back({.bank = 0, .address = 0x3000, .size = 0x10});
  ASSERT_TRUE(debugger_.AddModule(1, std::move(module)).ok());
  views_.Update();
  EXPECT_EQ(GetRowText(GetModules()->GetText({.columns = 8, .rows = 1}), 0),
            "  DATA 1");
  debugger_views.EndStop();
  debugger_views.SetOff();
  debugger_views.SetRunning();
  EXPECT_EQ(GetRowText(GetModules()->GetText({.columns = 22, .rows = 1}), 0),
            ModulesView::kNoModulesText);
}

TEST_F(DebuggerViewsTest, EnterInTheModulesViewFocusesTheCodeView) {
  SourceFiles source_files(nullptr, {});
  AddRomModule(&source_files);
  DebuggerViews debugger_views(&views_, &commands_, &debugger_, &source_files);
  debugger_views.SetRunning();
  debugger_views.SetOpen(true);
  View* const modules = GetModules();
  View* const code = GetCode();
  views_.Update();

  // Enter on a module shows its start, and focuses the code view.
  views_.SetFocus(modules);
  EXPECT_TRUE(modules->HandleKey(kKeyEnter));
  EXPECT_EQ(views_.GetFocus(), code);

  // Enter on its file too, showing the file from its start.
  views_.SetFocus(modules);
  EXPECT_TRUE(modules->HandleKey(kKeyDown));
  EXPECT_TRUE(modules->HandleKey(kKeyEnter));
  EXPECT_EQ(views_.GetFocus(), code);
  const absl::StatusOr<DebugLocation> location =
      debugger_views.GetSelectedCode();
  ASSERT_TRUE(location.ok()) << location.status();
  EXPECT_EQ(FormatLocation(*location),
            absl::StrCat("\"ROM\"[\"", kBootRomFile, "\":1]"));

  // `code` shows code, leaving focus where it was.
  views_.SetFocus(&focus_);
  debugger_views.ShowCode({.bank = 1, .address = 0});
  EXPECT_EQ(views_.GetFocus(), &focus_);
}

}  // namespace
}  // namespace oz3
