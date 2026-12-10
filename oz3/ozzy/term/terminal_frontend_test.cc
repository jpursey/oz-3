// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/term/terminal_frontend.h"

#include <memory>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/status/statusor.h"
#include "absl/strings/str_cat.h"
#include "absl/time/time.h"
#include "gb/base/context.h"
#include "gb/base/unicode.h"
#include "gb/cli/cli.h"
#include "gb/cli/cli_command_line.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/app/debugger_views.h"
#include "oz3/ozzy/app/error_view.h"
#include "oz3/ozzy/app/frontend.h"
#include "oz3/ozzy/app/frontend_keys.h"
#include "oz3/ozzy/app/log_view.h"
#include "oz3/ozzy/app/machine_view.h"
#include "oz3/ozzy/app/modules_view.h"
#include "oz3/ozzy/app/ozzy_host.h"
#include "oz3/ozzy/app/prompt_view.h"
#include "oz3/ozzy/app/registers_view.h"
#include "oz3/ozzy/app/status_view.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/machine/ozzy_settings.h"
#include "oz3/ozzy/machine/ozzy_testing.h"
#include "oz3/ozzy/term/console.h"
#include "oz3/ozzy/term/console_layout.h"
#include "oz3/ozzy/term/console_text.h"
#include "oz3/ozzy/term/fake_console.h"
#include "oz3/ozzy/ui/command_registry.h"
#include "oz3/ozzy/ui/keys.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_set.h"
#include "oz3/ozzy/ui/view_testing.h"

namespace oz3 {
namespace {

using ::testing::ElementsAre;
using ::testing::EndsWith;
using ::testing::HasSubstr;
using ::testing::IsEmpty;
using ::testing::Not;
using ::testing::StartsWith;

// What the boot ROM shows when Enter is pressed in an Ozzy with no drives.
constexpr std::string_view kNoDrive = "ERROR: No drive A:";

// Long enough for the boot ROM to answer Enter, and the screen to refresh.
constexpr absl::Duration kKeyTime = absl::Milliseconds(100);

// Tests of a frontend over a fake console, which the test keeps a pointer to,
// showing a set with a machine view, as the app's is without its panel.
class TerminalFrontendTest : public ::testing::Test {
 protected:
  TerminalFrontendTest() {
    auto console = std::make_unique<FakeConsole>();
    console_ = console.get();
    frontend_ = std::make_unique<TerminalFrontend>(std::move(console));
    set_.SetShown(&machine_, true);
    set_.SetFocus(&machine_);
  }

  // Creates an Ozzy with `settings`, attaches it to the machine view, and
  // runs it until it has booted.
  void BootOzzy(const OzzySettings& settings = {}) {
    ozzy_ = CreateTestOzzy(settings);
    ASSERT_NE(ozzy_, nullptr);
    machine_.Attach(ozzy_.get());
    ozzy_->Run(kBootTime);
  }

  // Updates the views, and then the frontend, returning what it drew.
  std::string Update() {
    set_.Update();
    frontend_->Update(set_);
    return console_->TakeText();
  }

  // Returns the console's picture of the set's views, as the frontend
  // composes it.
  TextContent ComposePicture() {
    const ConsoleSize size = console_->GetSize();
    TextContent picture;
    ComposeConsoleText(LayOutConsole(set_, size), set_.GetKeyFocus(), size,
                       picture);
    return picture;
  }

  // Returns the text that draws the console's picture whole.
  std::string DrawMachineWhole() {
    return DrawConsoleText(ComposePicture(), nullptr);
  }

  FakeConsole* console_ = nullptr;  // Owned by `frontend_`.
  std::unique_ptr<TerminalFrontend> frontend_;
  std::unique_ptr<Ozzy> ozzy_;
  MachineView machine_;
  ViewSet set_;
  ViewRegistration machine_registration_ =
      set_.Add(&machine_, {.area = ViewArea::kMain});
};

TEST_F(TerminalFrontendTest, OffMessageDrawnFirst) {
  const std::string text = Update();
  EXPECT_EQ(text, DrawMachineWhole());
  EXPECT_THAT(text, HasSubstr("The Ozzy is off."));

  // Nothing is drawn again until a view changes.
  EXPECT_EQ(Update(), "");
}

TEST_F(TerminalFrontendTest, ScreenDrawnThroughTheMachineView) {
  BootOzzy();
  const std::string text = Update();
  EXPECT_EQ(text, DrawMachineWhole());
  EXPECT_THAT(text, HasSubstr(kBootVersion));

  // The screen's cursor is drawn in the cells, so the console's is hidden.
  EXPECT_THAT(text, EndsWith("\x1B[?25l"));
}

TEST_F(TerminalFrontendTest, OnlyChangedRowsDrawn) {
  BootOzzy();
  Update();

  // Nothing is drawn without a refresh.
  EXPECT_EQ(Update(), "");

  const TextContent before = ComposePicture();
  ozzy_->GetKeyboard()->TypeKey(kKeyEnter);
  ozzy_->Run(kKeyTime);
  const std::string text = Update();
  EXPECT_EQ(text, DrawConsoleText(ComposePicture(), &before));
  EXPECT_THAT(text, HasSubstr(kNoDrive));
  EXPECT_THAT(text, Not(HasSubstr(kBootVersion)));
}

TEST_F(TerminalFrontendTest, DrawnWholeWhenTheConsoleResizes) {
  BootOzzy();
  Update();

  // A console larger than the screen shows it centered, in its surround.
  console_->SetSize({.columns = kDefaultScreenSize.columns + 2,
                     .rows = kDefaultScreenSize.rows + 2});
  std::string text = Update();
  EXPECT_EQ(text, DrawMachineWhole());
  EXPECT_THAT(
      text, HasSubstr(gb::ToUtf8(std::u32string(kDefaultScreenSize.columns + 2,
                                                MachineView::kSurround))));
  EXPECT_EQ(Update(), "");

  // A console smaller than the screen says so.
  console_->SetSize({.columns = 40, .rows = 20});
  text = Update();
  EXPECT_EQ(text, DrawMachineWhole());
  EXPECT_THAT(text, HasSubstr("There is room for 40 by 20,"));
}

TEST_F(TerminalFrontendTest, TeletypeDrawnThroughTheMachineView) {
  BootOzzy(GetTeletypeSettings(9600));
  std::string text = Update();
  EXPECT_EQ(text, DrawMachineWhole());
  EXPECT_THAT(text, HasSubstr(kBootVersion));
  EXPECT_THAT(text, HasSubstr(absl::StrCat("\x1B[", kDefaultScreenSize.rows,
                                           ";1HPress Enter to Boot...")));

  // The teletype's cursor is the console's, as the machine view is the input
  // view.
  EXPECT_THAT(text, EndsWith("\x1B[?25h"));

  // The lines are laid out again at a new size.
  console_->SetSize({.columns = 12, .rows = 5});
  text = Update();
  EXPECT_EQ(text, DrawMachineWhole());
  EXPECT_THAT(text, HasSubstr("\x1B[5;1Hto Boot..."));
}

TEST_F(TerminalFrontendTest, EmptyConsole) {
  console_->SetSize({});
  BootOzzy();
  EXPECT_EQ(Update(), absl::StrCat("\x1B[?25l", "\x1B[2J", "\x1B[?25l"));

  // It is drawn whole once the console has a size.
  console_->SetSize(kDefaultScreenSize);
  const std::string text = Update();
  EXPECT_EQ(text, DrawMachineWhole());
  EXPECT_THAT(text, HasSubstr(kBootVersion));
}

TEST_F(TerminalFrontendTest, BellRingsTheConsoles) {
  frontend_->RingBell();
  EXPECT_EQ(console_->TakeText(), "\a");
}

TEST_F(TerminalFrontendTest, KeysAreTheConsoles) {
  console_->SetKeys(
      {.typed = {kKeyEnter}, .changes = {KeyChange{.key = 'a', .held = true}}});
  const FrontendKeys keys = frontend_->TakeKeys();
  EXPECT_THAT(keys.typed, ElementsAre(kKeyEnter));
  EXPECT_THAT(keys.changes, ElementsAre(KeyChange{.key = 'a', .held = true}));

  // They are taken.
  EXPECT_THAT(frontend_->TakeKeys().typed, IsEmpty());
}

TEST_F(TerminalFrontendTest, QuitIsTheConsoles) {
  EXPECT_FALSE(frontend_->IsQuitRequested());
  console_->SetQuitRequested();
  EXPECT_TRUE(frontend_->IsQuitRequested());
}

// Tests of a frontend showing the app's panel's views too, added to the set
// as the app adds them, hidden until a test shows them.
class TerminalFrontendPanelTest : public TerminalFrontendTest {
 protected:
  TerminalFrontendPanelTest() {
    status_.SetText("Ozzy: on, 1 MHz");
    log_.AddLines("> drives\nThe Ozzy has no drives.");
  }

  // Shows the status, log, and prompt, as an open panel with the log.
  void OpenPanel() {
    set_.SetShown(&status_, true);
    set_.SetShown(&log_, true);
    set_.SetShown(&prompt_, true);
    set_.SetToolViewsShown(true);
    set_.SetFocus(&prompt_);
  }

  // Hides the panel's views.
  void ClosePanel() {
    set_.SetToolViewsShown(false);
    set_.SetShown(&error_, false);
    set_.SetFocus(&machine_);
  }

  // Returns row `row` of the console's picture.
  std::string GetPictureRow(int row) {
    return GetRowText(ComposePicture(), row);
  }

  StatusView status_;
  LogView log_;
  PromptView prompt_;
  ErrorView error_;
  ViewRegistration status_registration_ =
      set_.Add(&status_, {.area = ViewArea::kHeader});
  ViewRegistration log_registration_ =
      set_.Add(&log_, {.area = ViewArea::kBottom, .tab = "Log"});
  ViewRegistration prompt_registration_ =
      set_.Add(&prompt_, {.area = ViewArea::kFooter});
  ViewRegistration error_registration_ =
      set_.Add(&error_, {.area = ViewArea::kFloating});
};

TEST_F(TerminalFrontendPanelTest, PanelFramedAroundTheScreen) {
  // The log's 13 rows are a third of the 41 it is offered, more than a quarter
  // of the console's, as the machine view needs only the screen's 24. It is
  // below the machine view, whose frame it shares, and the machine view has the
  // rows between it and the status, for the screen centered in its surround.
  const int columns = kDefaultScreenSize.columns + 4;
  console_->SetSize({.columns = columns, .rows = 45});
  BootOzzy();
  OpenPanel();
  const std::string text = Update();
  EXPECT_EQ(text, DrawMachineWhole());
  EXPECT_THAT(GetPictureRow(0), StartsWith("Ozzy: on, 1 MHz"));
  EXPECT_THAT(GetPictureRow(1), StartsWith(Utf8(U"\u250C\u2500")));
  const std::string surround_row =
      Utf8(U"\u2502") +
      Utf8(std::u32string(columns - 2, MachineView::kSurround)) +
      Utf8(U"\u2502");
  EXPECT_EQ(GetPictureRow(2), surround_row);
  EXPECT_THAT(GetPictureRow(3), HasSubstr(kBootVersion));
  EXPECT_EQ(GetPictureRow(kDefaultScreenSize.rows + 3), surround_row);
  EXPECT_THAT(GetPictureRow(29), StartsWith(Utf8(U"\u251C Log \u2500")));
  EXPECT_THAT(GetPictureRow(42), StartsWith(Utf8(U"\u2502The Ozzy has no")));
  EXPECT_THAT(GetPictureRow(43), StartsWith(Utf8(U"\u2514\u2500")));
  EXPECT_THAT(GetPictureRow(44),
              StartsWith(absl::StrCat("> ", PromptView::kHint)));

  // The prompt has focus and takes keys, so the console's cursor is shown.
  EXPECT_THAT(text, EndsWith("\x1B[?25h"));
}

TEST_F(TerminalFrontendPanelTest, PanelFramedAroundTheTeletype) {
  console_->SetSize({.columns = 40, .rows = 20});
  BootOzzy(GetTeletypeSettings(9600));
  OpenPanel();
  const std::string text = Update();
  EXPECT_EQ(text, DrawMachineWhole());

  // The teletype's lines end at the bottom of the rows the panel leaves it,
  // above the log.
  EXPECT_THAT(GetPictureRow(0), StartsWith("Ozzy: on, 1 MHz"));
  EXPECT_THAT(GetPictureRow(11),
              StartsWith(Utf8(U"\u2502Press Enter to Boot...")));
  EXPECT_THAT(GetPictureRow(12), StartsWith(Utf8(U"\u251C Log \u2500")));
  EXPECT_THAT(GetPictureRow(19), StartsWith("> "));
}

TEST_F(TerminalFrontendPanelTest, ScreenDoesntFitBesideThePanel) {
  // In a console the screen's size, the status, the prompt, and the machine
  // view's frame leave it two columns and four rows short.
  BootOzzy();
  OpenPanel();
  set_.SetShown(&log_, false);
  const std::string text = Update();
  EXPECT_EQ(text, DrawMachineWhole());
  EXPECT_THAT(text, HasSubstr(absl::StrCat(
                        "There is room for ", kDefaultScreenSize.columns - 2,
                        " by ", kDefaultScreenSize.rows - 4, ",")));
}

TEST_F(TerminalFrontendPanelTest, ErrorFloatsWithItsBorder) {
  BootOzzy();
  OpenPanel();
  Update();
  const TextContent before = ComposePicture();
  error_.SetMessage("Unknown command \"x\".");
  set_.SetShown(&error_, true);
  const std::string text = Update();
  const TextContent with_error = ComposePicture();
  EXPECT_THAT(text, HasSubstr(Utf8(U"\u2551Unknown command \"x\".\u2551")));
  EXPECT_THAT(text, HasSubstr(Utf8(U"\u2554\u2550")));

  // The error has focus, and has no cursor of its own.
  EXPECT_THAT(text, EndsWith("\x1B[?25l"));

  // Hiding it draws again the rows it covered.
  set_.SetShown(&error_, false);
  const std::string hidden = Update();
  EXPECT_EQ(ComposePicture(), before);
  EXPECT_EQ(hidden, DrawConsoleText(before, &with_error));
}

TEST_F(TerminalFrontendPanelTest, MachineDrawnWholeAgainOnceThePanelCloses) {
  BootOzzy();
  Update();
  const TextContent machine_only = ComposePicture();
  OpenPanel();
  error_.SetMessage("An error.");
  set_.SetShown(&error_, true);
  Update();
  const TextContent with_panel = ComposePicture();
  ClosePanel();
  const std::string text = Update();
  EXPECT_EQ(ComposePicture(), machine_only);
  EXPECT_EQ(text, DrawConsoleText(machine_only, &with_panel));
  EXPECT_THAT(text, HasSubstr(kBootVersion));
}

// Tests of the layout of the panel with the debugger's views, at a stop in an
// Ozzy on a host, as the app shows them.
class TerminalFrontendDebuggerTest : public TerminalFrontendPanelTest {
 protected:
  TerminalFrontendDebuggerTest() {
    absl::StatusOr<std::unique_ptr<OzzyHost>> host =
        OzzyHost::Create(OzzySettings(), &context_);
    EXPECT_TRUE(host.ok()) << host.status();
    if (host.ok()) {
      host_ = *std::move(host);
      debugger_views_ = std::make_unique<DebuggerViews>(
          &set_, &commands_, host_->GetDebugger(), host_->GetSourceFiles());
    }
  }

  // The machine view lives longer than the host's Ozzy.
  ~TerminalFrontendDebuggerTest() override {
    if (attached_) {
      machine_.Detach();
    }
  }

  // Powers on the host's Ozzy, runs it until it has booted, and stops it in
  // the debugger's views, with the panel open.
  void StopOzzy() {
    ASSERT_NE(host_, nullptr);
    ASSERT_TRUE(host_->PowerOn().ok());
    host_->Run(kBootTime);
    machine_.Attach(host_->GetOzzy());
    attached_ = true;
    debugger_views_->Show(host_->GetDebugger(),
                          host_->GetOzzy()->GetProcessor(), 0);
    OpenPanel();
    set_.Update();
  }

  // Returns the set's view named `name`, or null, failing the test, if there
  // is none.
  View* FindView(std::string_view name) {
    for (View* view : set_.GetViews()) {
      if (view->GetName() == name) {
        return view;
      }
    }
    ADD_FAILURE() << "No view named " << name;
    return nullptr;
  }

  // Hides the debugger's view named `name`.
  void HideView(std::string_view name) {
    View* const view = FindView(name);
    if (view != nullptr) {
      set_.SetShown(view, false);
    }
  }

  // Returns the frame of the right area in a console of `size`.
  ConsoleFrame GetRightFrame(ConsoleSize size) {
    for (const ConsoleFrame& frame : LayOutConsole(set_, size).frames) {
      if (frame.area == ViewArea::kRight) {
        return frame;
      }
    }
    ADD_FAILURE() << "The right area has no frame";
    return {};
  }

  // Returns where the view named `name` is laid out in a console of `size`.
  ConsoleViewPlace GetPlace(std::string_view name, ConsoleSize size) {
    for (const ConsoleViewPlace& place : LayOutConsole(set_, size).places) {
      if (place.view->GetName() == name) {
        return place;
      }
    }
    ADD_FAILURE() << "No place for " << name;
    return {};
  }

  gb::Context context_;
  std::unique_ptr<OzzyHost> host_;
  CommandRegistry commands_;
  std::unique_ptr<DebuggerViews> debugger_views_;
  bool attached_ = false;
};

TEST_F(TerminalFrontendDebuggerTest, RoomTheScreenDoesntNeedGoesBesideIt) {
  // The code view gets every column the machine view doesn't need, which is
  // only the screen's 80 by 24, beside the modules view on the left, and the
  // registers view below it in their tab is as wide. The log gets the rows it
  // prefers, a third of those offered.
  StopOzzy();
  const ConsoleSize size = {.columns = 188, .rows = 48};
  const int right_columns =
      188 - 4 - kDefaultScreenSize.columns - ModulesView::kPreferredColumns;
  EXPECT_EQ(GetPlace("code", size).size.columns, right_columns);
  EXPECT_EQ(GetPlace("registers", size).size.columns, right_columns);
  EXPECT_EQ(GetPlace("modules", size).size.columns,
            ModulesView::kPreferredColumns);
  const ConsoleViewPlace machine = GetPlace(machine_.GetName(), size);
  EXPECT_EQ(machine.size,
            (TextSize{.columns = kDefaultScreenSize.columns, .rows = 29}));
  EXPECT_EQ(GetPlace(log_.GetName(), size).size.rows, 14);
}

TEST_F(TerminalFrontendDebuggerTest, RegistersAloneGetTheColumnsTheyPrefer) {
  // With the code view hidden, the registers view gets the columns it prefers,
  // more than a quarter, and the machine view the rest.
  StopOzzy();
  HideView("code");
  const ConsoleSize size = {.columns = 188, .rows = 48};
  EXPECT_EQ(GetPlace("registers", size).size.columns,
            RegistersView::kPreferredColumns);
  EXPECT_EQ(GetPlace(machine_.GetName(), size).size.columns,
            188 - 4 - RegistersView::kPreferredColumns -
                ModulesView::kPreferredColumns);
}

TEST_F(TerminalFrontendDebuggerTest, RegistersHaveATitleAndTheirOwnFocus) {
  // The registers view is titled in the line between it and the code view,
  // and focus on either is on its part of the tab they share, not on both.
  StopOzzy();
  const ConsoleSize size = {.columns = 188, .rows = 48};
  const ConsoleViewPlace code = GetPlace("code", size);
  const ConsoleViewPlace registers = GetPlace("registers", size);
  View* const code_view = FindView("code");
  View* const registers_view = FindView("registers");
  ASSERT_NE(code_view, nullptr);
  ASSERT_NE(registers_view, nullptr);

  set_.SetFocus(code_view);
  ConsoleFrame frame = GetRightFrame(size);
  EXPECT_THAT(frame.split_titles, ElementsAre("Registers"));
  EXPECT_TRUE(frame.focused);
  EXPECT_EQ(frame.focus_position, code.position);
  EXPECT_EQ(frame.focus_size, code.size);

  // F6 moves focus from the code view to the registers view.
  set_.FocusNext(/*backward=*/false);
  EXPECT_EQ(set_.GetKeyFocus(), registers_view);
  frame = GetRightFrame(size);
  EXPECT_TRUE(frame.focused);
  EXPECT_EQ(frame.focus_position, registers.position);
  EXPECT_EQ(frame.focus_size.columns, registers.size.columns);
  EXPECT_EQ(frame.focus_position.row + frame.focus_size.rows,
            frame.position.row + frame.size.rows);
}

TEST_F(TerminalFrontendDebuggerTest, NarrowConsoleKeepsTheQuarter) {
  // With only the screen's columns left past the right's quarter, the modules
  // view, and the frame's four lines (144 - 36 - 24 - 4 is 80), the code and
  // registers views keep their quarter.
  StopOzzy();
  const int columns = 144;
  const ConsoleSize size = {.columns = columns, .rows = 48};
  EXPECT_EQ(GetPlace("registers", size).size.columns, columns / 4);
  EXPECT_EQ(GetPlace(machine_.GetName(), size).size.columns,
            kDefaultScreenSize.columns);
}

TEST(TerminalFrontendTypeTest, CommandLineIsOzzytermsOwn) {
  TerminalFrontendType type;
  EXPECT_EQ(type.GetProgramName(), "ozzyterm");
  EXPECT_THAT(type.GetProgramHelp(), StartsWith("Runs an Ozzy computer"));
  EXPECT_THAT(type.GetFlags(), IsEmpty());
}

// Configures a terminal frontend for `settings`, with no flags, and returns
// whether it succeeded with a factory.
bool ConfigureTerminal(OzzySettings* settings) {
  static const gb::CliCommand kProgram = {.name = "ozzyterm"};
  absl::StatusOr<gb::CliCommandLine> command_line =
      gb::ParseCommandLine(&kProgram, {});
  if (!command_line.ok()) {
    ADD_FAILURE() << command_line.status();
    return false;
  }
  TerminalFrontendType type;
  absl::StatusOr<std::unique_ptr<FrontendFactory>> factory =
      type.Configure(settings, *command_line);
  if (!factory.ok()) {
    ADD_FAILURE() << factory.status();
    return false;
  }
  return *factory != nullptr;
}

TEST(TerminalFrontendTypeTest, ScreenDrawsNoPixels) {
  OzzySettings settings;
  ASSERT_TRUE(settings.screen.has_value());
  settings.screen->draw_pixels = true;
  EXPECT_TRUE(ConfigureTerminal(&settings));
  EXPECT_FALSE(settings.screen->draw_pixels);
}

TEST(TerminalFrontendTypeTest, ConfiguresAnOzzyWithNoScreen) {
  OzzySettings settings = GetTeletypeSettings(9600);
  ASSERT_FALSE(settings.screen.has_value());
  EXPECT_TRUE(ConfigureTerminal(&settings));
  EXPECT_FALSE(settings.screen.has_value());
}

}  // namespace
}  // namespace oz3
