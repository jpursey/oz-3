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
#include "gb/base/unicode.h"
#include "gb/cli/cli.h"
#include "gb/cli/cli_command_line.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/app/frontend.h"
#include "oz3/ozzy/app/frontend_keys.h"
#include "oz3/ozzy/app/machine_view.h"
#include "oz3/ozzy/app/view.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/machine/ozzy_settings.h"
#include "oz3/ozzy/machine/ozzy_testing.h"
#include "oz3/ozzy/term/console.h"
#include "oz3/ozzy/term/console_layout.h"
#include "oz3/ozzy/term/console_text.h"
#include "oz3/ozzy/term/fake_console.h"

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
    const std::vector<const View*> shown = set_.GetShown();
    TextContent picture;
    ComposeConsoleText(LayOutConsole(shown, size), set_.GetInputView(), size,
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
  ViewRegistration machine_registration_ = set_.Add(&machine_);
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

  // A console larger than the screen shows it centered, in a frame.
  console_->SetSize({.columns = kDefaultScreenSize.columns + 2,
                     .rows = kDefaultScreenSize.rows + 2});
  std::string text = Update();
  EXPECT_EQ(text, DrawMachineWhole());
  EXPECT_THAT(text, HasSubstr(gb::ToUtf8(U"\u250C\u2500")));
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
