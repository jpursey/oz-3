// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/term/console_display.h"

#include <cstdint>
#include <memory>
#include <string>
#include <string_view>
#include <vector>

#include "absl/strings/str_cat.h"
#include "absl/time/time.h"
#include "gb/base/context.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/devices/screen/screen.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/machine/ozzy_settings.h"
#include "oz3/ozzy/machine/ozzy_testing.h"
#include "oz3/ozzy/term/console.h"
#include "oz3/ozzy/term/console_text.h"
#include "oz3/ozzy/term/fake_console.h"

namespace oz3 {
namespace {

using ::testing::HasSubstr;
using ::testing::Not;

// What the boot ROM shows when Enter is pressed in an Ozzy with no drives.
constexpr std::string_view kNoDrive = "ERROR: No drive A:";

// Long enough for the boot ROM to answer Enter, and the screen to refresh.
constexpr absl::Duration kKeyTime = absl::Milliseconds(100);

OzzySettings TeletypeOnlySettings() {
  OzzySettings settings;
  settings.screen.reset();
  settings.teletype = OzzyTeletypeSettings();
  return settings;
}

TEST(ConsoleDisplayTest, NothingBeforeTheFirstRefresh) {
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy();
  ASSERT_NE(ozzy, nullptr);
  FakeConsole console;
  ConsoleDisplay display(ozzy.get(), &console);
  display.Update();
  EXPECT_EQ(console.TakeText(), "");
}

TEST(ConsoleDisplayTest, ScreenDrawnWholeFirst) {
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy();
  ASSERT_NE(ozzy, nullptr);
  FakeConsole console;
  ConsoleDisplay display(ozzy.get(), &console);
  ozzy->Run(kBootTime);
  display.Update();
  const std::string text = console.TakeText();
  EXPECT_EQ(text, DrawConsoleText(ozzy->GetScreen()->GetPicture(), nullptr));
  EXPECT_THAT(text, HasSubstr(kBootVersion));
}

TEST(ConsoleDisplayTest, ScreenRedrawnOnlyWhereChanged) {
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy();
  ASSERT_NE(ozzy, nullptr);
  FakeConsole console;
  ConsoleDisplay display(ozzy.get(), &console);
  ozzy->Run(kBootTime);
  display.Update();
  console.TakeText();

  // Nothing changes without a refresh.
  display.Update();
  EXPECT_EQ(console.TakeText(), "");

  const ScreenPicture before = ozzy->GetScreen()->GetPicture();
  ozzy->GetKeyboard()->TypeKey(kKeyEnter);
  ozzy->Run(kKeyTime);
  display.Update();
  const std::string text = console.TakeText();
  EXPECT_EQ(text, DrawConsoleText(ozzy->GetScreen()->GetPicture(), &before));
  EXPECT_THAT(text, HasSubstr(kNoDrive));
  EXPECT_THAT(text, Not(HasSubstr(kBootVersion)));
}

TEST(ConsoleDisplayTest, MessageWhileTooNarrow) {
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy();
  ASSERT_NE(ozzy, nullptr);
  FakeConsole console;
  console.SetSize({.columns = kDefaultScreenSize.columns - 1, .rows = 30});
  ConsoleDisplay display(ozzy.get(), &console);
  ozzy->Run(kBootTime);
  display.Update();
  const std::string text = console.TakeText();
  EXPECT_THAT(
      text, HasSubstr(absl::StrCat("The console is ",
                                   kDefaultScreenSize.columns - 1, " by 30")));
  EXPECT_THAT(
      text, HasSubstr(absl::StrCat("the screen is ", kDefaultScreenSize.columns,
                                   " by ", kDefaultScreenSize.rows)));
  EXPECT_THAT(text, Not(HasSubstr(kBootVersion)));

  // The message isn't drawn again, and the picture isn't drawn, as it changes.
  display.Update();
  EXPECT_EQ(console.TakeText(), "");
  ozzy->GetKeyboard()->TypeKey('x');
  ozzy->Run(kKeyTime);
  display.Update();
  EXPECT_EQ(console.TakeText(), "");
}

TEST(ConsoleDisplayTest, MessageWhileTooShort) {
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy();
  ASSERT_NE(ozzy, nullptr);
  FakeConsole console;
  console.SetSize({.columns = 100, .rows = kDefaultScreenSize.rows - 1});
  ConsoleDisplay display(ozzy.get(), &console);
  ozzy->Run(kBootTime);
  display.Update();
  EXPECT_THAT(console.TakeText(),
              HasSubstr(absl::StrCat("The console is 100 by ",
                                     kDefaultScreenSize.rows - 1)));
}

TEST(ConsoleDisplayTest, MessageRedrawnWhenTheConsoleResizes) {
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy();
  ASSERT_NE(ozzy, nullptr);
  FakeConsole console;
  console.SetSize({.columns = 40, .rows = 20});
  ConsoleDisplay display(ozzy.get(), &console);
  ozzy->Run(kBootTime);
  display.Update();
  console.TakeText();

  console.SetSize({.columns = 30, .rows = 10});
  display.Update();
  EXPECT_THAT(console.TakeText(), HasSubstr("The console is 30 by 10"));
}

TEST(ConsoleDisplayTest, ScreenDrawnWholeOnceTheConsoleFits) {
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy();
  ASSERT_NE(ozzy, nullptr);
  FakeConsole console;
  ConsoleDisplay display(ozzy.get(), &console);
  ozzy->Run(kBootTime);
  display.Update();
  console.TakeText();

  // The picture is drawn whole, though it didn't change, as the message was
  // drawn over it.
  console.SetSize({.columns = 40, .rows = 20});
  display.Update();
  console.TakeText();
  console.SetSize(kDefaultScreenSize);
  display.Update();
  EXPECT_EQ(console.TakeText(),
            DrawConsoleText(ozzy->GetScreen()->GetPicture(), nullptr));

  // Once drawn, the message is shown again when the console is too small.
  console.SetSize({.columns = 40, .rows = 20});
  display.Update();
  EXPECT_THAT(console.TakeText(), HasSubstr("The console is 40 by 20"));
}

TEST(ConsoleDisplayTest, ScreenDrawnWholeWhenTheConsoleResizes) {
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy();
  ASSERT_NE(ozzy, nullptr);
  FakeConsole console;
  ConsoleDisplay display(ozzy.get(), &console);
  ozzy->Run(kBootTime);
  display.Update();
  console.TakeText();

  console.SetSize({.columns = kDefaultScreenSize.columns + 1,
                   .rows = kDefaultScreenSize.rows});
  display.Update();
  EXPECT_EQ(console.TakeText(),
            DrawConsoleText(ozzy->GetScreen()->GetPicture(), nullptr));
  display.Update();
  EXPECT_EQ(console.TakeText(), "");
}

TEST(ConsoleDisplayTest, NothingBeforeTheFirstRefreshInASmallConsole) {
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy();
  ASSERT_NE(ozzy, nullptr);
  FakeConsole console;
  console.SetSize({.columns = 40, .rows = 20});
  ConsoleDisplay display(ozzy.get(), &console);
  display.Update();
  EXPECT_EQ(console.TakeText(), "");
}

TEST(ConsoleDisplayTest, TeletypeShownInAView) {
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy(TeletypeOnlySettings());
  ASSERT_NE(ozzy, nullptr);
  FakeConsole console;
  ConsoleDisplay display(ozzy.get(), &console);
  ozzy->Run(kBootTime);
  display.Update();

  // The first is drawn whole, and the prompt's line is the bottom row.
  std::string text = console.TakeText();
  EXPECT_THAT(text, HasSubstr(kBootVersion));
  EXPECT_THAT(text, HasSubstr(absl::StrCat("\x1B[", kDefaultScreenSize.rows,
                                           ";1HPress Enter to Boot...")));

  // Nothing changes without output.
  display.Update();
  EXPECT_EQ(console.TakeText(), "");

  ozzy->GetKeyboard()->TypeKey(kKeyEnter);
  ozzy->Run(kKeyTime);
  display.Update();
  text = console.TakeText();
  EXPECT_THAT(text, HasSubstr(kNoDrive));
  EXPECT_THAT(text, Not(HasSubstr("\x1B[2J")));
}

TEST(ConsoleDisplayTest, TeletypeDrawnWholeWhenTheConsoleResizes) {
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy(TeletypeOnlySettings());
  ASSERT_NE(ozzy, nullptr);
  FakeConsole console;
  ConsoleDisplay display(ozzy.get(), &console);
  ozzy->Run(kBootTime);
  display.Update();
  console.TakeText();

  console.SetSize({.columns = 12, .rows = 5});
  display.Update();
  const std::string text = console.TakeText();
  EXPECT_THAT(text, HasSubstr("\x1B[2J"));
  EXPECT_THAT(text, HasSubstr("\x1B[5;1Hto Boot..."));
}

TEST(ConsoleDisplayTest, TeletypeNotDrawnInAnEmptyConsole) {
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy(TeletypeOnlySettings());
  ASSERT_NE(ozzy, nullptr);
  FakeConsole console;
  console.SetSize({});
  ConsoleDisplay display(ozzy.get(), &console);
  ozzy->Run(kBootTime);
  display.Update();
  EXPECT_EQ(console.TakeText(), "");

  // It is drawn whole once the console has a size.
  console.SetSize(kDefaultScreenSize);
  display.Update();
  const std::string text = console.TakeText();
  EXPECT_THAT(text, HasSubstr("\x1B[2J"));
  EXPECT_THAT(text, HasSubstr(kBootVersion));
}

TEST(ConsoleDisplayTest, ShutDownInPlaceOfWhatWasShown) {
  FakeConsole console;
  ShowOzzyShutDown(console, -3);
  const std::string lines[] = {"Ozzy shut down, exit code -3.",
                               "Ctrl+Alt+Q quits."};
  EXPECT_EQ(console.TakeText(), DrawConsoleLines(lines));
}

TEST(ConsoleDisplayTest, NeitherScreenNorTeletype) {
  OzzySettings settings;
  settings.screen.reset();
  std::unique_ptr<Ozzy> ozzy = CreateTestOzzy(settings);
  ASSERT_NE(ozzy, nullptr);
  FakeConsole console;
  ConsoleDisplay display(ozzy.get(), &console);
  const std::string lines[] = {
      "This Ozzy has neither a screen nor a teletype."};
  EXPECT_EQ(console.TakeText(), DrawConsoleLines(lines));
  ozzy->Run(kBootTime);
  display.Update();
  EXPECT_EQ(console.TakeText(), "");
}

}  // namespace
}  // namespace oz3
