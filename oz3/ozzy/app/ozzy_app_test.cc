// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/ozzy_app.h"

#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/algorithm/container.h"
#include "absl/functional/any_invocable.h"
#include "absl/status/status.h"
#include "absl/strings/str_cat.h"
#include "absl/strings/str_join.h"
#include "absl/strings/str_replace.h"
#include "absl/strings/str_split.h"
#include "absl/strings/strip.h"
#include "absl/time/time.h"
#include "gb/base/context.h"
#include "gb/base/context_builder.h"
#include "gb/base/fake_clock.h"
#include "gb/cli/cli_path.h"
#include "gb/cli/cli_writer.h"
#include "gb/file/file_system.h"
#include "gb/file/local_file_protocol.h"
#include "gb/file/path.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/core/processor_config.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/devices/screen/screen.h"
#include "oz3/disk/faulty_file_protocol.h"
#include "oz3/ozzy/app/app_state_testing.h"
#include "oz3/ozzy/app/fake_frontend.h"
#include "oz3/ozzy/app/machine_view.h"
#include "oz3/ozzy/app/modules_view.h"
#include "oz3/ozzy/app/prompt_view.h"
#include "oz3/ozzy/machine/boot_rom.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/machine/ozzy_testing.h"
#include "oz3/ozzy/ui/keys.h"

namespace oz3 {
namespace {

using ::testing::AllOf;
using ::testing::Contains;
using ::testing::ContainsRegex;
using ::testing::ElementsAre;
using ::testing::HasSubstr;
using ::testing::IsEmpty;
using ::testing::Not;
using ::testing::Optional;
using ::testing::StartsWith;

// The keys of the panel.
constexpr uint16_t kPanelKey = CtrlKey('P') | kKeyAlt;
constexpr uint16_t kLogViewKey = CtrlKey('L') | kKeyAlt;
constexpr uint16_t kLogFocusKey = CtrlKey('L');
constexpr uint16_t kPromptFocusKey = CtrlKey('P');
constexpr uint16_t kMachineFocusKey = CtrlKey('O');
constexpr uint16_t kHelpKey = CtrlKey('H');
constexpr uint16_t kLeftAreaKey = kKeyLeft | kKeyCtrl | kKeyAlt;
constexpr uint16_t kRightAreaKey = kKeyRight | kKeyCtrl | kKeyAlt;
constexpr uint16_t kBottomAreaKey = kKeyDown | kKeyCtrl | kKeyAlt;
constexpr uint16_t kLayoutKey = kKeyUp | kKeyCtrl | kKeyAlt;
constexpr uint16_t kCtrlPageUp = kKeyPageUp | kKeyCtrl;
constexpr uint16_t kCtrlPageDown = kKeyPageDown | kKeyCtrl;

// The text of a view that wasn't shown (see OzzyAppTest::GetViewText).
constexpr std::string_view kNotShown = "<not shown>";

// The exit code RunApp returns if the app left none in the context.
constexpr int kNoExitCode = -100;

// The config file the tests write.
constexpr std::string_view kConfigPath = "mem:/test.ozzy";

// The image of drive A: in the tests that give the Ozzy one, which is beside
// the config file.
constexpr std::string_view kImagePath = "mem:/a.ozd";

// Restarts.
constexpr std::string_view kRestart = R"---(
    .STACK 0
    OUT.ID 0, 2
    HALT
)---";

// Shuts down with the exit code -3.
constexpr std::string_view kShutDownWithMinus3 = R"---(
    .STACK 0
    OUT.ID 0, 0FFFD0001h
    HALT
)---";

// Rings the teletype's bell, then waits.
constexpr std::string_view kRingBell = R"---(
    .STACK 0
    OUTS.IW 2, 7
    wait:
        JP wait
)---";

// An Ozzy with a teletype in place of its screen.
constexpr std::string_view kTeletypeConfig = R"---(devices: [
    { type: "teletype", baud: 0 }
    { type: "keyboard" }
])---";

// What the log says once the Ozzy shut down with exit code -3.
constexpr std::string_view kShutDownWithMinus3Text =
    "The Ozzy shut down, exit code -3.";

// An Ozzy with two floppy drives, and kImagePath in A:.
constexpr std::string_view kTwoDrivesConfig = R"---(drives: [
    { preset: "floppy-360k", image: "a.ozd" }
    { preset: "floppy-360k" }
])---";

// Waits for a typed key, then shuts down with it as the exit code.
constexpr std::string_view kShutDownWithTypedKey = R"---(
    .STACK 0
    wait:
        INS 1, R1
        JC NS, wait
        MVQ R0, 1
        OUT.ID 0, D0
        HALT
)---";

// Waits for a key in the first key state port to be pressed, and then
// released, then shuts down with the port's held keys (none) as the exit code.
constexpr std::string_view kShutDownWhenKeyReleased = R"---(
    .STACK 0
    pressed:
        INS 6, R1
        JC NS, pressed
    released:
        IN 6, R1
        TST R1
        JC NZ, released
        MVQ R0, 1
        OUT.ID 0, D0
        HALT
)---";

// Waits for a key in the first key state port to be pressed, then shuts down
// with the port's held keys as the exit code.
constexpr std::string_view kShutDownWithKeysHeld = R"---(
    .STACK 0
    wait:
        INS 6, R1
        JC NS, wait
        MVQ R0, 1
        OUT.ID 0, D0
        HALT
)---";

// Breaks core 0, then restarts.
constexpr std::string_view kBreakThenRestart = R"---(
    .STACK 16
        MVQ R1, 0
    start:
        OUTS.ID 5, 00010003h
        JC NS, start
    core:
        OUTS.IW 5, R1
        JC NS, core
        OUT.ID 0, 2
        HALT
)---";

// Breaks core 0, then shuts down with the first key typed as the exit code.
constexpr std::string_view kBreakThenShutDownWithTypedKey = R"---(
    .STACK 16
        MVQ R1, 0
    start:
        OUTS.ID 5, 00010003h
        JC NS, start
    core:
        OUTS.IW 5, R1
        JC NS, core
    wait:
        INS 1, R1
        JC NS, wait
        MVQ R0, 1
        OUT.ID 0, D0
        HALT
)---";

// The break key, and the hot keys of break mode.
constexpr uint16_t kBreakKey = CtrlKey('B') | kKeyAlt;
constexpr uint16_t kContinueKey = kKeyF5;
constexpr uint16_t kStepKey = kKeyF11 | kKeyCtrl;
constexpr uint16_t kOverKey = kKeyF10;
constexpr uint16_t kOutKey = kKeyF11 | kKeyShift;

// The keys of the debugger's views.
constexpr uint16_t kModulesFocusKey = CtrlKey('U');
constexpr uint16_t kModulesViewKey = CtrlKey('U') | kKeyAlt;
constexpr uint16_t kCodeFocusKey = CtrlKey('D');
constexpr uint16_t kCodeViewKey = CtrlKey('D') | kKeyAlt;
constexpr uint16_t kRegistersFocusKey = CtrlKey('R');
constexpr uint16_t kRegistersViewKey = CtrlKey('R') | kKeyAlt;
constexpr uint16_t kMemoryFocusKey = CtrlKey('E');
constexpr uint16_t kMemoryViewKey = CtrlKey('E') | kKeyAlt;

// Tests of the app, run with a fake frontend and clock, and a file system in
// memory whose files can be made to fail, which outlive each app a test runs.
// Each power on is added to the frontend's calls as "PowerOn".
class OzzyAppTest : public ::testing::Test {
 protected:
  OzzyAppTest() {
    auto protocol = std::make_unique<FaultyFileProtocol>();
    protocol_ = protocol.get();
    file_system_.Register(std::move(protocol), "mem");
    file_system_.SetDefaultProtocol("mem");

    // The game loop reads the clock until each frame is due.
    clock_.SetAutoAdvance(absl::Microseconds(10));
  }

  // Runs an app with `args` in `file_system`, or the test's, and returns the
  // exit code it left in its context.
  int RunApp(const std::vector<std::string_view>& args,
             gb::FileSystem* file_system = nullptr) {
    auto context = std::make_shared<gb::Context>(
        gb::ContextBuilder()
            .SetPtr<gb::Clock>(&clock_)
            .SetPtr<gb::FileSystem>(file_system != nullptr ? file_system
                                                           : &file_system_)
            .SetPtr<FrontendType>(&type_)
            .SetValue<gb::CliWriter>(
                [this](gb::CliText type, std::string_view text) {
                  Write(type, text);
                })
            .SetValue<OzzyPowerOnCallback>(
                [this](Ozzy& ozzy) { PowerOn(ozzy); })
            .Build());
    OzzyApp app;
    app.Run(context, args);
    return context->GetValueOrDefault<int>(OzzyApp::kKeyExitCode, kNoExitCode);
  }

  // Runs the app with no arguments, which must exit with 0, and returns the
  // pixel width of the Ozzy's screen, as it was when attached.
  int RunAndGetPixelWidth() {
    int pixel_width = -1;
    on_power_on_ = [&pixel_width](Ozzy& ozzy) {
      ASSERT_NE(ozzy.GetScreen(), nullptr);
      pixel_width = ozzy.GetScreen()->GetPicture().pixel_width;
    };
    EXPECT_EQ(RunApp({}), 0);
    on_power_on_ = nullptr;
    return pixel_width;
  }

  // Writes `config` as the config file.
  void WriteConfig(std::string_view config) {
    ASSERT_TRUE(file_system_.WriteFile(kConfigPath, config));
  }

  // Loads `program` on core 0 at the first power on, leaving the Ozzys of
  // later ones to boot as they would.
  void LoadAtFirstPowerOn(std::string_view program) {
    on_power_on_ = [this, program](Ozzy& ozzy) {
      if (absl::c_count(state().calls, "PowerOn") == 1) {
        EXPECT_TRUE(LoadOnCore0(ozzy, program));
      }
    };
  }

  FakeFrontendState& state() { return type_.GetState(); }

  // Returns frame `frame` (the last if -1), or an empty one, failing the
  // test, if there is no such frame.
  const FakeFrame& GetFrame(int frame) {
    static const FakeFrame s_no_frame;
    const int count = static_cast<int>(state().frames.size());
    const int index = frame < 0 ? count + frame : frame;
    if (index < 0 || index >= count) {
      ADD_FAILURE() << "No frame " << frame;
      return s_no_frame;
    }
    return state().frames[index];
  }

  // Adds a frame whose typed keys are `typed`, and whose key changes are
  // `changes`.
  void AddFrame(std::vector<uint16_t> typed = {},
                std::vector<KeyChange> changes = {}) {
    state().keys.push(
        {.typed = std::move(typed), .changes = std::move(changes)});
  }

  // Adds a frame that types `typed`, then `line` and Enter.
  void AddLine(std::string_view line, std::vector<uint16_t> typed = {}) {
    typed.insert(typed.end(), line.begin(), line.end());
    typed.push_back(kKeyEnter);
    AddFrame(std::move(typed));
  }

  // Returns the keys that move focus back to the prompt from the code view,
  // which a stop gave it, past the modules view.
  static std::vector<uint16_t> GetKeysFromCodeViewToPrompt() {
    return {kKeyF6 | kKeyShift, kKeyF6 | kKeyShift};
  }

  // Adds a frame that moves focus back to the prompt from the code view, then
  // types `line` and Enter.
  void AddLineFromCodeView(std::string_view line) {
    AddLine(line, GetKeysFromCodeViewToPrompt());
  }

  // Runs the app with `args` for a frame for each frame of keys added, and
  // `extra_frames` more, and returns its exit code.
  int RunAppForFrames(const std::vector<std::string_view>& args,
                      int extra_frames = 0) {
    state().quit_after_updates =
        static_cast<int>(state().keys.size()) + extra_frames;
    return RunApp(args);
  }

  // Returns the names of the views shown at frame `frame` (the last if -1).
  std::vector<std::string> GetShownNames(int frame = -1) {
    std::vector<std::string> names;
    for (const FakeShownView& view : GetFrame(frame).shown) {
      names.push_back(view.name);
    }
    return names;
  }

  // Returns the text of the view named `name` at frame `frame` (the last if
  // -1): its rows that aren't blank, without trailing spaces, a line each, or
  // kNotShown if it wasn't shown.
  std::string GetViewText(std::string_view name, int frame = -1) {
    for (const FakeShownView& view : GetFrame(frame).shown) {
      if (view.name != name) {
        continue;
      }
      std::vector<std::string_view> rows;
      for (const std::string& row : view.rows) {
        const std::string_view text = absl::StripTrailingAsciiWhitespace(row);
        if (!text.empty()) {
          rows.push_back(text);
        }
      }
      return absl::StrJoin(rows, "\n");
    }
    return std::string(kNotShown);
  }

  // Returns the lines of the log at the last frame, or none if it wasn't
  // shown.
  std::vector<std::string> GetLogLines() {
    const std::string text = GetViewText("log");
    if (text == kNotShown) {
      return {};
    }
    return absl::StrSplit(text, '\n');
  }

  // Called at each power on, after it is added to the frontend's calls.
  absl::AnyInvocable<void(Ozzy& ozzy)> on_power_on_;

  gb::FakeClock clock_;
  gb::FileSystem file_system_;
  FaultyFileProtocol* protocol_ = nullptr;  // Owned by file_system_.
  FakeFrontendType type_;

  // What the app wrote, and whether any of it was written while the frontend
  // was alive.
  std::string help_;
  std::string error_;
  bool wrote_with_frontend_ = false;

 private:
  void PowerOn(Ozzy& ozzy) {
    state().calls.push_back("PowerOn");
    if (on_power_on_ != nullptr) {
      on_power_on_(ozzy);
    }
  }

  void Write(gb::CliText type, std::string_view text) {
    absl::StrAppend(type == gb::CliText::kHelp ? &help_ : &error_, text);
    wrote_with_frontend_ = wrote_with_frontend_ || state().alive;
  }
};

//------------------------------------------------------------------------------
// Command line
//------------------------------------------------------------------------------

TEST_F(OzzyAppTest, HelpIsTheFrontendsAndTheApps) {
  EXPECT_EQ(RunApp({"--help"}), 0);
  EXPECT_THAT(help_, AllOf(HasSubstr("fake-ozzy"),
                           HasSubstr(FakeFrontendType::kProgramHelp),
                           HasSubstr("--stats"), HasSubstr("--fake-flag"),
                           HasSubstr("<config file>")));
  EXPECT_EQ(error_, "");
  EXPECT_FALSE(state().settings.has_value());
}

TEST_F(OzzyAppTest, NoClockDoesntRun) {
  auto context = std::make_shared<gb::Context>(
      gb::ContextBuilder()
          .SetPtr<gb::FileSystem>(&file_system_)
          .SetPtr<FrontendType>(&type_)
          .SetValue<gb::CliWriter>([](gb::CliText, std::string_view) {})
          .Build());
  OzzyApp app;
  app.Run(context, {});
  EXPECT_FALSE(context->Exists<int>(OzzyApp::kKeyExitCode));
  EXPECT_FALSE(state().settings.has_value());
}

TEST_F(OzzyAppTest, RunsWithoutAPowerOnCallback) {
  // With none in the context, and with an empty one.
  for (const bool empty : {false, true}) {
    SCOPED_TRACE(empty);
    gb::ContextBuilder builder;
    builder.SetPtr<gb::Clock>(&clock_)
        .SetPtr<gb::FileSystem>(&file_system_)
        .SetPtr<FrontendType>(&type_)
        .SetValue<gb::CliWriter>([](gb::CliText, std::string_view) {});
    if (empty) {
      builder.SetValue<OzzyPowerOnCallback>(OzzyPowerOnCallback());
    }
    auto context = std::make_shared<gb::Context>(builder.Build());
    OzzyApp app;
    app.Run(context, {});
    EXPECT_EQ(
        context->GetValueOrDefault<int>(OzzyApp::kKeyExitCode, kNoExitCode), 0);
  }
}

TEST_F(OzzyAppTest, UnknownFlag) {
  EXPECT_EQ(RunApp({"--bogus"}), 2);
  EXPECT_THAT(error_, HasSubstr("bogus"));
  EXPECT_FALSE(state().settings.has_value());
}

TEST_F(OzzyAppTest, MissingConfigFile) {
  EXPECT_EQ(RunApp({"mem:/missing.ozzy"}), 2);
  EXPECT_THAT(error_, HasSubstr("missing.ozzy"));
  EXPECT_FALSE(state().settings.has_value());
}

TEST_F(OzzyAppTest, BadConfigFile) {
  WriteConfig("clock_hz: \"fast\"");
  EXPECT_EQ(RunApp({kConfigPath}), 1);
  EXPECT_THAT(error_, HasSubstr("test.ozzy"));
  EXPECT_FALSE(state().settings.has_value());
}

TEST_F(OzzyAppTest, NoConfigFileRunsTheDefaultOzzy) {
  EXPECT_EQ(RunApp({}), 0);
  ASSERT_TRUE(state().settings.has_value());
  EXPECT_EQ(state().settings->clock_hz, ProcessorConfig::kDefaultClockHz);
  EXPECT_TRUE(state().settings->screen.has_value());
  EXPECT_THAT(state().calls, ElementsAre("PowerOn", "Update"));
  EXPECT_EQ(error_, "");
}

TEST_F(OzzyAppTest, RunsTheConfigFilesOzzy) {
  WriteConfig("clock_hz: 1000");
  EXPECT_EQ(RunApp({kConfigPath}), 0);
  ASSERT_TRUE(state().settings.has_value());
  EXPECT_EQ(state().settings->clock_hz, 1000);
  EXPECT_THAT(state().calls, ElementsAre("PowerOn", "Update"));
}

TEST_F(OzzyAppTest, ScreenDrawsPixelsWhenTheFrontendShowsThem) {
  state().shows_pixels = true;
  EXPECT_GT(RunAndGetPixelWidth(), 0);
}

TEST_F(OzzyAppTest, ScreenDrawsNoPixelsWhenTheFrontendDoesnt) {
  EXPECT_EQ(RunAndGetPixelWidth(), 0);
}

TEST_F(OzzyAppTest, FrontendReadsItsFlag) {
  EXPECT_EQ(RunApp({"--fake-flag", "value"}), 0);
  EXPECT_THAT(state().flag, Optional(std::string("value")));
}

TEST_F(OzzyAppTest, FrontendThatCantBeConfiguredIsWritten) {
  state().configure_error = absl::InvalidArgumentError("Bad frontend");
  EXPECT_EQ(RunApp({}), 1);
  EXPECT_EQ(error_, "Bad frontend");
  EXPECT_FALSE(state().created);
}

TEST_F(OzzyAppTest, FrontendThatFailsIsWritten) {
  state().create_error = absl::UnavailableError("No frontend");
  EXPECT_EQ(RunApp({}), 1);
  EXPECT_EQ(error_, "No frontend");
  EXPECT_FALSE(state().created);
  EXPECT_FALSE(wrote_with_frontend_);
}

//------------------------------------------------------------------------------
// The config protocol
//------------------------------------------------------------------------------

TEST_F(OzzyAppTest, ConfigProtocolIsTheConfigFilesFolder) {
  ASSERT_TRUE(file_system_.CreateFolder("mem:/configs"));
  MakeTestImage(&file_system_, "mem:/configs/a.ozd");
  ASSERT_TRUE(file_system_.WriteFile("mem:/configs/b.txt", "b"));
  ASSERT_TRUE(file_system_.WriteFile(
      "mem:/configs/test.ozzy",
      R"---(drives: [{ preset: "floppy-360k", image: "config:/a.ozd" }])---"));
  EXPECT_EQ(RunApp({"mem:/configs/test.ozzy"}), 0);
  EXPECT_EQ(error_, "");
  ASSERT_TRUE(state().settings.has_value());
  ASSERT_EQ(state().settings->drives.size(), 1);
  EXPECT_EQ(state().settings->drives[0].image, "config:/a.ozd");
  EXPECT_THAT(state().calls, ElementsAre("PowerOn", "Update"));

  // A relative path is from its root, the config file's folder.
  std::string text;
  EXPECT_TRUE(file_system_.ReadFile("config:b.txt", &text));
  EXPECT_EQ(text, "b");
  EXPECT_EQ(file_system_.GetCanonicalPath("config:/a.ozd"),
            file_system_.GetCanonicalPath("mem:/configs/a.ozd"));
}

TEST_F(OzzyAppTest, ConfigProtocolAlreadyRegisteredFails) {
  ASSERT_TRUE(file_system_.Register("mem:/", "config"));
  WriteConfig("clock_hz: 1000");
  EXPECT_EQ(RunApp({kConfigPath}), 1);
  EXPECT_THAT(error_, AllOf(HasSubstr("config:"), HasSubstr("already")));
  EXPECT_FALSE(state().created);
}

// Tests of the config protocol the app registers, in a file system that opens
// paths as the operating system does, as gb_cli's does, with the config files
// in a new temporary folder, which is the current directory while a test
// sets it.
class OzzyAppConfigFolderTest : public OzzyAppTest {
 protected:
  OzzyAppConfigFolderTest() : local_(gb::CreateCliFileSystem()) {}

  void SetUp() override {
    std::unique_ptr<gb::LocalFileProtocol> temp =
        gb::LocalFileProtocol::CreateTemp("ozzy_app_test");
    ASSERT_NE(temp, nullptr);
    folder_ = temp->GetRoot();
    ASSERT_TRUE(local_->Register(std::move(temp), "temp"));
    current_folder_ =
        local_->GetCurrentFolder(local_->GetDefaultProtocolName());
    ASSERT_FALSE(current_folder_.empty());
  }

  // The current directory is put back before the file system deletes the
  // temporary folder, which may not be deleted while it is current.
  void TearDown() override {
    if (!current_folder_.empty()) {
      EXPECT_TRUE(local_->SetCurrentFolder(current_folder_));
    }
  }

  // Returns the operating system's path of `name` in the temporary folder.
  std::string GetPath(std::string_view name) const {
    return gb::JoinPath(folder_, name);
  }

  // Writes the file `name` in the temporary folder.
  void WriteFile(std::string_view name, std::string_view text) {
    ASSERT_TRUE(local_->WriteFile(GetPath(name), text));
  }

  // Returns the text of `path`, or "<unreadable>" if it can't be read.
  std::string ReadFile(std::string_view path) {
    std::string text;
    if (!local_->ReadFile(path, &text)) {
      return "<unreadable>";
    }
    return text;
  }

  std::unique_ptr<gb::FileSystem> local_;
  std::string folder_;

 private:
  std::string current_folder_;
};

TEST_F(OzzyAppConfigFolderTest, ConfigProtocolIsTheConfigFilesFolder) {
  WriteFile("probe.txt", "probe");
  MakeTestImage(local_.get(), GetPath("a.ozd"));
  WriteFile(
      "test.ozzy",
      R"---(drives: [{ preset: "floppy-360k", image: "config:/a.ozd" }])---");
  EXPECT_EQ(RunApp({GetPath("test.ozzy")}, local_.get()), 0);
  EXPECT_THAT(state().calls, ElementsAre("PowerOn", "Update"));
  EXPECT_EQ(error_, "");
  EXPECT_EQ(ReadFile("config:/probe.txt"), "probe");
}

TEST_F(OzzyAppConfigFolderTest, RelativeConfigFileGivesRelativeImages) {
  ASSERT_TRUE(local_->SetCurrentFolder(folder_));
  WriteFile("probe.txt", "probe");
  MakeTestImage(local_.get(), GetPath("a.ozd"));
  MakeTestImage(local_.get(), GetPath("b.ozd"));
  WriteFile("test.ozzy", R"---(drives: [
      { preset: "floppy-360k", image: "a.ozd" },
      { preset: "floppy-360k", image: "config:/b.ozd" },
  ])---");
  EXPECT_EQ(RunApp({"test.ozzy"}, local_.get()), 0);
  EXPECT_EQ(error_, "");

  // The relative image is joined onto the config's folder as written, and the
  // one in the config protocol is kept as written, as both opened.
  ASSERT_TRUE(state().settings.has_value());
  ASSERT_EQ(state().settings->drives.size(), 2);
  EXPECT_EQ(state().settings->drives[0].image, "a.ozd");
  EXPECT_EQ(state().settings->drives[1].image, "config:/b.ozd");
  EXPECT_THAT(state().calls, ElementsAre("PowerOn", "Update"));
  EXPECT_EQ(ReadFile("config:/probe.txt"), "probe");
}

TEST_F(OzzyAppConfigFolderTest, ConfigFileWithAProtocol) {
  WriteFile("probe.txt", "probe");
  MakeTestImage(local_.get(), GetPath("a.ozd"));
  WriteFile("test.ozzy", R"---(drives: [
      { preset: "floppy-360k", image: "a.ozd" },
  ])---");
  EXPECT_EQ(RunApp({"temp:/test.ozzy"}, local_.get()), 0);
  EXPECT_EQ(error_, "");
  ASSERT_TRUE(state().settings.has_value());
  ASSERT_EQ(state().settings->drives.size(), 1);
  EXPECT_EQ(state().settings->drives[0].image, "temp:/a.ozd");
  EXPECT_THAT(state().calls, ElementsAre("PowerOn", "Update"));
  EXPECT_EQ(ReadFile("config:/probe.txt"), "probe");
}

TEST_F(OzzyAppConfigFolderTest, RelativeConfigFileWithAProtocol) {
  ASSERT_TRUE(local_->SetCurrentFolder(folder_));
  WriteFile("probe.txt", "probe");
  WriteFile("test.ozzy", "clock_hz: 1000");
  const std::string config_path =
      absl::StrCat(local_->GetDefaultProtocolName(), ":test.ozzy");
  EXPECT_EQ(RunApp({config_path}, local_.get()), 0);
  EXPECT_EQ(error_, "");
  EXPECT_EQ(ReadFile("config:/probe.txt"), "probe");
}

TEST_F(OzzyAppConfigFolderTest, RelativeConfigPathIsFromTheConfigsFolder) {
  // The current directory isn't the config's folder.
  MakeTestImage(local_.get(), GetPath("a.ozd"));
  WriteFile(
      "test.ozzy",
      R"---(drives: [{ preset: "floppy-360k", image: "config:a.ozd" }])---");
  EXPECT_EQ(RunApp({GetPath("test.ozzy")}, local_.get()), 0);
  EXPECT_EQ(error_, "");
  EXPECT_THAT(state().calls, ElementsAre("PowerOn", "Update"));
}

TEST_F(OzzyAppConfigFolderTest, NoConfigFileIsTheCurrentDirectory) {
  ASSERT_TRUE(local_->SetCurrentFolder(folder_));
  WriteFile("probe.txt", "probe");
  EXPECT_EQ(RunApp({}, local_.get()), 0);
  EXPECT_EQ(error_, "");
  EXPECT_EQ(ReadFile("config:/probe.txt"), "probe");
}

//------------------------------------------------------------------------------
// Running
//------------------------------------------------------------------------------

TEST_F(OzzyAppTest, EachFrameUpdatesTheFrontendUntilQuit) {
  state().quit_after_updates = 3;
  EXPECT_EQ(RunApp({}), 0);
  EXPECT_THAT(state().calls,
              ElementsAre("PowerOn", "Update", "Update", "Update"));
  EXPECT_FALSE(state().alive);
}

TEST_F(OzzyAppTest, FrontendShowsTheMachineView) {
  state().quit_after_updates = 2;
  EXPECT_EQ(RunApp({}), 0);
  ASSERT_EQ(state().frames.size(), 2);
  for (const FakeFrame& frame : state().frames) {
    ASSERT_EQ(frame.shown.size(), 1);
    EXPECT_EQ(frame.shown[0].name, MachineView::kName);
  }
  EXPECT_GT(state().frames[0].stamp, 0);
  EXPECT_THAT(GetViewText(MachineView::kName),
              Not(HasSubstr("The Ozzy is off.")));
}

TEST_F(OzzyAppTest, TeletypesBellRingsAfterTheFrontendUpdates) {
  WriteConfig(kTeletypeConfig);
  LoadAtFirstPowerOn(kRingBell);
  state().quit_after_updates = 2;
  EXPECT_EQ(RunApp({kConfigPath}), 0);
  EXPECT_THAT(state().calls,
              ElementsAre("PowerOn", "Update", "RingBell", "Update"));
}

TEST_F(OzzyAppTest, TypedKeysReachTheKeyboard) {
  LoadAtFirstPowerOn(kShutDownWithTypedKey);
  AddFrame({'a'});
  AddFrame({kLogViewKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(state().calls, ElementsAre("PowerOn", "Update", "Update"));
  EXPECT_THAT(GetLogLines(), Contains("The Ozzy shut down, exit code 97."));
}

TEST_F(OzzyAppTest, KeyChangesReachTheKeyboard) {
  LoadAtFirstPowerOn(kShutDownWithKeysHeld);
  AddFrame({}, {{.key = 3, .held = true}});
  AddFrame({kLogViewKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(state().calls, ElementsAre("PowerOn", "Update", "Update"));
  EXPECT_THAT(GetLogLines(), Contains("The Ozzy shut down, exit code 8."));
}

TEST_F(OzzyAppTest, KeysWithoutAKeyboardAreDropped) {
  WriteConfig(R"---(devices: [{ type: "timer" }])---");
  AddFrame({'a'});
  EXPECT_EQ(RunAppForFrames({kConfigPath}, 1), 0);
  EXPECT_THAT(state().keys, IsEmpty());
}

TEST_F(OzzyAppTest, RunTimeIsCapped) {
  // Each wait for a frame takes a second longer than asked, so the first and
  // third frames are over a second after the last, and run for the most a
  // frame runs, which is 100 cycles at 1 kHz. The second frame starts at once,
  // as the first ended late, so it runs for almost no time.
  clock_.SetSleepOffset(absl::Seconds(1));
  WriteConfig("clock_hz: 1000");
  state().quit_after_updates = 3;
  EXPECT_EQ(RunApp({"--stats", kConfigPath}), 0);
  EXPECT_THAT(help_, AllOf(HasSubstr("3 frames in 2.03 s: "),
                           HasSubstr("\n200 cycles: ")));
}

//------------------------------------------------------------------------------
// Power
//------------------------------------------------------------------------------

TEST_F(OzzyAppTest, RestartPowersOnANewOzzy) {
  // The machine view is detached from the first Ozzy, as it can only attach
  // the second once it is, and shows the second, which is blank until its
  // screen refreshes.
  LoadAtFirstPowerOn(kRestart);
  EXPECT_EQ(RunApp({}), 0);
  EXPECT_THAT(state().calls, ElementsAre("PowerOn", "PowerOn", "Update"));
  EXPECT_THAT(GetViewText(MachineView::kName), Not(HasSubstr("The Ozzy")));
}

TEST_F(OzzyAppTest, RestartIsLogged) {
  LoadAtFirstPowerOn(kRestart);
  AddFrame({kPanelKey, kLogViewKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(GetLogLines(), ElementsAre("The Ozzy restarted."));
}

TEST_F(OzzyAppTest, ShutDownLogsTheExitCodeAndOpensThePanel) {
  LoadAtFirstPowerOn(kShutDownWithMinus3);
  AddFrame();
  AddFrame();
  AddFrame({kLogViewKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(state().calls,
              ElementsAre("PowerOn", "Update", "Update", "Update"));
  EXPECT_THAT(GetShownNames(0), ElementsAre("machine", "status", "prompt"));
  EXPECT_THAT(GetViewText("machine", 0), HasSubstr("The Ozzy is off."));
  EXPECT_THAT(GetViewText("prompt", 0), HasSubstr("> "));

  // The log isn't shown until it is asked for.
  EXPECT_THAT(GetShownNames(),
              ElementsAre("machine", "status", "log", "prompt"));
  EXPECT_THAT(GetViewText("log"), kShutDownWithMinus3Text);
}

TEST_F(OzzyAppTest, FailedPowerOnAsTheAppStartsShowsTheError) {
  WriteConfig(
      R"---(drives: [{ preset: "floppy-360k", image: "missing.ozd" }])---");
  AddFrame();
  EXPECT_EQ(RunAppForFrames({kConfigPath}), 0);
  EXPECT_EQ(error_, "");
  EXPECT_THAT(state().calls, ElementsAre("Update"));
  EXPECT_THAT(GetShownNames(),
              ElementsAre("machine", "status", "prompt", "error"));
  EXPECT_THAT(GetViewText("machine"), HasSubstr("The Ozzy is off."));
  EXPECT_THAT(GetViewText("error"),
              AllOf(HasSubstr("Failed to power on the Ozzy: "),
                    HasSubstr("missing.ozd")));
}

TEST_F(OzzyAppTest, FailedPowerOnAtRestartShowsTheError) {
  MakeTestImage(&file_system_, kImagePath);
  WriteConfig(R"---(drives: [{ preset: "floppy-360k", image: "a.ozd" }])---");

  // The image can't be read by the time the Ozzy restarts.
  on_power_on_ = [this](Ozzy& ozzy) {
    EXPECT_TRUE(LoadOnCore0(ozzy, kRestart));
    protocol_->SetLimits({.reads = 0});
  };
  AddFrame();
  AddFrame({kKeyEnter, kLogViewKey});
  EXPECT_EQ(RunAppForFrames({kConfigPath}), 0);
  EXPECT_EQ(error_, "");
  EXPECT_THAT(state().calls, ElementsAre("PowerOn", "Update", "Update"));
  EXPECT_THAT(GetShownNames(0),
              ElementsAre("machine", "status", "prompt", "error"));
  EXPECT_THAT(
      GetViewText("error", 0),
      AllOf(HasSubstr("Failed to power on the Ozzy: "), HasSubstr("a.ozd")));

  // Enter dismissed the error, and the log has it.
  EXPECT_THAT(GetShownNames(),
              ElementsAre("machine", "status", "log", "prompt"));
  EXPECT_THAT(GetLogLines(),
              Contains(HasSubstr("Failed to power on the Ozzy: ")));
}

//------------------------------------------------------------------------------
// The panel's keys
//------------------------------------------------------------------------------

TEST_F(OzzyAppTest, PanelKeyOpensAndClosesThePanel) {
  AddFrame({kPanelKey});
  AddFrame();
  AddFrame({kPanelKey | kKeyShift});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(GetShownNames(0), ElementsAre("machine", "status", "prompt"));
  EXPECT_THAT(GetShownNames(1), ElementsAre("machine", "status", "prompt"));
  EXPECT_THAT(GetShownNames(2), ElementsAre("machine"));
}

TEST_F(OzzyAppTest, PanelKeyOpensAndClosesThePanelWhileOff) {
  AddFrame({kPanelKey});
  AddLine("off");
  AddFrame({kPanelKey});
  AddFrame({kPanelKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(GetShownNames(2), ElementsAre("machine"));
  EXPECT_THAT(GetViewText("machine", 2), HasSubstr("The Ozzy is off."));
  EXPECT_THAT(GetShownNames(3), ElementsAre("machine", "status", "prompt"));
}

TEST_F(OzzyAppTest, KeysGoToThePromptWhileThePanelIsOpen) {
  // The Ozzy runs while the panel is open, so it shuts down in the frame the
  // panel opened in.
  LoadAtFirstPowerOn(kShutDownWithMinus3);
  AddFrame({kPanelKey, 'o', 'f'});
  AddFrame({kLogViewKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_EQ(GetViewText("prompt", 0), "> of");
  EXPECT_THAT(GetLogLines(), ElementsAre(kShutDownWithMinus3Text));
}

TEST_F(OzzyAppTest, KeysBeforeAndAfterThePanelKeyGoToEachSide) {
  LoadAtFirstPowerOn(kShutDownWithTypedKey);
  AddFrame({kPanelKey, 'a'});
  AddFrame({'b', kPanelKey, 'c'});
  AddFrame({kLogViewKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_EQ(GetViewText("prompt", 0), "> a");

  // The program got 'c', and shut down, which opened the panel again.
  EXPECT_THAT(GetShownNames(1), ElementsAre("machine", "status", "prompt"));
  EXPECT_EQ(GetViewText("prompt", 1), "> ab");
  EXPECT_THAT(GetLogLines(), ElementsAre("The Ozzy shut down, exit code 99."));
}

TEST_F(OzzyAppTest, KeyChangesDroppedWhenTheKeysMove) {
  // The panel key and F6 each move focus to another view, so the key
  // changes of their frames are dropped.
  LoadAtFirstPowerOn(kShutDownWithKeysHeld);
  AddFrame({kPanelKey}, {{.key = 3, .held = true}});
  AddFrame({kPanelKey}, {{.key = 3, .held = true}});
  AddFrame({kPanelKey});
  AddFrame({kKeyF6}, {{.key = 3, .held = true}});
  AddFrame({}, {{.key = 3, .held = true}});
  AddFrame({kLogViewKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(GetShownNames(1), ElementsAre("machine"));
  EXPECT_THAT(GetShownNames(3), ElementsAre("machine", "status", "prompt"));
  EXPECT_THAT(GetLogLines(), ElementsAre("The Ozzy shut down, exit code 8."));
}

TEST_F(OzzyAppTest, QuitKeyQuits) {
  // Whatever has the keys, even the error.
  for (const bool error : {false, true}) {
    SCOPED_TRACE(error);
    state() = FakeFrontendState();
    if (error) {
      AddFrame({kPanelKey});
      AddLine("bogus");
    }
    AddFrame({'a', CtrlKey('Q') | kKeyAlt, kPanelKey});
    EXPECT_EQ(RunAppForFrames({}, 3), 0);
    EXPECT_EQ(state().frames.size(), error ? 2 : 0);
    EXPECT_FALSE(state().alive);
  }
}

TEST_F(OzzyAppTest, FocusMovesToTheMachine) {
  LoadAtFirstPowerOn(kShutDownWithTypedKey);
  AddFrame({kPanelKey});
  AddFrame({kKeyF6, 'a'});
  AddFrame({kLogViewKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_EQ(GetViewText("prompt", 1), absl::StrCat("> ", PromptView::kHint));
  EXPECT_THAT(GetLogLines(), ElementsAre("The Ozzy shut down, exit code 97."));
}

TEST_F(OzzyAppTest, ShutDownGivesThePromptTheKeys) {
  // The panel is open, but the machine view has the keys, until the Ozzy
  // shuts down.
  LoadAtFirstPowerOn(kShutDownWithTypedKey);
  AddFrame({kPanelKey});
  AddFrame({kKeyF6, 'a'});
  AddFrame({'x'});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_EQ(GetViewText("prompt"), "> x");
}

TEST_F(OzzyAppTest, StatusClockRateIsExact) {
  for (const auto& [clock_hz, text] :
       std::vector<std::pair<std::string_view, std::string_view>>{
           {"500", "500 Hz"},
           {"6000", "6 kHz"},
           {"6500", "6.5 kHz"},
           {"3579545", "3.579545 MHz"},
           {"1000001", "1.000001 MHz"},
           {"2000000", "2 MHz"}}) {
    SCOPED_TRACE(clock_hz);

    // A file system runs one app, as each registers its config protocol.
    gb::FileSystem file_system;
    file_system.Register(std::make_unique<FaultyFileProtocol>(), "mem");
    file_system.SetDefaultProtocol("mem");
    ASSERT_TRUE(file_system.WriteFile(kConfigPath,
                                      absl::StrCat("clock_hz: ", clock_hz)));
    state() = FakeFrontendState();
    AddFrame({kPanelKey});
    state().quit_after_updates = 1;
    EXPECT_EQ(RunApp({kConfigPath}, &file_system), 0);
    EXPECT_EQ(GetViewText("status"), absl::StrCat("Ozzy: on, ", text));
  }
}

TEST_F(OzzyAppTest, FocusMovesBackToTheMachine) {
  LoadAtFirstPowerOn(kShutDownWithTypedKey);
  AddFrame({kPanelKey});
  AddFrame({kKeyF6 | kKeyShift, 'a'});
  AddFrame({kLogViewKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(GetLogLines(), ElementsAre("The Ozzy shut down, exit code 97."));
}

TEST_F(OzzyAppTest, FocusMovesToTheLogWhichScrolls) {
  // The log is shown 3 rows at a time.
  state().text_size = {.columns = 80, .rows = 3};
  AddFrame({kPanelKey, kHelpKey});
  AddFrame({kKeyF6 | kKeyShift, kKeyPageUp});
  AddFrame({kKeyF6, 'x'});
  EXPECT_EQ(RunAppForFrames({}), 0);
  const std::string newest = GetViewText("log", 0);
  ASSERT_NE(newest, kNotShown);

  // The bottom row is the newest line, the end of help's list, which
  // scrolling a page up moves out of the view.
  const std::string newest_row = newest.substr(newest.rfind('\n') + 1);
  ASSERT_THAT(newest_row, Not(IsEmpty()));
  const std::string scrolled = GetViewText("log", 1);
  EXPECT_NE(scrolled, newest);
  EXPECT_THAT(scrolled, Not(HasSubstr(newest_row)));

  // F6 from the log went to the prompt, past the machine.
  EXPECT_EQ(GetViewText("log", 2), scrolled);
  EXPECT_EQ(GetViewText("prompt", 2), "> x");
}

TEST_F(OzzyAppTest, HeldKeysReleasedWhenTheMachineLosesTheKeys) {
  LoadAtFirstPowerOn(kShutDownWhenKeyReleased);
  AddFrame({}, {{.key = 3, .held = true}});
  AddFrame({kPanelKey});
  AddFrame({kLogViewKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(GetLogLines(), ElementsAre("The Ozzy shut down, exit code 0."));
}

TEST_F(OzzyAppTest, ErrorTakesEveryKeyUntilDismissed) {
  AddFrame({kPanelKey});
  AddLine("bogus");
  AddFrame({'a', kLogViewKey, kKeyF6});
  AddFrame({kKeyEnter, 'b'});
  AddLine("frob");
  AddFrame({kKeyEscape, 'c'});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(
      GetViewText("error", 1),
      HasSubstr("Unknown command \"bogus\". Type help to list the commands."));
  EXPECT_THAT(GetShownNames(2),
              ElementsAre("machine", "status", "prompt", "error"));
  EXPECT_EQ(GetViewText("prompt", 2), absl::StrCat("> ", PromptView::kHint));

  // Enter and Escape dismiss it.
  EXPECT_THAT(GetShownNames(3), ElementsAre("machine", "status", "prompt"));
  EXPECT_EQ(GetViewText("prompt", 3), "> b");
  EXPECT_THAT(GetViewText("error", 4), HasSubstr("\"bfrob\""));
  EXPECT_THAT(GetShownNames(5), ElementsAre("machine", "status", "prompt"));
  EXPECT_EQ(GetViewText("prompt", 5), "> c");
}

TEST_F(OzzyAppTest, ErrorStaysWhenThePanelCloses) {
  AddFrame({kPanelKey});
  AddLine("bogus");
  AddFrame({kPanelKey});
  AddFrame({kKeyEscape});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(GetShownNames(2), ElementsAre("machine", "error"));
  EXPECT_THAT(GetShownNames(3), ElementsAre("machine"));
}

//------------------------------------------------------------------------------
// The panel's commands
//------------------------------------------------------------------------------

TEST_F(OzzyAppTest, OnAndOff) {
  AddFrame({kPanelKey, kLogViewKey});
  AddLine("on");
  AddFrame({kKeyEscape});
  AddLine("off");
  AddLine("OFF");
  AddFrame({kKeyEscape});
  AddLine("on");
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(state().calls, Contains("PowerOn").Times(2));

  // On and off are commands only while the Ozzy is off and on.
  EXPECT_THAT(GetViewText("error", 1), HasSubstr("Unknown command \"on\""));
  EXPECT_THAT(GetViewText("machine", 3), HasSubstr("The Ozzy is off."));
  EXPECT_THAT(GetViewText("error", 4), HasSubstr("Unknown command \"OFF\""));

  // On leaves the panel open.
  EXPECT_THAT(GetShownNames(6),
              ElementsAre("machine", "status", "log", "prompt"));
  EXPECT_THAT(GetViewText("machine", 6), Not(HasSubstr("The Ozzy is off.")));
  EXPECT_THAT(GetLogLines(),
              ElementsAre("> on", HasSubstr("Unknown command \"on\""), "> off",
                          "The Ozzy is off.", "> OFF",
                          HasSubstr("Unknown command \"OFF\""), "> on",
                          "The Ozzy is on."));
}

TEST_F(OzzyAppTest, Restart) {
  AddFrame({kPanelKey, kLogViewKey});
  AddLine("restart");
  AddLine("off");
  AddLine("restart");
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(state().calls, Contains("PowerOn").Times(2));

  // Restart leaves the panel open, and is a command only while the Ozzy is
  // on.
  EXPECT_THAT(GetShownNames(1),
              ElementsAre("machine", "status", "log", "prompt"));
  EXPECT_THAT(GetLogLines(),
              ElementsAre("> restart", "The Ozzy restarted.", "> off",
                          "The Ozzy is off.", "> restart",
                          HasSubstr("Unknown command \"restart\"")));
}

TEST_F(OzzyAppTest, InsertEjectAndDrives) {
  MakeTestImage(&file_system_, kImagePath);
  MakeTestImage(&file_system_, "mem:/b.ozd");
  WriteConfig(kTwoDrivesConfig);
  AddFrame({kPanelKey, kLogViewKey});
  AddLine("drives");
  AddLine("insert b: \"mem:/b.ozd\"");
  AddLine("eject A");
  AddLine("drives");
  EXPECT_EQ(RunAppForFrames({kConfigPath}), 0);
  EXPECT_THAT(GetLogLines(),
              ElementsAre("> drives", "A: mem:/a.ozd", "B: empty",
                          "> insert b: \"mem:/b.ozd\"", "B: has mem:/b.ozd.",
                          "> eject A", "Ejected mem:/a.ozd from A:.",
                          "> drives", "A: empty", "B: mem:/b.ozd"));
}

TEST_F(OzzyAppTest, DiskInsertedWhileOnStaysThroughARestart) {
  // The program writes a file to drive A:, which is only there once the disk
  // is inserted, and still there once the Ozzy restarts.
  MakeTestImage(&file_system_, "mem:/b.ozd");
  WriteConfig(R"---(drives: [{ preset: "floppy-360k" }])---");
  AddFrame({kPanelKey, kLogViewKey});
  AddLine("insert a \"mem:/b.ozd\"");
  AddLine("restart");
  AddLine("drives");
  EXPECT_EQ(RunAppForFrames({kConfigPath}), 0);
  EXPECT_THAT(state().calls, Contains("PowerOn").Times(2));
  EXPECT_THAT(GetLogLines(),
              ElementsAre("> insert a \"mem:/b.ozd\"", "A: has mem:/b.ozd.",
                          "> restart", "The Ozzy restarted.", "> drives",
                          "A: mem:/b.ozd"));
}

TEST_F(OzzyAppTest, DriveErrors) {
  MakeTestImage(&file_system_, kImagePath);
  WriteConfig(kTwoDrivesConfig);
  const std::vector<std::pair<std::string_view, std::string_view>> lines = {
      {"insert a \"mem:/a.ozd\"", "A: has mem:/a.ozd; eject it first."},
      {"insert b \"mem:/a.ozd\"", "mem:/a.ozd is in A:."},
      {"insert b \"mem:/missing.ozd\"", "missing.ozd"},
      {"insert c \"mem:/a.ozd\"", "The Ozzy has no drive C:."},
      {"eject b", "B: is empty."},
      {"eject z", "The Ozzy has no drive Z:."},
      {"eject a1", "\"a1\" isn't a drive."},

      // A drive's colon is written against it.
      {"insert b : \"mem:/a.ozd\"", "(column 10)"},
      {"eject a :", "Unexpected text after the command"},
  };
  AddFrame({kPanelKey});
  for (const auto& [line, error] : lines) {
    AddLine(line);
    AddFrame({kKeyEscape});
  }
  EXPECT_EQ(RunAppForFrames({kConfigPath}), 0);
  for (int index = 0; index < static_cast<int>(lines.size()); ++index) {
    SCOPED_TRACE(lines[index].first);
    EXPECT_THAT(GetViewText("error", 1 + 2 * index),
                HasSubstr(lines[index].second));
  }
}

TEST_F(OzzyAppTest, DrivesWithNone) {
  AddFrame({kPanelKey, kLogViewKey});
  AddLine("drives");
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(GetLogLines(),
              ElementsAre("> drives", "The Ozzy has no drives."));
}

TEST_F(OzzyAppTest, Stats) {
  // The keys of a frame are taken before it runs the Ozzy.
  AddFrame({kPanelKey, kLogViewKey, 's', 't', 'a', 't', 's', kKeyEnter});
  AddLine("stats");
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(
      GetLogLines(),
      ElementsAre("> stats", "The Ozzy hasn't run yet.",
                  "The clock rate is 1 MHz.", "> stats",
                  ContainsRegex("^1 frames in "),
                  ContainsRegex("^Each frame took "),
                  ContainsRegex("^[0-9]+ cycles: [0-9]+ cycles a second"),
                  "The clock rate is 1 MHz."));
}

TEST_F(OzzyAppTest, ViewShowsAndHidesTheStatus) {
  AddFrame({kPanelKey});
  AddLine("view status");
  AddLine("View Status");
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(GetShownNames(0), ElementsAre("machine", "status", "prompt"));
  EXPECT_THAT(GetShownNames(1), ElementsAre("machine", "prompt"));
  EXPECT_THAT(GetShownNames(2), ElementsAre("machine", "status", "prompt"));
}

TEST_F(OzzyAppTest, ViewShowsAndHidesTheLog) {
  AddFrame({kPanelKey});
  AddLine("view log");
  AddLine("view log");
  AddFrame({kLogViewKey});
  AddFrame({kLogViewKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(GetShownNames(1),
              ElementsAre("machine", "status", "log", "prompt"));
  EXPECT_THAT(GetShownNames(2), ElementsAre("machine", "status", "prompt"));
  EXPECT_THAT(GetShownNames(3),
              ElementsAre("machine", "status", "log", "prompt"));
  EXPECT_THAT(GetShownNames(4), ElementsAre("machine", "status", "prompt"));
  EXPECT_THAT(GetLogLines(), IsEmpty());
}

TEST_F(OzzyAppTest, ViewThatIsNone) {
  AddFrame({kPanelKey, kLogViewKey});
  AddLine("view machine");
  AddFrame({kKeyEscape});
  AddLine("view");
  EXPECT_EQ(RunAppForFrames({}), 0);
  // The log wraps its lines, so they are read joined.
  EXPECT_EQ(absl::StrJoin(GetLogLines(), ""),
            "> view machine"
            "\"machine\" isn't a view. The views are status, log, modules, "
            "code, registers, and memory."
            "> view"
            "The views are status, log (Ctrl+L, Ctrl+Alt+L), modules (Ctrl+U, "
            "Ctrl+Alt+U), code (Ctrl+D, Ctrl+Alt+D), registers (Ctrl+R, "
            "Ctrl+Alt+R), and memory (Ctrl+E, Ctrl+Alt+E).");
}

TEST_F(OzzyAppTest, AreaShowsAndHidesAnArea) {
  // The bottom holds the log, which shows once help shows it.
  AddFrame({kPanelKey, kHelpKey});
  AddLine("area bottom");
  AddLine("Area BOTTOM");
  AddLine("area left");
  AddLine("area right");
  AddLine("area top");
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(
      GetFrame(0).shown_areas,
      ElementsAre(ViewArea::kLeft, ViewArea::kRight, ViewArea::kBottom));
  EXPECT_THAT(GetShownNames(0),
              ElementsAre("machine", "status", "log", "prompt"));
  EXPECT_THAT(GetFrame(1).shown_areas,
              ElementsAre(ViewArea::kLeft, ViewArea::kRight));
  EXPECT_THAT(GetShownNames(1), ElementsAre("machine", "status", "prompt"));
  EXPECT_THAT(GetShownNames(2),
              ElementsAre("machine", "status", "log", "prompt"));
  EXPECT_THAT(GetFrame(3).shown_areas,
              ElementsAre(ViewArea::kRight, ViewArea::kBottom));
  EXPECT_THAT(GetFrame(4).shown_areas, ElementsAre(ViewArea::kBottom));
  EXPECT_THAT(GetLogLines(), Contains("\"top\" isn't an area. The areas are "
                                      "left, right, and bottom."));
}

TEST_F(OzzyAppTest, AreaKeysWhileThePanelIsOpen) {
  // Each area keeps its state while the panel is closed.
  AddFrame({kPanelKey, kHelpKey, kBottomAreaKey});
  AddFrame({kLeftAreaKey, kRightAreaKey});
  AddFrame({kPanelKey});
  AddFrame({kPanelKey});
  AddFrame({kLeftAreaKey, kBottomAreaKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(GetFrame(0).shown_areas,
              ElementsAre(ViewArea::kLeft, ViewArea::kRight));
  EXPECT_THAT(GetShownNames(0), ElementsAre("machine", "status", "prompt"));
  EXPECT_THAT(GetFrame(1).shown_areas, IsEmpty());
  EXPECT_THAT(GetShownNames(2), ElementsAre("machine"));
  EXPECT_THAT(GetFrame(3).shown_areas, IsEmpty());
  EXPECT_THAT(GetShownNames(3), ElementsAre("machine", "status", "prompt"));
  EXPECT_THAT(GetFrame(4).shown_areas,
              ElementsAre(ViewArea::kLeft, ViewArea::kBottom));
  EXPECT_THAT(GetShownNames(4),
              ElementsAre("machine", "status", "log", "prompt"));
}

TEST_F(OzzyAppTest, AreaKeysReachTheMachineWhileThePanelIsClosed) {
  LoadAtFirstPowerOn(kShutDownWithTypedKey);
  AddFrame({kLeftAreaKey});
  AddFrame({kLogViewKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(
      GetFrame(0).shown_areas,
      ElementsAre(ViewArea::kLeft, ViewArea::kRight, ViewArea::kBottom));
  EXPECT_THAT(GetLogLines(),
              Contains(absl::StrCat("The Ozzy shut down, exit code ",
                                    kLeftAreaKey, ".")));
}

TEST_F(OzzyAppTest, LayoutPicksOrSwitches) {
  AddFrame({kPanelKey, kLogViewKey});
  AddLine("layout between");
  AddLine("layout BETWEEN");
  AddLine("layout full");
  AddFrame({kLayoutKey});
  AddFrame({kLayoutKey});
  AddLine("layout");
  AddLine("layout sideways");
  EXPECT_EQ(RunAppForFrames({}), 0);
  std::vector<ViewBottomLayout> layouts;
  for (int frame = 0; frame < 8; ++frame) {
    layouts.push_back(GetFrame(frame).bottom_layout);
  }
  EXPECT_THAT(
      layouts,
      ElementsAre(ViewBottomLayout::kFull, ViewBottomLayout::kBetween,
                  ViewBottomLayout::kBetween, ViewBottomLayout::kFull,
                  ViewBottomLayout::kBetween, ViewBottomLayout::kFull,
                  ViewBottomLayout::kBetween, ViewBottomLayout::kBetween));
  EXPECT_THAT(GetLogLines(), Contains("\"sideways\" isn't a layout. The "
                                      "layouts are full and between."));
}

TEST_F(OzzyAppTest, LayoutKeyReachesTheMachineWhileThePanelIsClosed) {
  LoadAtFirstPowerOn(kShutDownWithTypedKey);
  AddFrame({kLayoutKey});
  AddFrame({kLogViewKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_EQ(GetFrame(0).bottom_layout, ViewBottomLayout::kFull);
  EXPECT_THAT(GetLogLines(),
              Contains(absl::StrCat("The Ozzy shut down, exit code ",
                                    kLayoutKey, ".")));
}

TEST_F(OzzyAppTest, AreaWithFocus) {
  // The prompt is in the footer, the machine the main area, and the log the
  // bottom.
  AddFrame({kPanelKey, kHelpKey});
  AddFrame({kKeyF6});
  AddFrame({kKeyF6});
  AddFrame({kPanelKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_EQ(GetFrame(0).focus_area, ViewArea::kFooter);
  EXPECT_EQ(GetFrame(1).focus_area, ViewArea::kMain);
  EXPECT_EQ(GetFrame(2).focus_area, ViewArea::kBottom);
  EXPECT_EQ(GetFrame(3).focus_area, ViewArea::kMain);
}

TEST_F(OzzyAppTest, FocusMachine) {
  // Ctrl+O and focus machine each focus the machine while it takes keys, and
  // fail while it is off.
  AddFrame({kPanelKey, kHelpKey});
  AddFrame({kMachineFocusKey});
  AddFrame({kLogFocusKey});
  AddLine("focus machine", {kPromptFocusKey});
  AddLine("off", {kPromptFocusKey});
  AddFrame({kMachineFocusKey});
  AddFrame({kKeyEscape});
  AddLine("focus machine");
  AddFrame({kKeyEscape});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_EQ(GetFrame(0).focus, "prompt");
  EXPECT_EQ(GetFrame(1).focus, "machine");
  EXPECT_EQ(GetFrame(2).focus, "log");
  EXPECT_EQ(GetFrame(3).focus, "machine");
  EXPECT_EQ(GetFrame(-1).focus, "prompt");
  EXPECT_EQ(absl::c_count(GetLogLines(), "The machine view takes no keys now."),
            2);
}

TEST_F(OzzyAppTest, MachineFocusKeyReachesTheMachineWhileThePanelIsClosed) {
  LoadAtFirstPowerOn(kShutDownWithTypedKey);
  AddFrame({kMachineFocusKey});
  AddFrame({kLogViewKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(GetLogLines(),
              Contains(absl::StrCat("The Ozzy shut down, exit code ",
                                    kMachineFocusKey, ".")));
}

TEST_F(OzzyAppTest, CtrlPageUpAndPageDownGoToTheFocusedView) {
  // They select no tab: the log, focused, is given them, and takes neither,
  // and the machine, focused, takes Ctrl+PageDown, which it shuts down with.
  LoadAtFirstPowerOn(kShutDownWithTypedKey);
  AddFrame({kPanelKey, kHelpKey, kKeyF6, kKeyF6, kCtrlPageDown, kCtrlPageUp});
  AddFrame({kKeyF6 | kKeyShift, kCtrlPageDown});
  AddFrame();
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_EQ(GetFrame(0).focus_area, ViewArea::kBottom);
  EXPECT_THAT(GetShownNames(0),
              ElementsAre("machine", "status", "log", "prompt"));
  EXPECT_THAT(GetLogLines(),
              Contains(absl::StrCat("The Ozzy shut down, exit code ",
                                    kCtrlPageDown, ".")));
}

TEST_F(OzzyAppTest, ShowingTheLogShowsItsArea) {
  // Help, and Ctrl+Alt+L, show the log with its area, which was hidden.
  AddFrame({kPanelKey, kBottomAreaKey, kHelpKey});
  AddFrame({kBottomAreaKey});
  AddFrame({kLogViewKey});
  AddFrame({kLogViewKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(GetShownNames(0),
              ElementsAre("machine", "status", "log", "prompt"));
  EXPECT_THAT(GetShownNames(1), ElementsAre("machine", "status", "prompt"));
  EXPECT_THAT(GetShownNames(2),
              ElementsAre("machine", "status", "log", "prompt"));
  EXPECT_THAT(
      GetFrame(2).shown_areas,
      ElementsAre(ViewArea::kLeft, ViewArea::kRight, ViewArea::kBottom));
  EXPECT_THAT(GetShownNames(3), ElementsAre("machine", "status", "prompt"));
}

TEST_F(OzzyAppTest, HelpShowsTheLog) {
  for (const std::vector<uint16_t>& keys :
       {std::vector<uint16_t>{'h', 'e', 'l', 'p', kKeyEnter},
        std::vector<uint16_t>{kHelpKey}, std::vector<uint16_t>{kKeyF1}}) {
    SCOPED_TRACE(GetKeyName(keys[0]));
    state() = FakeFrontendState();
    state().text_size = {.columns = 200, .rows = 25};
    AddFrame({kPanelKey});
    AddFrame(keys);
    EXPECT_EQ(RunAppForFrames({}), 0);
    EXPECT_THAT(GetShownNames(),
                ElementsAre("machine", "status", "log", "prompt"));
    const std::string log = GetViewText("log");
    EXPECT_THAT(log,
                AllOf(HasSubstr("off "), HasSubstr("insert <drive>"),
                      HasSubstr("help [<command>]"), HasSubstr("(Ctrl+H, F1)"),
                      HasSubstr("(Ctrl+Alt+Left: area left, Ctrl+Alt+Right: "
                                "area right, Ctrl+Alt+Down: area bottom)"),
                      HasSubstr("(Ctrl+Alt+Up)"), HasSubstr("quit ")));
  }
}

TEST_F(OzzyAppTest, HelpForACommand) {
  AddFrame({kPanelKey});
  AddLine("help insert");
  AddLine("help bogus");
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(
      GetLogLines(),
      AllOf(Contains("> help insert"), Contains("insert <drive> \"<image>\""),
            Contains("Puts a disk image in an empty drive."),
            Contains(HasSubstr("The image is a path")),
            Contains("> help bogus"),
            Contains("Unknown command \"bogus\". Type help to list "
                     "the commands.")));
  EXPECT_THAT(GetShownNames(),
              ElementsAre("machine", "status", "log", "prompt", "error"));
}

TEST_F(OzzyAppTest, QuitPowersOffAndQuits) {
  AddFrame({kPanelKey});
  AddFrame({'q', 'u', 'i', 't', kKeyEnter, 'x'});
  EXPECT_EQ(RunAppForFrames({}, 3), 0);
  EXPECT_THAT(state().calls, ElementsAre("PowerOn", "Update"));
  EXPECT_FALSE(state().alive);
}

TEST_F(OzzyAppTest, LineThatDoesntParse) {
  AddFrame({kPanelKey});
  AddLine("eject \"a\"");
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(GetViewText("error"), HasSubstr("(column 7)"));
}

//------------------------------------------------------------------------------
// The status
//------------------------------------------------------------------------------

TEST_F(OzzyAppTest, StatusHasTheSpeedOnceASecondHasRun) {
  MakeTestImage(&file_system_, kImagePath);
  WriteConfig(kTwoDrivesConfig);
  AddFrame({kPanelKey});
  EXPECT_EQ(RunAppForFrames({kConfigPath}, 64), 0);
  EXPECT_EQ(GetViewText("status", 0), "Ozzy: on, 1 MHz   A: a.ozd   B: empty");
  EXPECT_THAT(GetViewText("status"),
              ContainsRegex("^Ozzy: on, 1 MHz, (99|100)%   A: a.ozd   "
                            "B: empty$"));
}

TEST_F(OzzyAppTest, StatusWhileOff) {
  AddFrame({kPanelKey});
  AddLine("off");
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_EQ(GetViewText("status"), "Ozzy: off, 1 MHz");
}

TEST_F(OzzyAppTest, StatusFollowsThePowerAndTheDisks) {
  MakeTestImage(&file_system_, kImagePath);
  MakeTestImage(&file_system_, "mem:/b.ozd");
  WriteConfig(kTwoDrivesConfig);
  AddFrame({kPanelKey});
  AddLine("insert b \"mem:/b.ozd\"");
  AddLine("eject a");
  AddLine("off");
  AddLine("view status");
  AddLine("on");
  AddLine("view status");
  EXPECT_EQ(RunAppForFrames({kConfigPath}), 0);
  EXPECT_EQ(GetViewText("status", 0), "Ozzy: on, 1 MHz   A: a.ozd   B: empty");
  EXPECT_EQ(GetViewText("status", 1), "Ozzy: on, 1 MHz   A: a.ozd   B: b.ozd");
  EXPECT_EQ(GetViewText("status", 2), "Ozzy: on, 1 MHz   A: empty   B: b.ozd");
  EXPECT_EQ(GetViewText("status", 3), "Ozzy: off, 1 MHz   A: empty   B: b.ozd");

  // A change while the status is hidden shows once it is shown again.
  EXPECT_THAT(GetShownNames(4), Not(Contains("status")));
  EXPECT_EQ(GetViewText("status", 6), "Ozzy: on, 1 MHz   A: empty   B: b.ozd");
}

//------------------------------------------------------------------------------
// Break mode
//------------------------------------------------------------------------------

TEST_F(OzzyAppTest, StopOpensThePanelWithoutShowingTheLog) {
  LoadAtFirstPowerOn(kStateTestBreakThenCall);
  AddFrame();
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_EQ(GetViewText("status"),
            "Ozzy: on, 1 MHz, stopped: core 0 at a break");
  EXPECT_THAT(GetShownNames(),
              ElementsAre("machine", "status", "prompt", "modules", "code",
                          "registers", "memory"));
  EXPECT_EQ(GetFrame(-1).focus_area, ViewArea::kRight);
}

TEST_F(OzzyAppTest, StepAndContinueByHotKey) {
  LoadAtFirstPowerOn(kStateTestBreakThenCall);
  AddFrame(
      {kPanelKey, kLogViewKey, kPanelKey});  // Shows the log, panel closed.
  AddFrame({kStepKey});
  AddFrame({kStepKey});
  AddFrame({kStepKey});
  AddFrame({kOverKey});
  AddFrame({kContinueKey});
  AddFrame({kBreakKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(
      GetLogLines(),
      ElementsAre("Stopped: core 0 at a break", "Core 0 is at 0:100B.",
                  "Stopped: core 0 stepped", "Core 0 is at 0:100D.",
                  "Stopped: core 0 stepped", "Core 0 is at 0:100F.",
                  "Stopped: core 0 stepped", "Core 0 is at 0:1010.",
                  "Stopped: core 0 stepped", "Core 0 is at 0:1012.",
                  "Stopped: core 0 at a break", "Core 0 is at 0:1013."));
}

TEST_F(OzzyAppTest, StepKeepsThePanelFocusAndPrompt) {
  LoadAtFirstPowerOn(kStateTestBreakThenCall);
  AddFrame();
  std::vector<uint16_t> typed = GetKeysFromCodeViewToPrompt();
  typed.insert(typed.end(), {'a', 'b', kStepKey});
  AddFrame(std::move(typed));
  EXPECT_EQ(RunAppForFrames({}), 0);

  // The step leaves the panel the stop opened as it is, with its focus (the
  // prompt, where Shift+F6 moved it from the code view, past the modules) and
  // the prompt's line.
  EXPECT_EQ(GetViewText("status"), "Ozzy: on, 1 MHz, stopped: core 0 stepped");
  EXPECT_THAT(GetShownNames(),
              ElementsAre("machine", "status", "prompt", "modules", "code",
                          "registers", "memory"));
  EXPECT_EQ(GetFrame(-1).focus_area, ViewArea::kFooter);
  EXPECT_THAT(GetViewText("prompt"), HasSubstr("> ab"));
}

TEST_F(OzzyAppTest, ContinueWithThePanelOpenGivesTheOzzyTheKeys) {
  LoadAtFirstPowerOn(kBreakThenShutDownWithTypedKey);
  AddFrame({kPanelKey});  // Open before the stop.
  AddFrame({'a', kContinueKey});
  AddFrame({'y'});
  AddFrame({kLogViewKey});
  EXPECT_EQ(RunAppForFrames({}), 0);

  // The panel stays open, and the key typed next goes to the Ozzy, which shuts
  // down with it, not to the prompt.
  EXPECT_THAT(GetShownNames(1), Contains("prompt"));
  EXPECT_EQ(GetFrame(1).focus_area, ViewArea::kFooter);
  EXPECT_THAT(GetViewText("prompt", 2), HasSubstr("> a"));
  EXPECT_THAT(GetViewText("prompt", 2), Not(HasSubstr("> ay")));
  EXPECT_THAT(GetLogLines(), Contains("The Ozzy shut down, exit code 121."));
}

TEST_F(OzzyAppTest, StepThatRunsOnGivesTheOzzyFocusUntilTheNextStop) {
  WriteConfig("cores: 2");
  LoadAtFirstPowerOn(kStateTestBreakThenCall);
  AddFrame();
  AddLineFromCodeView("core 1");
  AddFrame({'a', 'b', kStepKey});  // Core 1 is idle, so the step runs on.
  AddFrame();
  AddFrame({kBreakKey});
  EXPECT_EQ(RunAppForFrames({kConfigPath}), 0);

  // The panel stays open, the machine view has focus while the Ozzy runs, and
  // the next stop gives the code view focus, with the prompt's line as it was.
  EXPECT_THAT(GetShownNames(3), Contains("prompt"));
  EXPECT_EQ(GetFrame(3).focus_area, ViewArea::kMain);
  EXPECT_EQ(GetFrame(-1).focus_area, ViewArea::kRight);
  EXPECT_THAT(GetViewText("prompt"), HasSubstr("> ab"));
  EXPECT_THAT(GetViewText("status"), HasSubstr("stopped: core 0 at a break"));
}

TEST_F(OzzyAppTest, ContinueLeavesThePanelTheStopOpened) {
  LoadAtFirstPowerOn(kStateTestBreakThenCall);
  AddFrame();
  AddFrame({kContinueKey});
  AddFrame();
  EXPECT_EQ(RunAppForFrames({}), 0);

  // The panel stays open, and the Ozzy has focus once it runs on.
  EXPECT_EQ(GetViewText("status", 0),
            "Ozzy: on, 1 MHz, stopped: core 0 at a break");
  EXPECT_THAT(GetShownNames(), Contains("prompt"));
  EXPECT_EQ(GetFrame(-1).focus_area, ViewArea::kMain);
  EXPECT_THAT(GetViewText("status"), Not(HasSubstr("stopped")));
}

TEST_F(OzzyAppTest, KeysDontReachTheOzzyWhileStopped) {
  LoadAtFirstPowerOn(kBreakThenShutDownWithTypedKey);
  AddFrame();
  AddFrame({kPanelKey});  // The Ozzy has focus, but is stopped.
  AddFrame({'x'}, {{.key = 2, .held = true}});
  AddFrame({kContinueKey});
  AddFrame({'y'});
  AddFrame({kLogViewKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(GetShownNames(1), ElementsAre("machine"));
  EXPECT_THAT(GetLogLines(), Contains("The Ozzy shut down, exit code 121."));
}

TEST_F(OzzyAppTest, BreakKeyStopsWithThePanelClosed) {
  AddFrame(
      {kPanelKey, kLogViewKey, kPanelKey});  // Shows the log, panel closed.
  AddFrame({kBreakKey}, {{.key = 2, .held = true}});
  AddFrame();  // The boot ROM waits between polls, which runs no instruction.
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(GetShownNames(0), ElementsAre("machine"));

  // Core 0 stops in the boot ROM's module, at a source line of its map.
  const std::vector<std::string> lines = GetLogLines();
  ASSERT_EQ(lines.size(), 2);
  EXPECT_EQ(lines[0], "Stopped: core 0 at a break");
  EXPECT_THAT(lines[1], ContainsRegex("^Core 0 is at \"<BOOTROM>\"\\[[A-Z_@]+"
                                      "(\\+[0-9A-F]+)?\\] \\(0:[0-9A-F]{4}\\), "
                                      "[^:]+:[0-9]+\\.$"));
}

TEST_F(OzzyAppTest, BreakKeysPressesDontReachTheOzzy) {
  LoadAtFirstPowerOn(kShutDownWithKeysHeld);
  AddFrame({kBreakKey}, {{.key = 2, .held = true}});
  AddFrame({kContinueKey}, {{.key = 2, .held = false}});
  AddFrame();  // The machine view gets focus, which drops the frame's keys.
  AddFrame({}, {{.key = 3, .held = true}});
  AddFrame({kLogViewKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(GetLogLines(), Contains("The Ozzy shut down, exit code 8."));
}

TEST_F(OzzyAppTest, RestartWhileStoppedRunsAndKeepsThePanel) {
  LoadAtFirstPowerOn(kStateTestBreakThenCall);
  AddFrame();
  AddLineFromCodeView("restart");
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(GetShownNames(), Contains("prompt"));

  // The registers drop the stop of the Ozzy that was on.
  EXPECT_THAT(GetViewText("registers", 0),
              AllOf(StartsWith("Core 0: at 0:100B\n"), HasSubstr("R0 0000")));
  EXPECT_THAT(GetViewText("registers"),
              AllOf(StartsWith("Core 0: running\n"), HasSubstr("R0 ????"),
                    Not(HasSubstr("R0 0"))));
  EXPECT_THAT(GetViewText("status"), Not(HasSubstr("stopped")));
  EXPECT_THAT(state().calls, Contains("PowerOn").Times(2));
}

TEST_F(OzzyAppTest, BreakModeCommandsOnlyWhileStopped) {
  LoadAtFirstPowerOn(kRingBell);  // Which loops once it rings.
  AddFrame({kPanelKey});
  AddLine("help");
  AddLine("break");
  AddLine("help");
  EXPECT_EQ(RunAppForFrames({}), 0);

  // Help's lines wrap in the log, which shows its last lines.
  const std::string running_help =
      absl::StrReplaceAll(GetViewText("log", 1), {{"\n", ""}});
  EXPECT_THAT(running_help,
              AllOf(HasSubstr("(Ctrl+Alt+B)"), Not(HasSubstr("(F5)"))));
  EXPECT_THAT(
      absl::StrJoin(GetLogLines(), ""),
      AllOf(HasSubstr("from where it stopped. (F5)"),
            HasSubstr("next instruction. (Ctrl+F11)"),
            HasSubstr("interrupts. (F10)"),
            HasSubstr("function returns. (Shift+F11)"), HasSubstr("core <n>")));
}

//------------------------------------------------------------------------------
// The debugger's views
//------------------------------------------------------------------------------

TEST_F(OzzyAppTest, DebugOpensAndClosesTheDebugger) {
  AddFrame({kPanelKey});
  AddLine("debug");
  AddLine("debug");
  AddLine("break");
  AddFrame();  // The boot ROM waits between polls, which runs no instruction.
  AddFrame();  // So the break comes two frames on.
  AddLine("off");
  EXPECT_EQ(RunAppForFrames({}), 0);

  // Closed at first, and opened by `debug` with no stop yet. A stop opens it
  // again once `debug` closes it, and it stays open as the Ozzy powers off.
  EXPECT_THAT(GetShownNames(0), Not(Contains("registers")));
  EXPECT_THAT(GetViewText("registers", 1),
              StartsWith("Core 0: running\nR0 ????"));
  EXPECT_THAT(GetShownNames(2), Not(Contains("registers")));
  EXPECT_THAT(GetViewText("registers", 5),
              StartsWith("Core 0: at \"<BOOTROM>\"["));
  EXPECT_EQ(GetFrame(5).focus_area, ViewArea::kFooter);
  EXPECT_THAT(GetViewText("registers"), StartsWith("Core 0: off\nR0 ????"));
  for (int frame = 0; frame < 7; ++frame) {
    EXPECT_THAT(GetShownNames(frame), Not(Contains("log"))) << frame;
  }
}

TEST_F(OzzyAppTest, DebuggerStaysOpenThroughStepsAndRuns) {
  LoadAtFirstPowerOn(kStateTestBreakThenCall);
  AddFrame({kPanelKey});  // Open before the stop, so it stays open.
  AddFrame({kStepKey});
  AddFrame({kContinueKey});
  AddFrame({kBreakKey});
  EXPECT_EQ(RunAppForFrames({}), 0);

  // Running on, the registers keep the last stop. The prompt keeps focus
  // through the steps and `continue`, and the break, which stops the Ozzy as
  // the machine view has focus, gives it to the code view.
  EXPECT_THAT(GetViewText("registers", 1), StartsWith("Core 0: at 0:100D\n"));
  EXPECT_EQ(GetViewText("registers", 2), GetViewText("registers", 1));
  EXPECT_THAT(GetViewText("registers", 3), StartsWith("Core 0: at 0:1013\n"));
  for (int frame = 0; frame < 4; ++frame) {
    EXPECT_THAT(GetShownNames(frame), Not(Contains("log"))) << frame;
  }
  for (int frame = 0; frame < 3; ++frame) {
    EXPECT_EQ(GetFrame(frame).focus_area, ViewArea::kFooter) << frame;
  }
  EXPECT_EQ(GetFrame(3).focus_area, ViewArea::kRight);
}

TEST_F(OzzyAppTest, StopOpensTheDebuggerItClosed) {
  LoadAtFirstPowerOn(kStateTestBreakThenCall);
  AddFrame();
  AddLineFromCodeView("debug");
  AddFrame({kStepKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(GetShownNames(1), Not(Contains("registers")));
  EXPECT_THAT(GetViewText("registers"), StartsWith("Core 0: at 0:100D\n"));
}

TEST_F(OzzyAppTest, RegistersFollowTheStepsAndTheCurrentCore) {
  WriteConfig("cores: 2");
  LoadAtFirstPowerOn(kStateTestBreakThenCall);
  AddFrame();
  AddFrame({kStepKey});
  AddLineFromCodeView("core 1");
  EXPECT_EQ(RunAppForFrames({kConfigPath}), 0);
  EXPECT_THAT(GetViewText("registers", 0), StartsWith("Core 0: at 0:100B\n"));
  EXPECT_THAT(GetViewText("registers", 1), StartsWith("Core 0: at 0:100D\n"));
  EXPECT_THAT(
      GetViewText("registers"),
      AllOf(StartsWith("Core 1: idle\nR0 0000"), Not(HasSubstr("Core 0"))));
}

TEST_F(OzzyAppTest, ModulesViewShowsCodeAndFocusesIt) {
  LoadAtFirstPowerOn(kStateTestBreakThenCall);
  AddFrame();
  AddFrame({kKeyF6 | kKeyShift});
  AddFrame({kKeyEnter});
  AddFrame({kKeyF6 | kKeyShift, kKeyDown, kKeyEnter});
  EXPECT_EQ(RunAppForFrames({}), 0);

  // At the stop, the code view has focus, showing the program, which has no
  // map, with the modules on the left.
  EXPECT_EQ(GetFrame(0).focus_area, ViewArea::kRight);
  EXPECT_THAT(GetViewText("code", 0), StartsWith("Disassembly\n"));
  EXPECT_THAT(GetViewText("modules", 0),
              StartsWith(Utf8(std::u32string({ModulesView::kOpenMark})) +
                         " <BOOTROM> 0\n"));
  EXPECT_EQ(GetFrame(1).focus_area, ViewArea::kLeft);

  // Enter on the module shows its start, and on its file the file, each
  // giving the code view focus.
  const std::string title = absl::StrCat("\"<BOOTROM>\" ", kBootRomFile, "\n");
  EXPECT_THAT(GetViewText("code", 2), StartsWith(title));
  EXPECT_EQ(GetFrame(2).focus_area, ViewArea::kRight);
  EXPECT_THAT(GetViewText("code", 3), StartsWith(title));
  EXPECT_EQ(GetFrame(3).focus_area, ViewArea::kRight);
}

TEST_F(OzzyAppTest, FocusPassesOverTheMachineWhileStopped) {
  LoadAtFirstPowerOn(kStateTestBreakThenCall);

  // Shows the log, with the panel closed, so the stop gives the code view
  // focus.
  AddFrame({kPanelKey, kLogViewKey, kPanelKey});
  for (int i = 0; i < 6; ++i) {
    AddFrame({kKeyF6});
  }
  for (int i = 0; i < 6; ++i) {
    AddFrame({kKeyF6 | kKeyShift});
  }
  EXPECT_EQ(RunAppForFrames({}), 0);

  // The modules, in the left, the code view and the registers, in the right,
  // and the log and the memory, in the bottom's two tabs, can always have
  // focus, but the stopped machine takes no keys. From the code view, F6 goes
  // to the registers, the log, the memory, showing its tab, the prompt, the
  // modules, and the code view again, and Shift+F6 back the same way.
  const ViewArea forward[] = {
      ViewArea::kRight,  ViewArea::kRight, ViewArea::kBottom, ViewArea::kBottom,
      ViewArea::kFooter, ViewArea::kLeft,  ViewArea::kRight};
  for (int i = 0; i < 7; ++i) {
    EXPECT_EQ(GetFrame(i).focus_area, forward[i]) << "Frame " << i;
    EXPECT_EQ(GetFrame(12 - i).focus_area, forward[i]) << "Frame " << 12 - i;
  }
  EXPECT_THAT(GetShownNames(2), Contains("log"));
  EXPECT_THAT(GetShownNames(2), Not(Contains("memory")));
  EXPECT_THAT(GetShownNames(3), Contains("memory"));
  EXPECT_THAT(GetShownNames(3), Not(Contains("log")));
  EXPECT_THAT(GetShownNames(10), Contains("log"));
  EXPECT_THAT(GetShownNames(10), Not(Contains("memory")));
}

TEST_F(OzzyAppTest, RegistersKeysShowAnotherCoreUntilCoreChoosesOne) {
  WriteConfig("cores: 2");
  LoadAtFirstPowerOn(kStateTestBreakThenCall);
  AddFrame();
  AddFrame({kKeyF6, kKeyRight | kKeyCtrl});
  AddFrame({kStepKey});
  AddFrame({kKeyLeft | kKeyCtrl});
  AddFrame({kKeyRight | kKeyCtrl, kKeyF6, kKeyF6});
  AddLine("core 0");
  EXPECT_EQ(RunAppForFrames({kConfigPath}), 0);

  // F6 from the code view gives the registers focus, and Ctrl+Right shows
  // core 1 there, which a step on core 0 keeps.
  EXPECT_THAT(GetViewText("registers", 0), StartsWith("Core 0: at 0:100B\n"));
  EXPECT_THAT(GetViewText("registers", 1), StartsWith("Core 1: idle\n"));
  EXPECT_EQ(GetFrame(1).focus_area, ViewArea::kRight);
  EXPECT_THAT(GetViewText("registers", 2), StartsWith("Core 1: idle\n"));
  EXPECT_THAT(GetViewText("registers", 3), StartsWith("Core 0: at 0:100D\n"));

  // F6 twice from the registers goes to the prompt, past the memory, and
  // `core 0` shows core 0 again, though it was already the current core.
  EXPECT_THAT(GetViewText("registers", 4), StartsWith("Core 1: idle\n"));
  EXPECT_EQ(GetFrame(4).focus_area, ViewArea::kFooter);
  EXPECT_THAT(GetViewText("registers"), StartsWith("Core 0: at 0:100D\n"));
}

TEST_F(OzzyAppTest, ContinueFromTheRegistersGivesTheOzzyTheKeys) {
  LoadAtFirstPowerOn(kBreakThenShutDownWithTypedKey);
  AddFrame();
  AddFrame({kKeyF6, kContinueKey});
  AddFrame({'y'});
  AddFrame({kLogViewKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  // The key typed after the continue reaches the Ozzy, which shuts down with
  // it.
  EXPECT_EQ(GetFrame(1).focus_area, ViewArea::kRight);
  EXPECT_THAT(GetLogLines(), Contains("The Ozzy shut down, exit code 121."));
}

TEST_F(OzzyAppTest, RestartFromTheRegistersKeepsTheirFocus) {
  // The Ozzy restarts as it runs on, before it can take focus, so focus stays
  // on the registers, which still take keys, and Shift+F6 moves on from them
  // to the prompt, past the code view and the modules.
  LoadAtFirstPowerOn(kBreakThenRestart);
  AddFrame();
  AddFrame({kKeyF6, kContinueKey});
  AddFrame({kKeyDown});
  AddFrame({kKeyF6 | kKeyShift});
  AddFrame({kKeyF6 | kKeyShift});
  AddFrame({kKeyF6 | kKeyShift, 'a'});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_EQ(GetFrame(1).focus_area, ViewArea::kRight);
  EXPECT_EQ(GetFrame(2).focus_area, ViewArea::kRight);
  EXPECT_EQ(GetFrame(3).focus_area, ViewArea::kRight);
  EXPECT_EQ(GetFrame(4).focus_area, ViewArea::kLeft);
  EXPECT_EQ(GetFrame(5).focus_area, ViewArea::kFooter);
  EXPECT_THAT(GetViewText("prompt", 5), HasSubstr("> a"));
}

TEST_F(OzzyAppTest, ViewHidesTheRegistersThroughLaterStops) {
  LoadAtFirstPowerOn(kStateTestBreakThenCall);
  AddFrame();
  AddLineFromCodeView("view registers");
  AddFrame({kStepKey});
  AddLine("view registers");
  AddFrame({kStepKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(GetShownNames(0), Contains("registers"));
  EXPECT_THAT(GetShownNames(1), Not(Contains("registers")));
  EXPECT_THAT(GetShownNames(2), Not(Contains("registers")));
  EXPECT_THAT(GetShownNames(3), Contains("registers"));
  EXPECT_THAT(GetShownNames(4), Contains("registers"));
}

TEST_F(OzzyAppTest, ViewHidesTheRegistersWhileRunning) {
  AddFrame({kPanelKey});
  AddLine("view registers");
  AddLine("break");
  EXPECT_EQ(RunAppForFrames({}, 3), 0);  // The boot ROM waits between polls.
  EXPECT_THAT(GetViewText("status"), HasSubstr("stopped"));
  EXPECT_THAT(GetShownNames(), Not(Contains("registers")));
}

TEST_F(OzzyAppTest, ViewRevealsTheRegistersWithTheirArea) {
  LoadAtFirstPowerOn(kStateTestBreakThenCall);
  AddFrame();
  AddLineFromCodeView("area right");
  AddLine("view registers");
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(GetShownNames(1), Not(Contains("registers")));
  EXPECT_THAT(GetShownNames(), Contains("registers"));
  EXPECT_THAT(GetFrame(-1).shown_areas, Contains(ViewArea::kRight));
  EXPECT_EQ(GetFrame(-1).focus_area, ViewArea::kFooter);
}

//------------------------------------------------------------------------------
// Stats
//------------------------------------------------------------------------------

TEST_F(OzzyAppTest, NoStatsWithoutTheFlag) {
  EXPECT_EQ(RunApp({}), 0);
  EXPECT_EQ(help_, "");
}

TEST_F(OzzyAppTest, StatsAcrossARestart) {
  // At 6 kHz, each frame of about 1/60 s runs about 100 cycles, so both Ozzys'
  // are counted.
  WriteConfig("clock_hz: 6000");
  LoadAtFirstPowerOn(kRestart);
  state().quit_after_updates = 2;
  EXPECT_EQ(RunApp({"--stats", kConfigPath}), 0);
  EXPECT_THAT(state().calls,
              ElementsAre("PowerOn", "PowerOn", "Update", "Update"));
  EXPECT_FALSE(wrote_with_frontend_);

  // Each frame's time is its 1/60 s, and the fake clock's own advance at each
  // read, so the rate is a little under 60.
  EXPECT_THAT(
      help_,
      AllOf(ContainsRegex(
                "2 frames in 0\\.03 s: (59\\.9.|60\\.00) frames a second\n"),
            HasSubstr("Each frame took "),
            ContainsRegex("\n(198|199|200) cycles: ")));
}

TEST_F(OzzyAppTest, StatsWhenQuitBeforeTheFirstFrame) {
  state().quit_after_updates = 0;
  EXPECT_EQ(RunApp({"--stats"}), 0);
  EXPECT_EQ(help_, "The Ozzy quit before its first frame.\n");
  EXPECT_THAT(state().calls, ElementsAre("PowerOn"));
}

//------------------------------------------------------------------------------
// View keys
//------------------------------------------------------------------------------

TEST_F(OzzyAppTest, ViewKeysReachTheOzzyWhileItHasTheKeys) {
  for (const uint16_t key :
       {kLogFocusKey, kLogViewKey, kPromptFocusKey, kModulesFocusKey,
        kModulesViewKey, kCodeFocusKey, kCodeViewKey, kRegistersFocusKey,
        kRegistersViewKey, kMemoryFocusKey, kMemoryViewKey}) {
    SCOPED_TRACE(GetKeyName(key));
    state() = FakeFrontendState();
    LoadAtFirstPowerOn(kShutDownWithTypedKey);
    AddFrame({key});
    AddFrame({kLogViewKey});
    EXPECT_EQ(RunAppForFrames({}), 0);
    EXPECT_THAT(GetShownNames(0),
                AllOf(Not(Contains("log")), Not(Contains("modules")),
                      Not(Contains("code")), Not(Contains("registers")),
                      Not(Contains("memory"))));
    EXPECT_THAT(
        GetLogLines(),
        Contains(absl::StrCat("The Ozzy shut down, exit code ", key, ".")));
  }
}

TEST_F(OzzyAppTest, FocusKeyWhileOffOpensThePanelAndTheDebugger) {
  AddFrame({kPanelKey});
  AddLine("off");
  AddFrame({kPanelKey});
  AddFrame({kCodeFocusKey});
  AddFrame({kPanelKey});
  AddFrame({kLogFocusKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(GetShownNames(2), ElementsAre("machine"));
  EXPECT_THAT(GetShownNames(3),
              ElementsAre("machine", "status", "prompt", "modules", "code",
                          "registers", "memory"));
  EXPECT_EQ(GetFrame(3).focus, "code");
  EXPECT_THAT(GetShownNames(5),
              ElementsAre("machine", "status", "log", "prompt", "modules",
                          "code", "registers"));
  EXPECT_EQ(GetFrame(5).focus, "log");
}

TEST_F(OzzyAppTest, FocusKeysWhileStoppedWithThePanelClosed) {
  LoadAtFirstPowerOn(kStateTestBreakThenCall);
  AddFrame();
  AddFrame({kPanelKey});
  AddFrame({kMemoryFocusKey});
  AddFrame({kRegistersFocusKey});
  AddFrame({kModulesFocusKey});
  AddFrame({kPromptFocusKey});
  AddFrame({kLogFocusKey});
  AddFrame({kCodeFocusKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(GetShownNames(1), ElementsAre("machine"));
  EXPECT_THAT(GetShownNames(2),
              ElementsAre("machine", "status", "prompt", "modules", "code",
                          "registers", "memory"));
  const std::vector<std::string_view> focus = {"memory", "registers", "modules",
                                               "prompt", "log",       "code"};
  for (int frame = 2; frame < 8; ++frame) {
    EXPECT_EQ(GetFrame(frame).focus, focus[frame - 2]) << frame;
  }

  // The log takes the bottom's tab from the memory view.
  EXPECT_THAT(GetShownNames(6),
              ElementsAre("machine", "status", "log", "prompt", "modules",
                          "code", "registers"));
}

TEST_F(OzzyAppTest, FocusKeyShowsAHiddenViewAndItsArea) {
  LoadAtFirstPowerOn(kStateTestBreakThenCall);
  AddFrame();
  AddFrame({kRegistersViewKey, kLeftAreaKey});
  AddFrame({kRegistersFocusKey});
  AddFrame({kModulesFocusKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(GetShownNames(1),
              ElementsAre("machine", "status", "prompt", "code", "memory"));
  EXPECT_EQ(GetFrame(1).focus, "code");
  EXPECT_EQ(GetFrame(2).focus, "registers");
  EXPECT_EQ(GetFrame(3).focus, "modules");
  EXPECT_THAT(GetShownNames(3),
              ElementsAre("machine", "status", "prompt", "modules", "code",
                          "registers", "memory"));
}

TEST_F(OzzyAppTest, FocusKeyWithTheDebuggerClosedOpensIt) {
  AddFrame({kPanelKey, kRegistersFocusKey});
  AddFrame({kModulesViewKey});
  AddLine("debug", {kPromptFocusKey});
  AddFrame({kModulesFocusKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(GetShownNames(0),
              ElementsAre("machine", "status", "prompt", "modules", "code",
                          "registers", "memory"));
  EXPECT_EQ(GetFrame(0).focus, "registers");

  // The show or hide key only sets a closed debugger's view, for when it is
  // open.
  EXPECT_THAT(GetShownNames(1), ElementsAre("machine", "status", "prompt",
                                            "code", "registers", "memory"));
  EXPECT_THAT(GetShownNames(2), ElementsAre("machine", "status", "prompt"));
  EXPECT_EQ(GetFrame(2).focus, "prompt");
  EXPECT_THAT(GetShownNames(3),
              ElementsAre("machine", "status", "prompt", "modules", "code",
                          "registers", "memory"));
  EXPECT_EQ(GetFrame(3).focus, "modules");
}

TEST_F(OzzyAppTest, ViewKeyHidingTheFocusedViewFocusesThePrompt) {
  LoadAtFirstPowerOn(kStateTestBreakThenCall);
  AddFrame();
  AddFrame({kCodeViewKey});
  AddFrame({kCodeViewKey});
  AddFrame({kRegistersFocusKey, kMemoryViewKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_EQ(GetFrame(0).focus, "code");

  // The registers, in the code view's tab, would have focus otherwise.
  EXPECT_THAT(GetShownNames(1), ElementsAre("machine", "status", "prompt",
                                            "modules", "registers", "memory"));
  EXPECT_EQ(GetFrame(1).focus, "prompt");

  // Showing it, or hiding another, leaves focus where it is.
  EXPECT_THAT(GetShownNames(2), Contains("code"));
  EXPECT_EQ(GetFrame(2).focus, "prompt");
  EXPECT_THAT(GetShownNames(3), Not(Contains("memory")));
  EXPECT_EQ(GetFrame(3).focus, "registers");
}

TEST_F(OzzyAppTest, ViewKeysAreNoCommandsHotKeys) {
  // Each view's keys run, as no command's hot key takes them, while the Ozzy
  // is stopped (the break mode commands) and while it is off.
  LoadAtFirstPowerOn(kStateTestBreakThenCall);
  const std::vector<uint16_t> show_keys = {kLogViewKey, kModulesViewKey,
                                           kCodeViewKey, kRegistersViewKey,
                                           kMemoryViewKey};
  const std::vector<uint16_t> focus_keys = {
      kLogFocusKey,  kPromptFocusKey,    kModulesFocusKey,
      kCodeFocusKey, kRegistersFocusKey, kMemoryFocusKey};
  AddFrame();
  AddFrame(show_keys);
  AddFrame(focus_keys);
  AddLine("off", {kPromptFocusKey});
  AddFrame({kPromptFocusKey});
  AddFrame(show_keys);
  AddFrame(focus_keys);
  EXPECT_EQ(RunAppForFrames({}), 0);
  for (const int frame : {1, 5}) {
    SCOPED_TRACE(frame);

    // The log is shown, the next three hidden, and the memory view, which
    // shares the bottom with the log, has its tab selected again.
    EXPECT_THAT(GetShownNames(frame),
                ElementsAre("machine", "status", "prompt", "memory"));

    // Each was shown and focused in turn, ending at the memory view.
    EXPECT_EQ(GetFrame(frame + 1).focus, "memory");
    EXPECT_THAT(GetShownNames(frame + 1),
                ElementsAre("machine", "status", "prompt", "modules", "code",
                            "registers", "memory"));
  }
  EXPECT_THAT(GetLogLines(), Not(Contains(HasSubstr("isn't"))));
}

TEST_F(OzzyAppTest, ShowKeyWhileOffOpensThePanelAndShowsTheView) {
  AddFrame({kPanelKey});
  AddLine("off");
  AddFrame({kPanelKey});
  AddFrame({kLogViewKey});
  AddFrame({kLogViewKey});
  EXPECT_EQ(RunAppForFrames({}), 0);
  EXPECT_THAT(GetShownNames(2), ElementsAre("machine"));
  EXPECT_THAT(GetShownNames(3),
              ElementsAre("machine", "status", "log", "prompt"));
  EXPECT_EQ(GetFrame(3).focus, "prompt");
  EXPECT_THAT(GetShownNames(4), ElementsAre("machine", "status", "prompt"));
}

TEST_F(OzzyAppTest, ViewAndFocusHelpSayEachViewHasKeys) {
  AddFrame({kPanelKey});
  AddLine("help view");
  AddLine("help focus");
  EXPECT_EQ(RunAppForFrames({}), 0);
  // The log wraps its lines, so they are read joined.
  const std::string log = absl::StrJoin(GetLogLines(), "");
  EXPECT_THAT(log, AllOf(HasSubstr("Most views have a key that shows or "
                                   "hides them (Ctrl+Alt with a letter), "
                                   "which view with no name lists."),
                         HasSubstr("Each view has a key that focuses it (Ctrl "
                                   "with a letter), which focus with no name "
                                   "lists.")));
}

}  // namespace
}  // namespace oz3
