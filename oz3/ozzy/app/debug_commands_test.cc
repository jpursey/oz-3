// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/debug_commands.h"

#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <utility>

#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "absl/strings/str_cat.h"
#include "absl/time/time.h"
#include "gb/base/context_builder.h"
#include "gb/file/file_system.h"
#include "gb/file/memory_file_protocol.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/asm/program_assembler.h"
#include "oz3/debugger/debug_location.h"
#include "oz3/debugger/debug_text.h"
#include "oz3/debugger/debugger.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/app/ozzy_host.h"
#include "oz3/ozzy/machine/ozzy_settings.h"
#include "oz3/ozzy/machine/ozzy_testing.h"
#include "oz3/ozzy/ui/command_registry.h"
#include "oz3/program/program_map.h"
#include "oz3/program/program_map_file.h"

namespace oz3 {
namespace {

using ::testing::HasSubstr;
using ::testing::IsEmpty;
using ::testing::Not;
using ::testing::StartsWith;

// The program of the test's modules, whose LOOP is the word after MAIN.
constexpr std::string_view kModuleSource = R"(
    .SEGMENT code CODE
    MAIN:
        MVQ R0, 1
    LOOP:
        JP LOOP
)";

// A map for the boot ROM, as it has two segments, with a label of its own.
constexpr std::string_view kRomMapSource = R"(
    .SEGMENT code CODE
        MVQ R0, 1
    MINE:
        HALT
    .SEGMENT stack DATA
        .DW 0
)";

// Tests of the commands, run on a host whose Ozzy is on, with two cores and
// two modules of kModuleSource added: "A" at 1:1000 and "B" at 1:2000.
class DebugCommandsTest : public ::testing::Test {
 protected:
  void SetUp() override {
    ASSERT_TRUE(
        file_system_.Register(std::make_unique<gb::MemoryFileProtocol>()));
    file_system_.SetDefaultProtocol("mem");
    OzzySettings settings;
    settings.cores = 2;
    absl::StatusOr<std::unique_ptr<OzzyHost>> host = OzzyHost::Create(
        std::move(settings),
        gb::ContextBuilder().SetPtr<gb::FileSystem>(&file_system_).Build());
    ASSERT_TRUE(host.ok()) << host.status();
    host_ = *std::move(host);
    ASSERT_TRUE(host_->PowerOn().ok());
    commands_ = CreateCommands();

    program_ = AssembleTestProgram(kModuleSource);
    ASSERT_NE(program_, nullptr);
    AddModule(1, "A", 0x1000);
    AddModule(2, "B", 0x2000);
  }

  // Returns the commands, which add to logs_shown_ when they show the log,
  // and have selected_ as the code view's selected line.
  std::unique_ptr<DebugCommands> CreateCommands() {
    return std::make_unique<DebugCommands>(
        host_.get(), &registry_, [this] { ++logs_shown_; },
        [this] { return selected_; });
  }

  // Adds a module of kModuleSource named `name`, with its map, at `address`
  // in bank 1.
  void AddModule(int id, std::string_view name, uint16_t address) {
    const absl::Status status = debugger()->AddModule(
        id, {.name = std::string(name),
             .segments = {{.bank = 1, .address = address, .size = 0x10}},
             .map = std::make_shared<const ProgramMap>(program_->GetMap())});
    ASSERT_TRUE(status.ok()) << status;
  }

  // Writes the map of kRomMapSource to "mem:/rom.oz3m".
  void WriteRomMap() {
    std::unique_ptr<AsmProgram> rom_map = AssembleTestProgram(kRomMapSource);
    ASSERT_NE(rom_map, nullptr);
    const absl::Status status =
        WriteProgramMapFile(file_system_, "mem:/rom.oz3m", rom_map->GetMap());
    ASSERT_TRUE(status.ok()) << status;
  }

  Debugger* debugger() { return host_->GetDebugger(); }

  // Runs `line`, which must succeed, and returns what it said.
  std::string Run(std::string_view line) {
    absl::StatusOr<std::string> result = registry_.Run(line);
    EXPECT_TRUE(result.ok()) << line << ": " << result.status();
    if (!result.ok()) {
      return std::string();
    }
    return *std::move(result);
  }

  // Runs `line`, which must fail, and returns its error's message.
  std::string RunError(std::string_view line) {
    absl::StatusOr<std::string> result = registry_.Run(line);
    EXPECT_FALSE(result.ok()) << line << " said: " << *result;
    if (result.ok()) {
      return std::string();
    }
    return std::string(result.status().message());
  }

  gb::FileSystem file_system_;
  std::unique_ptr<OzzyHost> host_;
  CommandRegistry registry_;
  std::unique_ptr<DebugCommands> commands_;
  std::unique_ptr<AsmProgram> program_;
  int logs_shown_ = 0;
  absl::StatusOr<DebugLocation> selected_ =
      absl::FailedPreconditionError("Nothing is selected.");
};

//==============================================================================
// bp
//==============================================================================

TEST_F(DebugCommandsTest, HelpListsWhatEachDoes) {
  absl::StatusOr<std::string> help = registry_.GetHelp("bp");
  ASSERT_TRUE(help.ok()) << help.status();
  EXPECT_THAT(*help, HasSubstr("\nbp toggle [<location>]: "));
  EXPECT_THAT(*help, Not(HasSubstr("F9")));
  commands_->SetBreakMode(true);
  help = registry_.GetHelp("bp");
  ASSERT_TRUE(help.ok()) << help.status();
  EXPECT_THAT(*help, HasSubstr("F9: bp toggle, Ctrl+F9: bp switch"));
  help = registry_.GetHelp("module");
  ASSERT_TRUE(help.ok()) << help.status();
  EXPECT_THAT(*help, HasSubstr("\nmodule map \"<name>\" \"<map>\": "));
}

TEST_F(DebugCommandsTest, BpWithoutWhatToDo) {
  EXPECT_THAT(RunError("bp"), HasSubstr("Expected set, clear, toggle"));
  EXPECT_THAT(RunError("bp frob"), HasSubstr("Expected set, clear, toggle"));
  EXPECT_THAT(RunError("bp set"), HasSubstr("Expected a location"));
  EXPECT_THAT(RunError("bp clear"), HasSubstr("Expected a breakpoint's id"));
  EXPECT_THAT(RunError("bp list 1"), HasSubstr("Unexpected text"));
}

TEST_F(DebugCommandsTest, BpSetInAModule) {
  EXPECT_EQ(Run("bp set \"a\"[loop]"),
            "Breakpoint 1: \"a\"[loop], set at 1:1001.");
  EXPECT_EQ(Run("BP SET \"B\"[MAIN+1]"),
            "Breakpoint 2: \"B\"[MAIN+1], set at 1:2001.");
}

TEST_F(DebugCommandsTest, BpSetOnASourceLine) {
  // Line 5 is LOOP's, which writes nothing, so it is at the next line's JP.
  EXPECT_EQ(Run("bp set \"A\"[\"program\":5]"),
            "Breakpoint 1: \"A\"[\"program\":5], set at 1:1001.");
}

TEST_F(DebugCommandsTest, BpSetInSeveralPlaces) {
  EXPECT_EQ(Run("bp set [LOOP]"),
            "Breakpoint 1: [LOOP], set at 1:1001, 1:2001.");
}

TEST_F(DebugCommandsTest, BpSetPending) {
  EXPECT_EQ(Run("bp set \"C\"[LOOP]"), "Breakpoint 1: \"C\"[LOOP], pending.");
  AddModule(3, "C", 0x3000);
  EXPECT_EQ(Run("bp list"), "1: \"C\"[LOOP], set at 1:3001");
}

TEST_F(DebugCommandsTest, BpSetModuleNameWithAQuote) {
  AddModule(3, "C\"D", 0x3000);
  EXPECT_EQ(Run("bp set \"C\"\"D\"[LOOP]"),
            "Breakpoint 1: \"C\"\"D\"[LOOP], set at 1:3001.");
}

TEST_F(DebugCommandsTest, BpSetOnCores) {
  EXPECT_EQ(Run("bp set 1:1000 core 1"),
            "Breakpoint 1: 1:1000, core 1, set at 1:1000.");
  EXPECT_EQ(Run("bp set 1:1000 all"),
            "Breakpoint 2: 1:1000, all cores, set at 1:1000.");
  EXPECT_EQ(debugger()->GetBreakpoints()[0].cores, 0x02);
  EXPECT_EQ(debugger()->GetBreakpoints()[1].cores, kAllCores);
}

TEST_F(DebugCommandsTest, BpSetErrors) {
  EXPECT_THAT(RunError("bp set 1:1000 core 9"),
              HasSubstr("\"9\" isn't a core. The Ozzy's cores are 0 to 1."));
  EXPECT_THAT(RunError("bp set 1:1000 core"), HasSubstr("Expected a core"));
  EXPECT_THAT(RunError("bp set [\"a.oza\"]"),
              StartsWith("[\"a.oza\"] isn't a location: "));
  EXPECT_THAT(RunError("bp set 1:1000 core 0 x"), HasSubstr("Unexpected text"));
  EXPECT_THAT(debugger()->GetBreakpoints(), IsEmpty());
}

TEST_F(DebugCommandsTest, BpClear) {
  Run("bp set [MAIN]");
  Run("bp set [LOOP]");
  Run("bp set 1:1000");
  EXPECT_EQ(Run("bp clear 2"), "Cleared breakpoint 2.");
  EXPECT_EQ(RunError("bp clear 2"), "There is no breakpoint 2.");
  EXPECT_EQ(RunError("bp clear 1A"), "\"1A\" isn't a breakpoint's id.");
  EXPECT_EQ(Run("bp clear all"), "Cleared breakpoints 1, 3.");
  EXPECT_THAT(debugger()->GetBreakpoints(), IsEmpty());
  EXPECT_EQ(Run("bp clear all"), "There are no breakpoints.");
}

TEST_F(DebugCommandsTest, BpEnableAndDisable) {
  Run("bp set [MAIN]");
  Run("bp set \"C\"[LOOP]");
  EXPECT_EQ(Run("bp disable 1"), "Disabled breakpoint 1.");
  EXPECT_EQ(Run("bp list"),
            "1: [MAIN], disabled at 1:1000, 1:2000\n"
            "2: \"C\"[LOOP], pending");
  EXPECT_EQ(Run("bp disable all"), "Disabled breakpoints 1, 2.");
  EXPECT_EQ(Run("bp list"),
            "1: [MAIN], disabled at 1:1000, 1:2000\n"
            "2: \"C\"[LOOP], pending, disabled");
  EXPECT_EQ(Run("bp enable 2"), "Enabled breakpoint 2.");
  EXPECT_EQ(Run("bp enable all"), "Enabled breakpoints 1, 2.");
  EXPECT_EQ(Run("bp list"),
            "1: [MAIN], set at 1:1000, 1:2000\n"
            "2: \"C\"[LOOP], pending");
  EXPECT_EQ(RunError("bp enable 3"), "There is no breakpoint 3.");
}

TEST_F(DebugCommandsTest, BpToggleSetsThenClears) {
  EXPECT_EQ(Run("bp toggle \"A\"[LOOP]"),
            "Breakpoint 1: \"A\"[LOOP], set at 1:1001.");

  // Every breakpoint at the address is cleared, however it was written.
  Run("bp set 1:1001 core 1");
  Run("bp set \"B\"[LOOP]");
  EXPECT_EQ(Run("bp toggle 1:1001"), "Cleared breakpoints 1, 2.");
  EXPECT_EQ(Run("bp list"), "3: \"B\"[LOOP], set at 1:2001");
}

TEST_F(DebugCommandsTest, BpTogglePendingSetsThenClears) {
  EXPECT_EQ(Run("bp toggle \"C\"[LOOP]"),
            "Breakpoint 1: \"C\"[LOOP], pending.");
  Run("bp set \"C\"[MAIN]");
  EXPECT_EQ(Run("bp toggle \"c\"[loop]"), "Cleared breakpoint 1.");
  EXPECT_EQ(Run("bp list"), "2: \"C\"[MAIN], pending");
}

TEST_F(DebugCommandsTest, BpToggleInSeveralPlacesFails) {
  EXPECT_EQ(RunError("bp toggle [LOOP]"),
            "[LOOP] is in several places: \"A\"[LOOP] (1:1001), \"B\"[LOOP] "
            "(1:2001). Name its module, or give an address.");
  EXPECT_THAT(debugger()->GetBreakpoints(), IsEmpty());
}

TEST_F(DebugCommandsTest, BpSwitchDisablesThenEnables) {
  Run("bp set \"A\"[LOOP]");
  Run("bp set 1:1001 core 1");
  Run("bp set \"B\"[LOOP]");
  EXPECT_EQ(Run("bp switch \"A\"[MAIN+1]"), "Disabled breakpoints 1, 2.");
  EXPECT_EQ(Run("bp switch 1:1001"), "Enabled breakpoints 1, 2.");

  // They are enabled only if all are disabled.
  Run("bp disable 1");
  EXPECT_EQ(Run("bp switch 1:1001"), "Disabled breakpoints 1, 2.");
  EXPECT_EQ(Run("bp list"),
            "1: \"A\"[LOOP], disabled at 1:1001\n"
            "2: 1:1001, core 1, disabled at 1:1001\n"
            "3: \"B\"[LOOP], set at 1:2001");
}

TEST_F(DebugCommandsTest, BpSwitchPending) {
  Run("bp set \"C\"[LOOP]");
  EXPECT_EQ(Run("bp switch \"C\"[LOOP]"), "Disabled breakpoint 1.");
}

TEST_F(DebugCommandsTest, BpSwitchWithoutBreakpointsFails) {
  EXPECT_EQ(RunError("bp switch \"A\"[LOOP]"),
            "There are no breakpoints at \"A\"[LOOP].");
  EXPECT_EQ(RunError("bp switch \"C\"[LOOP]"),
            "There are no breakpoints at \"C\"[LOOP].");
  EXPECT_THAT(RunError("bp switch [MAIN]"), HasSubstr("several places"));
}

TEST_F(DebugCommandsTest, BpToggleAndSwitchAtTheSelectedLineByHotKey) {
  const auto run_hot_key = [this](uint16_t key) {
    std::optional<absl::StatusOr<std::string>> result =
        registry_.RunHotKey(key);
    EXPECT_TRUE(result.has_value() && result->ok());
    if (!result.has_value() || !result->ok()) {
      return std::string();
    }
    return **std::move(result);
  };

  commands_->SetBreakMode(true);

  // A source line, a label, and an address, each at the same word.
  const DebugLocation locations[] = {
      DebugLine{.module = "A", .file = "program", .line = 5},
      DebugLabel{.module = "A", .label = "LOOP"},
      DebugAddress{.bank = 1, .address = 0x1001},
  };
  int id = 0;
  for (const DebugLocation& location : locations) {
    SCOPED_TRACE(FormatLocation(location));
    ++id;
    selected_ = location;
    EXPECT_EQ(run_hot_key(kKeyF9),
              absl::StrCat("Breakpoint ", id, ": ", FormatLocation(location),
                           ", set at 1:1001."));
    EXPECT_EQ(run_hot_key(kKeyF9 | kKeyCtrl),
              absl::StrCat("Disabled breakpoint ", id, "."));
    EXPECT_EQ(run_hot_key(kKeyF9 | kKeyCtrl),
              absl::StrCat("Enabled breakpoint ", id, "."));
    EXPECT_EQ(run_hot_key(kKeyF9),
              absl::StrCat("Cleared breakpoint ", id, "."));
  }

  // A location given is used over the selected line.
  EXPECT_EQ(Run("bp toggle \"B\"[LOOP]"),
            "Breakpoint 4: \"B\"[LOOP], set at 1:2001.");
}

TEST_F(DebugCommandsTest, BpToggleAndSwitchWithoutASelectedLineFail) {
  EXPECT_EQ(RunError("bp toggle"), "Nothing is selected.");
  EXPECT_EQ(RunError("bp switch"), "Nothing is selected.");
}

TEST_F(DebugCommandsTest, HotKeysOnlyInBreakMode) {
  selected_ = DebugAddress{.bank = 1, .address = 0x1001};
  EXPECT_FALSE(registry_.RunHotKey(kKeyF9).has_value());
  commands_->SetBreakMode(true);
  EXPECT_TRUE(registry_.RunHotKey(kKeyF9).has_value());
  EXPECT_TRUE(registry_.RunHotKey(kKeyF9 | kKeyCtrl).has_value());
  commands_->SetBreakMode(false);
  EXPECT_FALSE(registry_.RunHotKey(kKeyF9 | kKeyCtrl).has_value());
  EXPECT_EQ(Run("bp list"), "1: 1:1001, disabled at 1:1001");
}

TEST_F(DebugCommandsTest, BpListShowsTheLog) {
  EXPECT_EQ(Run("bp list"), "There are no breakpoints.");
  EXPECT_EQ(logs_shown_, 0);
  Run("bp set [MAIN]");
  Run("bp list");
  EXPECT_EQ(logs_shown_, 1);
}

TEST_F(DebugCommandsTest, BreakpointsStopTheOzzy) {
  Run("bp set 0:0");
  Run("bp disable 1");
  EXPECT_FALSE(host_->Run(absl::Milliseconds(1)).stopped);
  Run("bp enable all");
  host_->PowerOff();
  ASSERT_TRUE(host_->PowerOn().ok());
  EXPECT_TRUE(host_->Run(absl::Milliseconds(1)).stopped);
}

//==============================================================================
// module
//==============================================================================

TEST_F(DebugCommandsTest, ModuleWithoutWhatToDo) {
  EXPECT_THAT(RunError("module"), HasSubstr("Expected list or map"));
  EXPECT_THAT(RunError("module map \"A\""), HasSubstr("Expected the map's"));
  EXPECT_THAT(RunError("module map A \"a.oz3m\""),
              HasSubstr("Expected the module's name"));
}

TEST_F(DebugCommandsTest, ModuleList) {
  ASSERT_TRUE(debugger()
                  ->AddModule(3, {.name = "C\"D",
                                  .cores = 0x05,
                                  .segments = {{.bank = 2, .size = 0x10000},
                                               {.bank = 3, .size = 1}}})
                  .ok());
  ASSERT_TRUE(debugger()
                  ->AddModule(4, {.name = "E",
                                  .cores = 0,
                                  .segments = {{.bank = 4, .size = 1}}})
                  .ok());
  EXPECT_EQ(Run("module list"),
            "0: \"<BOOTROM>\", core 0, at 0:0000-0FFF, 0:10E0-11FF, with a "
            "map\n"
            "1: \"A\", all cores, at 1:1000-100F, with a map\n"
            "2: \"B\", all cores, at 1:2000-200F, with a map\n"
            "3: \"C\"\"D\", cores 0, 2, at 2:0000-FFFF, 3:0000-0000, no map\n"
            "4: \"E\", no cores, at 4:0000-0000, no map");
  EXPECT_EQ(logs_shown_, 1);
}

TEST_F(DebugCommandsTest, ModuleMapIsKeptThroughAPowerCycle) {
  ASSERT_NO_FATAL_FAILURE(WriteRomMap());

  EXPECT_EQ(Run("module map \"<bootrom>\" \"mem:/rom.oz3m\""),
            "Modules named \"<bootrom>\" have the map mem:/rom.oz3m, now and "
            "whenever one loads.");
  EXPECT_EQ(Run("bp set \"<BOOTROM>\"[MINE]"),
            "Breakpoint 1: \"<BOOTROM>\"[MINE], set at 0:0001.");

  commands_.reset();
  host_->PowerOff();
  ASSERT_TRUE(host_->PowerOn().ok());
  commands_ = CreateCommands();
  EXPECT_EQ(Run("bp list"), "1: \"<BOOTROM>\"[MINE], set at 0:0001");
}

TEST_F(DebugCommandsTest, ModuleMapErrors) {
  EXPECT_THAT(RunError("module map \"A\" \"mem:/none.oz3m\""),
              StartsWith("Failed to give \"A\" a map: "));

  // The test's modules have one segment, and the map two.
  ASSERT_NO_FATAL_FAILURE(WriteRomMap());
  EXPECT_THAT(RunError("module map \"A\" \"mem:/rom.oz3m\""),
              HasSubstr("has 2 segments"));
}

}  // namespace
}  // namespace oz3
