// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/command_registry.h"

#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "absl/strings/str_cat.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/devices/keyboard/keyboard.h"

namespace oz3 {
namespace {

using ::testing::ElementsAre;

// A typed Ctrl with a letter, as a terminal reads it (see keyboard.h).
constexpr uint16_t CtrlKey(char letter) {
  return static_cast<uint16_t>((letter - 'A' + 1) | kKeyCtrl);
}

// Returns what a command said, or its error's message after "Error: ".
std::string Said(const absl::StatusOr<std::string>& result) {
  if (!result.ok()) {
    return absl::StrCat("Error: ", result.status().message());
  }
  return *result;
}

// Returns what a hot key's command said, as Said does, or "None" if no command
// has the hot key.
std::string Said(const std::optional<absl::StatusOr<std::string>>& result) {
  if (!result.has_value()) {
    return "None";
  }
  return Said(*result);
}

// Tests of a registry. Each command's handler records the arguments it was
// run with, by the names in `arg_names`.
class CommandRegistryTest : public ::testing::Test {
 protected:
  // Registers a command named `name` with `args`, whose handler records the
  // values of `arg_names` in `runs_`, and says `name` and those values.
  CommandRegistration Register(std::string_view name, std::string_view args,
                               std::vector<std::string> arg_names = {},
                               std::vector<uint16_t> hot_keys = {}) {
    auto def = std::make_unique<CommandDef>();
    def->name = std::string(name);
    def->args = std::string(args);
    def->usage = std::string(name);
    def->summary = absl::StrCat("Runs ", name, ".");
    def->hot_keys = std::move(hot_keys);
    def->run = [this, name = std::string(name), arg_names](
                   const CommandArgs& args) -> absl::StatusOr<std::string> {
      std::string said = name;
      for (const std::string& arg_name : arg_names) {
        absl::StrAppend(&said, " ", arg_name, "=[", args.GetText(arg_name),
                        "]");
      }
      runs_.push_back(said);
      return said;
    };
    return registry_.Register(std::move(def));
  }

  CommandRegistry registry_;
  std::vector<std::string> runs_;
};

TEST_F(CommandRegistryTest, CommandWithNoArguments) {
  CommandRegistration on = Register("on", "");
  CommandRegistration off = Register("off", "");

  EXPECT_EQ(Said(registry_.Run("on")), "on");
  EXPECT_EQ(Said(registry_.Run("  off  ")), "off");
  EXPECT_THAT(runs_, ElementsAre("on", "off"));
}

TEST_F(CommandRegistryTest, CommandWithIdentifier) {
  CommandRegistration eject =
      Register("eject", R"($drive=%ident [":"])", {"drive"});

  EXPECT_EQ(Said(registry_.Run("eject b:")), "eject drive=[b]");
  EXPECT_EQ(Said(registry_.Run("eject a")), "eject drive=[a]");
}

TEST_F(CommandRegistryTest, CommandWithStringKeepsBackslashes) {
  CommandRegistration insert = Register(
      "insert", R"($drive=%ident [":"] $image=%string)", {"drive", "image"});

  EXPECT_EQ(Said(registry_.Run(R"(insert A: "C:\disks\a.ozd")")),
            R"(insert drive=[a] image=[C:\disks\a.ozd])");
  EXPECT_EQ(Said(registry_.Run(R"(insert b "Mixed Case\n.ozd")")),
            R"(insert drive=[b] image=[Mixed Case\n.ozd])");
  EXPECT_EQ(Said(registry_.Run(R"(insert b "")")), "insert drive=[b] image=[]");
}

TEST_F(CommandRegistryTest, CommandWithOptionalPart) {
  CommandRegistration help = Register("help", "[$command=%ident]", {"command"});

  EXPECT_EQ(Said(registry_.Run("help")), "help command=[]");
  EXPECT_EQ(Said(registry_.Run("help insert")), "help command=[insert]");
}

TEST_F(CommandRegistryTest, CommandWithAlternatives) {
  CommandRegistration show =
      Register("show", R"(($all="all" | $name=%ident))", {"all", "name"});

  EXPECT_EQ(Said(registry_.Run("show all")), "show all=[all] name=[]");
  EXPECT_EQ(Said(registry_.Run("show log")), "show all=[] name=[log]");
}

TEST_F(CommandRegistryTest, NamesInAnyCase) {
  CommandRegistration restart = Register("restart", "");
  CommandRegistration eject =
      Register("eject", R"($drive=%ident [":"])", {"drive"});

  EXPECT_EQ(Said(registry_.Run("RESTART")), "restart");
  EXPECT_EQ(Said(registry_.Run("ReStart")), "restart");
  EXPECT_EQ(Said(registry_.Run("Eject B:")), "eject drive=[b]");
}

TEST_F(CommandRegistryTest, UnknownCommand) {
  CommandRegistration on = Register("on", "");

  absl::StatusOr<std::string> result = registry_.Run("Launch now");
  EXPECT_EQ(result.status().code(), absl::StatusCode::kInvalidArgument);
  EXPECT_EQ(result.status().message(),
            "Unknown command \"Launch\". Type help to list the commands.");

  result = registry_.Run(":on");
  EXPECT_EQ(result.status().message(),
            "Unknown command \":\". Type help to list the commands.");

  result = registry_.Run("");
  EXPECT_EQ(result.status().code(), absl::StatusCode::kInvalidArgument);
  EXPECT_EQ(result.status().message(), "Type help to list the commands.");
  EXPECT_TRUE(runs_.empty());
}

TEST_F(CommandRegistryTest, NoCommands) {
  EXPECT_EQ(Said(registry_.Run("on")),
            "Error: Unknown command \"on\". Type help to list the commands.");
  EXPECT_EQ(Said(registry_.RunHotKey(kKeyF1)), "None");
}

TEST_F(CommandRegistryTest, ParseError) {
  CommandRegistration on = Register("on", "");
  CommandRegistration insert = Register(
      "insert", R"($drive=%ident [":"] $image=%string)", {"drive", "image"});

  absl::StatusOr<std::string> result = registry_.Run("on now");
  EXPECT_EQ(result.status().code(), absl::StatusCode::kInvalidArgument);
  EXPECT_EQ(result.status().message(),
            "Parse error at \"now\": Unexpected text after the command "
            "(column 4)");

  EXPECT_EQ(Said(registry_.Run("insert b:")),
            "Error: Parse error at \"\": Expected string value (column 10)");
  EXPECT_EQ(Said(registry_.Run(R"(insert : "a.ozd")")),
            "Error: Parse error at \":\": Expected identifier (column 8)");
  EXPECT_EQ(Said(registry_.Run(R"(insert b: "a.ozd)")),
            "Error: Parse error at \"\"a.ozd\": Invalid token (column 11)");
  EXPECT_TRUE(runs_.empty());
}

TEST_F(CommandRegistryTest, HandlerError) {
  auto def = std::make_unique<CommandDef>();
  def->name = "off";
  def->run = [](const CommandArgs&) -> absl::StatusOr<std::string> {
    return absl::FailedPreconditionError("The Ozzy is already off.");
  };
  CommandRegistration off = registry_.Register(std::move(def));

  absl::StatusOr<std::string> result = registry_.Run("off");
  EXPECT_EQ(result.status().code(), absl::StatusCode::kFailedPrecondition);
  EXPECT_EQ(result.status().message(), "The Ozzy is already off.");
}

TEST_F(CommandRegistryTest, HotKeys) {
  CommandRegistration log = Register("log", "", {}, {CtrlKey('L')});
  CommandRegistration help = Register("help", "[$command=%ident]", {"command"},
                                      {CtrlKey('H'), kKeyF1});

  EXPECT_EQ(Said(registry_.RunHotKey(CtrlKey('L'))), "log");
  EXPECT_EQ(Said(registry_.RunHotKey(kKeyF1)), "help command=[]");
  EXPECT_EQ(Said(registry_.RunHotKey(CtrlKey('H'))), "help command=[]");
  EXPECT_EQ(registry_.RunHotKey('l'), std::nullopt);
  EXPECT_EQ(registry_.RunHotKey(kKeyF2), std::nullopt);
  EXPECT_THAT(runs_, ElementsAre("log", "help command=[]", "help command=[]"));
}

TEST_F(CommandRegistryTest, DestroyedRegistrationRemovesCommand) {
  CommandRegistration on = Register("on", "");
  CommandRegistration log = Register("log", "", {}, {CtrlKey('L')});
  EXPECT_EQ(Said(registry_.Run("log")), "log");

  log = CommandRegistration();
  EXPECT_FALSE(log);
  EXPECT_EQ(registry_.Run("log").status().message(),
            "Unknown command \"log\". Type help to list the commands.");
  EXPECT_EQ(registry_.RunHotKey(CtrlKey('L')), std::nullopt);
  EXPECT_EQ(Said(registry_.Run("on")), "on");

  // The name and hot key are free again, with a new grammar.
  {
    CommandRegistration log_view =
        Register("log", "$view=%ident", {"view"}, {CtrlKey('L')});
    EXPECT_TRUE(log_view);
    EXPECT_EQ(Said(registry_.Run("log all")), "log view=[all]");
    EXPECT_EQ(Said(registry_.RunHotKey(CtrlKey('L'))), "log view=[]");
  }
  EXPECT_EQ(registry_.Run("log all").status().code(),
            absl::StatusCode::kInvalidArgument);

  on.Reset();
  EXPECT_FALSE(on);
  EXPECT_EQ(registry_.Run("on").status().code(),
            absl::StatusCode::kInvalidArgument);
}

TEST_F(CommandRegistryTest, MovedRegistrationKeepsCommand) {
  CommandRegistration on = Register("on", "");
  CommandRegistration moved = std::move(on);
  EXPECT_TRUE(moved);
  EXPECT_EQ(Said(registry_.Run("on")), "on");

  CommandRegistration off = Register("off", "");
  moved = std::move(off);
  EXPECT_EQ(registry_.Run("on").status().code(),
            absl::StatusCode::kInvalidArgument);
  EXPECT_EQ(Said(registry_.Run("off")), "off");
}

TEST_F(CommandRegistryTest, HelpForEveryCommand) {
  EXPECT_EQ(registry_.GetHelp(), "");

  auto insert = std::make_unique<CommandDef>();
  insert->name = "insert";
  insert->args = R"($drive=%ident [":"] $image=%string)";
  insert->usage = R"(insert <drive> "<image>")";
  insert->summary = "Puts the image in the drive.";
  insert->run = [](const CommandArgs&) { return std::string(); };
  CommandRegistration insert_registration =
      registry_.Register(std::move(insert));
  CommandRegistration log = Register("log", "", {}, {CtrlKey('L')});
  CommandRegistration help = Register("help", "[$command=%ident]", {"command"},
                                      {CtrlKey('H'), kKeyF1});
  CommandRegistration keys =
      Register("keys", "", {},
               {kKeyF12 | kKeyShift, kKeyPageDown | kKeyAlt,
                'q' | kKeyCtrl | kKeyAlt, kKeyEscape, ' ', '?', 0x01});

  EXPECT_EQ(registry_.GetHelp(),
            "insert <drive> \"<image>\"  Puts the image in the drive.\n"
            "log                       Runs log. (Ctrl+L)\n"
            "help                      Runs help. (Ctrl+H, F1)\n"
            "keys                      Runs keys. (Shift+F12, Alt+PageDown, "
            "Ctrl+Alt+q, Escape, Space, ?, 01h)");
}

TEST_F(CommandRegistryTest, HelpForOneCommand) {
  auto insert = std::make_unique<CommandDef>();
  insert->name = "insert";
  insert->args = R"($drive=%ident [":"] $image=%string)";
  insert->usage = R"(insert <drive> "<image>")";
  insert->summary = "Puts the image in the drive.";
  insert->description = "The drive must be empty.\nPaths are as at a shell.";
  insert->run = [](const CommandArgs&) { return std::string(); };
  CommandRegistration insert_registration =
      registry_.Register(std::move(insert));
  CommandRegistration help = Register("help", "[$command=%ident]", {"command"},
                                      {CtrlKey('H'), kKeyF1});

  EXPECT_EQ(Said(registry_.GetHelp("insert")),
            "insert <drive> \"<image>\"\n"
            "Puts the image in the drive.\n"
            "The drive must be empty.\n"
            "Paths are as at a shell.");
  EXPECT_EQ(Said(registry_.GetHelp("HELP")),
            "help\n"
            "Runs help.\n"
            "Hot keys: Ctrl+H, F1");

  absl::StatusOr<std::string> result = registry_.GetHelp("Nope");
  EXPECT_EQ(result.status().code(), absl::StatusCode::kNotFound);
  EXPECT_EQ(result.status().message(),
            "Unknown command \"Nope\". Type help to list the commands.");
}

}  // namespace
}  // namespace oz3
