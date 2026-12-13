// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/ui/command_registry.h"

#include <cstdint>
#include <functional>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/functional/any_invocable.h"
#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "absl/strings/str_cat.h"
#include "absl/strings/str_join.h"
#include "absl/types/span.h"
#include "gb/parse/parse_result.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/ui/completer.h"
#include "oz3/ozzy/ui/keys.h"

namespace oz3 {
namespace {

using ::testing::ElementsAre;
using ::testing::HasSubstr;
using ::testing::IsEmpty;

// A typed Ctrl with a letter, as a terminal reads it (see keyboard.h).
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
                               std::vector<CommandHotKey> hot_keys = {}) {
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
        absl::StrAppend(&said, " ", arg_name, "=[", args.GetString(arg_name),
                        "]");
      }
      runs_.push_back(said);
      return said;
    };
    return registry_.Register(std::move(def));
  }

  // Registers a command named `name`, whose completion records what it is
  // given in `completes_`, and asks `completer` to complete the word after its
  // first `skip` characters, or asks for nothing if `completer` is null.
  CommandRegistration RegisterCompleted(std::string_view name,
                                        const Completer* completer,
                                        int skip = 0) {
    auto def = std::make_unique<CommandDef>();
    def->name = std::string(name);
    def->run = [](const CommandArgs&) -> absl::StatusOr<std::string> {
      return std::string();
    };
    def->complete = [this, completer, skip](
                        absl::Span<const std::string_view> args,
                        std::string_view word) -> CompletionRequest {
      completes_.push_back(
          absl::StrCat("[", absl::StrJoin(args, "|"), "] [", word, "]"));
      if (completer == nullptr) {
        return {};
      }
      return {.completer = completer, .prefix = word.substr(skip)};
    };
    return registry_.Register(std::move(def));
  }

  CommandRegistry registry_;
  std::vector<std::string> runs_;
  std::vector<std::string> completes_;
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

  // A "" in a string is read as written too, as a location reads it.
  EXPECT_EQ(Said(registry_.Run(R"(insert b "a""b")")),
            R"(insert drive=[b] image=[a""b])");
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

  result = registry_.Run("on\nnow");
  EXPECT_EQ(result.status().code(), absl::StatusCode::kInvalidArgument);
  EXPECT_EQ(result.status().message(), "A command is one line.");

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
            "Error: Parse error at \"\"a\": Invalid token (column 11)");
  EXPECT_TRUE(runs_.empty());
}

TEST_F(CommandRegistryTest, SymbolsAreParseErrors) {
  CommandRegistration on = Register("on", "");
  CommandRegistration eject =
      Register("eject", R"($drive=%ident [":"])", {"drive"});

  EXPECT_EQ(Said(registry_.Run("on [now]")),
            "Error: Parse error at \"[\": Unexpected text after the command "
            "(column 4)");
  EXPECT_EQ(Said(registry_.Run("eject @")),
            "Error: Parse error at \"@\": Expected identifier (column 7)");
  EXPECT_EQ(Said(registry_.Run("eject a;")),
            "Error: Parse error at \";\": Unexpected text after the command "
            "(column 8)");
  EXPECT_EQ(Said(registry_.Run("eject `a`")),
            "Error: Parse error at \"`a`\": Invalid token (column 7)");
  EXPECT_TRUE(runs_.empty());
}

TEST_F(CommandRegistryTest, CommandWithInteger) {
  auto def = std::make_unique<CommandDef>();
  def->name = "core";
  def->args = "$core=%int";
  def->run = [](const CommandArgs& args) -> absl::StatusOr<std::string> {
    return absl::StrCat("core=", args.GetInt("core"));
  };
  CommandRegistration core = registry_.Register(std::move(def));

  EXPECT_EQ(Said(registry_.Run("core 2")), "core=2");
  EXPECT_EQ(Said(registry_.Run("core 10")), "core=10");
  EXPECT_EQ(Said(registry_.Run("core 1A")),
            "Error: Parse error at \"1A\": Expected integer value (column 6)");
  EXPECT_EQ(Said(registry_.Run("core -1")),
            "Error: Parse error at \"-\": Expected integer value (column 6)");
  EXPECT_THAT(Said(registry_.Run("core 99999999999999999999")),
              HasSubstr("Invalid integer"));
  EXPECT_EQ(Said(registry_.Run("core two")),
            "Error: Parse error at \"two\": Expected integer value (column 6)");
}

TEST_F(CommandRegistryTest, IdentifierStartingWithUnderscore) {
  CommandRegistration help = Register("help", "[$command=%ident]", {"command"});

  EXPECT_EQ(Said(registry_.Run("help _Start2")), "help command=[_start2]");
}

TEST_F(CommandRegistryTest, CommandWithText) {
  auto def = std::make_unique<CommandDef>();
  def->name = "mem";
  def->args = R"($where=Text [$core="core" $n=%int])";
  def->run = [](const CommandArgs& args) -> absl::StatusOr<std::string> {
    std::string core;
    if (args.GetItem("n") != nullptr) {
      core = absl::StrCat(args.GetInt("n"));
    }
    return absl::StrCat("where=[", args.GetText("where"), "] core=[", core,
                        "]");
  };
  CommandRegistration mem = registry_.Register(std::move(def));

  EXPECT_EQ(Said(registry_.Run("mem 0:1200")), "where=[0:1200] core=[]");
  EXPECT_EQ(Said(registry_.Run(R"(mem "OZOS.SYS"[Main@Loop+2A] core 2)")),
            R"(where=["OZOS.SYS"[Main@Loop+2A]] core=[2])");
  EXPECT_EQ(Said(registry_.Run(R"(mem ["a""b c.oza":42])")),
            R"(where=[["a""b c.oza":42]] core=[])");
  EXPECT_EQ(Said(registry_.Run("mem [_START#2]")),
            "where=[[_START#2]] core=[]");
  EXPECT_EQ(Said(registry_.Run("mem ff")), "where=[ff] core=[]");

  // A space ends the text.
  EXPECT_EQ(Said(registry_.Run("mem [MAIN] + 2")),
            "Error: Parse error at \"+\": Unexpected text after the command "
            "(column 12)");
  EXPECT_EQ(Said(registry_.Run("mem")).substr(0, 19), "Error: Parse error ");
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
  CommandRegistration log = Register("log", "", {}, {{CtrlKey('L')}});
  CommandRegistration help = Register("help", "[$command=%ident]", {"command"},
                                      {{CtrlKey('H')}, {kKeyF1}});

  EXPECT_EQ(Said(registry_.RunHotKey(CtrlKey('L'))), "log");
  EXPECT_EQ(Said(registry_.RunHotKey(kKeyF1)), "help command=[]");
  EXPECT_EQ(Said(registry_.RunHotKey(CtrlKey('H'))), "help command=[]");
  EXPECT_EQ(registry_.RunHotKey('l'), std::nullopt);
  EXPECT_EQ(registry_.RunHotKey(kKeyF2), std::nullopt);
  EXPECT_THAT(runs_, ElementsAre("log", "help command=[]", "help command=[]"));
}

TEST_F(CommandRegistryTest, HotKeysWithArguments) {
  CommandRegistration area =
      Register("area", "[$area=%ident]", {"area"},
               {{kKeyLeft, "left"}, {kKeyRight, "RIGHT"}, {kKeyDown}});
  EXPECT_EQ(Said(registry_.RunHotKey(kKeyLeft)), "area area=[left]");
  EXPECT_EQ(Said(registry_.RunHotKey(kKeyRight)), "area area=[right]");
  EXPECT_EQ(Said(registry_.RunHotKey(kKeyDown)), "area area=[]");
  EXPECT_EQ(registry_.GetHelp(),
            "area  Runs area. (Left: area left, Right: area RIGHT, Down)");
}

TEST_F(CommandRegistryTest, AlwaysHotKeys) {
  CommandRegistration stop = Register(
      "stop", "", {}, {{.key = kKeyF5, .always = true}, {.key = kKeyF6}});
  EXPECT_TRUE(registry_.IsAlwaysHotKey(kKeyF5));
  EXPECT_FALSE(registry_.IsAlwaysHotKey(kKeyF6));
  EXPECT_FALSE(registry_.IsAlwaysHotKey(kKeyF7));
  EXPECT_EQ(Said(registry_.RunHotKey(kKeyF5)), "stop");

  stop.Reset();
  EXPECT_FALSE(registry_.IsAlwaysHotKey(kKeyF5));
}

TEST_F(CommandRegistryTest, DestroyedRegistrationRemovesCommand) {
  CommandRegistration on = Register("on", "");
  CommandRegistration log = Register("log", "", {}, {{CtrlKey('L')}});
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
        Register("log", "$view=%ident", {"view"}, {{CtrlKey('L')}});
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

// Registers a command named `name` with the hot key `hot_key` in `registry`,
// whose handler runs `run`.
CommandRegistration RegisterHandler(CommandRegistry& registry,
                                    std::string_view name, uint16_t hot_key,
                                    absl::AnyInvocable<void()> run) {
  auto def = std::make_unique<CommandDef>();
  def->name = std::string(name);
  def->usage = std::string(name);
  def->hot_keys = {{hot_key}};
  def->run = [run = std::move(run)](
                 const CommandArgs&) mutable -> absl::StatusOr<std::string> {
    run();
    return std::string();
  };
  return registry.Register(std::move(def));
}

TEST_F(CommandRegistryTest, HandlerCanChangeOtherCommands) {
  CommandRegistration other = Register("other", "");
  CommandRegistration added;
  CommandRegistration changer =
      RegisterHandler(registry_, "changer", CtrlKey('C'), [&] {
        other.Reset();
        added = Register("added", "");
      });
  EXPECT_EQ(Said(registry_.Run("changer")), "");
  EXPECT_EQ(Said(registry_.Run("other")),
            "Error: Unknown command \"other\". Type help to list the "
            "commands.");
  EXPECT_EQ(Said(registry_.Run("added")), "added");
}

TEST_F(CommandRegistryTest, HandlerCanRunCommands) {
  // A command run within its own handler is still running once the inner run
  // returns, so it can't unregister itself after it.
  CommandRegistration inner = Register("inner", "");
  int depth = 0;
  CommandRegistration outer;
  outer = RegisterHandler(registry_, "outer", CtrlKey('O'), [&] {
    ++depth;
    if (depth == 1) {
      EXPECT_EQ(Said(registry_.Run("outer")), "");
    }
    EXPECT_EQ(Said(registry_.Run("inner")), "inner");
  });
  EXPECT_EQ(Said(registry_.Run("outer")), "");
  EXPECT_EQ(depth, 2);
  EXPECT_THAT(runs_, ElementsAre("inner", "inner"));
}

TEST(CommandRegistryDeathTest, CommandCantUnregisterItselfWhileItRuns) {
  EXPECT_DEATH_IF_SUPPORTED(
      {
        CommandRegistry registry;
        CommandRegistration self;
        self = RegisterHandler(registry, "self", CtrlKey('S'),
                               [&self] { self.Reset(); });
        (void)registry.Run("self");
      },
      "A command can't unregister itself while it runs");
  EXPECT_DEATH_IF_SUPPORTED(
      {
        CommandRegistry registry;
        CommandRegistration self;
        self = RegisterHandler(registry, "self", CtrlKey('S'),
                               [&self] { self = CommandRegistration(); });
        (void)registry.RunHotKey(CtrlKey('S'));
      },
      "A command can't unregister itself while it runs");

  // Nor through another command it runs.
  EXPECT_DEATH_IF_SUPPORTED(
      {
        CommandRegistry registry;
        CommandRegistration self;
        CommandRegistration other = RegisterHandler(
            registry, "other", CtrlKey('O'), [&self] { self.Reset(); });
        self = RegisterHandler(registry, "self", CtrlKey('S'),
                               [&registry] { (void)registry.Run("other"); });
        (void)registry.Run("self");
      },
      "A command can't unregister itself while it runs");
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
  CommandRegistration log = Register("log", "", {}, {{CtrlKey('L')}});
  CommandRegistration help = Register("help", "[$command=%ident]", {"command"},
                                      {{CtrlKey('H')}, {kKeyF1}});

  EXPECT_EQ(registry_.GetHelp(),
            "insert <drive> \"<image>\"  Puts the image in the drive.\n"
            "log                       Runs log. (Ctrl+L)\n"
            "help                      Runs help. (Ctrl+H, F1)");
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
                                      {{CtrlKey('H')}, {kKeyF1}});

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

TEST_F(CommandRegistryTest, CompletesCommandNames) {
  CommandRegistration on = Register("on", "");
  CommandRegistration off = Register("off", "");
  CommandRegistration help = Register("help", "");
  EXPECT_EQ(registry_.Complete(""),
            (CommandCompletion{.start = 0, .words = {"help", "off", "on"}}));
  EXPECT_EQ(registry_.Complete("o"),
            (CommandCompletion{.start = 0, .words = {"off", "on"}}));
  EXPECT_EQ(registry_.Complete("  OF"),
            (CommandCompletion{.start = 2, .words = {"off"}}));
  EXPECT_EQ(registry_.Complete("on"),
            (CommandCompletion{.start = 0, .words = {"on"}}));
  EXPECT_EQ(registry_.Complete("x"), (CommandCompletion{.start = 0}));

  // The names' completer, which commands share, reads them as they change.
  const Completer* names = registry_.GetNameCompleter();
  EXPECT_THAT(names->Complete(""), ElementsAre("help", "off", "on"));
  off.Reset();
  CommandRegistration eject = Register("eject", "");
  EXPECT_THAT(names->Complete(""), ElementsAre("eject", "help", "on"));
  EXPECT_THAT(names->Complete("E"), ElementsAre("eject"));
}

TEST_F(CommandRegistryTest, CompletesArguments) {
  const WordCompleter words({"B:", "A:", "\"a b/", "\"a\""});
  CommandRegistration insert = RegisterCompleted("insert", &words);

  // The completer's words for the word, in its order.
  EXPECT_EQ(registry_.Complete("insert "),
            (CommandCompletion{.start = 7,
                               .words = {"B:", "A:", "\"a b/", "\"a\""}}));
  EXPECT_EQ(registry_.Complete("INSERT  a"),
            (CommandCompletion{.start = 8, .words = {"A:"}}));
  EXPECT_THAT(completes_, ElementsAre("[] []", "[] [a]"));

  // The word is after the last space outside a string, in which "" is a
  // quote.
  completes_.clear();
  EXPECT_EQ(registry_.Complete(" insert a: \"a"),
            (CommandCompletion{.start = 11, .words = {"\"a b/", "\"a\""}}));
  EXPECT_EQ(registry_.Complete("insert a: \"a b"),
            (CommandCompletion{.start = 10, .words = {"\"a b/"}}));
  EXPECT_EQ(registry_.Complete("insert \"x\" \"a\"\" \""),
            (CommandCompletion{.start = 11}));
  EXPECT_EQ(registry_.Complete("insert a:\"a"),
            (CommandCompletion{.start = 7}));
  EXPECT_THAT(completes_, ElementsAre("[a:] [\"a]", "[a:] [\"a b]",
                                      "[\"x\"] [\"a\"\" \"]", "[] [a:\"a]"));

  // The arguments before it are split the same way.
  completes_.clear();
  registry_.Complete("insert  \"a \"\"b\"\"\" c:\"x\" y");
  EXPECT_THAT(completes_, ElementsAre("[\"a \"\"b\"\"\"|c:\"x\"] [y]"));
}

TEST_F(CommandRegistryTest, CompletesEndOfWord) {
  const WordCompleter words({"\"a b/", "\"a\""});
  CommandRegistration image = RegisterCompleted("image", &words, /*skip=*/2);

  // The completer is given the end of the word the command asks for, and its
  // words replace only that.
  EXPECT_EQ(registry_.Complete("image a:\"a"),
            (CommandCompletion{.start = 8, .words = {"\"a b/", "\"a\""}}));
  EXPECT_EQ(registry_.Complete("image b:"),
            (CommandCompletion{.start = 8, .words = {"\"a b/", "\"a\""}}));
}

TEST_F(CommandRegistryTest, CompletesNothingWithoutCompleter) {
  CommandRegistration eject = Register("eject", "");
  CommandRegistration drive = RegisterCompleted("drive", nullptr);
  EXPECT_EQ(registry_.Complete("eject "), (CommandCompletion{.start = 6}));
  EXPECT_EQ(registry_.Complete("drive a"), (CommandCompletion{.start = 6}));
  EXPECT_THAT(completes_, ElementsAre("[] [a]"));
  EXPECT_EQ(registry_.Complete("nope a"), (CommandCompletion{.start = 5}));
}

TEST(CompleteFirstArgumentTest, CompletesOnlyTheFirst) {
  const WordCompleter words({"apple", "avocado"});
  CommandRegistry registry;
  auto def = std::make_unique<CommandDef>();
  def->name = "eat";
  def->args = "[$what=Text]";
  def->run = [](const CommandArgs&) -> absl::StatusOr<std::string> {
    return std::string();
  };
  def->complete = std::bind_front(&CompleteFirstArgument, &words);
  CommandRegistration eat = registry.Register(std::move(def));

  CommandCompletion completion = registry.Complete("eat a");
  EXPECT_EQ(completion.start, 4);
  EXPECT_THAT(completion.words, ElementsAre("apple", "avocado"));
  completion = registry.Complete("eat apple a");
  EXPECT_EQ(completion.start, 10);
  EXPECT_THAT(completion.words, IsEmpty());
}

// Completes a line of a command whose completion asks to complete a prefix
// that isn't the end of the word.
void CompleteWithBadPrefix() {
  const WordCompleter words({"a"});
  CommandRegistry registry;
  auto def = std::make_unique<CommandDef>();
  def->name = "bad";
  def->run = [](const CommandArgs&) -> absl::StatusOr<std::string> {
    return std::string();
  };
  def->complete = [&words](absl::Span<const std::string_view>,
                           std::string_view word) -> CompletionRequest {
    return {.completer = &words, .prefix = word.substr(0, 1)};
  };
  CommandRegistration bad = registry.Register(std::move(def));
  registry.Complete("bad ab");
}

TEST(CommandRegistryDeathTest, CompletionPrefixIsEndOfWord) {
  EXPECT_DEATH_IF_SUPPORTED(
      CompleteWithBadPrefix(),
      "asked to complete a prefix that isn't the end of \"ab\"");
}

TEST(CompletionWordsTest, SplitsAtSpacesAndStrings) {
  CompletionWords words = GetCompletionWords("");
  EXPECT_THAT(words.words, ElementsAre(""));
  EXPECT_EQ(words.last_start, 0);
  EXPECT_FALSE(words.last_open);

  words = GetCompletionWords(" bp  set\t\"a\"[x] ");
  EXPECT_THAT(words.words, ElementsAre("bp", "set", "\"a\"[x]", ""));
  EXPECT_EQ(words.last_start, 16);
  EXPECT_FALSE(words.last_open);

  words = GetCompletionWords("insert a:\"my \"\"disks/");
  EXPECT_THAT(words.words, ElementsAre("insert", "a:\"my \"\"disks/"));
  EXPECT_EQ(words.last_start, 7);
  EXPECT_TRUE(words.last_open);

  words = GetCompletionWords("bp set [\"l.oza\":4] ");
  EXPECT_THAT(words.words, ElementsAre("bp", "set", "[\"l.oza\":4]", ""));

  words = GetCompletionWords("\"a\"");
  EXPECT_THAT(words.words, ElementsAre("\"a\""));
  EXPECT_FALSE(words.last_open);
}

}  // namespace
}  // namespace oz3
