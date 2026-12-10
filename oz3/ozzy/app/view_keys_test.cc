// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/view_keys.h"

#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

#include "absl/status/statusor.h"
#include "absl/strings/str_cat.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/ui/command_registry.h"
#include "oz3/ozzy/ui/keys.h"

namespace oz3 {
namespace {

using ::testing::ElementsAre;

constexpr ViewKeys kViewKeys[] = {
    {.view = "both", .focus_key = CtrlKey('B'), .view_key = kKeyF2},
    {.view = "focus", .focus_key = CtrlKey('F')},
    {.view = "view", .view_key = kKeyF3},
};

class ViewKeysTest : public ::testing::Test {
 protected:
  // Registers `focus` and `view`, each of which adds the line it ran to
  // `ran_`.
  void RegisterCommands() {
    for (const std::string_view name : {kFocusCommand, kViewCommand}) {
      registrations_.push_back(commands_.Register(std::make_unique<CommandDef>(
          CommandDef{.name = std::string(name),
                     .args = "[$view=%ident]",
                     .run = [this, name](const CommandArgs& args)
                         -> absl::StatusOr<std::string> {
                       ran_.push_back(
                           absl::StrCat(name, " ", args.GetString("view")));
                       return std::string();
                     }})));
    }
  }

  CommandRegistry commands_;
  std::vector<std::string> ran_;
  std::vector<CommandRegistration> registrations_;
};

TEST_F(ViewKeysTest, KeysRunFocusAndView) {
  RegisterCommands();
  std::vector<HotKeyRegistration> keys = AddViewKeys(&commands_, kViewKeys);
  for (const uint16_t key : {CtrlKey('B'), kKeyF2, CtrlKey('F'), kKeyF3}) {
    EXPECT_TRUE(commands_.RunHotKey(key).has_value());
  }
  EXPECT_THAT(
      ran_, ElementsAre("focus both", "view both", "focus focus", "view view"));
}

TEST_F(ViewKeysTest, KeysAddedBeforeTheCommandsAreRegistered) {
  std::vector<HotKeyRegistration> keys = AddViewKeys(&commands_, kViewKeys);
  EXPECT_EQ(commands_.RunHotKey(CtrlKey('B')), std::nullopt);
  RegisterCommands();
  EXPECT_TRUE(commands_.RunHotKey(CtrlKey('B')).has_value());
  EXPECT_THAT(ran_, ElementsAre("focus both"));
}

TEST_F(ViewKeysTest, KeysRemovedWithTheirRegistrations) {
  RegisterCommands();
  {
    std::vector<HotKeyRegistration> keys = AddViewKeys(&commands_, kViewKeys);
  }
  EXPECT_EQ(commands_.RunHotKey(CtrlKey('B')), std::nullopt);
  EXPECT_EQ(commands_.RunHotKey(kKeyF3), std::nullopt);
}

}  // namespace
}  // namespace oz3
