// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_APP_STATE_TESTING_H_
#define OZ3_OZZY_APP_APP_STATE_TESTING_H_

#include <memory>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/functional/any_invocable.h"
#include "absl/status/statusor.h"
#include "absl/strings/ascii.h"
#include "absl/strings/str_join.h"
#include "absl/time/time.h"
#include "gb/base/context_builder.h"
#include "gb/file/file_system.h"
#include "gb/game/game_state_machine.h"
#include "gtest/gtest.h"
#include "oz3/disk/faulty_file_protocol.h"
#include "oz3/ozzy/app/app_state_context.h"
#include "oz3/ozzy/app/break_state.h"
#include "oz3/ozzy/app/debug_target.h"
#include "oz3/ozzy/app/machine_view.h"
#include "oz3/ozzy/app/off_state.h"
#include "oz3/ozzy/app/on_state.h"
#include "oz3/ozzy/app/ozzy_host.h"
#include "oz3/ozzy/app/panel.h"
#include "oz3/ozzy/app/run_state.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/machine/ozzy_settings.h"
#include "oz3/ozzy/machine/ozzy_testing.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_testing.h"

namespace oz3 {

// The image of drive A: in the tests that give the Ozzy one.
inline constexpr std::string_view kStateTestImagePath = "mem:/a.ozd";

// Restarts.
inline constexpr std::string_view kStateTestRestart = R"---(
    .STACK 0
    OUT.ID 0, 2
    HALT
)---";

// Shuts down with the exit code -3.
inline constexpr std::string_view kStateTestShutDownWithMinus3 = R"---(
    .STACK 0
    OUT.ID 0, 0FFFD0001h
    HALT
)---";

// Asks the debug port to break core `%d`, then halts.
inline constexpr std::string_view kStateTestBreakCore = R"---(
    .STACK 16
        MVQ R1, %d
    start:
        OUTS.ID 5, 00010003h
        JC NS, start
    core:
        OUTS.IW 5, R1
        JC NS, core
    wait:
        TSTP.I 5
        JC S, wait
        HALT
)---";

// Asks the debug port to break core 0, then calls a function, and loops. Core 0
// stops at 100Bh, steps to 100Dh, 100Fh (MVQ R0, 1), and 1010h (CALL), whose
// function is at 1015h, and returns to 1012h (MVQ R0, 2), before the loop at
// 1013h.
inline constexpr std::string_view kStateTestBreakThenCall = R"---(
    .STACK 16
        MVQ R1, 0
    start:
        OUTS.ID 5, 00010003h
        JC NS, start
    core:
        OUTS.IW 5, R1
        JC NS, core
    wait:
        TSTP.I 5
        JC S, wait
        MVQ R0, 1
        CALL function
        MVQ R0, 2
    loop:
        JP loop
    function:
        MVQ R2, 3
        MVQ R2, 4
        RET
)---";

// Tests of the app's states, on a state machine whose context the test fills
// with what the app's would hold, on a host whose file system is in memory,
// and whose files can be made to fail.
class AppStateTest : public ::testing::Test {
 protected:
  AppStateTest() {
    auto protocol = std::make_unique<FaultyFileProtocol>();
    protocol_ = protocol.get();
    file_system_.Register(std::move(protocol), "mem");
    file_system_.SetDefaultProtocol("mem");
  }

  // Creates the host, with `settings`, and the state machine, with no state
  // active.
  void CreateStates(OzzySettings settings = {}) {
    // A second call replaces what the first made, the views before the host.
    states_.reset();
    debugger_views_.reset();
    absl::StatusOr<std::unique_ptr<OzzyHost>> host = OzzyHost::Create(
        std::move(settings),
        gb::ContextBuilder().SetPtr<gb::FileSystem>(&file_system_).Build());
    ASSERT_TRUE(host.ok()) << host.status();
    host_ = *std::move(host);
    debugger_views_ = std::make_unique<DebuggerViews>(
        panel_.GetViews(), panel_.GetCommands(), &debug_target_,
        host_->GetDebugger(), host_->GetSourceFiles());
    states_ = gb::GameStateMachine::Create(
        gb::ContextBuilder()
            .SetPtr<OzzyHost>(host_.get())
            .SetPtr<Panel>(&panel_)
            .SetPtr<CommandRegistry>(panel_.GetCommands())
            .SetPtr<LogView>(panel_.GetLog())
            .SetPtr<MachineView>(&machine_view_)
            .SetPtr<OzzyAppStats>(&stats_)
            .SetPtr<OzzySpeed>(&speed_)
            .SetPtr<OzzyStatusPart>(&status_part_)
            .SetPtr<DebuggerViews>(debugger_views_.get())
            .SetPtr<OzzyPowerOnCallback>(&power_on_callback_)
            .Build());
    states_->Register<OffState>();
    states_->Register<OnState>();
    states_->Register<RunState>();
    states_->Register<BreakState>();
  }

  // Creates the host with drive A: holding kStateTestImagePath, and the state
  // machine.
  void CreateStatesWithDrive() {
    MakeTestImage(&file_system_, kStateTestImagePath);
    OzzySettings settings;
    settings.drives.push_back({.image = std::string(kStateTestImagePath)});
    CreateStates(std::move(settings));
  }

  // Enters `StateType` at the top, in an update of no time, as the app does.
  template <typename StateType>
  void Enter() {
    ASSERT_TRUE(states_->ChangeState(gb::kNoGameStateId,
                                     gb::GetGameStateId<StateType>()));
    states_->Update(absl::ZeroDuration());
  }

  // Returns whether `StateType` is active.
  template <typename StateType>
  bool IsActive() const {
    return states_->IsActive<StateType>();
  }

  // Runs `line` as the panel does, expecting it to succeed, and returns what
  // it said.
  std::string Run(std::string_view line) {
    absl::StatusOr<std::string> result = panel_.GetCommands()->Run(line);
    EXPECT_TRUE(result.ok()) << line << ": " << result.status();
    return result.ok() ? *std::move(result) : std::string();
  }

  // Runs `line` as the panel does, expecting it to fail, and returns its
  // error's message.
  std::string RunError(std::string_view line) {
    absl::StatusOr<std::string> result = panel_.GetCommands()->Run(line);
    EXPECT_FALSE(result.ok()) << line;
    return std::string(result.status().message());
  }

  // Returns the view named `name`, or null if it isn't in the panel.
  View* FindView(std::string_view name) {
    return oz3::FindView(*panel_.GetViews(), name);
  }

  // Returns whether `name` is a command now.
  bool HasCommand(std::string_view name) {
    return panel_.GetCommands()->GetHelp(name).ok();
  }

  // Returns the log's lines, oldest first.
  std::vector<std::string> GetLog() {
    std::vector<std::string> lines;
    for (const std::string& row :
         GetRows(panel_.GetLog()->GetText({.columns = 120, .rows = 30}))) {
      const std::string_view line = absl::StripTrailingAsciiWhitespace(row);
      if (!line.empty()) {
        lines.emplace_back(line);
      }
    }
    return lines;
  }

  // Returns the machine view's text, a line a row, which says when no Ozzy is
  // attached.
  std::string GetMachineText() {
    return absl::StrJoin(
        GetRows(machine_view_.GetText({.columns = 80, .rows = 25})), "\n");
  }

  // Called at each power on, after it is counted.
  absl::AnyInvocable<void(Ozzy& ozzy)> on_power_on_;
  int power_on_count_ = 0;

  gb::FileSystem file_system_;
  FaultyFileProtocol* protocol_ = nullptr;  // Owned by file_system_.
  DebugTarget debug_target_;
  MachineView machine_view_{&debug_target_};
  Panel panel_{&machine_view_};
  OzzyAppStats stats_;
  OzzySpeed speed_;
  OzzyStatusPart status_part_;
  OzzyPowerOnCallback power_on_callback_ = [this](Ozzy& ozzy) {
    ++power_on_count_;
    if (on_power_on_ != nullptr) {
      on_power_on_(ozzy);
    }
  };
  std::unique_ptr<OzzyHost> host_;
  std::unique_ptr<DebuggerViews> debugger_views_;  // Created with the host.
  std::unique_ptr<gb::GameStateMachine> states_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_APP_STATE_TESTING_H_
