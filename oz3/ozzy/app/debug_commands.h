// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_DEBUG_COMMANDS_H_
#define OZ3_OZZY_APP_DEBUG_COMMANDS_H_

#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

#include "absl/status/statusor.h"
#include "absl/types/span.h"
#include "oz3/debugger/debug_location.h"
#include "oz3/debugger/debugger.h"
#include "oz3/ozzy/app/choice_view.h"
#include "oz3/ozzy/app/debugger_views.h"
#include "oz3/ozzy/app/ozzy_host.h"
#include "oz3/ozzy/app/panel.h"
#include "oz3/ozzy/ui/command_registry.h"
#include "oz3/ozzy/ui/completer.h"

namespace oz3 {

//==============================================================================
// DebugCommands
//==============================================================================

// The commands of a host's debugger, `bp` for its breakpoints, `module` for
// its modules, `mem` for the memory view, and `code` for the code view,
// registered while this lives, with any choice `mem` asks for open until it is
// made or this is destroyed. Its owner keeps it while the host's Ozzy is on.
// `bp` completes its actions, the breakpoints' ids, and the cores after `set`'s
// location, and `module` its actions.
class DebugCommands final {
 public:
  // Registers the commands in the panel's commands. The host's Ozzy must be
  // on, and `host`, `debugger_views`, and `panel` must outlive this.
  DebugCommands(OzzyHost* host, DebuggerViews* debugger_views, Panel* panel);

  DebugCommands(const DebugCommands&) = delete;
  DebugCommands& operator=(const DebugCommands&) = delete;
  ~DebugCommands() = default;

 private:
  //----------------------------------------------------------------------------
  // Implementation
  //----------------------------------------------------------------------------

  // Returns the location the command's `where` argument writes, or the error
  // for the user.
  absl::StatusOr<DebugLocation> GetLocation(const CommandArgs& args) const;

  // Returns every address `location` is at (see Debugger::Resolve), or the
  // error for the user if it isn't valid.
  absl::StatusOr<std::vector<DebugAddress>> Resolve(
      const DebugLocation& location) const;

  // Returns the error for the user for `location`, which is at `addresses`,
  // several places, listing them.
  absl::Status SeveralPlacesError(
      const DebugLocation& location,
      const std::vector<DebugAddress>& addresses) const;

  // Returns the location the command's `where` argument writes, where a label
  // alone, as the views write it (LOOP or LOOP+2), is that label in any module
  // ([LOOP]), or the error for the user.
  absl::StatusOr<DebugLocation> GetLabelOrLocation(
      const CommandArgs& args) const;

  // Returns every address `location` is at, as Debugger::Resolve does, but for
  // a relative location that names no module and is in the module of the code
  // view's selected line, which is at its places in that module only. Returns
  // the error for the user if it isn't valid.
  absl::StatusOr<std::vector<DebugAddress>> ResolvePreferringCode(
      const DebugLocation& location) const;

  // Shows memory from `address`, the place chosen in `mem`'s choice, in the
  // memory view, or the error for the user.
  void ShowChosenMemory(DebugAddress address);

  // Returns the location the command's `where` argument writes, or without
  // one, the code view's selected line, or the error for the user.
  absl::StatusOr<DebugLocation> GetLocationOrSelected(
      const CommandArgs& args) const;

  // Returns the one address the command's `where` argument is at, or the error
  // for the user if it isn't a valid location, or is in several places or in
  // no module.
  absl::StatusOr<DebugAddress> GetLoadedAddress(const CommandArgs& args) const;

  // Validates that `location` is at one address at most, and returns it, or
  // none if it is in no module. Returns the error for the user if it isn't
  // valid, or is in several places, listing them.
  absl::StatusOr<std::optional<DebugAddress>> ValidateOneAddress(
      const DebugLocation& location) const;

  // Returns the ids of the breakpoints at the one address `location` is at,
  // however they were written, or if it is in no module, those written as it
  // is, in any case. Returns the error for the user if it isn't valid, or is in
  // several places.
  absl::StatusOr<std::vector<int>> FindBreakpointsAt(
      const DebugLocation& location) const;

  // Returns the ids of the breakpoints the command's `id` or `all` argument
  // names, or the error for the user if there is no such breakpoint.
  absl::StatusOr<std::vector<int>> GetBreakpointIds(
      const CommandArgs& args) const;

  // Adds a breakpoint at `location` on `cores`, and returns what `bp set`
  // says.
  absl::StatusOr<std::string> AddBreakpoint(DebugLocation location,
                                            std::optional<uint8_t> cores);

  // Removes the breakpoints `ids`, and returns what a command says of it,
  // which says there are none if `ids` is empty.
  std::string ClearBreakpoints(const std::vector<int>& ids);

  // Enables or disables the breakpoints `ids`, and returns what a command says
  // of it, which says there are none if `ids` is empty.
  std::string EnableBreakpoints(const std::vector<int>& ids, bool enabled);

  // `bp`'s completion (see CommandDef): its actions, then the breakpoints' ids
  // after `clear`, `enable`, and `disable`, or the cores after `set`'s
  // location.
  CompletionRequest CompleteBp(absl::Span<const std::string_view> args,
                               std::string_view word) const;

  //----------------------------------------------------------------------------
  // Commands
  //----------------------------------------------------------------------------

  absl::StatusOr<std::string> RunBp(const CommandArgs& args);
  absl::StatusOr<std::string> RunBpSet(const CommandArgs& args);
  absl::StatusOr<std::string> RunBpClear(const CommandArgs& args);
  absl::StatusOr<std::string> RunBpToggle(const CommandArgs& args);
  absl::StatusOr<std::string> RunBpEnable(const CommandArgs& args,
                                          bool enabled);
  absl::StatusOr<std::string> RunBpSwitch(const CommandArgs& args);
  absl::StatusOr<std::string> RunBpList();
  absl::StatusOr<std::string> RunModule(const CommandArgs& args);
  absl::StatusOr<std::string> RunModuleList();
  absl::StatusOr<std::string> RunModuleMap(const CommandArgs& args);
  absl::StatusOr<std::string> RunMem(const CommandArgs& args);
  absl::StatusOr<std::string> RunCode(const CommandArgs& args);

  OzzyHost* const host_;
  DebuggerViews* const debugger_views_;
  Panel* const panel_;
  Debugger* const debugger_;

  // What the commands complete to (see CompleteBp).
  const WordCompleter bp_actions_;
  const WordCompleter breakpoint_ids_;
  const WordCompleter bp_set_words_;
  const WordCompleter module_actions_;

  std::vector<CommandRegistration> registrations_;

  // The choice of where `mem` shows memory from, while it is open.
  ChoiceHandle mem_choice_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_DEBUG_COMMANDS_H_
