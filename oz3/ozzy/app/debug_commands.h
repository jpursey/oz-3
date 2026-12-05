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

#include "absl/functional/any_invocable.h"
#include "absl/status/statusor.h"
#include "oz3/debugger/debug_location.h"
#include "oz3/debugger/debugger.h"
#include "oz3/ozzy/app/ozzy_host.h"
#include "oz3/ozzy/ui/command_registry.h"

namespace oz3 {

//==============================================================================
// Locations
//
// How the debugger's commands read a location, for any command that takes one.
//==============================================================================

// Returns the location `text` writes (see ParseLocation), or the error for the
// user.
absl::StatusOr<DebugLocation> ParseCommandLocation(std::string_view text);

// Returns the one address `location` is at in `debugger`'s modules, or nullopt
// if it is in none. Returns the error for the user if it isn't valid, or is in
// several places, listing them.
absl::StatusOr<std::optional<DebugAddress>> ResolveOneAddress(
    const Debugger& debugger, const DebugLocation& location);

//==============================================================================
// DebugCommands
//==============================================================================

// Returns the code view's selected line, as a location, or the error for the
// user if there is none.
using SelectedLocationCallback =
    absl::AnyInvocable<absl::StatusOr<DebugLocation>()>;

// The commands of a host's debugger that are there whenever its Ozzy is on,
// registered while this lives: `bp`, which sets, clears, enables, disables,
// and lists breakpoints, and `module`, which lists the modules and gives one a
// map. Each is one command whose first argument is the thing to do.
//
// A location is written as the debugger's text functions read it (see
// ParseLocation), with nothing between its parts. A command that acts on the
// breakpoints at one address (`bp toggle` and `bp switch`) fails if its
// location is in several places, listing them, and acts on the pending
// breakpoints written as it is if it is in none. Without a location, each acts
// at the code view's selected line, which F9 and Ctrl+F9 do in break mode.
class DebugCommands final {
 public:
  // Registers the commands in `commands`. The host's Ozzy must be on, and
  // `host` and `commands` must outlive this. `show_log` is called when a
  // command lists something, so the log it is added to can be seen, and
  // `get_selected_location` when one acts at the code view's selected line.
  DebugCommands(OzzyHost* host, CommandRegistry* commands,
                absl::AnyInvocable<void()> show_log,
                SelectedLocationCallback get_selected_location);

  DebugCommands(const DebugCommands&) = delete;
  DebugCommands& operator=(const DebugCommands&) = delete;
  ~DebugCommands() = default;

  // Sets whether the app is in break mode, where F9 and Ctrl+F9 run `bp
  // toggle` and `bp switch` at the code view's selected line. Outside it, the
  // keys aren't the commands', so they reach the Ozzy. It must not be called
  // from a command.
  void SetBreakMode(bool in_break_mode);

 private:
  //----------------------------------------------------------------------------
  // Implementation
  //----------------------------------------------------------------------------

  // Registers `bp`, again if it is registered, with F9 and Ctrl+F9 if
  // `with_keys`.
  void RegisterBp(bool with_keys);

  // Returns the location the command's `where` argument writes, or the error
  // for the user.
  absl::StatusOr<DebugLocation> GetLocation(const CommandArgs& args) const;

  // Returns the location the command's `where` argument writes, or if it has
  // none, the code view's selected line, or the error for the user.
  absl::StatusOr<DebugLocation> GetLocationOrSelected(const CommandArgs& args);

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

  // Removes the breakpoints `ids`, and returns what a command says of it.
  std::string ClearBreakpoints(const std::vector<int>& ids);

  // Enables or disables the breakpoints `ids`, and returns what a command says
  // of it.
  std::string EnableBreakpoints(const std::vector<int>& ids, bool enabled);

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

  OzzyHost* const host_;
  Debugger* const debugger_;
  absl::AnyInvocable<void()> show_log_;
  SelectedLocationCallback get_selected_location_;
  CommandRegistry* const commands_;
  CommandRegistration bp_registration_;
  std::vector<CommandRegistration> registrations_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_DEBUG_COMMANDS_H_
