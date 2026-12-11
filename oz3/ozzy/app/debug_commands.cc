// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/debug_commands.h"

#include <cstdint>
#include <functional>
#include <limits>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/algorithm/container.h"
#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "absl/strings/match.h"
#include "absl/strings/str_cat.h"
#include "absl/strings/str_format.h"
#include "absl/strings/str_join.h"
#include "absl/strings/str_replace.h"
#include "oz3/core/core_types.h"
#include "oz3/core/processor.h"
#include "oz3/debugger/debug_text.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/machine/ozzy.h"

namespace oz3 {

namespace {

// The hot keys of `bp toggle` and `bp switch` at the code view's selected line.
constexpr uint16_t kBpToggleKey = kKeyF9;
constexpr uint16_t kBpSwitchKey = kKeyF9 | kKeyCtrl;

//==============================================================================
// Grammar
//==============================================================================

// The arguments of `bp`: what to do, then its arguments.
constexpr std::string_view kBpArgs = R"(
  ($action="set" $where=Text:"Expected a location"
       [("core" $core=%int:"Expected a core" | $all="all")] |
   $action=("clear" | "enable" | "disable")
       ($id=%int | $all="all"):"Expected a breakpoint's id, or all" |
   $action=("toggle" | "switch") [$where=Text] |
   $action="list"
  ):"Expected set, clear, toggle, enable, disable, switch, or list"
)";

// The arguments of `module`: what to do, then its arguments.
constexpr std::string_view kModuleArgs = R"(
  ($action="list" |
   $action="map"
       $name=%string:"Expected the module's name, in double quotes"
       $map=%string:"Expected the map's path, in double quotes"
  ):"Expected list or map"
)";

//==============================================================================
// Text
//==============================================================================

// The error a command returns for the user.
absl::Status CommandError(std::string_view message) {
  return absl::FailedPreconditionError(message);
}

// Returns `cores`, a bit for each core index, for the user: "all cores",
// "core 2", "cores 0, 2", or "no cores".
std::string DescribeCores(uint8_t cores) {
  if (cores == kAllCores) {
    return "all cores";
  }
  if (cores == 0) {
    return "no cores";
  }
  std::vector<int> indexes;
  for (int core = 0; core < kMaxCores; ++core) {
    if ((cores & (1 << core)) != 0) {
      indexes.push_back(core);
    }
  }
  if (indexes.size() == 1) {
    return absl::StrCat("core ", indexes.front());
  }
  return absl::StrCat("cores ", absl::StrJoin(indexes, ", "));
}

// Returns `ids` for the user: "breakpoint 2", or "breakpoints 1, 2".
std::string NameBreakpoints(const std::vector<int>& ids) {
  if (ids.size() == 1) {
    return absl::StrCat("breakpoint ", ids.front());
  }
  return absl::StrCat("breakpoints ", absl::StrJoin(ids, ", "));
}

// Returns `breakpoint` for the user, as `bp list` writes it: its id, where it
// was set, its cores if it was given them, and whether it is set, pending, or
// disabled (`3: ["main.oza":12], core 1, set at 2:1012`).
std::string DescribeBreakpoint(const DebugBreakpoint& breakpoint) {
  std::string text =
      absl::StrCat(breakpoint.id, ": ", FormatLocation(breakpoint.location));
  if (breakpoint.cores.has_value()) {
    absl::StrAppend(&text, ", ", DescribeCores(*breakpoint.cores));
  }
  if (breakpoint.addresses.empty()) {
    absl::StrAppend(&text, ", pending");
    if (!breakpoint.enabled) {
      absl::StrAppend(&text, ", disabled");
    }
    return text;
  }
  const std::string_view state = breakpoint.enabled ? "set" : "disabled";
  absl::StrAppend(&text, ", ", state, " at ",
                  absl::StrJoin(breakpoint.addresses, ", ",
                                [](std::string* out, DebugAddress address) {
                                  absl::StrAppend(out, FormatLocation(address));
                                }));
  return text;
}

// Returns breakpoint `id` of `debugger`, or nullopt if there is none.
std::optional<DebugBreakpoint> FindBreakpoint(const Debugger& debugger,
                                              int id) {
  for (DebugBreakpoint& breakpoint : debugger.GetBreakpoints()) {
    if (breakpoint.id == id) {
      return std::move(breakpoint);
    }
  }
  return std::nullopt;
}

// Returns `segment` for the user, as the words it covers ("2:1000-101F").
std::string DescribeSegment(const DebugSegment& segment) {
  return absl::StrFormat("%X:%04X-%04X", segment.bank, segment.address,
                         segment.address + segment.size - 1);
}

}  // namespace

//==============================================================================
// DebugCommands
//==============================================================================

DebugCommands::DebugCommands(OzzyHost* host, DebuggerViews* debugger_views,
                             CommandRegistry* commands)
    : host_(host),
      debugger_views_(debugger_views),
      debugger_(host->GetDebugger()) {
  registrations_.push_back(commands->Register(std::make_unique<CommandDef>(
      CommandDef{.name = "bp",
                 .args = std::string(kBpArgs),
                 .usage = "bp <action> ...",
                 .summary = "Breakpoints: set, clear, toggle, enable, "
                            "disable, switch, or list.",
                 .description =
                     "bp set <location> [core <n> | all]: Sets a breakpoint, "
                     "on its module's cores, one core, or all.\n"
                     "bp clear <id> | all: Clears a breakpoint, or all of "
                     "them.\n"
                     "bp toggle [<location>]: Sets a breakpoint, or clears "
                     "those at the location's address, or at the code view's "
                     "selected line without one.\n"
                     "bp enable <id> | all: Enables a breakpoint, or all of "
                     "them.\n"
                     "bp disable <id> | all: Disables a breakpoint, or all of "
                     "them, keeping it to enable again.\n"
                     "bp switch [<location>]: Disables the breakpoints at the "
                     "location's address, or at the code view's selected "
                     "line without one, or enables them if all are "
                     "disabled.\n"
                     "bp list: Lists the breakpoints, and whether each is "
                     "set, pending, or disabled.",
                 .hot_keys = {{.key = kBpToggleKey, .args = "toggle"},
                              {.key = kBpSwitchKey, .args = "switch"}},
                 .run = std::bind_front(&DebugCommands::RunBp, this)})));
  registrations_.push_back(commands->Register(std::make_unique<CommandDef>(
      CommandDef{.name = "module",
                 .args = std::string(kModuleArgs),
                 .usage = "module <action> ...",
                 .summary = "Modules: list, or give one a map.",
                 .description =
                     "module list: Lists the modules: their ids, names, "
                     "cores, segments, and whether each has a map.\n"
                     "module map \"<name>\" \"<map>\": Gives the modules of "
                     "that name the map file on the host, now and whenever "
                     "one loads. The name is written as in a location, and "
                     "the map as an image is.",
                 .run = std::bind_front(&DebugCommands::RunModule, this)})));
  registrations_.push_back(commands->Register(std::make_unique<CommandDef>(
      CommandDef{.name = "mem",
                 .args = "$where=Text",
                 .usage = "mem <location>",
                 .summary = "Shows memory from a location in the memory view.",
                 .description =
                     "It needs a stop. While the view has focus, Up and Down "
                     "scroll it a row, PageUp and PageDown a page, Ctrl+Up "
                     "and Ctrl+Down a memory page (1000h words), Ctrl+PageUp "
                     "and Ctrl+PageDown to the previous and next memory page "
                     "boundary, Ctrl+Left and Ctrl+Right go to the previous "
                     "and next bank, Shift+Left and Shift+Right move it by a "
                     "word, Home goes back to the location, and L hides and "
                     "shows the labels. C, D, E, S, and F go to where the "
                     "current core's BC, BD, BE, SP, and FP point.",
                 .run = std::bind_front(&DebugCommands::RunMem, this)})));
  registrations_.push_back(commands->Register(std::make_unique<CommandDef>(
      CommandDef{.name = "code",
                 .args = "$where=Text",
                 .usage = "code <location>",
                 .summary = "Shows a location in the code view.",
                 .description =
                     "It shows the location's source line whether or not the "
                     "Ozzy is stopped, and code with no source as "
                     "disassembly at a stop, or as a line saying so while the "
                     "Ozzy runs.",
                 .run = std::bind_front(&DebugCommands::RunCode, this)})));
}

//------------------------------------------------------------------------------
// Implementation
//------------------------------------------------------------------------------

absl::StatusOr<DebugLocation> DebugCommands::GetLocation(
    const CommandArgs& args) const {
  const std::string_view text = args.GetText("where");
  absl::StatusOr<DebugLocation> location = ParseLocation(text);
  if (!location.ok()) {
    return CommandError(
        absl::StrCat(text, " isn't a location: ", location.status().message()));
  }
  return location;
}

absl::StatusOr<DebugLocation> DebugCommands::GetLocationOrSelected(
    const CommandArgs& args) const {
  if (args.GetItem("where") == nullptr) {
    return debugger_views_->GetSelectedCode();
  }
  return GetLocation(args);
}

absl::StatusOr<DebugAddress> DebugCommands::GetLoadedAddress(
    const CommandArgs& args) const {
  absl::StatusOr<DebugLocation> location = GetLocation(args);
  if (!location.ok()) {
    return location.status();
  }
  absl::StatusOr<std::optional<DebugAddress>> address =
      ValidateOneAddress(*location);
  if (!address.ok()) {
    return address.status();
  }
  if (!address->has_value()) {
    return CommandError(
        absl::StrCat("No module has ", FormatLocation(*location), "."));
  }
  return **address;
}

absl::StatusOr<std::optional<DebugAddress>> DebugCommands::ValidateOneAddress(
    const DebugLocation& location) const {
  absl::StatusOr<std::vector<DebugAddress>> addresses =
      debugger_->Resolve(location);
  if (!addresses.ok()) {
    return CommandError(addresses.status().message());
  }
  if (addresses->size() > 1) {
    return CommandError(absl::StrCat(
        FormatLocation(location), " is in several places: ",
        absl::StrJoin(*addresses, ", ",
                      [this](std::string* out, DebugAddress address) {
                        absl::StrAppend(out,
                                        DescribeAddress(*debugger_, address));
                      }),
        ". Name its module, or give an address."));
  }
  if (addresses->empty()) {
    return std::nullopt;
  }
  return addresses->front();
}

absl::StatusOr<std::vector<int>> DebugCommands::FindBreakpointsAt(
    const DebugLocation& location) const {
  absl::StatusOr<std::optional<DebugAddress>> address =
      ValidateOneAddress(location);
  if (!address.ok()) {
    return address.status();
  }
  if (address->has_value()) {
    return debugger_->FindBreakpoints(**address);
  }

  // A location in no module has only the pending breakpoints written as it is,
  // in any case, as its names are matched.
  const std::string text = FormatLocation(location);
  std::vector<int> ids;
  for (const DebugBreakpoint& breakpoint : debugger_->GetBreakpoints()) {
    if (absl::EqualsIgnoreCase(FormatLocation(breakpoint.location), text)) {
      ids.push_back(breakpoint.id);
    }
  }
  return ids;
}

absl::StatusOr<std::vector<int>> DebugCommands::GetBreakpointIds(
    const CommandArgs& args) const {
  std::vector<int> ids;
  if (args.GetItem("all") != nullptr) {
    for (const DebugBreakpoint& breakpoint : debugger_->GetBreakpoints()) {
      ids.push_back(breakpoint.id);
    }
    return ids;
  }
  const int64_t id = args.GetInt("id");
  if (id > std::numeric_limits<int>::max() ||
      !FindBreakpoint(*debugger_, static_cast<int>(id)).has_value()) {
    return CommandError(absl::StrCat("There is no breakpoint ", id, "."));
  }
  ids.push_back(static_cast<int>(id));
  return ids;
}

absl::StatusOr<std::string> DebugCommands::AddBreakpoint(
    DebugLocation location, std::optional<uint8_t> cores) {
  absl::StatusOr<int> id = debugger_->AddBreakpoint(std::move(location), cores);
  if (!id.ok()) {
    return CommandError(id.status().message());
  }
  return absl::StrCat(
      "Breakpoint ", DescribeBreakpoint(*FindBreakpoint(*debugger_, *id)), ".");
}

std::string DebugCommands::ClearBreakpoints(const std::vector<int>& ids) {
  if (ids.empty()) {
    return "There are no breakpoints.";
  }
  for (const int id : ids) {
    debugger_->RemoveBreakpoint(id);
  }
  return absl::StrCat("Cleared ", NameBreakpoints(ids), ".");
}

std::string DebugCommands::EnableBreakpoints(const std::vector<int>& ids,
                                             bool enabled) {
  if (ids.empty()) {
    return "There are no breakpoints.";
  }
  for (const int id : ids) {
    debugger_->EnableBreakpoint(id, enabled);
  }
  const std::string_view verb = enabled ? "Enabled " : "Disabled ";
  return absl::StrCat(verb, NameBreakpoints(ids), ".");
}

//------------------------------------------------------------------------------
// Commands
//------------------------------------------------------------------------------

absl::StatusOr<std::string> DebugCommands::RunBp(const CommandArgs& args) {
  const std::string_view action = args.GetString("action");
  if (action == "set") {
    return RunBpSet(args);
  }
  if (action == "clear") {
    return RunBpClear(args);
  }
  if (action == "toggle") {
    return RunBpToggle(args);
  }
  if (action == "enable") {
    return RunBpEnable(args, true);
  }
  if (action == "disable") {
    return RunBpEnable(args, false);
  }
  if (action == "switch") {
    return RunBpSwitch(args);
  }
  return RunBpList();
}

absl::StatusOr<std::string> DebugCommands::RunBpSet(const CommandArgs& args) {
  absl::StatusOr<DebugLocation> location = GetLocation(args);
  if (!location.ok()) {
    return location.status();
  }
  std::optional<uint8_t> cores;
  if (args.GetItem("all") != nullptr) {
    cores = kAllCores;
  } else if (args.GetItem("core") != nullptr) {
    // A restart that failed leaves the Ozzy off until the state changes.
    Ozzy* const ozzy = host_->GetOzzy();
    if (ozzy == nullptr) {
      return CommandError("The Ozzy is off.");
    }
    const int64_t core = args.GetInt("core");
    const int count = ozzy->GetProcessor()->GetNumCores();
    if (core >= count) {
      return CommandError(absl::StrFormat(
          "%d isn't a core. The Ozzy's cores are 0 to %d.", core, count - 1));
    }
    cores = static_cast<uint8_t>(1 << core);
  }
  return AddBreakpoint(*std::move(location), cores);
}

absl::StatusOr<std::string> DebugCommands::RunBpClear(const CommandArgs& args) {
  absl::StatusOr<std::vector<int>> ids = GetBreakpointIds(args);
  if (!ids.ok()) {
    return ids.status();
  }
  return ClearBreakpoints(*ids);
}

absl::StatusOr<std::string> DebugCommands::RunBpToggle(
    const CommandArgs& args) {
  absl::StatusOr<DebugLocation> location = GetLocationOrSelected(args);
  if (!location.ok()) {
    return location.status();
  }
  absl::StatusOr<std::vector<int>> ids = FindBreakpointsAt(*location);
  if (!ids.ok()) {
    return ids.status();
  }
  if (ids->empty()) {
    return AddBreakpoint(*std::move(location), std::nullopt);
  }
  return ClearBreakpoints(*ids);
}

absl::StatusOr<std::string> DebugCommands::RunBpEnable(const CommandArgs& args,
                                                       bool enabled) {
  absl::StatusOr<std::vector<int>> ids = GetBreakpointIds(args);
  if (!ids.ok()) {
    return ids.status();
  }
  return EnableBreakpoints(*ids, enabled);
}

absl::StatusOr<std::string> DebugCommands::RunBpSwitch(
    const CommandArgs& args) {
  absl::StatusOr<DebugLocation> location = GetLocationOrSelected(args);
  if (!location.ok()) {
    return location.status();
  }
  absl::StatusOr<std::vector<int>> ids = FindBreakpointsAt(*location);
  if (!ids.ok()) {
    return ids.status();
  }
  if (ids->empty()) {
    return CommandError(absl::StrCat("There are no breakpoints at ",
                                     FormatLocation(*location), "."));
  }

  // They are enabled only if every one of them is disabled.
  const bool enabled = absl::c_none_of(
      debugger_->GetBreakpoints(), [&ids](const DebugBreakpoint& breakpoint) {
        return breakpoint.enabled && absl::c_linear_search(*ids, breakpoint.id);
      });
  return EnableBreakpoints(*ids, enabled);
}

absl::StatusOr<std::string> DebugCommands::RunBpList() {
  const std::vector<DebugBreakpoint> breakpoints = debugger_->GetBreakpoints();
  if (breakpoints.empty()) {
    return "There are no breakpoints.";
  }
  return absl::StrJoin(breakpoints, "\n",
                       [](std::string* out, const DebugBreakpoint& breakpoint) {
                         absl::StrAppend(out, DescribeBreakpoint(breakpoint));
                       });
}

absl::StatusOr<std::string> DebugCommands::RunModule(const CommandArgs& args) {
  if (args.GetString("action") == "map") {
    return RunModuleMap(args);
  }
  return RunModuleList();
}

absl::StatusOr<std::string> DebugCommands::RunModuleList() {
  const std::vector<int> ids = debugger_->GetModuleIds();
  if (ids.empty()) {
    return "There are no modules.";
  }
  std::vector<std::string> lines;
  lines.reserve(ids.size());
  for (const int id : ids) {
    const DebugModule* const module = debugger_->GetModule(id);
    const std::string_view map =
        module->map != nullptr ? "with a map" : "no map";
    lines.push_back(absl::StrCat(
        id, ": ", FormatModuleName(module->name), ", ",
        DescribeCores(module->cores), ", at ",
        absl::StrJoin(module->segments, ", ",
                      [](std::string* out, const DebugSegment& segment) {
                        absl::StrAppend(out, DescribeSegment(segment));
                      }),
        ", ", map));
  }
  return absl::StrJoin(lines, "\n");
}

absl::StatusOr<std::string> DebugCommands::RunModuleMap(
    const CommandArgs& args) {
  // The name is written as in a location, where "" is a '"', and the path as
  // an image is, as written.
  const std::string name =
      absl::StrReplaceAll(args.GetString("name"), {{"\"\"", "\""}});
  const std::string_view path = args.GetString("map");
  if (const absl::Status status = host_->SetModuleMap(name, path);
      !status.ok()) {
    return CommandError(absl::StrCat("Failed to give ", FormatModuleName(name),
                                     " a map: ", status.message()));
  }
  return absl::StrCat("Modules named ", FormatModuleName(name),
                      " have the map ", path, ", now and whenever one loads.");
}

absl::StatusOr<std::string> DebugCommands::RunMem(const CommandArgs& args) {
  if (absl::Status status = debugger_views_->ValidateMemoryStop();
      !status.ok()) {
    return status;
  }
  absl::StatusOr<DebugAddress> address = GetLoadedAddress(args);
  if (!address.ok()) {
    return address.status();
  }
  if (absl::Status status = debugger_views_->ShowMemory(*address);
      !status.ok()) {
    return status;
  }
  return std::string();
}

absl::StatusOr<std::string> DebugCommands::RunCode(const CommandArgs& args) {
  absl::StatusOr<DebugAddress> address = GetLoadedAddress(args);
  if (!address.ok()) {
    return address.status();
  }
  debugger_views_->ShowCode(*address);
  return std::string();
}

}  // namespace oz3
