// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/debug_commands.h"

#include <cstdint>
#include <functional>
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
#include "absl/strings/numbers.h"
#include "absl/strings/str_cat.h"
#include "absl/strings/str_format.h"
#include "absl/strings/str_join.h"
#include "absl/strings/str_replace.h"
#include "oz3/core/core_types.h"
#include "oz3/core/processor.h"
#include "oz3/debugger/debug_text.h"
#include "oz3/devices/keyboard/keyboard.h"

namespace oz3 {

namespace {

//==============================================================================
// Grammar
//==============================================================================

// The arguments of `bp`: what to do, then its arguments.
constexpr std::string_view kBpArgs = R"(
  ($action="set" $where=Text:"Expected a location"
       [("core" $core=%number:"Expected a core" | $all="all")] |
   $action=("clear" | "enable" | "disable")
       ($id=%number | $all="all"):"Expected a breakpoint's id, or all" |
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

// The hot keys of `bp toggle` and `bp switch`.
constexpr uint16_t kToggleKey = kKeyF9;
constexpr uint16_t kSwitchKey = kKeyF9 | kKeyCtrl;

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

// Returns `address` for the user: where it is in its module, if it is in one,
// and the address ("\"OZOS.SYS\"[MAIN+2] (2:1012)").
std::string DescribeAddress(const Debugger& debugger, DebugAddress address) {
  std::string text = FormatAddress(debugger, address);
  const std::string absolute = FormatLocation(address);
  if (text != absolute) {
    absl::StrAppend(&text, " (", absolute, ")");
  }
  return text;
}

// Returns `name` as a location writes a module's name: in double quotes, with
// "" for a '"'.
std::string QuoteName(std::string_view name) {
  return absl::StrCat("\"", absl::StrReplaceAll(name, {{"\"", "\"\""}}), "\"");
}

// Returns `segment` for the user, as the words it covers ("2:1000-101F").
std::string DescribeSegment(const DebugSegment& segment) {
  return absl::StrFormat("%X:%04X-%04X", segment.bank, segment.address,
                         segment.address + segment.size - 1);
}

}  // namespace

//==============================================================================
// Locations
//==============================================================================

absl::StatusOr<DebugLocation> ParseCommandLocation(std::string_view text) {
  absl::StatusOr<DebugLocation> location = ParseLocation(text);
  if (!location.ok()) {
    return CommandError(
        absl::StrCat(text, " isn't a location: ", location.status().message()));
  }
  return location;
}

absl::StatusOr<std::optional<DebugAddress>> ResolveOneAddress(
    const Debugger& debugger, const DebugLocation& location) {
  absl::StatusOr<std::vector<DebugAddress>> addresses =
      debugger.Resolve(location);
  if (!addresses.ok()) {
    return CommandError(addresses.status().message());
  }
  if (addresses->size() > 1) {
    return CommandError(absl::StrCat(
        FormatLocation(location), " is in several places: ",
        absl::StrJoin(*addresses, ", ",
                      [&debugger](std::string* out, DebugAddress address) {
                        absl::StrAppend(out,
                                        DescribeAddress(debugger, address));
                      }),
        ". Name its module, or give an address."));
  }
  if (addresses->empty()) {
    return std::nullopt;
  }
  return addresses->front();
}

//==============================================================================
// DebugCommands
//==============================================================================

DebugCommands::DebugCommands(OzzyHost* host, CommandRegistry* commands,
                             absl::AnyInvocable<void()> show_log,
                             SelectedLocationCallback get_selected_location)
    : host_(host),
      debugger_(host->GetDebugger()),
      show_log_(std::move(show_log)),
      get_selected_location_(std::move(get_selected_location)),
      commands_(commands) {
  RegisterBp(/*with_keys=*/false);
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
}

void DebugCommands::SetBreakMode(bool in_break_mode) {
  RegisterBp(/*with_keys=*/in_break_mode);
}

//------------------------------------------------------------------------------
// Implementation
//------------------------------------------------------------------------------

void DebugCommands::RegisterBp(bool with_keys) {
  std::vector<CommandHotKey> hot_keys;
  if (with_keys) {
    hot_keys = {{kToggleKey, "toggle"}, {kSwitchKey, "switch"}};
  }
  bp_registration_.Reset();
  bp_registration_ = commands_->Register(std::make_unique<CommandDef>(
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
                     "those at the location's address, or at the code "
                     "view's selected line.\n"
                     "bp enable <id> | all: Enables a breakpoint, or all of "
                     "them.\n"
                     "bp disable <id> | all: Disables a breakpoint, or all of "
                     "them, keeping it to enable again.\n"
                     "bp switch [<location>]: Disables the breakpoints at "
                     "the location's address, or the code view's selected "
                     "line, or enables them if all are disabled.\n"
                     "bp list: Lists the breakpoints, and whether each is "
                     "set, pending, or disabled.",
                 .hot_keys = std::move(hot_keys),
                 .run = std::bind_front(&DebugCommands::RunBp, this)}));
}

absl::StatusOr<DebugLocation> DebugCommands::GetLocation(
    const CommandArgs& args) const {
  return ParseCommandLocation(args.GetText("where"));
}

absl::StatusOr<DebugLocation> DebugCommands::GetLocationOrSelected(
    const CommandArgs& args) {
  if (!args.GetText("where").empty()) {
    return GetLocation(args);
  }
  absl::StatusOr<DebugLocation> location = get_selected_location_();
  if (!location.ok()) {
    return CommandError(location.status().message());
  }
  return location;
}

absl::StatusOr<std::vector<int>> DebugCommands::FindBreakpointsAt(
    const DebugLocation& location) const {
  absl::StatusOr<std::optional<DebugAddress>> address =
      ResolveOneAddress(*debugger_, location);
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
  const std::string_view text = args.GetString("id");
  int id = 0;
  if (!absl::SimpleAtoi(text, &id)) {
    return CommandError(
        absl::StrFormat("\"%s\" isn't a breakpoint's id.", text));
  }
  if (!FindBreakpoint(*debugger_, id).has_value()) {
    return CommandError(absl::StrCat("There is no breakpoint ", id, "."));
  }
  ids.push_back(id);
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
  for (const int id : ids) {
    debugger_->RemoveBreakpoint(id);
  }
  return absl::StrCat("Cleared ", NameBreakpoints(ids), ".");
}

std::string DebugCommands::EnableBreakpoints(const std::vector<int>& ids,
                                             bool enabled) {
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
  } else if (const std::string_view text = args.GetString("core");
             !text.empty()) {
    const int count = host_->GetOzzy()->GetProcessor()->GetNumCores();
    int core = 0;
    if (!absl::SimpleAtoi(text, &core) || core < 0 || core >= count) {
      return CommandError(
          absl::StrFormat("\"%s\" isn't a core. The Ozzy's cores are 0 to %d.",
                          text, count - 1));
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
  if (ids->empty()) {
    return "There are no breakpoints.";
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
  if (ids->empty()) {
    return "There are no breakpoints.";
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
  show_log_();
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
        id, ": ", QuoteName(module->name), ", ", DescribeCores(module->cores),
        ", at ",
        absl::StrJoin(module->segments, ", ",
                      [](std::string* out, const DebugSegment& segment) {
                        absl::StrAppend(out, DescribeSegment(segment));
                      }),
        ", ", map));
  }
  show_log_();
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
    return CommandError(absl::StrCat("Failed to give ", QuoteName(name),
                                     " a map: ", status.message()));
  }
  return absl::StrCat("Modules named ", QuoteName(name), " have the map ", path,
                      ", now and whenever one loads.");
}

}  // namespace oz3
