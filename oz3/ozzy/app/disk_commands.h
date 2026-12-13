// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_DISK_COMMANDS_H_
#define OZ3_OZZY_APP_DISK_COMMANDS_H_

#include <string>
#include <vector>

#include "absl/status/statusor.h"
#include "oz3/ozzy/app/ozzy_host.h"
#include "oz3/ozzy/ui/command_registry.h"
#include "oz3/ozzy/ui/completer.h"

namespace oz3 {

// The commands that change and list a host's disks, `insert`, `eject`, and
// `drives`, which apply whether the Ozzy is on or off. They are registered
// while this lives. `insert` and `eject` complete their drive.
class DiskCommands final {
 public:
  // Registers the commands in `commands`, on `host`. `host` and `commands`
  // must outlive this.
  DiskCommands(OzzyHost* host, CommandRegistry* commands);
  DiskCommands(const DiskCommands&) = delete;
  DiskCommands& operator=(const DiskCommands&) = delete;
  ~DiskCommands();

 private:
  // Registers `def`, keeping its registration while this lives.
  void AddCommand(CommandDef def);

  // Returns the drive the command's `drive` argument names, or the error for
  // the user if the Ozzy has no such drive.
  absl::StatusOr<int> GetDrive(const CommandArgs& args) const;

  // The handlers of the commands, which return what each says.
  absl::StatusOr<std::string> RunInsert(const CommandArgs& args);
  absl::StatusOr<std::string> RunEject(const CommandArgs& args);
  absl::StatusOr<std::string> RunDrives(const CommandArgs& args) const;

  OzzyHost* const host_;
  CommandRegistry* const commands_;
  const WordCompleter drive_names_;  // "A:" and on, as the host has them.
  std::vector<CommandRegistration> registrations_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_DISK_COMMANDS_H_
