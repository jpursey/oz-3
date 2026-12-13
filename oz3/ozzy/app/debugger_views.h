// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_DEBUGGER_VIEWS_H_
#define OZ3_OZZY_APP_DEBUGGER_VIEWS_H_

#include <optional>
#include <string>
#include <vector>

#include "absl/status/status.h"
#include "absl/status/statusor.h"
#include "oz3/core/processor.h"
#include "oz3/debugger/debug_files.h"
#include "oz3/debugger/debug_location.h"
#include "oz3/debugger/debugger.h"
#include "oz3/ozzy/app/code_view.h"
#include "oz3/ozzy/app/debug_target.h"
#include "oz3/ozzy/app/memory_view.h"
#include "oz3/ozzy/app/modules_view.h"
#include "oz3/ozzy/app/registers_view.h"
#include "oz3/ozzy/ui/command_registry.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_set.h"

namespace oz3 {

// The debugger: a group of views in a view set, open or closed, closed at
// first, which `debug` and each stop open (see Show). Its views show a
// DebugTarget, which only this changes, from the stops it is given.
class DebuggerViews final {
 public:
  // Adds the views to `views`, each with its keys (see ViewKeys), and `debug`
  // to `commands`. Focusing a view while the group is closed opens it (see
  // ViewSet::Add). The views show `target`, which only this changes, and which
  // other views may read. The modules and code views read the modules and
  // breakpoints of `debugger`, the host's, and the source lines of
  // `source_files`, which may be null. Each must outlive this.
  DebuggerViews(ViewSet* views, CommandRegistry* commands, DebugTarget* target,
                const Debugger* debugger, SourceFiles* source_files);
  DebuggerViews(const DebuggerViews&) = delete;
  DebuggerViews& operator=(const DebuggerViews&) = delete;
  ~DebuggerViews() = default;

  // Opens or closes the group, as `debug` does.
  void SetOpen(bool open);
  bool IsOpen() const { return open_; }

  // Sets the Ozzy running, as it powers on.
  void SetRunning();

  // Opens the group, and sets the Ozzy stopped: `processor`, stopped in
  // `debugger`, with `core` the current core. Both must outlive the views, or
  // the stop must end first (see EndStop and SetOff). Returns the code view,
  // which it shows at the core's next instruction, for the stop to focus (see
  // Panel::OpenForStop).
  View* Show(const Debugger* debugger, const Processor* processor, int core);

  // Makes `core` the current core, while the Ozzy is stopped, and shows its
  // next instruction in the code view.
  void SetCore(int core);

  // Sets a stopped Ozzy running, as its stop ends. An Ozzy that is off stays
  // off.
  void EndStop();

  // Sets the Ozzy off, and updates the views, so none keeps what it showed of
  // the Ozzy that was on.
  void SetOff();

  // Validates that the views show a stop, which the memory view needs to move,
  // returning an error for the user if not.
  absl::Status ValidateMemoryStop() const;

  // Shows memory from `address`, whose bank must be a memory bank's index, in
  // the memory view, opening the group and showing the view and its tab, as
  // `mem` does. Returns an error for the user, changing nothing, unless the
  // views show a stop (see ValidateMemoryStop).
  absl::Status ShowMemory(DebugAddress address);

  // Returns where 16-bit register `reg` of the current core points (see
  // GetRegisterAddress in debug_text.h), for `mem`. Returns an error for the
  // user unless the views show a stop (see ValidateMemoryStop), the core is
  // between instructions, and the register points into memory (it isn't MB).
  absl::StatusOr<DebugAddress> GetRegisterAddress(int reg) const;

  // Shows the code at `address` in the code view, selecting it, opening the
  // group and showing the view and its tab, whether or not the views show a
  // stop.
  void ShowCode(DebugAddress address);

  // Shows the start of file `file` of module `module`'s map in the code view,
  // with the view and its tab, and gives it focus, as Enter in the modules
  // view does, while the group is open.
  void ShowFile(int module, int file);

  // Returns the code view's selected line as a location (see
  // CodeView::GetSelectedLocation), for the breakpoint commands given none.
  // Returns an error for the user if the group is closed, or the view has no
  // location to give.
  absl::StatusOr<DebugLocation> GetSelectedCode() const;

  // Returns the id of the module of the code view's selected line (see
  // CodeView::GetSelectedModule), or nullopt if the group is closed, or the
  // view has none.
  std::optional<int> GetSelectedCodeModule() const;

 private:
  // Adds `view` to the view set at `placement`, with `keys`, shown and
  // disabled, enabled by opening the group.
  void AddView(View* view, ViewPlacement placement, ViewKeys keys);

  // The handler of `debug`.
  absl::StatusOr<std::string> RunDebug(const CommandArgs& args);

  // Shows a module's start at `address` as ShowCode does, and gives the code
  // view focus, as Enter in the modules view does, while the group is open.
  void ShowModuleStart(DebugAddress address);

  // Gives the code view focus, if it is drawn.
  void FocusCodeView();

  ViewSet* const views_;
  DebugTarget* const target_;
  CodeView code_view_;
  ModulesView modules_view_;
  RegistersView registers_view_;
  MemoryView memory_view_;
  bool open_ = false;

  // The views, each in the set while this lives, and `debug`.
  std::vector<View*> added_views_;
  std::vector<ViewRegistration> view_registrations_;
  CommandRegistration debug_registration_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_DEBUGGER_VIEWS_H_
