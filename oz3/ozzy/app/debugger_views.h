// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_DEBUGGER_VIEWS_H_
#define OZ3_OZZY_APP_DEBUGGER_VIEWS_H_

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
// first, which `debug` and each stop open (see Show). Its views show its
// DebugTarget, which only this changes, from the stops it is given.
class DebuggerViews final {
 public:
  // Adds the views to `views`, and `debug` to `commands`. The modules and code
  // views read the modules and breakpoints of `debugger`, the host's, and the
  // source lines of `source_files`, which may be null. Each must outlive this.
  DebuggerViews(ViewSet* views, CommandRegistry* commands,
                const Debugger* debugger, SourceFiles* source_files);
  DebuggerViews(const DebuggerViews&) = delete;
  DebuggerViews& operator=(const DebuggerViews&) = delete;
  ~DebuggerViews() = default;

  // Opens or closes the group, as `debug` does.
  void SetOpen(bool open);
  bool IsOpen() const { return open_; }

  // Opens the group, and shows `processor`, stopped in `debugger`, with `core`
  // the current core. Both must outlive the views, or the views must be frozen
  // or cleared first (see Freeze and Clear). Returns the code view, which it
  // shows at the core's next instruction, for the stop to focus (see
  // Panel::OpenForStop).
  View* Show(const Debugger* debugger, const Processor* processor, int core);

  // Makes `core` the current core, while the views show a stop, and shows its
  // next instruction in the code view.
  void SetCore(int core);

  // Keeps the stop the views show, faint, and drops the processor, as it runs
  // on.
  void Freeze();

  // Clears the views of any stop, as the Ozzy is gone, so they say they have
  // none.
  void Clear();

  // Validates that the views show a stop, which the memory view needs to move,
  // returning an error for the user if not.
  absl::Status ValidateMemoryStop() const;

  // Shows memory from `address`, whose bank must be a memory bank's index, in
  // the memory view, opening the group and showing the view and its tab, as
  // `mem` does. Returns an error for the user, changing nothing, unless the
  // views show a stop (see ValidateMemoryStop).
  absl::Status ShowMemory(DebugAddress address);

  // Shows the code at `address` in the code view, selecting it, opening the
  // group and showing the view and its tab, whether or not the views show a
  // stop.
  void ShowCode(DebugAddress address);

  // Shows the start of file `file` of the map of module `module` in the code
  // view, selecting it, and shows the view and its tab, as Enter in the
  // modules view does, if the module has that file and it reads. It does
  // nothing while the group is closed, as only the open modules view calls it.
  void ShowFile(int module, int file);

  // Returns the code view's selected line as a location (see
  // CodeView::GetSelectedLocation), for the breakpoint commands given none.
  // Returns an error for the user if the group is closed, or the view has no
  // location to give.
  absl::StatusOr<DebugLocation> GetSelectedCode() const;

 private:
  // Adds `view` to the view set at `placement`, shown and disabled.
  void AddView(View* view, ViewPlacement placement);

  // The handler of `debug`.
  absl::StatusOr<std::string> RunDebug(const CommandArgs& args);

  ViewSet* const views_;
  DebugTarget target_;
  CodeView code_view_;
  ModulesView modules_view_;
  RegistersView registers_view_{&target_};
  MemoryView memory_view_{&target_};
  bool open_ = false;

  // The views, each in the set while this lives, and `debug`.
  std::vector<View*> added_views_;
  std::vector<ViewRegistration> view_registrations_;
  CommandRegistration debug_registration_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_DEBUGGER_VIEWS_H_
