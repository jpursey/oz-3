// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_DEBUGGER_VIEWS_H_
#define OZ3_OZZY_APP_DEBUGGER_VIEWS_H_

#include <vector>

#include "oz3/core/processor.h"
#include "oz3/debugger/debugger.h"
#include "oz3/ozzy/app/registers_view.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_set.h"

namespace oz3 {

// The debugger's views: the registers, in a Debug tab on the right. They are
// in a view set for this one's life, shown at first, and enabled only while
// they have a stop to show (see Show), so `view` shows and hides them in or
// out of break mode, as it does any view.
class DebuggerViews final {
 public:
  // Adds the views to `views`, which must outlive this, disabled.
  explicit DebuggerViews(ViewSet* views);
  DebuggerViews(const DebuggerViews&) = delete;
  DebuggerViews& operator=(const DebuggerViews&) = delete;
  ~DebuggerViews() = default;

  // Shows `processor`, stopped in `debugger`, with `core` the current core,
  // and enables the views, which takes no focus. Both must outlive the views,
  // or be taken back first (see Clear).
  void Show(const Debugger* debugger, const Processor* processor, int core);

  // Makes `core` the current core, while the views have a stop.
  void SetCore(int core);

  // Takes the stop back, and disables the views.
  void Clear();

 private:
  // Adds `view` to the view set at `placement`, shown and disabled.
  void AddView(View* view, ViewPlacement placement);

  // Enables or disables every view.
  void SetEnabled(bool enabled);

  ViewSet* const views_;
  RegistersView registers_view_;

  // The views, each in the set while this lives.
  std::vector<View*> added_views_;
  std::vector<ViewRegistration> view_registrations_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_DEBUGGER_VIEWS_H_
