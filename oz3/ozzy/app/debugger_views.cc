// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/debugger_views.h"

#include <utility>

namespace oz3 {

DebuggerViews::DebuggerViews(ViewSet* views) : views_(views) {
  AddView(&registers_view_,
          {.area = ViewArea::kRight, .tab = "Debug", .order = 1});
}

void DebuggerViews::AddView(View* view, ViewPlacement placement) {
  view_registrations_.push_back(views_->Add(view, std::move(placement)));
  views_->SetEnabled(view, false);
  views_->SetShown(view, true);
  added_views_.push_back(view);
}

void DebuggerViews::Show(const Debugger* debugger, const Processor* processor,
                         int core) {
  registers_view_.Show(debugger, processor, core);
  SetEnabled(true);
}

void DebuggerViews::SetCore(int core) { registers_view_.SetCore(core); }

void DebuggerViews::Clear() {
  SetEnabled(false);
  registers_view_.Clear();
}

void DebuggerViews::SetEnabled(bool enabled) {
  for (View* const view : added_views_) {
    views_->SetEnabled(view, enabled);
  }
}

}  // namespace oz3
