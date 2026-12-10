// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/debugger_views.h"

#include <cstdint>
#include <functional>
#include <memory>
#include <string>
#include <utility>

#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/app/panel.h"
#include "oz3/ozzy/ui/keys.h"

namespace oz3 {

namespace {

// The tab the code view and the registers share in the right area, so both are
// drawn at a stop, the code view above the registers, as views with one tab
// name in an area share the tab, in their order.
constexpr char kDebugTab[] = "Debug";

// The keys of the views (see ViewKeys). Ctrl+M is the typed key event of
// Ctrl+Enter too, and a POSIX terminal sends it as Enter, so there the memory
// view's keys don't arrive.
constexpr uint16_t kModulesFocusKey = CtrlKey('U');
constexpr uint16_t kModulesViewKey = CtrlKey('U') | kKeyAlt;
constexpr uint16_t kCodeFocusKey = CtrlKey('D');
constexpr uint16_t kCodeViewKey = CtrlKey('D') | kKeyAlt;
constexpr uint16_t kRegistersFocusKey = CtrlKey('R');
constexpr uint16_t kRegistersViewKey = CtrlKey('R') | kKeyAlt;
constexpr uint16_t kMemoryFocusKey = CtrlKey('M');
constexpr uint16_t kMemoryViewKey = CtrlKey('M') | kKeyAlt;
constexpr ViewKeys kViewKeys[] = {
    {.view = "modules",
     .focus_key = kModulesFocusKey,
     .view_key = kModulesViewKey},
    {.view = "code", .focus_key = kCodeFocusKey, .view_key = kCodeViewKey},
    {.view = "registers",
     .focus_key = kRegistersFocusKey,
     .view_key = kRegistersViewKey},
    {.view = "memory",
     .focus_key = kMemoryFocusKey,
     .view_key = kMemoryViewKey},
};

}  // namespace

DebuggerViews::DebuggerViews(ViewSet* views, CommandRegistry* commands,
                             const Debugger* debugger,
                             SourceFiles* source_files)
    : views_(views),
      code_view_(&target_, debugger, source_files),
      modules_view_(&target_, debugger, source_files,
                    std::bind_front(&DebuggerViews::ShowFile, this),
                    std::bind_front(&DebuggerViews::ShowModuleStart, this)) {
  AddView(&modules_view_, {.area = ViewArea::kLeft, .tab = "Modules"});
  AddView(&code_view_,
          {.area = ViewArea::kRight, .tab = kDebugTab, .order = 0});
  AddView(&registers_view_,
          {.area = ViewArea::kRight, .tab = kDebugTab, .order = 1});
  AddView(&memory_view_, {.area = ViewArea::kBottom, .tab = "Memory"});
  debug_registration_ =
      commands->Register(std::make_unique<CommandDef>(CommandDef{
          .name = "debug",
          .usage = "debug",
          .summary = "Opens or closes the debugger's views.",
          .description = "A stop opens them, and they stay open until this "
                         "closes them.",
          .run = std::bind_front(&DebuggerViews::RunDebug, this)}));
  view_key_registrations_ = AddViewKeys(commands, kViewKeys);
}

void DebuggerViews::AddView(View* view, ViewPlacement placement) {
  view_registrations_.push_back(views_->Add(view, std::move(placement)));
  views_->SetEnabled(view, false);
  views_->SetShown(view, true);
  views_->SetEnabler(view,
                     std::bind_front(&DebuggerViews::SetOpen, this, true));
  added_views_.push_back(view);
}

void DebuggerViews::SetOpen(bool open) {
  open_ = open;
  for (View* const view : added_views_) {
    views_->SetEnabled(view, open);
  }
}

void DebuggerViews::SetRunning() { target_.SetRunning(); }

View* DebuggerViews::Show(const Debugger* debugger, const Processor* processor,
                          int core) {
  target_.SetStopped(debugger, processor, core);
  SetOpen(true);
  code_view_.ShowNextInstruction();
  views_->Reveal(&code_view_);
  return &code_view_;
}

void DebuggerViews::SetCore(int core) {
  target_.SetCore(core);
  code_view_.ShowNextInstruction();
}

void DebuggerViews::EndStop() { target_.EndStop(); }

void DebuggerViews::SetOff() {
  target_.SetOff();

  // A restart powers the Ozzy on again before the view set next updates the
  // views.
  for (View* const view : added_views_) {
    view->Update();
  }
}

absl::Status DebuggerViews::ValidateMemoryStop() const {
  if (target_.GetState() != DebugTarget::State::kStopped) {
    return absl::FailedPreconditionError(
        "The memory view needs a stop: the Ozzy isn't stopped.");
  }
  return absl::OkStatus();
}

absl::Status DebuggerViews::ShowMemory(DebugAddress address) {
  if (absl::Status status = ValidateMemoryStop(); !status.ok()) {
    return status;
  }
  memory_view_.MoveTo(address);
  SetOpen(true);
  views_->Reveal(&memory_view_);
  return absl::OkStatus();
}

void DebuggerViews::ShowCode(DebugAddress address) {
  code_view_.ShowAddress(address);
  SetOpen(true);
  views_->Reveal(&code_view_);
}

void DebuggerViews::ShowFile(int module, int file) {
  // It opens nothing, as Enter in the modules view, which takes keys only
  // while the group is open, calls it. A file the module doesn't have, or that
  // doesn't read, shows nothing.
  if (open_ && code_view_.ShowFile(module, file, 0)) {
    views_->Reveal(&code_view_);
    FocusCodeView();
  }
}

void DebuggerViews::ShowModuleStart(DebugAddress address) {
  // As ShowFile, it opens nothing, as only the open modules view calls it.
  if (!open_) {
    return;
  }
  ShowCode(address);
  FocusCodeView();
}

void DebuggerViews::FocusCodeView() {
  if (views_->IsDrawn(&code_view_)) {
    views_->SetFocus(&code_view_);
  }
}

absl::StatusOr<DebugLocation> DebuggerViews::GetSelectedCode() const {
  if (!open_) {
    return absl::FailedPreconditionError(
        "The debugger is closed: debug opens it.");
  }
  return code_view_.GetSelectedLocation();
}

absl::StatusOr<std::string> DebuggerViews::RunDebug(const CommandArgs&) {
  SetOpen(!open_);
  return std::string();
}

}  // namespace oz3
