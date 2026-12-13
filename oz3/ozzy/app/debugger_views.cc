// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/debugger_views.h"

#include <cstdint>
#include <functional>
#include <memory>
#include <optional>
#include <string>
#include <string_view>
#include <utility>

#include "absl/strings/str_cat.h"
#include "oz3/core/cpu_core.h"
#include "oz3/debugger/debug_text.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/ui/keys.h"

namespace oz3 {

namespace {

// The tab the code view and the registers share in the right area, so both are
// drawn at a stop, the code view above the registers, as views with one tab
// name in an area share the tab, in their order.
constexpr char kDebugTab[] = "Debug";

// The keys of the views (see ViewKeys).
constexpr ViewKeys kModulesKeys = {.focus_key = CtrlKey('U'),
                                   .show_key = CtrlKey('U') | kKeyAlt};
constexpr ViewKeys kCodeKeys = {.focus_key = CtrlKey('D'),
                                .show_key = CtrlKey('D') | kKeyAlt};
constexpr ViewKeys kRegistersKeys = {.focus_key = CtrlKey('R'),
                                     .show_key = CtrlKey('R') | kKeyAlt};
constexpr ViewKeys kMemoryKeys = {.focus_key = CtrlKey('E'),
                                  .show_key = CtrlKey('E') | kKeyAlt};

}  // namespace

DebuggerViews::DebuggerViews(ViewSet* views, CommandRegistry* commands,
                             DebugTarget* target, const Debugger* debugger,
                             SourceFiles* source_files)
    : views_(views),
      target_(target),
      code_view_(target, debugger, source_files),
      modules_view_(target, debugger, source_files,
                    std::bind_front(&DebuggerViews::ShowFile, this),
                    std::bind_front(&DebuggerViews::ShowModuleStart, this)),
      registers_view_(target),
      memory_view_(target) {
  AddView(&modules_view_, {.area = ViewArea::kLeft, .tab = "Modules"},
          kModulesKeys);
  AddView(&code_view_, {.area = ViewArea::kRight, .tab = kDebugTab, .order = 0},
          kCodeKeys);
  AddView(&registers_view_,
          {.area = ViewArea::kRight,
           .tab = kDebugTab,
           .order = 1,
           .title = "Registers"},
          kRegistersKeys);
  AddView(&memory_view_, {.area = ViewArea::kBottom, .tab = "Memory"},
          kMemoryKeys);
  debug_registration_ =
      commands->Register(std::make_unique<CommandDef>(CommandDef{
          .name = "debug",
          .usage = "debug",
          .summary = "Opens or closes the debugger's views.",
          .description = "A stop opens them, and they stay open until this "
                         "closes them.",
          .run = std::bind_front(&DebuggerViews::RunDebug, this)}));
}

void DebuggerViews::AddView(View* view, ViewPlacement placement,
                            ViewKeys keys) {
  view_registrations_.push_back(
      views_->Add(view, std::move(placement), keys,
                  std::bind_front(&DebuggerViews::SetOpen, this, true)));
  views_->SetEnabled(view, false);
  views_->SetShown(view, true);
  added_views_.push_back(view);
}

void DebuggerViews::SetOpen(bool open) {
  open_ = open;
  for (View* const view : added_views_) {
    views_->SetEnabled(view, open);
  }
}

void DebuggerViews::SetRunning() { target_->SetRunning(); }

View* DebuggerViews::Show(const Debugger* debugger, const Processor* processor,
                          int core) {
  target_->SetStopped(debugger, processor, core);
  SetOpen(true);
  code_view_.ShowNextInstruction();
  views_->Reveal(&code_view_);
  return &code_view_;
}

void DebuggerViews::SetCore(int core) {
  target_->SetCore(core);
  code_view_.ShowNextInstruction();
}

void DebuggerViews::EndStop() { target_->EndStop(); }

void DebuggerViews::SetOff() {
  target_->SetOff();

  // A restart powers the Ozzy on again before the view set next updates the
  // views.
  for (View* const view : added_views_) {
    view->Update();
  }
}

absl::Status DebuggerViews::ValidateMemoryStop() const {
  if (target_->GetState() != DebugTarget::State::kStopped) {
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

absl::StatusOr<DebugAddress> DebuggerViews::GetRegisterAddress(int reg) const {
  if (absl::Status status = ValidateMemoryStop(); !status.ok()) {
    return status;
  }
  const std::string_view name = CpuCore::GetWordRegName(reg);
  const int core_index = target_->GetCore();
  const CpuCore& core = *target_->GetProcessor()->GetCore(core_index);
  if (!IsBetweenInstructions(core)) {
    return absl::FailedPreconditionError(
        absl::StrCat(name, " points nowhere: core ", core_index,
                     " isn't between instructions, so its registers are "
                     "partway through a change."));
  }
  const std::optional<DebugAddress> address =
      oz3::GetRegisterAddress(core, reg);
  if (!address.has_value()) {
    return absl::InvalidArgumentError(
        absl::StrCat(name, " doesn't point into memory."));
  }
  return *address;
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

std::optional<int> DebuggerViews::GetSelectedCodeModule() const {
  if (!open_) {
    return std::nullopt;
  }
  return code_view_.GetSelectedModule();
}

absl::StatusOr<std::string> DebuggerViews::RunDebug(const CommandArgs&) {
  SetOpen(!open_);
  return std::string();
}

}  // namespace oz3
