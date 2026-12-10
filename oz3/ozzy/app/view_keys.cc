// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/view_keys.h"

#include <string>
#include <utility>
#include <vector>

#include "absl/types/span.h"
#include "oz3/ozzy/ui/command_registry.h"

namespace oz3 {

std::vector<HotKeyRegistration> AddViewKeys(CommandRegistry* commands,
                                            absl::Span<const ViewKeys> views) {
  std::vector<CommandHotKey> focus_keys;
  std::vector<CommandHotKey> view_keys;
  focus_keys.reserve(views.size());
  view_keys.reserve(views.size());
  for (const ViewKeys& view : views) {
    if (view.focus_key != 0) {
      focus_keys.push_back(
          {.key = view.focus_key, .args = std::string(view.view)});
    }
    if (view.view_key != 0) {
      view_keys.push_back(
          {.key = view.view_key, .args = std::string(view.view)});
    }
  }
  std::vector<HotKeyRegistration> registrations;
  registrations.reserve(2);
  registrations.push_back(
      commands->AddHotKeys(kFocusCommand, std::move(focus_keys)));
  registrations.push_back(
      commands->AddHotKeys(kViewCommand, std::move(view_keys)));
  return registrations;
}

}  // namespace oz3
