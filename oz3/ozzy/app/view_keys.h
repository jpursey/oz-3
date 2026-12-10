// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_VIEW_KEYS_H_
#define OZ3_OZZY_APP_VIEW_KEYS_H_

#include <cstdint>
#include <string_view>
#include <vector>

#include "absl/types/span.h"
#include "oz3/ozzy/ui/command_registry.h"

namespace oz3 {

// The names of the panel's commands that a view's keys run (see Panel).
inline constexpr std::string_view kFocusCommand = "focus";
inline constexpr std::string_view kViewCommand = "view";

// The keys of a view the panel's commands name: one that focuses it, showing
// it if it is hidden (`focus`), and one that shows or hides it (`view`), each 0
// for none.
struct ViewKeys {
  std::string_view view;  // The view's name.
  uint16_t focus_key = 0;
  uint16_t view_key = 0;
};

// Adds the keys of `views` to `commands` as hot keys of `focus` and `view`,
// kept while the returned registrations are, whether those commands are
// registered yet or not (see CommandRegistry::AddHotKeys).
[[nodiscard]] std::vector<HotKeyRegistration> AddViewKeys(
    CommandRegistry* commands, absl::Span<const ViewKeys> views);

}  // namespace oz3

#endif  // OZ3_OZZY_APP_VIEW_KEYS_H_
