## Copyright (c) 2026 John Pursey
##
## Use of this source code is governed by an MIT-style License that can be found
## in the LICENSE file or at https://opensource.org/licenses/MIT.

set(oz3_ozzy_ui_SOURCE
  command_registry.cc command_registry.h
  completer.cc completer.h
  image_content.h
  keys.cc keys.h
  movement.cc movement.h
  text_content.cc text_content.h
  view.cc view.h
  view_set.cc view_set.h
)
set(oz3_ozzy_ui_DEPS
  absl::algorithm_container
  absl::any_invocable
  absl::no_destructor
  absl::span
  absl::status
  absl::statusor
  absl::str_format
  absl::strings
  gb_base
  gb_parse
  oz3_devices_keyboard
  oz3_devices_screen
)
set(oz3_ozzy_ui_LIBS
  absl::check
)
set(oz3_ozzy_ui_TEST_SOURCE
  command_registry_test.cc
  completer_test.cc
  fake_view.h
  keys_test.cc
  movement_test.cc
  text_content_test.cc
  view_set_test.cc
  view_test.cc
  view_testing.h
)

gb_add_library(oz3_ozzy_ui)
