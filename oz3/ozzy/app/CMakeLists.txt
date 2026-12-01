## Copyright (c) 2026 John Pursey
##
## Use of this source code is governed by an MIT-style License that can be found
## in the LICENSE file or at https://opensource.org/licenses/MIT.

set(oz3_ozzy_app_SOURCE
  command_registry.cc command_registry.h
  file_paths.cc file_paths.h
  frontend.h
  frontend_keys.cc frontend_keys.h
  ozzy_app.cc ozzy_app.h
  ozzy_host.cc ozzy_host.h
  panel_views.cc panel_views.h
  view.cc view.h
)
set(oz3_ozzy_app_DEPS
  absl::algorithm_container
  absl::any_invocable
  absl::memory
  absl::no_destructor
  absl::span
  absl::status
  absl::statusor
  absl::str_format
  absl::strings
  absl::time
  gb_base
  gb_cli
  gb_file
  gb_game
  gb_parse
  oz3_core
  oz3_devices_disk_drive
  oz3_devices_keyboard
  oz3_devices_power_control
  oz3_devices_screen
  oz3_disk
  oz3_ozzy_machine
)
set(oz3_ozzy_app_LIBS
  absl::check
  absl::log
)
set(oz3_ozzy_app_TEST_SOURCE
  command_registry_test.cc
  fake_frontend.h
  file_paths_test.cc
  frontend_keys_test.cc
  ozzy_app_test.cc
  ozzy_host_test.cc
  panel_views_test.cc
  view_test.cc
  view_testing.h
)
set(oz3_ozzy_app_TEST_DEPS
  absl::algorithm_container
  absl::any_invocable
  gb_cli
  gb_file
  oz3_disk_testing
  oz3_ozzy_testing
)

gb_add_library(oz3_ozzy_app)
