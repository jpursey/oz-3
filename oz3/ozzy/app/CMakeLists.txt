## Copyright (c) 2026 John Pursey
##
## Use of this source code is governed by an MIT-style License that can be found
## in the LICENSE file or at https://opensource.org/licenses/MIT.

set(oz3_ozzy_app_SOURCE
  character_code_point.cc character_code_point.h
  code_view.cc code_view.h
  modules_view.cc modules_view.h
  debug_commands.cc debug_commands.h
  error_view.cc error_view.h
  frontend.h
  frontend_keys.cc frontend_keys.h
  log_view.cc log_view.h
  machine_view.cc machine_view.h
  ozzy_app.cc ozzy_app.h
  ozzy_host.cc ozzy_host.h
  prompt_view.cc prompt_view.h
  registers_view.cc registers_view.h
  status_view.cc status_view.h
  teletype_view.cc teletype_view.h
)
set(oz3_ozzy_app_DEPS
  absl::algorithm_container
  absl::any_invocable
  absl::flat_hash_map
  absl::flat_hash_set
  absl::memory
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
  oz3_debugger
  oz3_devices_debug_port
  oz3_devices_disk_drive
  oz3_devices_keyboard
  oz3_devices_power_control
  oz3_devices_screen
  oz3_devices_teletype
  oz3_disk
  oz3_ozzy_machine
  oz3_ozzy_ui
  oz3_program
  oz3_syntax
)
set(oz3_ozzy_app_LIBS
  absl::check
  absl::log
)
set(oz3_ozzy_app_TEST_SOURCE
  character_code_point_test.cc
  code_view_test.cc
  modules_view_test.cc
  debug_commands_test.cc
  error_view_test.cc
  fake_frontend.h
  frontend_keys_test.cc
  log_view_test.cc
  machine_view_test.cc
  ozzy_app_test.cc
  ozzy_host_debugger_test.cc
  ozzy_host_test.cc
  prompt_view_test.cc
  registers_view_test.cc
  status_view_test.cc
  teletype_view_test.cc
)
set(oz3_ozzy_app_TEST_DEPS
  absl::algorithm_container
  absl::any_invocable
  gb_cli
  gb_container
  gb_file
  oz3_disk_testing
  oz3_ozzy_testing
)

gb_add_library(oz3_ozzy_app)
