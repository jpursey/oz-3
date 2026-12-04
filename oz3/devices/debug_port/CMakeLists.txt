## Copyright (c) 2026 John Pursey
##
## Use of this source code is governed by an MIT-style License that can be found
## in the LICENSE file or at https://opensource.org/licenses/MIT.

set(oz3_devices_debug_port_SOURCE
  debug_port.cc debug_port.h
)
set(oz3_devices_debug_port_DEPS
  absl::any_invocable
  absl::flat_hash_map
  absl::memory
  absl::span
  absl::strings
  gb_base
  oz3_core
)
set(oz3_devices_debug_port_TEST_SOURCE
  debug_port_test.cc
)
set(oz3_devices_debug_port_TEST_DEPS
  oz3_devices_testing
)

gb_add_library(oz3_devices_debug_port)
