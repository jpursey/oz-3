## Copyright (c) 2024 John Pursey
##
## Use of this source code is governed by an MIT-style License that can be found
## in the LICENSE file or at https://opensource.org/licenses/MIT.

set(oz3_core_SOURCE
  component.h
  core_types.h
  cpu_core.cc cpu_core.h
  cpu_core_config.cc cpu_core_config.h
  date_time.cc date_time.h
  device.cc device.h
  device_config.h
  device_factory.h
  execution_component.h
  instruction_def.cc instruction_def.h
  instruction_compiler.cc instruction_compiler.h
  instruction_set.cc instruction_set.h
  lockable.cc lockable.h
  memory_bank.cc memory_bank.h
  memory_bank_config.cc memory_bank_config.h
  memory_map.cc memory_map.h
  microcode.cc microcode.h
  port.cc port.h
  processor.cc processor.h
  processor_config.cc processor_config.h
  trap_handler.h
)
set(oz3_core_DEPS
  absl::civil_time
  absl::memory
  absl::span
  absl::status
  absl::strings
  absl::time
  gb_base
  gb_container
)
set(oz3_core_LIBS
  absl::check
  absl::log
)

set(oz3_core_TEST_SOURCE
  cpu_core_test.cc
  date_time_test.cc
  device_test.cc
  execution_component_test.cc
  instruction_compiler_test.cc
  instruction_def_test.cc
  instruction_set_test.cc
  lockable_test.cc
  memory_bank_test.cc
  port_test.cc
  processor_config_test.cc
  processor_test.cc
)
set(oz3_core_TEST_DEPS
  oz3_core_testing
)

gb_add_library(oz3_core)

# Test support for libraries that run cores, such as instruction set tests, and
# a fake device, memory map, and trap handler for tests that need them.
set(oz3_core_testing_SOURCE
  base_core_test.cc base_core_test.h
  fake_device.cc fake_device.h
  fake_memory_map.cc fake_memory_map.h
  fake_trap_handler.cc fake_trap_handler.h
)
set(oz3_core_testing_DEPS
  absl::flat_hash_map
  absl::function_ref
  absl::span
  gtest
  oz3_core
)
set(oz3_core_testing_LIBS
  absl::check
  absl::log
)

gb_add_library(oz3_core_testing)
