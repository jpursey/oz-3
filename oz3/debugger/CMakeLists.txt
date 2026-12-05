## Copyright (c) 2026 John Pursey
##
## Use of this source code is governed by an MIT-style License that can be found
## in the LICENSE file or at https://opensource.org/licenses/MIT.

set(oz3_debugger_SOURCE
  debug_files.cc debug_files.h
  debug_location.h
  debug_text.cc debug_text.h
  debugger.cc debugger.h
)
set(oz3_debugger_DEPS
  absl::algorithm_container
  absl::node_hash_map
  absl::flat_hash_map
  absl::no_destructor
  absl::span
  absl::status
  absl::statusor
  absl::str_format
  absl::strings
  gb_file
  gb_parse
  oz3_core
  oz3_program
  oz3_syntax
)
set(oz3_debugger_LIBS
  absl::check
)

# The tests debug assembled programs, so they use asm, and disassemble with the
# default instruction set.
set(oz3_debugger_TEST_SOURCE
  debug_files_test.cc
  debug_text_test.cc
  debugger_stop_test.cc
  debugger_test.cc
  debugger_testing.h
)
set(oz3_debugger_TEST_DEPS
  oz3_asm
  oz3_instructions
)

gb_add_library(oz3_debugger)
