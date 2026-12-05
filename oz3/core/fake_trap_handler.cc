// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/core/fake_trap_handler.h"

#include <cstdint>
#include <vector>

namespace oz3 {

void FakeTrapHandler::StopAt(int core, uint16_t address) {
  stop_at_.push_back({core, address});
}

std::vector<uint16_t> FakeTrapHandler::GetTrapAddresses(int core) const {
  std::vector<uint16_t> addresses;
  for (const Trap& trap : traps_) {
    if (trap.core == core) {
      addresses.push_back(trap.address);
    }
  }
  return addresses;
}

bool FakeTrapHandler::ShouldStop(int core, int bank, uint16_t address) {
  traps_.push_back({core, bank, address});
  events_.push_back({.kind = Event::Kind::kTrap, .core = core});
  if (stop_always_) {
    return true;
  }
  for (const auto& [stop_core, stop_address] : stop_at_) {
    if (stop_core == core && stop_address == address) {
      return true;
    }
  }
  return false;
}

void FakeTrapHandler::OnStopped(uint8_t cores) {
  events_.push_back({.kind = Event::Kind::kStopped, .cores = cores});
}

void FakeTrapHandler::OnResumed() {
  events_.push_back({.kind = Event::Kind::kResumed});
}

}  // namespace oz3
