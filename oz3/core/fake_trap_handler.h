// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_CORE_FAKE_TRAP_HANDLER_H_
#define OZ3_CORE_FAKE_TRAP_HANDLER_H_

#include <cstdint>
#include <utility>
#include <vector>

#include "oz3/core/trap_handler.h"

namespace oz3 {

//==============================================================================
// FakeTrapHandler
//==============================================================================

// A trap handler for tests, which records every trap, stops at the ones it is
// told to, and records when its processor is destroyed.
class FakeTrapHandler : public TrapHandler {
 public:
  // A trap the handler was asked about.
  struct Trap {
    int core;
    int bank;
    uint16_t address;

    auto operator<=>(const Trap&) const = default;
  };

  FakeTrapHandler() = default;
  FakeTrapHandler(const FakeTrapHandler&) = delete;
  FakeTrapHandler& operator=(const FakeTrapHandler&) = delete;
  ~FakeTrapHandler() override = default;

  // Stops at every trap.
  void StopAlways() { stop_always_ = true; }

  // Stops when `core` traps before the instruction at `address`.
  void StopAt(int core, uint16_t address);

  // Returns every trap so far, in order.
  const std::vector<Trap>& GetTraps() const { return traps_; }

  // Returns the addresses `core` trapped at, in order.
  std::vector<uint16_t> GetTrapAddresses(int core) const;

  // An event the handler was told of: a trap (ShouldStop), a stop (OnStopped),
  // or resuming after one (OnResumed).
  struct Event {
    enum class Kind { kTrap, kStopped, kResumed };
    Kind kind;
    int core = 0;       // For kTrap.
    uint8_t cores = 0;  // For kStopped.

    auto operator<=>(const Event&) const = default;
  };

  // Returns every event so far, in order.
  const std::vector<Event>& GetEvents() const { return events_; }

  // Returns true once the processor this is the handler of is destroyed.
  bool IsProcessorDestroyed() const { return processor_destroyed_; }

  // TrapHandler implementation.
  bool ShouldStop(int core, int bank, uint16_t address) override;

 protected:
  void OnStopped(uint8_t cores) override;
  void OnResumed() override;
  void OnProcessorDestroyed() override { processor_destroyed_ = true; }

 private:
  bool stop_always_ = false;
  std::vector<std::pair<int, uint16_t>> stop_at_;
  std::vector<Trap> traps_;
  std::vector<Event> events_;
  bool processor_destroyed_ = false;
};

}  // namespace oz3

#endif  // OZ3_CORE_FAKE_TRAP_HANDLER_H_
