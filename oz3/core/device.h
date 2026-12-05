// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_CORE_DEVICE_H_
#define OZ3_CORE_DEVICE_H_

#include <cstdint>
#include <memory>
#include <string_view>

#include "absl/log/check.h"
#include "oz3/core/core_types.h"
#include "oz3/core/device_config.h"
#include "oz3/core/execution_component.h"
#include "oz3/core/processor.h"

namespace oz3 {

//==============================================================================
// Device
//==============================================================================

// A Device is hardware outside the OZ-3 (a screen, a keyboard, a disk drive)
// that a Processor runs in step with its cores, cycle by cycle.
//
// Each Processor creates its own device from a DeviceFactory in its config,
// and runs it after its cores, in the order the devices were added. A device
// sees only what this class gives it: the ports and interrupts it is wired to,
// its own pages, and any memory bank as shared memory. It uses them as a core
// does: through their locks, at its current cycle, at the start of an
// Execute(), and then it advances its cycles past what it did.
class Device : public ExecutionComponent {
 public:
  //----------------------------------------------------------------------------
  // Construction / Destruction
  //----------------------------------------------------------------------------

  ~Device() override = default;

  //----------------------------------------------------------------------------
  // Accessors
  //----------------------------------------------------------------------------

  // Returns the device's name, from its DeviceConfig.
  std::string_view GetName() const { return config_.name; }

  // Returns the map of the device's own pages, which cores read and write them
  // through, and the device locks to use them, or null for a device without
  // pages. A device has pages if its DeviceConfig gives it any, and must return
  // its map once constructed: the Processor puts it in its memory bank as it
  // creates the banks, before the device is attached.
  virtual MemoryMap* GetMemoryMap() { return nullptr; }

  //----------------------------------------------------------------------------
  // Component implementation
  //----------------------------------------------------------------------------

  void AttachProcessor(CoreInternal, Processor* processor) final;

 protected:
  //----------------------------------------------------------------------------
  // Derived class interface
  //----------------------------------------------------------------------------

  // Constructs a device wired as `config`, which is the config of the factory
  // creating it.
  explicit Device(DeviceConfig config);

  // Returns the processor's clock rate, in cycles per second, for turning rates
  // in real time (such as a baud rate) into cycles.
  int64_t GetClockHz() const;

  // Returns the number of ports the device is wired to.
  int GetPortCount() const;

  // Returns or locks one of the device's ports, numbered as in its
  // DeviceConfig. The port must be in the range [0, GetPortCount()). A lock
  // granted later wakes the device, so it can sleep while it waits for it.
  Port& GetPort(int port);
  std::unique_ptr<Lock> LockPort(int port);

  // Returns any memory bank, to lock and use as shared memory. The bank must be
  // in the range [0, kMaxMemoryBanks). A device that sleeps while it waits for
  // a bank's lock (or its own pages', through its MemoryMap) names itself when
  // it asks for it (`RequestLock(this)`), so the grant wakes it.
  MemoryBank* GetMemory(int bank);

  // Returns the number of interrupts the device is wired to.
  int GetInterruptCount() const;

  // Returns the cores one of the device's interrupts is connected to, among
  // those the processor has. The interrupt is numbered as in its DeviceConfig,
  // and must be in the range [0, GetInterruptCount()).
  uint8_t GetInterruptCores(int interrupt) const;

  // Raises one of the device's interrupts on the cores it is connected to, as a
  // shared interrupt if its wiring says so, and returns the cores it was newly
  // raised on (see Processor::RaiseInterrupt and RaiseSharedInterrupt). The
  // interrupt must be in the range [0, GetInterruptCount()).
  uint8_t RaiseInterrupt(int interrupt);

 private:
  //----------------------------------------------------------------------------
  // Implementation
  //----------------------------------------------------------------------------

  // The device's name and wiring.
  const DeviceConfig config_;

  // The processor the device is attached to.
  Processor* processor_ = nullptr;
};

//==============================================================================
// Device inlines
//==============================================================================

inline int64_t Device::GetClockHz() const {
  DCHECK(processor_ != nullptr);
  return processor_->GetClockHz();
}

inline int Device::GetPortCount() const {
  return static_cast<int>(config_.ports.size());
}

inline Port& Device::GetPort(int port) {
  DCHECK(processor_ != nullptr);
  DCHECK(port >= 0 && port < GetPortCount());
  return processor_->GetPort(config_.ports[port]);
}

inline std::unique_ptr<Lock> Device::LockPort(int port) {
  DCHECK(processor_ != nullptr);
  DCHECK(port >= 0 && port < GetPortCount());
  return processor_->LockPort(config_.ports[port], this);
}

inline MemoryBank* Device::GetMemory(int bank) {
  DCHECK(processor_ != nullptr);
  DCHECK(bank >= 0 && bank < kMaxMemoryBanks);
  return processor_->GetMemory(bank);
}

inline int Device::GetInterruptCount() const {
  return static_cast<int>(config_.interrupts.size());
}

inline uint8_t Device::GetInterruptCores(int interrupt) const {
  DCHECK(processor_ != nullptr);
  DCHECK(interrupt >= 0 && interrupt < GetInterruptCount());
  const uint8_t processor_cores =
      static_cast<uint8_t>((1 << processor_->GetNumCores()) - 1);
  return config_.interrupts[interrupt].cores & processor_cores;
}

inline uint8_t Device::RaiseInterrupt(int interrupt) {
  DCHECK(processor_ != nullptr);
  DCHECK(interrupt >= 0 && interrupt < GetInterruptCount());
  const DeviceInterrupt& wiring = config_.interrupts[interrupt];
  if (wiring.shared) {
    return processor_->RaiseSharedInterrupt(wiring.interrupt, wiring.cores);
  }
  return processor_->RaiseInterrupt(wiring.interrupt, wiring.cores);
}

}  // namespace oz3

#endif  // OZ3_CORE_DEVICE_H_
