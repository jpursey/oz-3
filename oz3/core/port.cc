// Copyright (c) 2024 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/core/port.h"

#include <algorithm>

#include "absl/memory/memory.h"
#include "absl/strings/str_cat.h"
#include "oz3/core/core_types.h"

namespace oz3 {

namespace internal {

void PortLockable::OnLocked() { bank_->OnPortLocked(port_index_); }

void PortLockable::OnUnlocked() { bank_->OnPortUnlocked(port_index_); }

}  // namespace internal

void Port::AddComponent(CoreInternal, ExecutionComponent* component) {
  if (std::ranges::find(components_, component) == components_.end()) {
    components_.push_back(component);
  }
}

uint16_t Port::LoadWord(const Lock& lock, uint16_t mode, uint16_t& value) {
  DCHECK(lock.IsLocked(*lockable_));
  WakeComponents();
  const uint16_t status = status_;
  if (mode & T & (~status & 1)) {
    return 0;
  }
  value = value_[address_];
  if (mode & S) {
    status_ = 0;
  }
  if (mode & A) {
    address_ = 1 - address_;
  }
  return status;
}

uint16_t Port::StoreWord(const Lock& lock, uint16_t mode, uint16_t value) {
  DCHECK(lock.IsLocked(*lockable_));
  WakeComponents();
  const uint16_t status = status_;
  if (mode & T & status) {
    return 1;
  }
  value_[address_] = value;
  if (mode & S) {
    status_ = 1;
  }
  if (mode & A) {
    address_ = 1 - address_;
  }
  return status;
}

// Each word advances the address, so the second puts it back where it was.
// Word 1 moves unconditionally once word 0 has, so only S applies to it.
uint16_t PortWords::Load(Port& port, const Lock& lock, uint16_t mode) {
  const uint16_t t = mode & Port::T;
  const uint16_t status = port.LoadWord(lock, t | Port::A, words_[0]);
  if (t != 0 && status == 0) {
    return status;
  }
  port.LoadWord(lock, (mode & Port::S) | Port::A, words_[1]);
  return status;
}

uint16_t PortWords::Store(Port& port, const Lock& lock, uint16_t mode) const {
  const uint16_t t = mode & Port::T;
  const uint16_t status = port.StoreWord(lock, t | Port::A, words_[0]);
  if (t != 0 && status != 0) {
    return status;
  }
  port.StoreWord(lock, (mode & Port::S) | Port::A, words_[1]);
  return status;
}

std::string PortWords::ToString() const {
  return absl::StrCat("{", absl::Hex(words_[0], absl::kZeroPad4), "h, ",
                      absl::Hex(words_[1], absl::kZeroPad4), "h}");
}

PortBank::PortBank(int num_ports) : ports_(num_ports) {
  DCHECK(num_ports >= 0 && num_ports <= kMaxPorts);
}

std::unique_ptr<Lock> PortBank::LockPort(int index,
                                         ExecutionComponent* component) {
  DCHECK(index >= 0 && index < GetCount());
  Port& port = ports_[index];
  if (port.lockable_ == nullptr) {
    if (!free_lockables_.empty()) {
      port.lockable_ = std::move(free_lockables_.back());
      port.lockable_->port_index_ = index;
      free_lockables_.pop_back();
    } else {
      port.lockable_ =
          absl::WrapUnique(new internal::PortLockable(this, index));
    }
  }
  return port.lockable_->RequestLock(component);
}

void PortBank::OnPortLocked(int index) {
  DCHECK(index >= 0 && index < GetCount());
  ports_[index].address_ = 0;
}

void PortBank::OnPortUnlocked(int index) {
  DCHECK(index >= 0 && index < GetCount());
  Port& port = ports_[index];
  free_lockables_.push_back(std::move(port.lockable_));
  port.lockable_ = nullptr;
}

}  // namespace oz3