// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/core/device.h"

#include <cstdint>
#include <memory>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/types/span.h"
#include "gb/base/context.h"
#include "gb/base/validated_context.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/core/base_core_test.h"
#include "oz3/core/cpu_core.h"
#include "oz3/core/date_time.h"
#include "oz3/core/fake_device.h"
#include "oz3/core/instruction_compiler.h"
#include "oz3/core/memory_bank.h"
#include "oz3/core/port.h"
#include "oz3/core/processor.h"
#include "oz3/core/processor_config.h"

namespace oz3 {
namespace {

using ::testing::ElementsAre;

// STW stores R0 at EXTRA address R1, and LDW loads R2 from it. PSTW stores R0
// to port R3.
constexpr InstructionDef kTestInstructions[] = {
    {.op = 0, .op_name = "NOP", .code = "UL;"},
    {.op = 1, .op_name = "STW", .code = "UL;LK(EXTRA);ADR(R1);ST(R0);UL;"},
    {.op = 2, .op_name = "LDW", .code = "UL;LK(EXTRA);ADR(R1);LD(R2);UL;"},
    {.op = 3, .op_name = "PSTW", .code = "UL;PLK(R3);PST(___,R0);PUL;"},
};

std::shared_ptr<const InstructionSet> GetTestInstructionSet() {
  static std::shared_ptr<const InstructionSet> s_instruction_set =
      CompileInstructionSet({kTestInstructions});
  return s_instruction_set;
}

TEST(DeviceTest, FactoryCreatesDeviceForEachProcessor) {
  const ProcessorConfig config = ProcessorConfig().AddDevice(
      std::make_shared<FakeDeviceFactory>(DeviceConfig{.name = "Fake"}));
  Processor processor_a(config);
  Processor processor_b(config);

  Device* device_a = processor_a.GetDevice("Fake");
  Device* device_b = processor_b.GetDevice("Fake");
  ASSERT_NE(device_a, nullptr);
  ASSERT_NE(device_b, nullptr);
  EXPECT_NE(device_a, device_b);
  EXPECT_EQ(device_a->GetName(), "Fake");
  EXPECT_EQ(processor_a.GetDevice("Other"), nullptr);
}

TEST(DeviceTest, ProcessorFindsDevicesByName) {
  Processor processor(ProcessorConfig()
                          .AddDevice(std::make_shared<FakeDeviceFactory>(
                              DeviceConfig{.name = "A"}))
                          .AddDevice(std::make_shared<FakeDeviceFactory>(
                              DeviceConfig{.name = "B"})));
  ASSERT_NE(processor.GetDevice("A"), nullptr);
  ASSERT_NE(processor.GetDevice("B"), nullptr);
  EXPECT_EQ(processor.GetDevice("A")->GetName(), "A");
  EXPECT_EQ(processor.GetDevice("B")->GetName(), "B");
}

// A value a fake device may require from the processor's context.
GB_CONTEXT_CONSTRAINT(kConstraintValue, kInRequired, int);

TEST(DeviceTest, FactoryGetsTheProcessorsContext) {
  const ProcessorConfig config =
      ProcessorConfig()
          .AddDevice(std::make_shared<FakeDeviceFactory>(
              DeviceConfig{.name = "A"},
              std::vector<gb::ContextConstraint>{kConstraintValue}))
          .AddDevice(std::make_shared<FakeDeviceFactory>(
              DeviceConfig{.name = "B"},
              std::vector<gb::ContextConstraint>{kConstraintValue}));
  gb::Context context_a;
  context_a.SetValue<int>(1);
  Processor processor_a(config, std::move(context_a));
  gb::Context context_b;
  context_b.SetValue<int>(2);
  Processor processor_b(config, std::move(context_b));

  FakeDevice* device_a = GetFakeDevice(processor_a, "A");
  ASSERT_NE(device_a, nullptr);
  EXPECT_EQ(device_a->GetContext().GetValue<int>(), 1);
  FakeDevice* other_a = GetFakeDevice(processor_a, "B");
  ASSERT_NE(other_a, nullptr);
  EXPECT_EQ(other_a->GetContext().GetContext(),
            device_a->GetContext().GetContext());
  FakeDevice* device_b = GetFakeDevice(processor_b, "A");
  ASSERT_NE(device_b, nullptr);
  EXPECT_EQ(device_b->GetContext().GetValue<int>(), 2);
}

TEST(DeviceTest, DeviceReadsOnlyWhatItDeclares) {
  gb::Context context;
  context.SetValue<int>(1);
  Processor processor(
      ProcessorConfig().AddDevice(
          std::make_shared<FakeDeviceFactory>(DeviceConfig{.name = "Fake"})),
      std::move(context));
  FakeDevice* device = GetFakeDevice(processor, "Fake");
  ASSERT_NE(device, nullptr);
  ASSERT_TRUE(device->GetContext().IsValid());
  EXPECT_FALSE(device->GetContext().Exists<int>());
  EXPECT_FALSE(device->GetContext().SetValue<int>(2));
}

TEST(DeviceTest, FactoryRejectsAContextWithoutWhatTheDeviceRequires) {
  const FakeDeviceFactory factory(
      DeviceConfig{.name = "Fake"},
      std::vector<gb::ContextConstraint>{kConstraintValue});
  gb::Context context;
  gb::ValidatedContext validated(&context, {});
  EXPECT_EQ(factory.CreateDevice(validated), nullptr);
  context.SetValue<int>(1);
  EXPECT_NE(factory.CreateDevice(validated), nullptr);
}

TEST(DeviceTest, ContextHasTheLocalHostClockByDefault) {
  Processor processor(
      ProcessorConfig().AddDevice(std::make_shared<FakeDeviceFactory>(
          DeviceConfig{.name = "Fake"},
          std::vector<gb::ContextConstraint>{kConstraintHostClock})));
  FakeDevice* device = GetFakeDevice(processor, "Fake");
  ASSERT_NE(device, nullptr);
  HostClock* clock = device->GetContext().GetPtr<HostClock>();
  ASSERT_NE(clock, nullptr);
  EXPECT_TRUE(*clock);
}

TEST(DeviceTest, ContextIsEmptyByDefault) {
  Processor processor(ProcessorConfig().AddDevice(
      std::make_shared<FakeDeviceFactory>(DeviceConfig{.name = "Fake"})));
  FakeDevice* device = GetFakeDevice(processor, "Fake");
  ASSERT_NE(device, nullptr);
  ASSERT_TRUE(device->GetContext().IsValid());
  EXPECT_TRUE(device->GetContext().GetContext()->Empty());
}

TEST(DeviceTest, GetsProcessorClockRate) {
  Processor processor(ProcessorConfig().SetClockHz(4'000'000).AddDevice(
      std::make_shared<FakeDeviceFactory>(DeviceConfig{.name = "Fake"})));
  EXPECT_EQ(processor.GetClockHz(), 4'000'000);
  FakeDevice* device = GetFakeDevice(processor, "Fake");
  ASSERT_NE(device, nullptr);
  EXPECT_EQ(device->GetClockHz(), 4'000'000);
}

TEST(DeviceTest, DeviceOutlivesItsFactory) {
  auto factory = std::make_shared<FakeDeviceFactory>(
      DeviceConfig{.name = "Fake", .ports = {0}});
  std::weak_ptr<const FakeDeviceFactory> weak_factory = factory;
  Processor processor(
      ProcessorConfig().SetPortCount(1).AddDevice(std::move(factory)));
  EXPECT_TRUE(weak_factory.expired());

  FakeDevice* device = GetFakeDevice(processor, "Fake");
  ASSERT_EQ(device->GetPortCount(), 1);
  EXPECT_EQ(&device->GetPort(0), &processor.GetPort(0));
  processor.Execute(1);
  EXPECT_THAT(device->GetRunCycles(), ElementsAre(0));
}

TEST(DeviceTest, RunsInStepWithProcessor) {
  auto factory =
      std::make_shared<FakeDeviceFactory>(DeviceConfig{.name = "Fake"});
  Processor processor(ProcessorConfig().AddDevice(factory));
  FakeDevice* device = GetFakeDevice(processor, "Fake");
  device->SetStep([](FakeDevice&) { return 3; });

  processor.Execute(10);
  EXPECT_THAT(device->GetRunCycles(), ElementsAre(0, 3, 6, 9));
  EXPECT_EQ(device->GetCycles(), 12);
}

TEST(DeviceTest, RunsAfterCoresInOrderAdded) {
  auto factory_a =
      std::make_shared<FakeDeviceFactory>(DeviceConfig{.name = "A"});
  auto factory_b =
      std::make_shared<FakeDeviceFactory>(DeviceConfig{.name = "B"});
  Processor processor(ProcessorConfig::OneCore(GetTestInstructionSet())
                          .AddDevice(factory_a)
                          .AddDevice(factory_b));
  const CpuCore* core = processor.GetCore(0);
  std::vector<std::string_view> order;
  std::vector<Cycles> core_cycles;
  GetFakeDevice(processor, "A")->SetStep([&](FakeDevice&) {
    order.push_back("A");
    core_cycles.push_back(core->GetCycles());
    return 1;
  });
  GetFakeDevice(processor, "B")->SetStep([&](FakeDevice&) {
    order.push_back("B");
    return 1;
  });

  processor.Execute(2);
  EXPECT_THAT(order, ElementsAre("A", "B", "A", "B"));

  // The idle core has already run in the first cycle before the device does,
  // and found nothing to do, so it sleeps through the second.
  EXPECT_THAT(core_cycles, ElementsAre(1, 1));
}

TEST(DeviceTest, UsesItsPorts) {
  auto factory = std::make_shared<FakeDeviceFactory>(
      DeviceConfig{.name = "Fake", .ports = {5, 2}});
  Processor processor(ProcessorConfig().SetPortCount(8).AddDevice(factory));
  FakeDevice* device = GetFakeDevice(processor, "Fake");
  ASSERT_EQ(device->GetPortCount(), 2);
  EXPECT_EQ(&device->GetPort(0), &processor.GetPort(5));
  EXPECT_EQ(&device->GetPort(1), &processor.GetPort(2));

  // What the device stores, the host loads, and the reverse.
  device->SetStep([](FakeDevice& device) {
    auto lock = device.LockPort(0);
    EXPECT_TRUE(lock->IsLocked());
    uint16_t value = 0;
    device.GetPort(0).LoadWord(*lock, 0, value);
    device.GetPort(0).StoreWord(*lock, 0, value + 1);
    return 1;
  });
  {
    auto lock = processor.LockPort(5);
    processor.GetPort(5).StoreWord(*lock, 0, 41);
  }
  processor.Execute(1);
  auto lock = processor.LockPort(5);
  uint16_t value = 0;
  processor.GetPort(5).LoadWord(*lock, 0, value);
  EXPECT_EQ(value, 42);
}

TEST(DeviceTest, WaitsForPortHostHolds) {
  auto factory = std::make_shared<FakeDeviceFactory>(
      DeviceConfig{.name = "Fake", .ports = {0}});
  Processor processor(ProcessorConfig().SetPortCount(1).AddDevice(factory));
  FakeDevice* device = GetFakeDevice(processor, "Fake");
  std::unique_ptr<Lock> device_lock;
  std::vector<Cycles> locked_cycles;
  device->SetStep([&](FakeDevice& device) {
    if (device_lock == nullptr) {
      device_lock = device.LockPort(0);
    }
    if (!device_lock->IsLocked()) {
      return 1;
    }
    locked_cycles.push_back(device.GetCycles());
    device.GetPort(0).StoreWord(*device_lock, 0, 7);
    device_lock.reset();
    return 1;
  });

  auto host_lock = processor.LockPort(0);
  processor.Execute(3);
  EXPECT_TRUE(locked_cycles.empty());
  host_lock.reset();
  processor.Execute(1);
  EXPECT_THAT(locked_cycles, ElementsAre(3));
  EXPECT_EQ(processor.GetPort(0).GetValue(0), 7);
}

TEST(DeviceTest, SleepsUntilGrantedPortHostHolds) {
  auto factory = std::make_shared<FakeDeviceFactory>(
      DeviceConfig{.name = "Fake", .ports = {0}});
  Processor processor(ProcessorConfig().SetPortCount(1).AddDevice(factory));
  FakeDevice* device = GetFakeDevice(processor, "Fake");
  std::unique_ptr<Lock> device_lock;
  std::vector<Cycles> locked_cycles;
  device->SetStep([&](FakeDevice& device) {
    if (device_lock == nullptr) {
      device_lock = device.LockPort(0);
    }
    if (device_lock->IsLocked()) {
      locked_cycles.push_back(device.GetCycles());
      device_lock.reset();
    }
    device.Sleep();
    return Cycles{0};
  });

  // The grant wakes the device, which then uses the port at the cycle it would
  // by checking every cycle (see WaitsForPortHostHolds).
  auto host_lock = processor.LockPort(0);
  processor.Execute(3);
  EXPECT_THAT(device->GetRunCycles(), ElementsAre(0));
  host_lock.reset();
  processor.Execute(3);
  EXPECT_THAT(device->GetRunCycles(), ElementsAre(0, 3));
  EXPECT_THAT(locked_cycles, ElementsAre(3));
}

// Returns the cycle a device waiting for a port that another device holds
// gets it, when it runs before or after the holder, and sleeps or checks for
// the lock every cycle while it waits. The holder locks the port at cycle 0,
// and releases it at cycle 5, and the waiter asks for it at cycle 1.
Cycles GetCycleWaiterGetsPort(bool waiter_first, bool sleeps) {
  auto holder_factory = std::make_shared<FakeDeviceFactory>(
      DeviceConfig{.name = "Holder", .ports = {0}});
  auto waiter_factory = std::make_shared<FakeDeviceFactory>(
      DeviceConfig{.name = "Waiter", .ports = {0}});
  ProcessorConfig config;
  config.SetPortCount(1);
  if (waiter_first) {
    config.AddDevice(waiter_factory).AddDevice(holder_factory);
  } else {
    config.AddDevice(holder_factory).AddDevice(waiter_factory);
  }
  Processor processor(config);
  std::unique_ptr<Lock> holder_lock;
  GetFakeDevice(processor, "Holder")->SetStep([&](FakeDevice& device) {
    if (device.GetCycles() == 0) {
      holder_lock = device.LockPort(0);
      EXPECT_TRUE(holder_lock->IsLocked());
    } else if (device.GetCycles() == 5) {
      holder_lock.reset();
    }
    return 1;
  });
  std::unique_ptr<Lock> waiter_lock;
  Cycles locked_cycle = -1;
  GetFakeDevice(processor, "Waiter")->SetStep([&](FakeDevice& device) {
    if (device.GetCycles() == 0) {
      return Cycles{1};
    }
    if (waiter_lock == nullptr) {
      waiter_lock = device.LockPort(0);
    }
    if (!waiter_lock->IsLocked()) {
      if (sleeps) {
        device.Sleep();
        return Cycles{0};
      }
      return Cycles{1};
    }
    locked_cycle = device.GetCycles();
    waiter_lock.reset();
    device.Sleep();
    return Cycles{0};
  });
  processor.Execute(10);
  return locked_cycle;
}

TEST(DeviceTest, SleepingDeviceGetsPortWhenCheckingDeviceWould) {
  // A waiter after the holder gets the port in the cycle the holder releases
  // it, and one before it in the next cycle, as it has run in that cycle by
  // then. Whether it slept or checked every cycle doesn't change either.
  EXPECT_EQ(GetCycleWaiterGetsPort(/*waiter_first=*/false, /*sleeps=*/false),
            5);
  EXPECT_EQ(GetCycleWaiterGetsPort(/*waiter_first=*/false, /*sleeps=*/true), 5);
  EXPECT_EQ(GetCycleWaiterGetsPort(/*waiter_first=*/true, /*sleeps=*/false), 6);
  EXPECT_EQ(GetCycleWaiterGetsPort(/*waiter_first=*/true, /*sleeps=*/true), 6);
}

TEST(DeviceTest, GrantNeverMovesCyclesBackward) {
  auto factory = std::make_shared<FakeDeviceFactory>(
      DeviceConfig{.name = "Fake", .ports = {0}});
  Processor processor(ProcessorConfig().SetPortCount(1).AddDevice(factory));
  FakeDevice* device = GetFakeDevice(processor, "Fake");
  std::unique_ptr<Lock> device_lock;
  device->SetStep([&](FakeDevice& device) {
    if (device_lock == nullptr) {
      device_lock = device.LockPort(0);
      device.AdvanceCycles(10);
    }
    device.Sleep();
    return Cycles{0};
  });

  // The device asks for the port at cycle 0, and is busy until 10, so a grant
  // before then runs it at 10.
  auto host_lock = processor.LockPort(0);
  processor.Execute(3);
  host_lock.reset();
  processor.Execute(20);
  EXPECT_THAT(device->GetRunCycles(), ElementsAre(0, 10));
}

TEST(DeviceTest, UsesAnyBankAsSharedMemory) {
  auto factory =
      std::make_shared<FakeDeviceFactory>(DeviceConfig{.name = "Fake"});
  Processor processor(ProcessorConfig::MultiBank(2).AddDevice(factory));
  FakeDevice* device = GetFakeDevice(processor, "Fake");
  EXPECT_EQ(device->GetMemory(1), processor.GetMemory(1));

  std::unique_ptr<Lock> device_lock;
  device->SetStep([&](FakeDevice& device) {
    MemoryBank* bank = device.GetMemory(1);
    if (device_lock == nullptr) {
      device_lock = bank->RequestLock();
    }
    if (!device_lock->IsLocked()) {
      return Cycles{1};
    }
    Cycles cycles = bank->SetAddress(*device_lock, 100);
    cycles += bank->StoreWord(*device_lock, 0xABCD);
    device_lock.reset();
    return cycles;
  });

  // The device waits while the host holds the bank.
  auto host_lock = processor.GetMemory(1)->RequestLock();
  processor.Execute(2);
  EXPECT_EQ(processor.GetMemory(1)->GetMem(100, 1)[0], 0);
  host_lock.reset();

  // Then its write costs it the bank's cycles.
  processor.Execute(1);
  EXPECT_EQ(processor.GetMemory(1)->GetMem(100, 1)[0], 0xABCD);
  EXPECT_THAT(device->GetRunCycles(), ElementsAre(0, 1, 2));
  EXPECT_EQ(device->GetCycles(),
            2 + kMemoryBankSetAddressCycles + kMemoryBankAccessWordCycles);
}

TEST(DeviceTest, RaisesInterruptsOnCoresWiredTo) {
  auto factory = std::make_shared<FakeDeviceFactory>(DeviceConfig{
      .name = "Fake",
      .interrupts = {{.interrupt = 5, .cores = 0b1010}, {.interrupt = 6}}});
  Processor processor(ProcessorConfig::MultiCore(3, GetTestInstructionSet())
                          .AddDevice(factory));
  FakeDevice* device = GetFakeDevice(processor, "Fake");
  ASSERT_EQ(device->GetInterruptCount(), 2);

  // Only the cores the processor has.
  EXPECT_EQ(device->GetInterruptCores(0), 0b010);
  EXPECT_EQ(device->GetInterruptCores(1), 0b111);

  EXPECT_EQ(device->RaiseInterrupt(0), 0b010);
  EXPECT_EQ(processor.GetCore(0)->GetInterrupts(), 0);
  EXPECT_EQ(processor.GetCore(1)->GetInterrupts(), 1u << 5);
  EXPECT_EQ(processor.GetCore(2)->GetInterrupts(), 0);
  EXPECT_EQ(device->RaiseInterrupt(0), 0);

  processor.RaiseInterrupt(6, 0b001);
  EXPECT_EQ(device->RaiseInterrupt(1), 0b110);
}

TEST(DeviceTest, RaisesSharedInterruptsWhenWiredShared) {
  auto factory = std::make_shared<FakeDeviceFactory>(DeviceConfig{
      .name = "Fake",
      .interrupts = {{.interrupt = 5, .cores = 0b110, .shared = true}}});
  Processor processor(ProcessorConfig::MultiCore(3, GetTestInstructionSet())
                          .AddDevice(factory));
  FakeDevice* device = GetFakeDevice(processor, "Fake");

  EXPECT_EQ(device->RaiseInterrupt(0), 0b110);
  EXPECT_EQ(processor.GetCore(0)->GetSharedInterrupts(), 0);
  EXPECT_EQ(processor.GetCore(1)->GetSharedInterrupts(), 1u << 5);
  EXPECT_EQ(processor.GetCore(2)->GetSharedInterrupts(), 1u << 5);
  for (int i = 0; i < 3; ++i) {
    EXPECT_EQ(processor.GetCore(i)->GetInterrupts(), 0) << "core " << i;
  }
  EXPECT_EQ(device->RaiseInterrupt(0), 0);
}

TEST(DeviceTest, DevicesSharingALineMergeRaises) {
  auto factory_a = std::make_shared<FakeDeviceFactory>(
      DeviceConfig{.name = "A", .interrupts = {{.interrupt = 3}}});
  auto factory_b = std::make_shared<FakeDeviceFactory>(
      DeviceConfig{.name = "B", .interrupts = {{.interrupt = 3}}});
  Processor processor(ProcessorConfig::MultiCore(2, GetTestInstructionSet())
                          .AddDevice(factory_a)
                          .AddDevice(factory_b));

  EXPECT_EQ(GetFakeDevice(processor, "A")->RaiseInterrupt(0), 0b11);
  EXPECT_EQ(GetFakeDevice(processor, "B")->RaiseInterrupt(0), 0);
  EXPECT_EQ(processor.GetCore(0)->GetInterrupts(), 1u << 3);
  EXPECT_EQ(processor.GetCore(1)->GetInterrupts(), 1u << 3);
}

TEST(DeviceTest, HostLoadFromPortWakesDevice) {
  auto factory = std::make_shared<FakeDeviceFactory>(
      DeviceConfig{.name = "Fake", .ports = {3}});
  Processor processor(ProcessorConfig().SetPortCount(4).AddDevice(factory));
  FakeDevice* device = GetFakeDevice(processor, "Fake");
  device->SetStep(FakeDevice::SleepForever);
  processor.Execute(5);

  // A load counts, as a device may wait for a core to take what it put there.
  {
    auto lock = processor.LockPort(3);
    uint16_t value = 0;
    processor.GetPort(3).LoadWord(*lock, 0, value);
  }
  processor.Execute(5);
  EXPECT_THAT(device->GetRunCycles(), ElementsAre(0, 5));
}

TEST(DeviceTest, PortWakesOnlyDevicesWiredToIt) {
  Processor processor(ProcessorConfig()
                          .SetPortCount(2)
                          .AddDevice(std::make_shared<FakeDeviceFactory>(
                              DeviceConfig{.name = "A", .ports = {0}}))
                          .AddDevice(std::make_shared<FakeDeviceFactory>(
                              DeviceConfig{.name = "B", .ports = {1, 0}}))
                          .AddDevice(std::make_shared<FakeDeviceFactory>(
                              DeviceConfig{.name = "C", .ports = {1}})));
  FakeDevice* a = GetFakeDevice(processor, "A");
  FakeDevice* b = GetFakeDevice(processor, "B");
  FakeDevice* c = GetFakeDevice(processor, "C");
  a->SetStep(FakeDevice::SleepForever);
  b->SetStep(FakeDevice::SleepForever);
  c->SetStep(FakeDevice::SleepForever);
  processor.Execute(2);

  {
    auto lock = processor.LockPort(0);
    processor.GetPort(0).StoreWord(*lock, 0, 1);
  }
  processor.Execute(2);
  EXPECT_THAT(a->GetRunCycles(), ElementsAre(0, 2));
  EXPECT_THAT(b->GetRunCycles(), ElementsAre(0, 2));
  EXPECT_THAT(c->GetRunCycles(), ElementsAre(0));
}

TEST(DeviceTest, DeviceStoreToPortWakesOthersOnIt) {
  Processor processor(ProcessorConfig()
                          .SetPortCount(1)
                          .AddDevice(std::make_shared<FakeDeviceFactory>(
                              DeviceConfig{.name = "Sender", .ports = {0}}))
                          .AddDevice(std::make_shared<FakeDeviceFactory>(
                              DeviceConfig{.name = "Receiver", .ports = {0}})));
  FakeDevice* sender = GetFakeDevice(processor, "Sender");
  FakeDevice* receiver = GetFakeDevice(processor, "Receiver");
  receiver->SetStep(FakeDevice::SleepForever);

  // The sender's store doesn't wake itself, as it is awake when it stores.
  sender->SetStep([](FakeDevice& device) {
    if (device.GetCycles() == 3) {
      auto lock = device.LockPort(0);
      EXPECT_TRUE(lock->IsLocked());
      device.GetPort(0).StoreWord(*lock, 0, 1);
      device.Sleep();
      return Cycles{0};
    }
    return Cycles{1};
  });

  processor.Execute(10);
  EXPECT_THAT(sender->GetRunCycles(), ElementsAre(0, 1, 2, 3));
  EXPECT_THAT(receiver->GetRunCycles(), ElementsAre(0, 4));
}

TEST(DeviceTest, PagesAreReadAndWrittenThroughTheirBank) {
  Processor processor(ProcessorConfig::MultiBank(1).AddDevice(
      std::make_shared<FakeDeviceFactory>(DeviceConfig{
          .name = "Fake",
          .memory = {.bank = 0,
                     .pages = {.start_page = 14, .page_count = 2}}})));
  FakeDevice* device = GetFakeDevice(processor, "Fake");
  MemoryBank* bank = processor.GetMemory(0);
  ASSERT_NE(device->GetMemoryMap(), nullptr);
  EXPECT_EQ(bank->GetMapPageMasks().read_mask, 0xC000);
  EXPECT_EQ(bank->GetMapPageMasks().write_mask, 0xC000);
  EXPECT_EQ(bank->GetMemPageMasks().read_mask, 0x3FFF);

  // The device's own addresses start at its first page.
  auto lock = bank->RequestLock();
  absl::Span<uint16_t> words = device->GetMemoryMap()->GetMem();
  bank->SetAddress(*lock, 0xE005);
  bank->StoreWord(*lock, 7);
  EXPECT_EQ(words[5], 7);
  words[kMemoryBankPageSize + 3] = 9;
  uint16_t value = 0;
  bank->SetAddress(*lock, 0xF003);
  bank->LoadWord(*lock, value);
  EXPECT_EQ(value, 9);

  // Physical memory under the pages is untouched.
  EXPECT_EQ(bank->GetMem(0xE005, 1)[0], 0);
}

TEST(DeviceTest, PagesHonorDeviceMasks) {
  // The device's first page is read-only, and its second write-only.
  Processor processor(ProcessorConfig::MultiBank(1).AddDevice(
      std::make_shared<FakeDeviceFactory>(DeviceConfig{
          .name = "Fake",
          .memory = {.bank = 0,
                     .pages = {.start_page = 4, .page_count = 2},
                     .masks = {.read_mask = 0b01, .write_mask = 0b10}}})));
  FakeDevice* device = GetFakeDevice(processor, "Fake");
  MemoryBank* bank = processor.GetMemory(0);
  EXPECT_EQ(bank->GetMapPageMasks().read_mask, 0x0010);
  EXPECT_EQ(bank->GetMapPageMasks().write_mask, 0x0020);

  auto lock = bank->RequestLock();
  absl::Span<uint16_t> words = device->GetMemoryMap()->GetMem();
  words[1] = 3;
  words[kMemoryBankPageSize + 1] = 4;
  bank->SetAddress(*lock, 0x4000);
  bank->StoreWord(*lock, 1);
  bank->SetAddress(*lock, 0x5000);
  bank->StoreWord(*lock, 2);
  EXPECT_EQ(words[0], 0);
  EXPECT_EQ(words[kMemoryBankPageSize], 2);

  uint16_t value = 0;
  bank->SetAddress(*lock, 0x4001);
  bank->LoadWord(*lock, value);
  EXPECT_EQ(value, 3);
  bank->SetAddress(*lock, 0x5001);
  bank->LoadWord(*lock, value);
  EXPECT_EQ(value, 0);
}

TEST(DeviceTest, DevicesHaveTheirOwnPagesInOneBank) {
  Processor processor(
      ProcessorConfig::MultiBank(1)
          .AddDevice(std::make_shared<FakeDeviceFactory>(DeviceConfig{
              .name = "A",
              .memory = {.bank = 0,
                         .pages = {.start_page = 2, .page_count = 1}}}))
          .AddDevice(std::make_shared<FakeDeviceFactory>(DeviceConfig{
              .name = "B",
              .memory = {.bank = 0,
                         .pages = {.start_page = 8, .page_count = 2}}})));
  MemoryBank* bank = processor.GetMemory(0);
  EXPECT_EQ(bank->GetMapPageMasks().read_mask, 0x0304);

  auto lock = bank->RequestLock();
  bank->SetAddress(*lock, 0x2000);
  bank->StoreWord(*lock, 1);
  bank->SetAddress(*lock, 0x8000);
  bank->StoreWord(*lock, 2);
  EXPECT_EQ(GetFakeDevice(processor, "A")->GetMemoryMap()->GetMem()[0], 1);
  EXPECT_EQ(GetFakeDevice(processor, "B")->GetMemoryMap()->GetMem()[0], 2);
}

TEST(DeviceTest, DeviceWithoutPagesLeavesBankAsConfigured) {
  Processor processor(ProcessorConfig::MultiBank(1).AddDevice(
      std::make_shared<FakeDeviceFactory>(DeviceConfig{.name = "Fake"})));
  EXPECT_EQ(GetFakeDevice(processor, "Fake")->GetMemoryMap(), nullptr);
  const MemoryBank* bank = processor.GetMemory(0);
  EXPECT_EQ(bank->GetMemPageMasks().read_mask, 0xFFFF);
  EXPECT_EQ(bank->GetMemPageMasks().write_mask, 0xFFFF);
  EXPECT_EQ(bank->GetMapPageMasks().read_mask, 0);
  EXPECT_EQ(bank->GetMapPageMasks().write_mask, 0);
}

// Runs core 0 with a device that has one page at page 15 of bank 1, the
// core's EXTRA bank, which the core addresses from 0.
//
// Each cycle, the cores run before the devices. So a lock a core releases is
// granted to a device waiting for it in the same cycle, and the device uses it
// then. A lock a device releases is granted to a core waiting for it in the
// same cycle too, but after the core ran, so it uses it a cycle later.
class DevicePagesTest : public BaseCoreTest {
 protected:
  static constexpr int kAddress = 5;

  DevicePagesTest()
      : BaseCoreTest({kTestInstructions}, GetTestInstructionSet()) {}

  void SetUp() override {
    ASSERT_TRUE(InitAndReset(
        {.num_memory_banks = 2,
         .devices = {std::make_shared<FakeDeviceFactory>(DeviceConfig{
             .name = "Fake",
             .memory = {.bank = 1,
                        .pages = {.start_page = 15, .page_count = 1}}})}}));
    GetState().SetRegisters({{CpuCore::BE, 0xF000}, {CpuCore::R1, kAddress}});
    device_ = GetFakeDevice(GetProcessor(), "Fake");
  }

  FakeDevice* device_ = nullptr;
};

TEST_F(DevicePagesTest, DeviceGetsPagesInCycleCoreReleasesThem) {
  CoreState& state = GetState();
  state.SetRegisters({{CpuCore::R0, 42}});
  const uint16_t end_ip = state.code.AddValue(Encode("STW")).AddNopGetAddress();

  // Each cycle, the device locks its pages, reads the word the core stores,
  // and releases them, or waits for the lock.
  struct LockedRead {
    Cycles cycle = 0;
    uint16_t word = 0;
    auto operator<=>(const LockedRead&) const = default;
  };
  std::unique_ptr<Lock> lock;
  std::vector<Cycles> wait_cycles;
  std::vector<LockedRead> reads;
  device_->SetStep([&](FakeDevice& device) {
    if (lock == nullptr) {
      lock = device.GetMemoryMap()->RequestLock();
    }
    if (!lock->IsLocked()) {
      wait_cycles.push_back(device.GetCycles());
      return 1;
    }
    reads.push_back({.cycle = device.GetCycles(),
                     .word = device.GetMemoryMap()->GetMem()[kAddress]});
    lock.reset();
    return 1;
  });

  // The core locks the bank once STW is fetched, and releases it after its
  // store. The device locked and released the free bank every cycle before,
  // which didn't delay the core.
  constexpr Cycles kLockCycle = kCpuCoreFetchAndDecodeCycles;
  constexpr Cycles kUnlockCycle =
      kLockCycle + kCpuCoreCycles_ADR + kCpuCoreCycles_ST;
  EXPECT_EQ(CyclesUntilIp(end_ip), kUnlockCycle);

  // The device waits while the core holds the bank, and gets it in the cycle
  // the core releases it, where it sees the core's store.
  std::vector<Cycles> expected_wait_cycles;
  for (Cycles cycle = kLockCycle; cycle < kUnlockCycle; ++cycle) {
    expected_wait_cycles.push_back(cycle);
  }
  EXPECT_EQ(wait_cycles, expected_wait_cycles);
  ASSERT_EQ(static_cast<Cycles>(reads.size()), kLockCycle + 1);
  EXPECT_EQ(reads[kLockCycle - 1],
            (LockedRead{.cycle = kLockCycle - 1, .word = 0}));
  EXPECT_EQ(reads.back(), (LockedRead{.cycle = kUnlockCycle, .word = 42}));
}

TEST_F(DevicePagesTest, SleepingDeviceGetsPagesInCycleCoreReleasesThem) {
  CoreState& state = GetState();
  state.SetRegisters({{CpuCore::R0, 42}});
  const uint16_t end_ip = state.code.AddValue(Encode("STW")).AddNopGetAddress();

  // Each cycle, the device locks its pages, reads the word the core stores, and
  // releases them, or sleeps until it is granted the lock.
  std::unique_ptr<Lock> lock;
  Cycles read_cycle = 0;
  uint16_t word = 0;
  device_->SetStep([&](FakeDevice& device) {
    if (lock == nullptr) {
      lock = device.GetMemoryMap()->RequestLock(&device);
    }
    if (!lock->IsLocked()) {
      device.Sleep();
      return Cycles{0};
    }
    read_cycle = device.GetCycles();
    word = device.GetMemoryMap()->GetMem()[kAddress];
    lock.reset();
    return Cycles{1};
  });

  // The device sleeps from the cycle it finds the core holding the bank, and
  // the core's release wakes it in time to get the bank in the same cycle, as
  // DeviceGetsPagesInCycleCoreReleasesThem does by checking every cycle.
  constexpr Cycles kLockCycle = kCpuCoreFetchAndDecodeCycles;
  constexpr Cycles kUnlockCycle =
      kLockCycle + kCpuCoreCycles_ADR + kCpuCoreCycles_ST;
  EXPECT_EQ(CyclesUntilIp(end_ip), kUnlockCycle);
  const std::vector<Cycles>& run_cycles = device_->GetRunCycles();
  ASSERT_EQ(static_cast<Cycles>(run_cycles.size()), kLockCycle + 2);
  EXPECT_EQ(run_cycles[kLockCycle], kLockCycle);
  EXPECT_EQ(run_cycles.back(), kUnlockCycle);
  EXPECT_EQ(read_cycle, kUnlockCycle);
  EXPECT_EQ(word, 42);
}

TEST_F(DevicePagesTest, CoreGetsPagesCycleAfterDeviceReleasesThem) {
  CoreState& state = GetState();
  const uint16_t end_ip = state.code.AddValue(Encode("LDW")).AddNopGetAddress();

  // The device holds its pages from cycle 0, and at kReleaseCycle writes the
  // word the core loads, and releases them.
  constexpr Cycles kReleaseCycle = kCpuCoreFetchAndDecodeCycles + 3;
  std::unique_ptr<Lock> lock;
  device_->SetStep([&](FakeDevice& device) {
    if (device.GetCycles() == 0) {
      lock = device.GetMemoryMap()->RequestLock();
      EXPECT_TRUE(lock->IsLocked());
    } else if (device.GetCycles() == kReleaseCycle) {
      device.GetMemoryMap()->GetMem()[kAddress] = 99;
      lock.reset();
    }
    return 1;
  });

  // The core waits from its LK, and is granted the bank in kReleaseCycle,
  // after it ran. So it loads in the next cycle, and sees the device's write.
  EXPECT_EQ(CyclesUntilIp(end_ip),
            kReleaseCycle + 1 + kCpuCoreCycles_ADR + kCpuCoreCycles_LD);
  EXPECT_EQ(state.r2, 99);
}

TEST_F(DevicePagesTest, MapWriteWakesDevice) {
  CoreState& state = GetState();
  state.SetRegisters({{CpuCore::R0, 42}});
  const uint16_t end_ip = state.code.AddValue(Encode("STW")).AddNopGetAddress();

  // The device sleeps until its map is written, and then reads what was
  // written under the lock, and sleeps again.
  device_->GetMemoryMap()->SetOnWrite([this] { device_->Wake(); });
  std::unique_ptr<Lock> lock;
  Cycles read_cycle = 0;
  uint16_t word = 0;
  device_->SetStep([&](FakeDevice& device) {
    if (device.GetCycles() > 0) {
      if (lock == nullptr) {
        lock = device.GetMemoryMap()->RequestLock();
      }
      if (!lock->IsLocked()) {
        return Cycles{1};
      }
      read_cycle = device.GetCycles();
      word = device.GetMemoryMap()->GetMem()[kAddress];
      lock.reset();
    }
    device.Sleep();
    return Cycles{0};
  });

  // The core stores in the step after STW is fetched, which wakes the device
  // for the next cycle. The core still holds the bank then, so the device
  // waits for it, and gets it in the cycle the core releases it.
  constexpr Cycles kStoreCycle = kCpuCoreFetchAndDecodeCycles;
  constexpr Cycles kUnlockCycle =
      kStoreCycle + kCpuCoreCycles_ADR + kCpuCoreCycles_ST;
  EXPECT_EQ(CyclesUntilIp(end_ip), kUnlockCycle);
  Execute(5);
  EXPECT_THAT(device_->GetRunCycles(),
              ElementsAre(0, kStoreCycle + 1, kUnlockCycle));
  EXPECT_EQ(read_cycle, kUnlockCycle);
  EXPECT_EQ(word, 42);
}

// Runs core 0 with a device asleep on port 0, which loads the port's value
// whenever it is woken.
class DevicePortTest : public BaseCoreTest {
 protected:
  DevicePortTest()
      : BaseCoreTest({kTestInstructions}, GetTestInstructionSet()) {}

  void SetUp() override {
    ASSERT_TRUE(
        InitAndReset({.num_ports = 1,
                      .devices = {std::make_shared<FakeDeviceFactory>(
                          DeviceConfig{.name = "Fake", .ports = {0}})}}));
    device_ = GetFakeDevice(GetProcessor(), "Fake");
    device_->SetStep([this](FakeDevice& device) {
      if (device.GetCycles() > 0) {
        auto lock = device.LockPort(0);
        EXPECT_TRUE(lock->IsLocked());
        uint16_t value = 0;
        device.GetPort(0).LoadWord(*lock, 0, value);
        values_.push_back(value);
      }
      device.Sleep();
      return Cycles{0};
    });
  }

  FakeDevice* device_ = nullptr;
  std::vector<uint16_t> values_;
};

TEST_F(DevicePortTest, CoreStoreToPortWakesDevice) {
  CoreState& state = GetState();
  state.SetRegisters({{CpuCore::R0, 42}, {CpuCore::R3, 0}});
  state.code.AddValue(Encode("PSTW"));

  // The core stores in the step after PSTW is fetched, which wakes the device
  // for the next cycle. The core releases the port at the start of that cycle,
  // before the device runs, so the device gets it then.
  constexpr Cycles kStoreCycle = kCpuCoreFetchAndDecodeCycles;
  Execute(10);
  EXPECT_THAT(device_->GetRunCycles(), ElementsAre(0, kStoreCycle + 1));
  EXPECT_THAT(values_, ElementsAre(42));
}

}  // namespace
}  // namespace oz3
