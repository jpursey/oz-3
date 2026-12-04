// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/devices/debug_port/debug_port.h"

#include <array>
#include <cstdint>
#include <memory>
#include <string>
#include <string_view>
#include <vector>

#include "absl/strings/str_format.h"
#include "absl/types/span.h"
#include "gb/base/context.h"
#include "gb/base/validated_context.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/core/lockable.h"
#include "oz3/core/port.h"
#include "oz3/devices/device_program_test.h"

namespace oz3 {
namespace {

using ::testing::ElementsAre;
using ::testing::Field;
using ::testing::IsEmpty;
using ::testing::Pair;
using ::testing::UnorderedElementsAre;

// The processor port the debug port is on.
constexpr int kPort = 1;

// Where the tests put records: away from the programs, which load in bank 0.
constexpr int kBank = 2;
constexpr uint16_t kAddress = 0x8000;

// Packs `text` as two characters a word, the first in the low byte,
// zero-padded to `words` words.
std::vector<uint16_t> PackText(std::string_view text, int words) {
  std::vector<uint16_t> packed(words, 0);
  for (int i = 0; i < static_cast<int>(text.size()); ++i) {
    packed[i / 2] |= static_cast<uint8_t>(text[i]) << (i % 2 == 0 ? 0 : 8);
  }
  return packed;
}

// Returns a loaded record's words, with `name` and `extension` packed as a
// directory entry packs them, and `segments` as their bank, address, and size
// words.
std::vector<uint16_t> LoadedRecord(
    uint16_t id, uint16_t drive, std::string_view name,
    std::string_view extension, uint16_t cores,
    absl::Span<const std::array<uint16_t, 3>> segments) {
  std::vector<uint16_t> words = {1, id, drive};
  const std::vector<uint16_t> name_words = PackText(name, 6);
  words.insert(words.end(), name_words.begin(), name_words.end());
  const std::vector<uint16_t> extension_words = PackText(extension, 2);
  words.insert(words.end(), extension_words.begin(), extension_words.end());
  words.push_back(cores);
  words.push_back(static_cast<uint16_t>(segments.size()));
  for (const std::array<uint16_t, 3>& segment : segments) {
    words.insert(words.end(), segment.begin(), segment.end());
  }
  return words;
}

class DebugPortTest : public DeviceProgramTest {
 protected:
  // Initializes a processor with a debug port named "Debug" on kPort, whose
  // callback adds each record to records_, unless `with_callback` is false,
  // when its context has none. Returns whether it did.
  bool InitDebugPort(bool with_callback = true) {
    gb::Context context;
    if (with_callback) {
      context.SetNew<DebugPortCallback>([this](const DebugPortRecord& record) {
        records_.push_back(record);
      });
    }
    return Init({.num_memory_banks = kBank + 1,
                 .num_ports = kPort + 1,
                 .devices = {std::make_shared<DebugPortFactory>(
                     "Debug", DebugPortSettings{.port = kPort})},
                 .context = std::move(context)});
  }

  DebugPort* GetDebugPort() {
    return static_cast<DebugPort*>(GetProcessor().GetDevice("Debug"));
  }

  // Puts `words` at kAddress in kBank.
  void SetRecord(absl::Span<const uint16_t> words) {
    MemAccessor memory = GetMemory(kBank);
    memory.SetAddress(kAddress);
    for (const uint16_t word : words) {
      memory.AddValue(word);
    }
  }

  // Runs a program that writes the record at `bank` and kAddress to the debug
  // port, and waits for the status to clear. Returns whether it ran to its
  // end.
  bool RunRecord(int bank = kBank) {
    if (!Load(absl::StrFormat(R"---(
          .STACK 16
              OUTS.ID 1, %04X%04Xh
              JC NS, fail
          wait:
              TSTP.I 1
              JC S, wait
              HALT
          fail:
              MVQ R0, 1
              HALT
        )---",
                              bank, kAddress))) {
      return false;
    }
    return ExecuteUntilHalt() && GetState().r0 == 0;
  }

  // Writes the address of the record at kAddress in kBank to the debug port as
  // OUTS.ID does. No core may be using the port, so its lock is granted at
  // once.
  void WriteAddress() {
    std::unique_ptr<Lock> lock = LockPort(kPort);
    ASSERT_TRUE(lock->IsLocked());
    PortWords::FromWords(kAddress, kBank)
        .Store(GetPort(kPort), *lock, Port::T | Port::S);
  }

  // The records the debug port passed to the callback, in order.
  std::vector<DebugPortRecord> records_;
};

TEST_F(DebugPortTest, LoadedRecordAddsAModule) {
  ASSERT_TRUE(InitDebugPort());
  SetRecord(LoadedRecord(3, 1, "OZOS", "SYS", 0x05,
                         {{{0, 0x1000, 0x0200}, {1, 0x0000, 0}}}));
  ASSERT_TRUE(RunRecord());
  const DebugPortModule expected = {
      .id = 3,
      .drive = 1,
      .name = "OZOS.SYS",
      .cores = 0x05,
      .segments = {{.bank = 0, .address = 0x1000, .size = 0x200},
                   {.bank = 1, .address = 0x0000, .size = 0x10000}},
  };
  EXPECT_THAT(records_, ElementsAre(DebugPortRecord(expected)));
  EXPECT_THAT(GetDebugPort()->GetModules(), ElementsAre(Pair(3, expected)));
  EXPECT_EQ(GetPort(kPort).GetStatus(), 0);
}

TEST_F(DebugPortTest, NameMayHoldWhatADiskDoesNot) {
  ASSERT_TRUE(InitDebugPort());
  SetRecord(LoadedRecord(0xFFFF, 0xFFFF, "<a loader~>", "", 0,
                         {{{0, 0x0100, 0x00E0}}}));
  ASSERT_TRUE(RunRecord());
  EXPECT_THAT(records_,
              ElementsAre(DebugPortRecord(DebugPortModule{
                  .id = 0xFFFF,
                  .drive = -1,
                  .name = "<a loader~>",
                  .cores = 0,
                  .segments = {{.bank = 0, .address = 0x100, .size = 0xE0}},
              })));
}

TEST_F(DebugPortTest, AnyDriveButFFFFhIsADrive) {
  ASSERT_TRUE(InitDebugPort());
  SetRecord(LoadedRecord(1, 0xFFFE, "A", "", 1, {{{0, 0, 1}}}));
  ASSERT_TRUE(RunRecord());
  SetRecord(LoadedRecord(2, 4, "B", "", 1, {{{0, 0, 1}}}));
  ASSERT_TRUE(RunRecord());
  EXPECT_THAT(
      GetDebugPort()->GetModules(),
      UnorderedElementsAre(Pair(1, Field(&DebugPortModule::drive, 0xFFFE)),
                           Pair(2, Field(&DebugPortModule::drive, 4))));
}

TEST_F(DebugPortTest, NameAndExtensionFillTheirFields) {
  ASSERT_TRUE(InitDebugPort());
  SetRecord(LoadedRecord(1, 0, "ABCDEFGHIJKL", "MNOP", 0xFF, {{{0, 0, 1}}}));
  ASSERT_TRUE(RunRecord());
  ASSERT_EQ(GetDebugPort()->GetModules().size(), 1);
  EXPECT_EQ(GetDebugPort()->GetModules().begin()->second.name,
            "ABCDEFGHIJKL.MNOP");
}

TEST_F(DebugPortTest, LoadedRecordReplacesTheModuleWithItsId) {
  ASSERT_TRUE(InitDebugPort());
  SetRecord(LoadedRecord(2, 0, "OLD", "SYS", 1, {{{0, 0x1000, 0x10}}}));
  ASSERT_TRUE(RunRecord());
  SetRecord(LoadedRecord(4, 0, "OTHER", "", 1, {{{0, 0x3000, 0x10}}}));
  ASSERT_TRUE(RunRecord());
  SetRecord(LoadedRecord(2, 0, "NEW", "SYS", 2, {{{0, 0x2000, 0x20}}}));
  ASSERT_TRUE(RunRecord());
  EXPECT_EQ(records_.size(), 3);
  EXPECT_THAT(
      GetDebugPort()->GetModules(),
      UnorderedElementsAre(Pair(2, Field(&DebugPortModule::name, "NEW.SYS")),
                           Pair(4, Field(&DebugPortModule::name, "OTHER"))));
}

TEST_F(DebugPortTest, UnloadedRecordRemovesTheModule) {
  ASSERT_TRUE(InitDebugPort());
  SetRecord(LoadedRecord(5, 0, "PROG", "", 1, {{{0, 0x1000, 0x10}}}));
  ASSERT_TRUE(RunRecord());
  SetRecord({2, 5});
  ASSERT_TRUE(RunRecord());
  EXPECT_THAT(GetDebugPort()->GetModules(), IsEmpty());

  // An id not in the table changes nothing, but is still passed on.
  SetRecord({2, 6});
  ASSERT_TRUE(RunRecord());
  ASSERT_EQ(records_.size(), 3);
  EXPECT_EQ(records_[1], DebugPortRecord(DebugPortUnloaded{.id = 5}));
  EXPECT_EQ(records_[2], DebugPortRecord(DebugPortUnloaded{.id = 6}));
}

TEST_F(DebugPortTest, BreakRecordIsPassedOn) {
  ASSERT_TRUE(InitDebugPort());
  SetRecord({3, 7});
  ASSERT_TRUE(RunRecord());
  EXPECT_THAT(records_,
              ElementsAre(DebugPortRecord(DebugPortBreak{.core = 7})));
  EXPECT_THAT(GetDebugPort()->GetModules(), IsEmpty());
}

TEST_F(DebugPortTest, OutOfRangeRecordsAreIgnored) {
  const std::vector<std::vector<uint16_t>> records = {
      {0, 1},                                           // No kind 0.
      {4, 1},                                           // No kind 4.
      {2, 0},                                           // Unloaded with no id.
      {3, 8},                                           // Break of core 8.
      LoadedRecord(0, 0, "A", "", 1, {{{0, 0, 1}}}),    // No id.
      LoadedRecord(1, 0, "", "SYS", 1, {{{0, 0, 1}}}),  // No name.
      LoadedRecord(1, 0, "A\x7F", "", 1, {{{0, 0, 1}}}),  // Not printable.
      LoadedRecord(1, 0, "A", "\x1F", 1, {{{0, 0, 1}}}),  // Not printable.
      LoadedRecord(1, 0, std::string_view("A\0B", 3), "", 1,
                   {{{0, 0, 1}}}),                        // After padding.
      LoadedRecord(1, 0, "A", "", 0x100, {{{0, 0, 1}}}),  // Core 8.
      LoadedRecord(1, 0, "A", "", 1, {}),                 // No segments.
      LoadedRecord(1, 0, "A", "", 1,
                   std::vector<std::array<uint16_t, 3>>(257, {0, 0, 1})),
      LoadedRecord(1, 0, "A", "", 1, {{{0, 0, 1}, {16, 0, 1}}}),  // Bank 16.
      LoadedRecord(1, 0, "A", "", 1, {{{0, 0xFF00, 0x200}}}),  // Past the end.
      LoadedRecord(1, 0, "A", "", 1, {{{0, 1, 0}}}),           // Past the end.
  };
  ASSERT_TRUE(InitDebugPort());
  for (int i = 0; i < static_cast<int>(records.size()); ++i) {
    SCOPED_TRACE(absl::StrFormat("Record %d", i));
    SetRecord(records[i]);
    ASSERT_TRUE(RunRecord());
    EXPECT_THAT(records_, IsEmpty());
    EXPECT_THAT(GetDebugPort()->GetModules(), IsEmpty());
    EXPECT_EQ(GetPort(kPort).GetStatus(), 0);
  }
}

TEST_F(DebugPortTest, MostSegmentsAreRead) {
  ASSERT_TRUE(InitDebugPort());
  std::vector<std::array<uint16_t, 3>> segments;
  for (int i = 0; i < 256; ++i) {
    segments.push_back({static_cast<uint16_t>(i % 16),
                        static_cast<uint16_t>(i * 0x100), 0x10});
  }
  SetRecord(LoadedRecord(1, 0, "BIG", "", 1, segments));
  ASSERT_TRUE(RunRecord());
  const auto& modules = GetDebugPort()->GetModules();
  ASSERT_EQ(modules.size(), 1);
  const DebugPortModule& module = modules.begin()->second;
  ASSERT_EQ(module.segments.size(), 256);
  EXPECT_EQ(module.segments[255],
            (DebugPortSegment{.bank = 15, .address = 0xFF00, .size = 0x10}));
}

TEST_F(DebugPortTest, SegmentMayEndAtTheEndOfItsBank) {
  ASSERT_TRUE(InitDebugPort());
  SetRecord(LoadedRecord(1, 0, "A", "", 1, {{{0, 0xF000, 0x1000}}}));
  ASSERT_TRUE(RunRecord());
  EXPECT_THAT(records_,
              ElementsAre(DebugPortRecord(DebugPortModule{
                  .id = 1,
                  .drive = 0,
                  .name = "A",
                  .cores = 1,
                  .segments = {{.bank = 0, .address = 0xF000, .size = 0x1000}},
              })));
}

TEST_F(DebugPortTest, RecordInABankTheProcessorCantHaveIsIgnored) {
  ASSERT_TRUE(InitDebugPort());
  ASSERT_TRUE(RunRecord(16));
  EXPECT_THAT(records_, IsEmpty());
  EXPECT_EQ(GetPort(kPort).GetStatus(), 0);
}

TEST_F(DebugPortTest, StatusClearsOnceTheRecordIsRead) {
  ASSERT_TRUE(InitDebugPort());

  // A break is 2 words: a cycle to set the address, and one for each word.
  SetRecord({3, 0});
  WriteAddress();
  Execute(3);
  EXPECT_EQ(GetPort(kPort).GetStatus(), 1);
  EXPECT_THAT(records_, IsEmpty());
  Execute(1);
  EXPECT_EQ(GetPort(kPort).GetStatus(), 0);
  EXPECT_EQ(records_.size(), 1);

  // A loaded record with 2 segments is 19 words.
  SetRecord(LoadedRecord(1, 0, "A", "", 1, {{{0, 0, 1}, {0, 1, 1}}}));
  WriteAddress();
  Execute(20);
  EXPECT_EQ(GetPort(kPort).GetStatus(), 1);
  EXPECT_EQ(records_.size(), 1);
  Execute(1);
  EXPECT_EQ(GetPort(kPort).GetStatus(), 0);
  EXPECT_EQ(records_.size(), 2);
}

TEST_F(DebugPortTest, IgnoredRecordsTakeTheCyclesOfTheWordsRead) {
  struct Case {
    std::vector<uint16_t> record;
    int cycles;
  };
  const std::vector<Case> cases = {
      {{4, 0}, 2},                                                 // Reserved.
      {{3, 8}, 3},                                                 // Core 8.
      {LoadedRecord(0, 0, "A", "", 1, {{{0, 0, 1}}}), 14},         // No id.
      {LoadedRecord(1, 0, "A", "", 1, {{{0, 0, 1}, {16, 0, 1}}}),  // Bank 16.
       20},
  };
  ASSERT_TRUE(InitDebugPort());
  for (int i = 0; i < static_cast<int>(cases.size()); ++i) {
    SCOPED_TRACE(absl::StrFormat("Case %d", i));
    SetRecord(cases[i].record);
    WriteAddress();
    Execute(cases[i].cycles);
    EXPECT_EQ(GetPort(kPort).GetStatus(), 1);
    Execute(1);
    EXPECT_EQ(GetPort(kPort).GetStatus(), 0);
  }
  EXPECT_THAT(records_, IsEmpty());
}

TEST_F(DebugPortTest, WaitsForTheBank) {
  ASSERT_TRUE(InitDebugPort());
  SetRecord({3, 0});
  std::unique_ptr<Lock> bank_lock =
      GetProcessor().GetMemory(kBank)->RequestLock();
  ASSERT_TRUE(bank_lock->IsLocked());
  WriteAddress();
  Execute(5);
  EXPECT_EQ(GetPort(kPort).GetStatus(), 1);
  bank_lock.reset();
  Execute(3);
  EXPECT_EQ(GetPort(kPort).GetStatus(), 1);
  EXPECT_THAT(records_, IsEmpty());
  Execute(1);
  EXPECT_EQ(GetPort(kPort).GetStatus(), 0);
  EXPECT_EQ(records_.size(), 1);
}

TEST_F(DebugPortTest, KeepsModulesWithNoCallback) {
  ASSERT_TRUE(InitDebugPort(/*with_callback=*/false));
  SetRecord(LoadedRecord(1, 0, "A", "", 1, {{{0, 0, 1}}}));
  ASSERT_TRUE(RunRecord());
  EXPECT_EQ(GetDebugPort()->GetModules().size(), 1);
  EXPECT_EQ(GetPort(kPort).GetStatus(), 0);
}

TEST_F(DebugPortTest, FactoryNeedsNoCallback) {
  const DebugPortFactory factory("Debug", {.port = kPort});
  gb::Context context;
  gb::ValidatedContext validated(&context, {});
  EXPECT_NE(factory.CreateDevice(validated), nullptr);
}

}  // namespace
}  // namespace oz3
