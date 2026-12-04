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

// Port word 1 as a program writes it with a record's kind, to start the record.
constexpr uint16_t kStartCommand = 1;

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
    return Init({.num_ports = kPort + 1,
                 .devices = {std::make_shared<DebugPortFactory>(
                     "Debug", DebugPortSettings{.port = kPort})},
                 .context = std::move(context)});
  }

  DebugPort* GetDebugPort() {
    return static_cast<DebugPort*>(GetProcessor().GetDevice("Debug"));
  }

  // Runs a program that writes `words` to the debug port as a record: its
  // kind with the value 1 in port word 1, with OUTS.ID, and the rest a word at
  // a time with OUTR.IW, then waits for the status to clear. Returns whether it
  // ran to its end, with each word taken before OUTR.IW wrote the next.
  bool RunRecord(absl::Span<const uint16_t> words) {
    if (words.size() < 2) {
      ADD_FAILURE() << "A record to run has words after its kind";
      return false;
    }
    const absl::Span<const uint16_t> rest = words.subspan(1);
    if (!Load(absl::StrFormat(R"---(
          .SEGMENT main CODE
          start:
              OUTS.ID 1, 0%04X%04Xh
              JC NS, start
              MOV R1, record
              MOV R7, %d
          send:
              OUTR.IW 1, (R1)
              JC S, wait
              MVQ R0, 1          ; A word wasn't taken before the next
              JP send
          wait:
              TSTP.I 1
              JC S, wait
              HALT
          .SEGMENT vars DATA
          record:
              .DS %d
        )---",
                              kStartCommand, words[0], rest.size(),
                              rest.size()))) {
      return false;
    }
    SetData("RECORD", rest);
    return ExecuteUntilHalt() && GetState().r0 == 0;
  }

  // Writes `words` to the debug port as OUTS.ID and OUTS.IW do, each the cycle
  // after the last is taken. No core may be using the port, so its lock is
  // granted at once.
  void WritePort(PortWords words) {
    std::unique_ptr<Lock> lock = LockPort(kPort);
    ASSERT_TRUE(lock->IsLocked());
    ASSERT_EQ(words.Store(GetPort(kPort), *lock, Port::T | Port::S), 0);
    lock.reset();
    Execute(1);
  }
  void WriteWord(uint16_t word) {
    std::unique_ptr<Lock> lock = LockPort(kPort);
    ASSERT_TRUE(lock->IsLocked());
    ASSERT_EQ(GetPort(kPort).StoreWord(*lock, Port::T | Port::S, word), 0);
    lock.reset();
    Execute(1);
  }
  void WriteWords(absl::Span<const uint16_t> words) {
    for (const uint16_t word : words) {
      WriteWord(word);
    }
  }

  // Writes the start of a record of `kind`, as OUTS.ID does.
  void WriteStart(uint16_t kind) {
    WritePort(PortWords::FromWords(kind, kStartCommand));
  }

  // Writes `words` as a record: the kind as a start, and the rest as words.
  void WriteRecord(absl::Span<const uint16_t> words) {
    WriteStart(words[0]);
    WriteWords(words.subspan(1));
  }

  // The records the debug port passed to the callback, in order.
  std::vector<DebugPortRecord> records_;
};

TEST_F(DebugPortTest, LoadedRecordAddsAModule) {
  ASSERT_TRUE(InitDebugPort());
  ASSERT_TRUE(RunRecord(LoadedRecord(3, 1, "OZOS", "SYS", 0x05,
                                     {{{0, 0x1000, 0x0200}, {1, 0x0000, 0}}})));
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
  ASSERT_TRUE(RunRecord(LoadedRecord(0xFFFF, 0xFFFF, "<a loader~>", "", 0xFF,
                                     {{{0, 0x0100, 0x00E0}}})));
  EXPECT_THAT(records_,
              ElementsAre(DebugPortRecord(DebugPortModule{
                  .id = 0xFFFF,
                  .drive = -1,
                  .name = "<a loader~>",
                  .cores = 0xFF,
                  .segments = {{.bank = 0, .address = 0x100, .size = 0xE0}},
              })));
}

TEST_F(DebugPortTest, AnyDriveButFFFFhIsADrive) {
  ASSERT_TRUE(InitDebugPort());
  ASSERT_TRUE(RunRecord(LoadedRecord(1, 0xFFFE, "A", "", 1, {{{0, 0, 1}}})));
  ASSERT_TRUE(RunRecord(LoadedRecord(2, 4, "B", "", 1, {{{0, 0, 1}}})));
  EXPECT_THAT(
      GetDebugPort()->GetModules(),
      UnorderedElementsAre(Pair(1, Field(&DebugPortModule::drive, 0xFFFE)),
                           Pair(2, Field(&DebugPortModule::drive, 4))));
}

TEST_F(DebugPortTest, NameAndExtensionFillTheirFields) {
  ASSERT_TRUE(InitDebugPort());
  ASSERT_TRUE(RunRecord(
      LoadedRecord(1, 0, "ABCDEFGHIJKL", "MNOP", 0xFF, {{{0, 0, 1}}})));
  ASSERT_EQ(GetDebugPort()->GetModules().size(), 1);
  EXPECT_EQ(GetDebugPort()->GetModules().begin()->second.name,
            "ABCDEFGHIJKL.MNOP");
}

TEST_F(DebugPortTest, LoadedRecordReplacesTheModuleWithItsId) {
  ASSERT_TRUE(InitDebugPort());
  ASSERT_TRUE(
      RunRecord(LoadedRecord(2, 0, "OLD", "SYS", 1, {{{0, 0x1000, 0x10}}})));
  ASSERT_TRUE(
      RunRecord(LoadedRecord(4, 0, "OTHER", "", 1, {{{0, 0x3000, 0x10}}})));
  ASSERT_TRUE(
      RunRecord(LoadedRecord(2, 0, "NEW", "SYS", 2, {{{0, 0x2000, 0x20}}})));
  EXPECT_EQ(records_.size(), 3);
  EXPECT_THAT(
      GetDebugPort()->GetModules(),
      UnorderedElementsAre(Pair(2, Field(&DebugPortModule::name, "NEW.SYS")),
                           Pair(4, Field(&DebugPortModule::name, "OTHER"))));
}

TEST_F(DebugPortTest, UnloadedRecordRemovesTheModule) {
  ASSERT_TRUE(InitDebugPort());
  ASSERT_TRUE(
      RunRecord(LoadedRecord(5, 0, "PROG", "", 1, {{{0, 0x1000, 0x10}}})));
  ASSERT_TRUE(RunRecord({2, 5}));
  EXPECT_THAT(GetDebugPort()->GetModules(), IsEmpty());

  // An id not in the table changes nothing, but is still passed on.
  ASSERT_TRUE(RunRecord({2, 6}));
  ASSERT_EQ(records_.size(), 3);
  EXPECT_EQ(records_[1], DebugPortRecord(DebugPortUnloaded{.id = 5}));
  EXPECT_EQ(records_[2], DebugPortRecord(DebugPortUnloaded{.id = 6}));
}

TEST_F(DebugPortTest, BreakRecordIsPassedOn) {
  ASSERT_TRUE(InitDebugPort());
  ASSERT_TRUE(RunRecord({3, 7}));
  EXPECT_THAT(records_,
              ElementsAre(DebugPortRecord(DebugPortBreak{.core = 7})));
  EXPECT_THAT(GetDebugPort()->GetModules(), IsEmpty());
}

TEST_F(DebugPortTest, OutOfRangeRecordsAreIgnored) {
  const std::vector<std::vector<uint16_t>> records = {
      {0},                                              // No kind 0.
      {4},                                              // No kind 4.
      {2, 0},                                           // Unloaded with no id.
      {3, 8},                                           // Break of core 8.
      LoadedRecord(0, 0, "A", "", 1, {{{0, 0, 1}}}),    // No id.
      LoadedRecord(1, 0, "", "SYS", 1, {{{0, 0, 1}}}),  // No name.
      LoadedRecord(1, 0, "A\x7F", "", 1, {{{0, 0, 1}}}),  // Not printable.
      LoadedRecord(1, 0, "A", "\x1F", 1, {{{0, 0, 1}}}),  // Not printable.
      LoadedRecord(1, 0, std::string_view("A\0B", 3), "", 1,
                   {{{0, 0, 1}}}),                        // After padding.
      LoadedRecord(1, 0, "A", "", 0, {{{0, 0, 1}}}),      // No cores.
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
    records_.clear();

    // The words left after the record ends are ignored.
    std::vector<uint16_t> words = records[i];
    words.insert(words.end(), {3, 1});
    WriteRecord(words);
    WriteRecord({3, 1});
    EXPECT_THAT(records_,
                ElementsAre(DebugPortRecord(DebugPortBreak{.core = 1})));
    EXPECT_THAT(GetDebugPort()->GetModules(), IsEmpty());
    EXPECT_EQ(GetPort(kPort).GetStatus(), 0);
  }
}

TEST_F(DebugPortTest, WordsWithNoRecordAreIgnored) {
  ASSERT_TRUE(InitDebugPort());
  WriteWords({3, 4});
  EXPECT_THAT(records_, IsEmpty());
  WriteRecord({3, 4});
  EXPECT_THAT(records_,
              ElementsAre(DebugPortRecord(DebugPortBreak{.core = 4})));
}

TEST_F(DebugPortTest, MostSegmentsAreTaken) {
  ASSERT_TRUE(InitDebugPort());
  std::vector<std::array<uint16_t, 3>> segments;
  for (int i = 0; i < 256; ++i) {
    segments.push_back({static_cast<uint16_t>(i % 16),
                        static_cast<uint16_t>(i * 0x100), 0x10});
  }
  ASSERT_TRUE(RunRecord(LoadedRecord(1, 0, "BIG", "", 1, segments)));
  const auto& modules = GetDebugPort()->GetModules();
  ASSERT_EQ(modules.size(), 1);
  const DebugPortModule& module = modules.begin()->second;
  ASSERT_EQ(module.segments.size(), 256);
  EXPECT_EQ(module.segments[255],
            (DebugPortSegment{.bank = 15, .address = 0xFF00, .size = 0x10}));
}

TEST_F(DebugPortTest, SegmentMayEndAtTheEndOfItsBank) {
  ASSERT_TRUE(InitDebugPort());
  ASSERT_TRUE(
      RunRecord(LoadedRecord(1, 0, "A", "", 1, {{{0, 0xF000, 0x1000}}})));
  EXPECT_THAT(records_,
              ElementsAre(DebugPortRecord(DebugPortModule{
                  .id = 1,
                  .drive = 0,
                  .name = "A",
                  .cores = 1,
                  .segments = {{.bank = 0, .address = 0xF000, .size = 0x1000}},
              })));
}

TEST_F(DebugPortTest, TakesEachWriteTheCycleAfter) {
  ASSERT_TRUE(InitDebugPort());

  // A loaded record with 2 segments is 19 words. It is taken with its last.
  const std::vector<uint16_t> words =
      LoadedRecord(1, 0, "A", "", 1, {{{0, 0, 1}, {0, 1, 1}}});
  WriteRecord(absl::MakeConstSpan(words).subspan(0, 18));
  EXPECT_EQ(GetPort(kPort).GetStatus(), 0);
  EXPECT_EQ(GetPort(kPort).GetValue(1), 0);
  EXPECT_THAT(records_, IsEmpty());
  WriteWord(words[18]);
  EXPECT_EQ(GetPort(kPort).GetStatus(), 0);
  EXPECT_EQ(records_.size(), 1);
}

TEST_F(DebugPortTest, AProgramWritesFieldsFromRegisters) {
  ASSERT_TRUE(InitDebugPort());
  ASSERT_TRUE(Load(R"---(
    .STACK 16
        MVQ R1, 2              ; Core 2
    start:
        OUTS.ID 1, 00010003h   ; Start a break
        JC NS, start
    core:
        OUTS.IW 1, R1
        JC NS, core
    wait:
        TSTP.I 1
        JC S, wait
        HALT
  )---"));
  ASSERT_TRUE(ExecuteUntilHalt());
  EXPECT_THAT(records_,
              ElementsAre(DebugPortRecord(DebugPortBreak{.core = 2})));
}

TEST_F(DebugPortTest, MalformedStartDropsTheRecord) {
  ASSERT_TRUE(InitDebugPort());
  for (const uint16_t tag : {0x0002, 0x0100, 0xDB00, 0xFFFF}) {
    SCOPED_TRACE(absl::StrFormat("Word 1 %04Xh", tag));
    WriteStart(3);
    WritePort(PortWords::FromWords(3, tag));
    EXPECT_EQ(GetPort(kPort).GetValue(1), 0);
    WriteWord(4);  // With no record in progress, ignored.
    EXPECT_THAT(records_, IsEmpty());
  }
  WriteRecord({3, 4});
  EXPECT_THAT(records_,
              ElementsAre(DebugPortRecord(DebugPortBreak{.core = 4})));
}

TEST_F(DebugPortTest, LostStartStartsNoRecord) {
  ASSERT_TRUE(InitDebugPort());

  // A core reads the start before the debug port takes it.
  std::unique_ptr<Lock> lock = LockPort(kPort);
  ASSERT_TRUE(lock->IsLocked());
  PortWords::FromWords(2, kStartCommand)
      .Store(GetPort(kPort), *lock, Port::T | Port::S);
  PortWords().Load(GetPort(kPort), *lock, Port::T | Port::S);
  lock.reset();
  Execute(1);
  EXPECT_EQ(GetPort(kPort).GetValue(1), 0);

  // So the words after it, an unloaded record's id, are ignored.
  WriteWords({3, 4});
  EXPECT_THAT(records_, IsEmpty());
}

TEST_F(DebugPortTest, WaitsForThePort) {
  ASSERT_TRUE(InitDebugPort());
  std::unique_ptr<Lock> lock = LockPort(kPort);
  ASSERT_TRUE(lock->IsLocked());
  PortWords::FromWords(3, kStartCommand)
      .Store(GetPort(kPort), *lock, Port::T | Port::S);
  Execute(3);
  EXPECT_EQ(GetPort(kPort).GetStatus(), 1);
  EXPECT_THAT(records_, IsEmpty());
  lock.reset();
  Execute(1);
  EXPECT_EQ(GetPort(kPort).GetStatus(), 0);
  WriteWord(5);
  EXPECT_THAT(records_,
              ElementsAre(DebugPortRecord(DebugPortBreak{.core = 5})));
}

TEST_F(DebugPortTest, StartDropsTheRecordInProgress) {
  std::vector<std::array<uint16_t, 3>> segments(256, {0, 0, 1});
  const std::vector<uint16_t> words = LoadedRecord(1, 0, "A", "", 1, segments);
  ASSERT_TRUE(InitDebugPort());

  // However much of a record a program wrote, the next start drops it.
  for (const int count : {1, 2, 12, 13, 14, 780}) {
    SCOPED_TRACE(absl::StrFormat("After %d words", count));
    records_.clear();
    WriteRecord(absl::MakeConstSpan(words).subspan(0, count));
    WriteRecord({3, 6});
    EXPECT_THAT(records_,
                ElementsAre(DebugPortRecord(DebugPortBreak{.core = 6})));
  }
  EXPECT_THAT(GetDebugPort()->GetModules(), IsEmpty());
}

TEST_F(DebugPortTest, KeepsModulesWithNoCallback) {
  ASSERT_TRUE(InitDebugPort(/*with_callback=*/false));
  ASSERT_TRUE(RunRecord(LoadedRecord(1, 0, "A", "", 1, {{{0, 0, 1}}})));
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
