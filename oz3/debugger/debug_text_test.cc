// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/debugger/debug_text.h"

#include <memory>
#include <optional>
#include <string>
#include <string_view>

#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/core/processor.h"
#include "oz3/core/processor_config.h"
#include "oz3/debugger/debugger.h"
#include "oz3/program/program_map.h"

namespace oz3 {
namespace {

using ::testing::HasSubstr;

// Returns the location `text` parses to, or an address after a test failure if
// it doesn't parse.
DebugLocation Parse(std::string_view text) {
  absl::StatusOr<DebugLocation> location = ParseLocation(text);
  EXPECT_TRUE(location.ok()) << text << ": " << location.status();
  return location.value_or(DebugAddress{});
}

// Returns the message of the error parsing `text`, or "" after a test failure
// if it parses.
std::string ParseError(std::string_view text) {
  absl::StatusOr<DebugLocation> location = ParseLocation(text);
  EXPECT_FALSE(location.ok()) << text << " parsed";
  return location.ok() ? "" : std::string(location.status().message());
}

//==============================================================================
// ParseLocation and FormatLocation
//==============================================================================

TEST(DebugTextTest, Address) {
  EXPECT_EQ(Parse("0:1200"), DebugLocation(DebugAddress{0, 0x1200}));
  EXPECT_EQ(Parse(" f:ffFF "), DebugLocation(DebugAddress{15, 0xFFFF}));
  EXPECT_EQ(Parse("00:0"), DebugLocation(DebugAddress{0, 0}));
  EXPECT_EQ(FormatLocation(DebugAddress{0, 0x1200}), "0:1200");
  EXPECT_EQ(FormatLocation(DebugAddress{10, 0xA0}), "A:00A0");
  EXPECT_EQ(Parse("A:00A0"), DebugLocation(DebugAddress{10, 0xA0}));
  EXPECT_EQ(Parse("a:beef"), DebugLocation(DebugAddress{10, 0xBEEF}));

  EXPECT_THAT(ParseError("10:0"), HasSubstr("A bank must be"));
  EXPECT_THAT(ParseError("0:10000"), HasSubstr("An address must be"));
  EXPECT_THAT(ParseError("0:12G"), HasSubstr("An address must be"));
  EXPECT_THAT(ParseError("0:"), HasSubstr("Expected an address"));
  EXPECT_THAT(ParseError("0:12 3"), HasSubstr("Unexpected text"));
  EXPECT_FALSE(ParseLocation("").ok());
  EXPECT_FALSE(ParseLocation("1200").ok());
}

TEST(DebugTextTest, Line) {
  DebugLine line;
  line.file = "loader.oza";
  line.line = 42;
  EXPECT_EQ(Parse("[\"loader.oza\":42]"), DebugLocation(line));
  EXPECT_EQ(FormatLocation(line), "[\"loader.oza\":42]");

  line.module = "<LOADER>";
  line.file = "os/main file.oza";
  line.line = 1;
  EXPECT_EQ(Parse("\"<LOADER>\" [ \"os/main file.oza\" : 1 ]"),
            DebugLocation(line));
  EXPECT_EQ(FormatLocation(line), "\"<LOADER>\"[\"os/main file.oza\":1]");

  EXPECT_THAT(ParseError("[\"a.oza\":0]"), HasSubstr("A line must be"));
  EXPECT_THAT(ParseError("[\"a.oza\":1A]"), HasSubstr("A line must be"));
  EXPECT_THAT(ParseError("[\"a.oza\"]"), HasSubstr("':'"));
  EXPECT_THAT(ParseError("[\"a.oza\":]"), HasSubstr("Expected a line"));
}

TEST(DebugTextTest, Label) {
  DebugLabel label;
  label.label = "MAIN@LOOP";
  EXPECT_EQ(Parse("[MAIN@LOOP]"), DebugLocation(label));
  EXPECT_EQ(FormatLocation(label), "[MAIN@LOOP]");

  label.offset = 0x2A;
  label.module = "OZOS.SYS";
  EXPECT_EQ(Parse("\"OZOS.SYS\"[MAIN@LOOP+2a]"), DebugLocation(label));
  EXPECT_EQ(FormatLocation(label), "\"OZOS.SYS\"[MAIN@LOOP+2A]");

  label = DebugLabel{};
  label.label = "@loop";
  EXPECT_EQ(Parse("[@loop]"), DebugLocation(label));
  label.label = "WAITIN#2@WAIT";
  label.offset = 1;
  EXPECT_EQ(Parse("[WAITIN#2@WAIT+1]"), DebugLocation(label));
  label.offset = 0xBEEF;
  EXPECT_EQ(Parse("[WAITIN#2@WAIT+BEEF]"), DebugLocation(label));
  label.offset = 1;
  EXPECT_EQ(FormatLocation(label), "[WAITIN#2@WAIT+1]");
  label.label = "_A1";
  label.offset = 0;
  EXPECT_EQ(Parse("[_A1]"), DebugLocation(label));

  // A label never starts with a digit, so this is a segment missing its offset.
  EXPECT_THAT(ParseError("[1A]"), HasSubstr("Expected ':'"));
  EXPECT_THAT(ParseError("[MAIN+]"), HasSubstr("Expected an offset"));
  EXPECT_THAT(ParseError("[MAIN+10000]"), HasSubstr("An offset must be"));
  EXPECT_FALSE(ParseLocation("[MAIN").ok());
  EXPECT_FALSE(ParseLocation("MAIN").ok());
  EXPECT_FALSE(ParseLocation("[MAIN] x").ok());
  EXPECT_FALSE(ParseLocation("[MAIN.W]").ok());
}

TEST(DebugTextTest, LabelThatIsAModulesName) {
  // A module's name is a string, so a label is never read as one.
  DebugLabel label;
  label.label = "MAIN";
  EXPECT_EQ(Parse("[MAIN]"), DebugLocation(label));
  label.module = "MAIN";
  EXPECT_EQ(Parse("\"MAIN\"[MAIN]"), DebugLocation(label));
  EXPECT_FALSE(ParseLocation("MAIN[MAIN]").ok());
}

TEST(DebugTextTest, SegmentOffset) {
  DebugSegmentOffset segment{.module = std::string("OZOS.SYS")};
  segment.offset = 0x1A0;
  EXPECT_EQ(Parse("\"OZOS.SYS\"[0:1A0]"), DebugLocation(segment));
  EXPECT_EQ(FormatLocation(segment), "\"OZOS.SYS\"[0:1A0]");

  segment.module = std::nullopt;
  segment.segment = 12;
  segment.offset = 0;
  EXPECT_EQ(Parse("[12:0]"), DebugLocation(segment));
  EXPECT_EQ(FormatLocation(segment), "[12:0]");

  // A file is a string, so a segment is never read as a line.
  DebugLine line;
  line.file = "12";
  EXPECT_EQ(Parse("[\"12\":1]"), DebugLocation(line));

  EXPECT_THAT(ParseError("[A:0]"), HasSubstr("A segment must be"));
  EXPECT_THAT(ParseError("[1A:X]"), HasSubstr("A segment must be"));
  EXPECT_THAT(ParseError("[1A:0]"), HasSubstr("A segment must be"));
  EXPECT_THAT(ParseError("[0:]"), HasSubstr("Expected an offset"));
  EXPECT_THAT(ParseError("[0:X]"), HasSubstr("An offset must be"));
}

TEST(DebugTextTest, ModuleNameWithAnyPrintableCharacter) {
  std::string name;
  for (char c = ' '; c <= '~'; ++c) {
    name.push_back(c);
  }
  DebugSegmentOffset location{.module = name};
  const std::string text = FormatLocation(location);
  EXPECT_EQ(Parse(text), DebugLocation(location));
}

TEST(DebugTextTest, QuoteInString) {
  // A '"' in a string is written "", in a module's name or a file.
  DebugLabel label{.module = "A\"B"};
  label.label = "MAIN";
  EXPECT_EQ(Parse(R"("A""B"[MAIN])"), DebugLocation(label));
  EXPECT_EQ(FormatLocation(label), R"("A""B"[MAIN])");

  DebugLine line{.module = "\""};
  line.file = "say \"hi\".oza";
  line.line = 3;
  EXPECT_EQ(Parse(R"(""""["say ""hi"".oza":3])"), DebugLocation(line));
  EXPECT_EQ(FormatLocation(line), R"(""""["say ""hi"".oza":3])");

  EXPECT_FALSE(ParseLocation(R"("A"B"[MAIN])").ok());
}

//==============================================================================
// FormatAddress
//==============================================================================

TEST(DebugTextTest, FormatAddress) {
  Processor processor(ProcessorConfig::MultiBank(2));
  Debugger debugger;
  debugger.Attach(&processor, {});
  absl::StatusOr<ProgramMap> map =
      ProgramMap::Create({"main.oza"}, {"code", "data"}, {},
                         {{.name = "MAIN", .segment = 0, .offset = 0x10},
                          {.name = "MAIN@LOOP", .segment = 0, .offset = 0x14}},
                         {});
  ASSERT_TRUE(map.ok()) << map.status();
  ASSERT_TRUE(
      debugger
          .AddModule(
              1, {.name = "OZOS.SYS",
                  .segments = {{.bank = 0, .address = 0x1000, .size = 0x100},
                               {.bank = 1, .address = 0, .size = 0x100}},
                  .map = std::make_shared<ProgramMap>(*std::move(map))})
          .ok());
  ASSERT_TRUE(
      debugger
          .AddModule(
              2, {.name = "A\"B",
                  .segments = {{.bank = 0, .address = 0x2000, .size = 0x10}}})
          .ok());
  ASSERT_TRUE(
      debugger
          .AddModule(
              3, {.name = "<LOADER>",
                  .segments = {{.bank = 0, .address = 0x3000, .size = 0x10}}})
          .ok());

  EXPECT_EQ(FormatAddress(debugger, {0, 0x1000}), "\"OZOS.SYS\"[0:0]");
  EXPECT_EQ(FormatAddress(debugger, {0, 0x1010}), "\"OZOS.SYS\"[MAIN]");
  EXPECT_EQ(FormatAddress(debugger, {0, 0x1013}), "\"OZOS.SYS\"[MAIN+3]");
  EXPECT_EQ(FormatAddress(debugger, {0, 0x10FF}), "\"OZOS.SYS\"[MAIN@LOOP+EB]");
  EXPECT_EQ(FormatAddress(debugger, {1, 0x1A}), "\"OZOS.SYS\"[1:1A]");
  EXPECT_EQ(FormatAddress(debugger, {0, 0x3002}), "\"<LOADER>\"[0:2]");
  EXPECT_EQ(FormatAddress(debugger, {0, 0x2000}), R"("A""B"[0:0])");
  ASSERT_TRUE(
      debugger
          .AddModule(4,
                     {.name = "A\nB",
                      .segments = {{.bank = 0, .address = 0x4000, .size = 1}}})
          .ok());
  EXPECT_EQ(FormatAddress(debugger, {0, 0x4000}), "0:4000");
  EXPECT_EQ(FormatAddress(debugger, {0, 0x1100}), "0:1100");
  EXPECT_EQ(FormatAddress(debugger, {1, 0xFFFF}), "1:FFFF");
}

//==============================================================================
// FormatStops
//==============================================================================

TEST(DebugTextTest, FormatStops) {
  EXPECT_EQ(FormatStops({}), "Running");
  EXPECT_EQ(FormatStops({{.core = 1, .reason = DebugStop::Reason::kStep}}),
            "Stopped: core 1 stepped");
  EXPECT_EQ(FormatStops({{.core = 0,
                          .reason = DebugStop::Reason::kBreakpoint,
                          .breakpoint = 2},
                         {.core = 2, .reason = DebugStop::Reason::kStep},
                         {.core = 3, .reason = DebugStop::Reason::kBreak}}),
            "Stopped: core 0 at breakpoint 2, core 2 stepped, core 3 at a "
            "break");
}

}  // namespace
}  // namespace oz3
