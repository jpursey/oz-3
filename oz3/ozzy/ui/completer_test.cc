// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/ui/completer.h"

#include <string>
#include <vector>

#include "gmock/gmock.h"
#include "gtest/gtest.h"

namespace oz3 {
namespace {

using ::testing::ElementsAre;
using ::testing::IsEmpty;

TEST(WordCompleterTest, CompletesFixedWords) {
  const WordCompleter completer({"set", "Clear", "switch", "SET"});
  EXPECT_THAT(completer.Complete(""),
              ElementsAre("set", "Clear", "switch", "SET"));
  EXPECT_THAT(completer.Complete("s"), ElementsAre("set", "switch", "SET"));
  EXPECT_THAT(completer.Complete("Se"), ElementsAre("set", "SET"));
  EXPECT_THAT(completer.Complete("cLEAR"), ElementsAre("Clear"));
  EXPECT_THAT(completer.Complete("clears"), IsEmpty());
}

TEST(WordCompleterTest, CompletesWordsReadOnEachCompletion) {
  std::vector<std::string> ids = {"3", "1"};
  int reads = 0;
  const WordCompleter completer([&ids, &reads] {
    ++reads;
    return ids;
  });
  EXPECT_EQ(reads, 0);
  EXPECT_THAT(completer.Complete(""), ElementsAre("3", "1"));
  ids.push_back("12");
  EXPECT_THAT(completer.Complete("1"), ElementsAre("1", "12"));
  EXPECT_EQ(reads, 2);
}

TEST(WordCompleterTest, CompletesStringsWithTheirQuotes) {
  const WordCompleter completer({"\"a b/", "\"A\"", "a"});
  EXPECT_THAT(completer.Complete("\""), ElementsAre("\"a b/", "\"A\""));
  EXPECT_THAT(completer.Complete("\"a "), ElementsAre("\"a b/"));
}

}  // namespace
}  // namespace oz3
