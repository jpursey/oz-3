// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/choice_view.h"

#include <cstdint>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/strings/str_cat.h"
#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/ui/keys.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_set.h"
#include "oz3/ozzy/ui/view_testing.h"

namespace oz3 {
namespace {

using ::testing::Each;
using ::testing::ElementsAre;
using ::testing::IsEmpty;

// Tests of a choice in a view set, as the panel shows it.
class ChoiceViewTest : public ::testing::Test {
 protected:
  // Sets a choice of `options`, keeping its handle, whose callback keeps the
  // chosen option, as "<index> <text>", and shows the view.
  void SetChoice(std::vector<std::string> options) {
    handle_ = choice_.SetChoice(
        "Which?", std::move(options), [this](int index, std::string_view text) {
          chosen_.push_back(absl::StrCat(index, " ", text));
        });
    set_.SetShown(&choice_, true);
  }

  // Gives the set `key`, which the choice must take.
  void Press(uint16_t key) { EXPECT_TRUE(set_.HandleKey(key)); }

  // Returns the choice's rows at `size`.
  std::vector<std::string> GetRowsAt(TextSize size) {
    return GetRows(choice_.GetText(size));
  }

  ChoiceView choice_;
  ViewSet set_;
  ViewRegistration registration_ =
      set_.Add(&choice_, {.area = ViewArea::kFloating});
  ChoiceHandle handle_;
  std::vector<std::string> chosen_;
};

TEST_F(ChoiceViewTest, Properties) {
  EXPECT_EQ(choice_.GetName(), "choice");
  EXPECT_EQ(choice_.GetBorder(), ViewBorder::kBold);
  EXPECT_TRUE(choice_.IsModal());
  EXPECT_TRUE(choice_.TakesKeys());
  EXPECT_FALSE(choice_.IsOpen());
}

TEST_F(ChoiceViewTest, PreferredSizeFitsQuestionAndOptions) {
  const TextSize max = {.columns = 80, .rows = 25};
  SetChoice({"a", "b"});
  EXPECT_EQ(choice_.GetPreferredTextSize(max),
            (TextSize{.columns = 6, .rows = 3}));

  // The options are indented a cell.
  SetChoice({"An option"});
  EXPECT_EQ(choice_.GetPreferredTextSize(max),
            (TextSize{.columns = 10, .rows = 2}));

  // At most kMaxColumns wide, and within `max`.
  SetChoice({std::string(100, 'x'), "b", "c"});
  EXPECT_EQ(choice_.GetPreferredTextSize(max),
            (TextSize{.columns = ChoiceView::kMaxColumns, .rows = 4}));
  EXPECT_EQ(choice_.GetPreferredTextSize({.columns = 20, .rows = 2}),
            (TextSize{.columns = 20, .rows = 2}));
}

TEST_F(ChoiceViewTest, ShowsTheSelectedOptionInInverse) {
  SetChoice({"one", "two"});
  const TextSize size = {.columns = 6, .rows = 3};
  EXPECT_THAT(GetRowsAt(size), ElementsAre("Which?", " one  ", " two  "));
  const TextContent& text = choice_.GetText(size);
  EXPECT_THAT(GetRowAttributes(text, 0), Each(0));
  EXPECT_THAT(GetRowAttributes(text, 1), Each(kTextInverse));
  EXPECT_THAT(GetRowAttributes(text, 2), Each(0));
  EXPECT_EQ(text.cursor_mode, TextCursorMode::kNone);
}

TEST_F(ChoiceViewTest, EnterChoosesTheSelectedOption) {
  SetChoice({"one", "two", "three"});
  EXPECT_TRUE(choice_.IsOpen());
  Press(kKeyDown);
  Press(kKeyDown);
  Press(kKeyUp);
  EXPECT_THAT(chosen_, IsEmpty());
  Press(kKeyEnter);
  EXPECT_THAT(set_.GetDrawn(), IsEmpty());
  EXPECT_FALSE(choice_.IsOpen());
  EXPECT_THAT(chosen_, ElementsAre("1 two"));

  // It runs once.
  set_.SetShown(&choice_, true);
  Press(kKeyEnter);
  EXPECT_THAT(chosen_, ElementsAre("1 two"));
}

TEST_F(ChoiceViewTest, CallbackMaySetAnotherChoice) {
  handle_ = choice_.SetChoice(
      "Which?", {"one"}, [this](int, std::string_view) { SetChoice({"two"}); });
  set_.SetShown(&choice_, true);
  Press(kKeyEnter);
  EXPECT_TRUE(choice_.IsOpen());
  EXPECT_THAT(set_.GetDrawn(), ElementsAre(&choice_));
  Press(kKeyEnter);
  EXPECT_THAT(chosen_, ElementsAre("0 two"));
}

TEST_F(ChoiceViewTest, MovesWithinTheOptions) {
  SetChoice({"0", "1", "2", "3", "4", "5"});

  // The options show 2 rows, a page.
  const TextSize size = {.columns = 6, .rows = 3};
  EXPECT_THAT(GetRowsAt(size), ElementsAre("Which?", " 0    ", " 1    "));
  Press(kKeyUp);
  Press(kKeyPageDown);
  EXPECT_THAT(GetRowsAt(size), ElementsAre("Which?", " 1    ", " 2    "));
  Press(kKeyEnd);
  Press(kKeyDown);
  EXPECT_THAT(GetRowsAt(size), ElementsAre("Which?", " 4    ", " 5    "));
  Press(kKeyPageUp);
  EXPECT_THAT(GetRowsAt(size), ElementsAre("Which?", " 3    ", " 4    "));
  Press(kKeyHome);
  EXPECT_THAT(GetRowsAt(size), ElementsAre("Which?", " 0    ", " 1    "));
  Press(kKeyEnd);
  Press(kKeyPageUp);
  Press(kKeyEnter);
  EXPECT_THAT(chosen_, ElementsAre("3 3"));
}

TEST_F(ChoiceViewTest, TakesEveryKeyAndEscapeCancels) {
  SetChoice({"one", "two"});
  Press('x');
  Press(kKeyF6);
  Press(CtrlKey('L'));
  EXPECT_THAT(set_.GetDrawn(), ElementsAre(&choice_));

  Press(kKeyEscape);
  EXPECT_THAT(set_.GetDrawn(), IsEmpty());
  EXPECT_FALSE(choice_.IsOpen());
  EXPECT_THAT(chosen_, IsEmpty());
}

TEST_F(ChoiceViewTest, AnotherChoiceReplacesIt) {
  SetChoice({"one", "two"});
  Press(kKeyDown);
  ChoiceHandle first = std::move(handle_);
  SetChoice({"three", "four"});
  EXPECT_THAT(GetRowsAt({.columns = 6, .rows = 3}),
              ElementsAre("Which?", " three", " four "));

  // The first's handle no longer cancels it.
  first = ChoiceHandle();
  EXPECT_TRUE(choice_.IsOpen());
  Press(kKeyEnter);
  EXPECT_THAT(chosen_, ElementsAre("0 three"));
}

TEST_F(ChoiceViewTest, DestroyingTheHandleCancels) {
  SetChoice({"one", "two"});
  handle_ = ChoiceHandle();
  EXPECT_FALSE(choice_.IsOpen());
  EXPECT_THAT(set_.GetDrawn(), IsEmpty());

  // Its keys then do nothing.
  set_.SetShown(&choice_, true);
  Press(kKeyEnter);
  EXPECT_THAT(chosen_, IsEmpty());

  // A moved handle cancels it once, from where it was moved to.
  SetChoice({"one", "two"});
  {
    ChoiceHandle moved(std::move(handle_));
    EXPECT_TRUE(choice_.IsOpen());
  }
  EXPECT_FALSE(choice_.IsOpen());
}

}  // namespace
}  // namespace oz3
