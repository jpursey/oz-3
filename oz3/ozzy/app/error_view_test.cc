// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/error_view.h"

#include <cstdint>
#include <string>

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

using ::testing::ElementsAre;
using ::testing::IsEmpty;

TEST(ErrorViewTest, Properties) {
  ErrorView error;
  EXPECT_EQ(error.GetName(), "error");
  EXPECT_EQ(error.GetPlacement(), ViewPlacement::kFloating);
  EXPECT_EQ(error.GetBorder(), ViewBorder::kBold);
  EXPECT_TRUE(error.IsModal());
  EXPECT_TRUE(error.TakesKeys());
}

TEST(ErrorViewTest, PreferredSizeFitsMessage) {
  ErrorView error;
  const TextSize max = {.columns = 80, .rows = 25};
  error.SetMessage("Failed.");
  EXPECT_EQ(error.GetPreferredTextSize(max),
            (TextSize{.columns = 7, .rows = 1}));
  error.SetMessage("Failed.\nThe second line is longer.");
  EXPECT_EQ(error.GetPreferredTextSize(max),
            (TextSize{.columns = 26, .rows = 2}));
  error.SetMessage(Utf8(U"\u00E9\u00E8"));
  EXPECT_EQ(error.GetPreferredTextSize(max),
            (TextSize{.columns = 2, .rows = 1}));

  // Wrapped at most at the maximum width, or narrower within `max`, and cut
  // at its rows.
  std::string message;
  for (int i = 0; i < 20; ++i) {
    absl::StrAppend(&message, "word ");
  }
  error.SetMessage(message);
  EXPECT_EQ(error.GetPreferredTextSize(max),
            (TextSize{.columns = 59, .rows = 2}));
  EXPECT_EQ(error.GetPreferredTextSize({.columns = 20, .rows = 25}),
            (TextSize{.columns = 19, .rows = 5}));
  EXPECT_EQ(error.GetPreferredTextSize({.columns = 20, .rows = 3}),
            (TextSize{.columns = 19, .rows = 3}));
}

TEST(ErrorViewTest, WrapsBetweenWords) {
  ErrorView error;
  error.SetMessage("aaa bbb ccc");
  EXPECT_THAT(GetRows(error.GetText({.columns = 7, .rows = 2})),
              ElementsAre("aaa bbb", "  ccc  "));
  EXPECT_THAT(GetRows(error.GetText({.columns = 3, .rows = 3})),
              ElementsAre("aaa", "bbb", "ccc"));
  EXPECT_THAT(GetRows(error.GetText({.columns = 5, .rows = 3})),
              ElementsAre(" aaa ", " bbb ", " ccc "));

  // Spaces at a break are dropped.
  error.SetMessage("aaa   bbb");
  EXPECT_THAT(GetRows(error.GetText({.columns = 4, .rows = 2})),
              ElementsAre("aaa ", "bbb "));

  // A word wider than the view is broken within it.
  error.SetMessage("abcdefghij k");
  EXPECT_THAT(GetRows(error.GetText({.columns = 4, .rows = 4})),
              ElementsAre("abcd", "efgh", "ij k", "    "));

  // Code points are cells.
  error.SetMessage(Utf8(U"\u00E9\u00E8 \u2500"));
  EXPECT_THAT(GetRows(error.GetText({.columns = 2, .rows = 2})),
              ElementsAre(Utf8(U"\u00E9\u00E8"), Utf8(U"\u2500 ")));
}

TEST(ErrorViewTest, LinesCentered) {
  ErrorView error;
  error.SetMessage("Failed.\nThe disk is full");
  const TextSize size = error.GetPreferredTextSize({.columns = 80, .rows = 25});
  const TextContent& text = error.GetText(size);
  EXPECT_THAT(GetRows(text),
              ElementsAre("    Failed.     ", "The disk is full"));
  EXPECT_EQ(text.cursor_mode, TextCursorMode::kNone);
}

TEST(ErrorViewTest, TakesEveryKeyAndEnterOrEscapeCloses) {
  ErrorView error;
  ViewSet set;
  ViewRegistration registration = set.Add(&error);
  error.SetMessage("Failed.");
  for (const uint16_t close_key : {kKeyEnter, kKeyEscape}) {
    SCOPED_TRACE(GetKeyName(close_key));
    set.SetShown(&error, true);
    const int64_t stamp = error.GetStamp();
    EXPECT_TRUE(set.HandleKey('x'));
    EXPECT_TRUE(set.HandleKey(kKeyF6));
    EXPECT_TRUE(set.HandleKey(CtrlKey('L')));
    EXPECT_THAT(set.GetDrawn(), ElementsAre(&error));

    EXPECT_TRUE(set.HandleKey(close_key));
    EXPECT_THAT(set.GetDrawn(), IsEmpty());

    // Closing doesn't change what it shows.
    EXPECT_EQ(error.GetStamp(), stamp);
  }
}

TEST(ErrorViewTest, StampsOnlyWhenMessageDiffers) {
  ErrorView error;
  ViewInSet in_set(&error);
  in_set.Changed();
  error.SetMessage("Failed.");
  EXPECT_TRUE(in_set.Changed());
  error.SetMessage("Failed.");
  EXPECT_FALSE(in_set.Changed());
  error.SetMessage("Failed again.");
  EXPECT_TRUE(in_set.Changed());
  EXPECT_THAT(GetRows(error.GetText({.columns = 13, .rows = 1})),
              ElementsAre("Failed again."));
}

}  // namespace
}  // namespace oz3
