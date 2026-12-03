// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/status_view.h"

#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_testing.h"

namespace oz3 {
namespace {

using ::testing::Each;
using ::testing::ElementsAre;

TEST(StatusViewTest, Properties) {
  StatusView status;
  EXPECT_EQ(status.GetName(), "status");
  EXPECT_EQ(status.GetPlacement(), ViewPlacement::kAbove);
  EXPECT_EQ(status.GetBorder(), ViewBorder::kNone);
  EXPECT_FALSE(status.IsModal());
  EXPECT_FALSE(status.TakesKeys());
  EXPECT_EQ(status.GetPreferredTextSize({.columns = 80, .rows = 25}),
            (TextSize{.columns = 80, .rows = 1}));
}

TEST(StatusViewTest, TextOnLeftInInverse) {
  StatusView status;
  const TextContent* text = &status.GetText({.columns = 4, .rows = 1});
  EXPECT_THAT(GetRows(*text), ElementsAre("    "));
  EXPECT_THAT(GetRowAttributes(*text, 0), Each(kTextInverse));

  status.SetText("Ozzy: on");
  text = &status.GetText({.columns = 12, .rows = 1});
  EXPECT_THAT(GetRows(*text), ElementsAre("Ozzy: on    "));
  EXPECT_THAT(GetRowAttributes(*text, 0), Each(kTextInverse));
  EXPECT_EQ(text->cursor_mode, TextCursorMode::kNone);

  text = &status.GetText({.columns = 4, .rows = 1});
  EXPECT_THAT(GetRows(*text), ElementsAre("Ozzy"));
  EXPECT_THAT(GetRowAttributes(*text, 0), Each(kTextInverse));
}

TEST(StatusViewTest, StampsOnlyWhenTextDiffers) {
  StatusView status;
  ViewInSet in_set(&status);
  in_set.Changed();
  status.SetText("");
  EXPECT_FALSE(in_set.Changed());
  status.SetText("on");
  EXPECT_TRUE(in_set.Changed());
  status.SetText("on");
  EXPECT_FALSE(in_set.Changed());
  status.SetText("off");
  EXPECT_TRUE(in_set.Changed());
  EXPECT_THAT(GetRows(status.GetText({.columns = 4, .rows = 1})),
              ElementsAre("off "));
}

}  // namespace
}  // namespace oz3
