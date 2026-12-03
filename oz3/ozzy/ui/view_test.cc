// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/ui/view.h"

#include <string>
#include <string_view>

#include "gmock/gmock.h"
#include "gtest/gtest.h"
#include "oz3/devices/screen/screen.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view_testing.h"

namespace oz3 {
namespace {

using ::testing::ElementsAre;

//==============================================================================
// Test views
//==============================================================================

// A view that lays out the text a test sets on its top row, with its cursor
// after it, and counts its layouts.
class TestView final : public View {
 public:
  explicit TestView(std::string_view name,
                    ViewPlacement placement = ViewPlacement::kMain,
                    ViewInput input = ViewInput::kFocused)
      : View(name, placement, ViewBorder::kNone, input) {}

  void Change() { Changed(); }

  // Sets the text the view lays out on its top row, with its cursor after it.
  // The cursor's column counts bytes, so tests give it ASCII.
  void SetText(std::string_view text) {
    text_ = text;
    Changed();
  }

  int GetLayOutCount() const { return lay_out_count_; }

 protected:
  void LayOutText(TextContent& content) const override {
    ++lay_out_count_;
    WriteText(content, {}, text_);
    if (!text_.empty()) {
      content.cursor_mode = TextCursorMode::kFocus;
      content.cursor = {.column = static_cast<int>(text_.size()), .row = 0};
      content.cursor_style = ScreenCursorStyle::kUnderline;
    }
  }

 private:
  std::string text_;
  mutable int lay_out_count_ = 0;
};

// The default behavior of every View override.
class DefaultView final : public View {
 public:
  DefaultView() : View("default", ViewPlacement::kAbove, ViewBorder::kBold) {}

 protected:
  void LayOutText(TextContent& content) const override {}
};

//==============================================================================
// View
//==============================================================================

TEST(ViewTest, Properties) {
  TestView main("main");
  EXPECT_EQ(main.GetName(), "main");
  EXPECT_EQ(main.GetPlacement(), ViewPlacement::kMain);
  EXPECT_EQ(main.GetBorder(), ViewBorder::kNone);
  EXPECT_FALSE(main.IsModal());

  TestView error("error", ViewPlacement::kFloating, ViewInput::kModal);
  EXPECT_EQ(error.GetPlacement(), ViewPlacement::kFloating);
  EXPECT_TRUE(error.IsModal());
}

TEST(ViewTest, Defaults) {
  DefaultView view;
  EXPECT_EQ(view.GetBorder(), ViewBorder::kBold);
  EXPECT_FALSE(view.IsModal());
  EXPECT_FALSE(view.TakesKeys());
  EXPECT_FALSE(view.HandleKey('a'));
  EXPECT_FALSE(view.HandleKeyChange({.key = 'a', .held = true}));
  EXPECT_EQ(view.GetPreferredTextSize({.columns = 10, .rows = 5}),
            (TextSize{.columns = 10, .rows = 5}));
  EXPECT_EQ(view.GetImage(), nullptr);
  view.Update();
}

TEST(ViewTest, NoStampOutsideASet) {
  TestView view("view");
  view.Change();
  EXPECT_EQ(view.GetStamp(), 0);
}

TEST(ViewTest, GetTextLaysOutOnlyAfterChangeOrResize) {
  TestView view("view");
  view.SetText("ab");
  const TextContent& text = view.GetText({.columns = 4, .rows = 2});
  EXPECT_EQ(view.GetLayOutCount(), 1);
  EXPECT_EQ(text.size, (TextSize{.columns = 4, .rows = 2}));
  EXPECT_THAT(GetRows(text), ElementsAre("ab  ", "    "));
  EXPECT_EQ(text.cursor_mode, TextCursorMode::kFocus);
  EXPECT_EQ(text.cursor, (TextPosition{.column = 2, .row = 0}));
  EXPECT_EQ(text.cursor_style, ScreenCursorStyle::kUnderline);

  // The same size, with no change, is the same content, not laid out again.
  const TextCell* cells = text.cells.data();
  EXPECT_EQ(&view.GetText({.columns = 4, .rows = 2}), &text);
  EXPECT_EQ(view.GetLayOutCount(), 1);

  // A change lays it out again, in the same storage, from blank cells with no
  // cursor.
  view.SetText("");
  EXPECT_EQ(&view.GetText({.columns = 4, .rows = 2}), &text);
  EXPECT_EQ(view.GetLayOutCount(), 2);
  EXPECT_EQ(text.cells.data(), cells);
  EXPECT_THAT(GetRows(text), ElementsAre("    ", "    "));
  EXPECT_EQ(text.cursor_mode, TextCursorMode::kNone);
  EXPECT_EQ(text.cursor_style, ScreenCursorStyle::kBlock);

  // So does a new size, and then the same one again.
  view.SetText("xyz");
  EXPECT_THAT(GetRows(view.GetText({.columns = 2, .rows = 1})),
              ElementsAre("xy"));
  EXPECT_EQ(view.GetLayOutCount(), 3);
  view.GetText({.columns = 2, .rows = 1});
  EXPECT_EQ(view.GetLayOutCount(), 3);
  EXPECT_THAT(GetRows(view.GetText({.columns = 4, .rows = 2})),
              ElementsAre("xyz ", "    "));
  EXPECT_EQ(view.GetLayOutCount(), 4);
}

}  // namespace
}  // namespace oz3
