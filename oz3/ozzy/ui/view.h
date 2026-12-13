// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_UI_VIEW_H_
#define OZ3_OZZY_UI_VIEW_H_

#include <cstdint>
#include <string>
#include <string_view>

#include "oz3/ozzy/ui/image_content.h"
#include "oz3/ozzy/ui/keys.h"
#include "oz3/ozzy/ui/text_content.h"

namespace oz3 {

class ViewSet;

//==============================================================================
// View
//==============================================================================

// The parts of an app's layout, as an editor's are, which a frontend lays out.
// The header and footer are rows across the top and bottom, each stacking its
// views. The main view has the space the others leave. The left, right, and
// bottom are around it, each holding tabs (see ViewPlacement), which show one
// at a time, the selected tab's views splitting the area. A floating view is
// over the rest, centered.
enum class ViewArea {
  kHeader,
  kFooter,
  kMain,
  kLeft,
  kRight,
  kBottom,
  kFloating,
};

// Returns whether `area` holds tabs: the left, right, or bottom.
constexpr bool IsTabbedArea(ViewArea area) {
  return area == ViewArea::kLeft || area == ViewArea::kRight ||
         area == ViewArea::kBottom;
}

// Where a view is in its set's layout: its area, the tab it is in, its order
// there, lowest first (the top, or the left), with views of the same order in
// the order they were added, and its title. Only the left, right, and bottom
// have tabs, so a view in another area has none (an empty tab), and no title.
// The tabs are in the order of their lowest views, as views are.
//
// A frontend shows a view's title above it where its tab has a view above it,
// as in the left and right. The tab's first view is under the tab's name, and
// the bottom's views are side by side, so their titles aren't shown.
struct ViewPlacement {
  bool operator==(const ViewPlacement&) const = default;

  ViewArea area = ViewArea::kMain;
  std::string tab;
  int order = 0;
  std::string title;
};

// How the bottom area is laid out: across the whole width, below the left,
// main, and right (full), or below the main view only, between the left and
// right (between).
enum class ViewBottomLayout { kFull, kBetween };

// Whether a view is modal: it takes focus while it is shown, and gives it back
// once hidden (see ViewSet).
enum class ViewInput { kFocused, kModal };

// Something an app shows. A view lays out its content as text at the size a
// frontend gives it, and may also have an image, which a frontend that draws
// pixels uses in place of the text. It takes keys while it has focus, which a
// modal view takes while it is shown.
//
// Every change to what a view shows must call Changed(), or a frontend won't
// draw it, and GetText keeps the text laid out before it. A view is in at most
// one ViewSet at a time, and must outlive its registration there. Views are
// used on one thread, the app's: GetText's layout is cached in the view.
class View {
 public:
  View(const View&) = delete;
  View& operator=(const View&) = delete;
  virtual ~View();

  //----------------------------------------------------------------------------
  // Properties
  //----------------------------------------------------------------------------

  // What the view is, which never changes: its name, unique in its set (such
  // as "log"), its border, which a frontend draws only while the view floats
  // (as the layout frames the other areas), and whether it is modal. Where it
  // is placed is its set's (see ViewSet::Add).
  std::string_view GetName() const { return name_; }
  ViewBorder GetBorder() const { return border_; }
  bool IsModal() const { return input_ == ViewInput::kModal; }

  // Returns the stamp of the view's last change (see ViewSet::GetStamp), or 0
  // if it has never been in a set.
  int64_t GetStamp() const { return stamp_; }

  // Reveals the view in its set (see ViewSet::Reveal), if it is in one.
  void Reveal();

  //----------------------------------------------------------------------------
  // Overrides
  //----------------------------------------------------------------------------

  // Called once a frame, before the views are drawn, whether or not it is
  // shown. Does nothing by default.
  virtual void Update();

  // Returns whether the view takes keys now, which may change. A view that
  // doesn't is given none, and focus moves past it. False by default. It is
  // only asked of a view outside the left, right, and bottom: a view in one of
  // those can always have focus, so its area's tabs can be selected.
  virtual bool TakesKeys() const;

  // Input, while the view has focus. Each returns whether the view took the
  // key, which is false for a key it has nothing to act on. By default,
  // neither takes any.
  virtual bool HandleKey(uint16_t key);
  virtual bool HandleKeyChange(const KeyChange& change);

  // Returns the text size the view wants within `max`, which a frontend gives
  // it as much of as its area allows. The default is `max`.
  virtual TextSize GetPreferredTextSize(TextSize max) const;

  // Returns the view's image, such as the screen's pixels, or null if it has
  // none (the default). Its size is its own: a frontend scales it to the
  // view's area. The view owns it, and it is valid while the view lives (and
  // while it returns it), its levels changing in place at Update or a
  // change.
  virtual const ImageContent* GetImage() const;

  //----------------------------------------------------------------------------
  // Text
  //----------------------------------------------------------------------------

  // Returns the view's text laid out at `size`, which the view owns. It is
  // laid out again (see LayOutText) only when the size differs from the last
  // call's, or the view changed since; otherwise it is the same content,
  // untouched. So a resize is only a new size, and asking when nothing
  // changed costs nothing.
  //
  // A view keeps one layout, at the last size asked for, so the content is
  // valid until the view's next GetText, or its destruction: a frontend asks
  // at one size, uses it while drawing, and doesn't keep it.
  const TextContent& GetText(TextSize size) const;

 protected:
  explicit View(std::string_view name, ViewBorder border = ViewBorder::kNone,
                ViewInput input = ViewInput::kFocused);

  // Stamps a change of the view's text or image, which every change calls.
  // The text is laid out again at the next GetText.
  void Changed();

  // Returns the size the text was last laid out at (see GetText), or zero by
  // zero if it never was.
  TextSize GetLaidOutSize() const { return text_.size; }

  // Hides the view in its set, if it is in one, such as when a key it handles
  // dismisses it.
  void Close();

  // Called when the view gains or loses its set's focus, with whether it has
  // it now. It must not change the set. Does nothing by default.
  virtual void OnFocusChange(bool has_focus);

  // Lays out the view's text in `content`, which ResetTextContent has made the
  // size asked for, all spaces with no cursor.
  virtual void LayOutText(TextContent& content) const = 0;

 private:
  friend class ViewSet;

  const std::string name_;
  const ViewBorder border_;
  const ViewInput input_;
  ViewSet* set_ = nullptr;
  int64_t stamp_ = 0;

  // The text as last laid out, which GetText keeps until the size or the view
  // changes.
  mutable TextContent text_;
  mutable bool text_current_ = false;
};

}  // namespace oz3

#endif  // OZ3_OZZY_UI_VIEW_H_
