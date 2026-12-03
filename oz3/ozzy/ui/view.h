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

// How a frontend places a view it doesn't know by name, as a tiling window
// manager does. The tiled views (main, above, and below) share the area
// without overlapping, and a floating view is drawn over them. Several views
// with one placement stack outward from the main view in their set's order.
enum class ViewPlacement {
  kMain,      // Tiled: the area the other tiled views leave.
  kAbove,     // Tiled: above the main view, at its preferred height.
  kBelow,     // Tiled: below the main view, at its preferred height.
  kFloating,  // Over the tiled views, centered at its preferred size.
};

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
  // as "log"), its placement, its border, and whether it is modal.
  std::string_view GetName() const { return name_; }
  ViewPlacement GetPlacement() const { return placement_; }
  ViewBorder GetBorder() const { return border_; }
  bool IsModal() const { return input_ == ViewInput::kModal; }

  // Returns the stamp of the view's last change (see ViewSet::GetStamp), or 0
  // if it has never been in a set.
  int64_t GetStamp() const { return stamp_; }

  //----------------------------------------------------------------------------
  // Overrides
  //----------------------------------------------------------------------------

  // Called once a frame, before the views are drawn, whether or not it is
  // shown. Does nothing by default.
  virtual void Update();

  // Returns whether the view takes keys now, which may change. A view that
  // doesn't is given none, and focus moves past it. False by default.
  virtual bool TakesKeys() const;

  // Input, while the view has focus. Each returns whether the view took the
  // key. By default, neither takes any.
  virtual bool HandleKey(uint16_t key);
  virtual bool HandleKeyChange(const KeyChange& change);

  // Returns the text size the view wants within `max`: its height for a view
  // above or below the main view, and its size for a floating view. The
  // default is `max`.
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
  View(std::string_view name, ViewPlacement placement, ViewBorder border,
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
  const ViewPlacement placement_;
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
