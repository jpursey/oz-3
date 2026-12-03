// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_VIEW_H_
#define OZ3_OZZY_APP_VIEW_H_

#include <cstdint>
#include <string>
#include <string_view>
#include <vector>

#include "oz3/devices/screen/screen.h"
#include "oz3/ozzy/app/frontend_keys.h"

namespace oz3 {

class ViewSet;

//==============================================================================
// Text and image content
//==============================================================================

// A size, and a position from the top left, in cells.
struct TextSize {
  bool operator==(const TextSize&) const = default;

  int columns = 0;
  int rows = 0;
};
struct TextPosition {
  bool operator==(const TextPosition&) const = default;

  int column = 0;
  int row = 0;
};

// The attributes of a text cell, which are a screen cell's high byte (see
// screen.h), so a screen's cells keep theirs. These are the ones text shows;
// a frontend leaves out the rest (the alternate glyphs, and the left and right
// lines).
inline constexpr uint8_t kTextInverse = kScreenInverse >> 8;
inline constexpr uint8_t kTextFaint = kScreenHalfIntensity >> 8;
inline constexpr uint8_t kTextBlink = kScreenBlink >> 8;
inline constexpr uint8_t kTextUnderline = kScreenLineBottom >> 8;
inline constexpr uint8_t kTextOverline = kScreenLineTop >> 8;

// A cell of text content: one code point (a Unicode scalar value, as the
// writing functions always give), and its attributes (the kText constants
// above). A frontend encodes the code point as it draws it.
struct TextCell {
  bool operator==(const TextCell&) const = default;

  char32_t code_point = U' ';
  uint8_t attributes = 0;
};
static_assert(sizeof(TextCell) <= 8, "A text cell is small, with no heap");

// How text content's cursor is shown.
enum class TextCursorMode {
  // No cursor.
  kNone,

  // Where typing goes, which a frontend shows with its own cursor (such as the
  // terminal's), only while the view is focused and takes keys (see
  // ViewSet::GetKeyFocus). It blinks if `cursor_blinks`.
  kFocus,

  // Part of what the view shows, which a frontend draws in the view's cells
  // in its style, whatever has focus. It never blinks by itself: a view blinks
  // it by changing between kNone and kCustom.
  kCustom,
};

// A view's content as text at a size: size.columns * size.rows cells, row by
// row, and its cursor, if it has one where it is shown. Content is kept and
// written in place (see ResetTextContent), so its cells' storage is reused
// from one layout to the next.
struct TextContent {
  bool operator==(const TextContent&) const = default;

  TextSize size;
  std::vector<TextCell> cells;

  // The cursor: its position, style, and whether it blinks, which have no
  // meaning while its mode is kNone, and whether it blinks only for kFocus.
  TextCursorMode cursor_mode = TextCursorMode::kNone;
  TextPosition cursor;
  ScreenCursorStyle cursor_style = ScreenCursorStyle::kBlock;
  bool cursor_blinks = true;
};

// A view's content as an image: width * height gray levels (0 black to 255
// full), row by row from the top, which a frontend tints and scales. A pixel
// is `pixel_aspect` times as tall as it is wide. A view keeps its own, and
// updates its levels in place.
struct ImageContent {
  bool operator==(const ImageContent&) const = default;

  int width = 0;
  int height = 0;
  float pixel_aspect = 1.0f;
  std::vector<uint8_t> levels;
};

//==============================================================================
// Writing text content
//==============================================================================

// Functions that views lay out their text with. Each code point of `text`
// (UTF-8) is one cell, and a byte that isn't valid UTF-8 is one cell of
// U+FFFD. Whatever falls outside the content is cut off.

// Makes `content` of `size`, with every cell a space with no attributes, and
// no cursor (kNone, with the default position and style). Its cells' storage is
// reused, so it allocates only to grow.
void ResetTextContent(TextContent& content, TextSize size);

// Returns the number of cells `text` takes.
int GetTextCellCount(std::string_view text);

// Returns the start of `text` that takes its first `cells` cells, or all of it
// if it takes fewer.
std::string_view GetTextCells(std::string_view text, int cells);

// Writes `text` from `position` rightward, with `attributes` on each of its
// cells.
void WriteText(TextContent& content, TextPosition position,
               std::string_view text, uint8_t attributes = 0);

// Writes `text` on `row`, centered in the content's width, with any odd cell
// on the right. Text wider than the content shows its middle.
void WriteCenteredText(TextContent& content, int row, std::string_view text,
                       uint8_t attributes = 0);

// Sets the attributes of every cell on `row` to `attributes`.
void SetTextAttributes(TextContent& content, int row, uint8_t attributes);

// How a frontend frames a view, outside its size: none, single-line, or
// double-line box characters.
enum class ViewBorder { kNone, kNormal, kBold };

// Writes a frame of box characters (single-line for kNormal, double-line for
// kBold, and none for kNone) around the area at `position` of `size`, in the
// cells just outside it, with no attributes.
void WriteTextFrame(TextContent& content, TextPosition position, TextSize size,
                    ViewBorder border);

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

//==============================================================================
// ViewRegistration
//==============================================================================

// Keeps a view in its ViewSet, and removes it when destroyed. An empty one
// (default constructed, moved from, or reset) holds nothing. It must be
// destroyed before both the view and the set.
class ViewRegistration final {
 public:
  ViewRegistration() = default;
  ViewRegistration(ViewRegistration&& other);
  ViewRegistration& operator=(ViewRegistration&& other);
  ~ViewRegistration();

  // Removes the view it holds now, if any, and holds nothing.
  void Reset();

 private:
  friend class ViewSet;

  ViewRegistration(ViewSet* set, View* view) : set_(set), view_(view) {}

  ViewSet* set_ = nullptr;
  View* view_ = nullptr;
};

//==============================================================================
// ViewSet
//==============================================================================

// The views an app shows, in drawing order (bottom up), which are drawn, and
// which has focus. It must outlive every registration it gives.
//
// A view is drawn while it is shown (see SetShown), and it is the main view
// (ViewPlacement::kMain), modal, or one of the tool views while they are shown
// (see SetToolViewsShown). The tool views are every other view, such as an
// app's controls around its main view.
//
// Focus is on a drawn view, or none. Showing a modal view gives it focus, and
// hiding it gives focus back to what had it before, so the modal views open
// at once are a stack, the focus on the last opened.
class ViewSet final {
 public:
  ViewSet() = default;
  ViewSet(const ViewSet&) = delete;
  ViewSet& operator=(const ViewSet&) = delete;
  ~ViewSet();

  //----------------------------------------------------------------------------
  // Views
  //----------------------------------------------------------------------------

  // Adds `view` on top of the others, hidden. It is removed when the handle is
  // destroyed, which must be before `view` is, and focus moves as if it were
  // hidden. `view` must not be in a set, and its name must not be another's in
  // this one.
  ViewRegistration Add(View* view);

  // Shows or hides `view`, which must be in the set: whether it is drawn while
  // the rules above allow it. A focused view that is no longer drawn loses
  // focus to the next view as FocusNext finds it, or to none.
  void SetShown(View* view, bool shown);
  bool IsShown(const View* view) const;

  // Shows or hides the tool views, as a group, keeping each view's own shown
  // state. They are hidden at first.
  void SetToolViewsShown(bool shown);
  bool AreToolViewsShown() const { return tool_views_shown_; }

  // Returns whether `view` is drawn.
  bool IsDrawn(const View* view) const;

  //----------------------------------------------------------------------------
  // Focus and keys
  //----------------------------------------------------------------------------

  // Gives focus to `view`, which must be drawn, or to none if it is null. A
  // focused view that doesn't take keys at the moment (see View::TakesKeys)
  // keeps focus, and is given keys once it does. While a modal view has focus,
  // a view that isn't modal is given focus once the modal views are hidden.
  void SetFocus(View* view);
  View* GetFocus() const { return focus_; }

  // Returns the focused view if it takes keys, which is where keys go and
  // where a frontend shows a focus cursor (see TextCursorMode::kFocus), or
  // null.
  const View* GetKeyFocus() const;

  // Moves focus to the next drawn view that takes keys and isn't modal after
  // the focused one, or before it if `backward`, wrapping around. With no
  // focused view, it is the first such view (or the last, if `backward`).
  // Focus is unchanged if no other view takes keys, or a modal view has it.
  void FocusNext(bool backward);

  // Gives `key` to the focused view if it takes keys. Returns whether it took
  // it.
  bool HandleKey(uint16_t key);
  bool HandleKeyChange(const KeyChange& change);

  //----------------------------------------------------------------------------
  // Drawing
  //----------------------------------------------------------------------------

  // Calls every view's Update, bottom up. A view's Update must not add or
  // remove views.
  void Update();

  // Returns the drawn views, bottom up.
  std::vector<const View*> GetDrawn() const;

  // Returns the newest stamp of any view in the set, or of the last change to
  // which views are in it, drawn, or focused. Stamps come from one sequence
  // for the whole set, so a frontend keeps a single number: the newest stamp
  // it drew.
  int64_t GetStamp() const { return stamp_; }

 private:
  friend class View;
  friend class ViewRegistration;

  struct Entry {
    View* view;
    bool shown;
  };

  // A modal view that is open, and the focus it gives back when it hides.
  struct OpenModal {
    View* view;
    View* focus_before;
  };

  int64_t NextStamp() { return ++stamp_; }
  void Remove(View* view);
  int FindIndex(const View* view) const;  // -1 if it isn't in the set.
  bool IsDrawn(const Entry& entry) const;
  View* FindNextFocus(const View* from, bool backward) const;

  // Sets focus_ to `view`, telling the views that gain and lose it.
  void ChangeFocus(View* view);

  // Updates focus and the open modal views after a change to which views are
  // drawn.
  void UpdateFocus();

  std::vector<Entry> entries_;
  View* focus_ = nullptr;
  bool tool_views_shown_ = false;

  // The modal views drawn, in the order they were shown.
  std::vector<OpenModal> open_modals_;

  int64_t stamp_ = 0;
  bool updating_ = false;  // In Update, when views can't be added or removed.
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_VIEW_H_
