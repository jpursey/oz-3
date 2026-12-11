// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_MACHINE_VIEW_H_
#define OZ3_OZZY_APP_MACHINE_VIEW_H_

#include <bitset>
#include <cstdint>
#include <optional>
#include <string_view>

#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/app/debug_target.h"
#include "oz3/ozzy/app/teletype_view.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/ui/image_content.h"
#include "oz3/ozzy/ui/keys.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"

namespace oz3 {

// The Ozzy itself, as a view: its screen, or without one, its teletype's
// lines, and its keyboard. It shows an Ozzy while one is attached, and says
// the Ozzy is off while none is.
//
// With a screen, the text is the screen's cells as of its last refresh, or as
// they are at each stop in the debugger, each character as its code point (see
// GetCharacterCodePoint) with its attributes, and the screen's cursor,
// centered in the view, with every cell around it kSurround, faint. Where the
// screen doesn't fit, the text says so. Without a screen, the text is the
// teletype's lines (see TeletypeView). With neither, the text says so.
class MachineView final : public View {
 public:
  // The view's name in its set.
  static constexpr std::string_view kName = "machine";

  // The character in every cell around the screen, drawn faint.
  static constexpr char32_t kSurround = U'\u2591';

  //----------------------------------------------------------------------------
  // Construction / Destruction
  //----------------------------------------------------------------------------

  // Creates the view with no Ozzy attached, which shows the screen as it is
  // at each of `target`'s stops. `target` must outlive this.
  explicit MachineView(const DebugTarget* target);
  ~MachineView() override = default;

  //----------------------------------------------------------------------------
  // Operations
  //----------------------------------------------------------------------------

  // Shows `ozzy`, which must not be null, and must outlive its attachment. No
  // Ozzy may be attached already. The teletype's lines start empty.
  void Attach(Ozzy* ozzy);

  // Stops showing the Ozzy attached, which there must be, taking the
  // teletype's last output (so a bell it printed still rings) and releasing the
  // keys it holds, so the view says the Ozzy is off. Called before the Ozzy
  // powers off.
  void Detach();

  // Returns whether the teletype printed a bell since the last call, even one
  // printed by an Ozzy since detached.
  bool TakeBell();

  // Pauses the view's keys, or resumes them: while paused, as while the Ozzy is
  // stopped in the debugger, the view takes no keys. Pausing releases every key
  // it holds, so none stays held while the program can't see its release. The
  // view isn't paused at first, and stays as it is set through attaching and
  // detaching.
  void SetPaused(bool paused);

  //----------------------------------------------------------------------------
  // View overrides
  //----------------------------------------------------------------------------

  // Takes the teletype's output into its lines, and notes a screen's refresh,
  // or takes the screen's picture at a stop (see Screen::TakePicture), each a
  // change, whether or not the view is shown.
  void Update() override;

  // Keys are taken while an Ozzy with a keyboard is attached and the view isn't
  // paused, and go to its keyboard: typed keys, and keys pressed and released.
  bool TakesKeys() const override;
  bool HandleKey(uint16_t key) override;
  bool HandleKeyChange(const KeyChange& change) override;

  // With a screen, the screen's size in cells, within `max`, so the rest of
  // the console goes to the views beside it. Without one, `max`. With no Ozzy
  // attached, what it preferred for the last Ozzy attached, so the layout stays
  // put through power off and on, or `max` before any.
  TextSize GetPreferredTextSize(TextSize max) const override;

  // Returns the screen's pixels as gray levels (off 0, dim 128, and bright
  // 255) as of its last refresh or stop, each twice as tall as it is wide, or
  // null if the screen draws none, or has neither refreshed nor stopped yet.
  const ImageContent* GetImage() const override;

 protected:
  void LayOutText(TextContent& content) const override;

  // Releases every key the view holds down in the keyboard once it loses
  // focus, so none stays held while the program can't see its release.
  void OnFocusChange(bool has_focus) override;

 private:
  //----------------------------------------------------------------------------
  // Implementation
  //----------------------------------------------------------------------------

  // Lays out the screen's picture in `content`, or the message saying it
  // doesn't fit.
  void LayOutScreen(TextContent& content) const;

  // Releases every key the view holds down in the keyboard.
  void ReleaseKeys();

  // Copies the screen's pixels into image_.
  void UpdateImage();

  const DebugTarget* const target_;
  Ozzy* ozzy_ = nullptr;  // The Ozzy attached, or null for none.

  // The teletype's lines, while an Ozzy without a screen is attached.
  std::optional<TeletypeView> teletype_view_;

  // The screen's frame count and the target's stop count last shown, and
  // whether the screen's picture has been shown since the Ozzy was attached,
  // which it is at its first refresh or stop.
  int64_t frame_count_ = 0;
  int stop_count_ = 0;
  bool has_picture_ = false;

  // The screen's pixels, with no levels while there are none to show.
  ImageContent image_;

  // Whether the teletype printed a bell that TakeBell hasn't returned.
  bool bell_ = false;

  bool paused_ = false;

  // The size GetPreferredTextSize prefers, set at each Attach: the screen's,
  // or 0 by 0 for `max`.
  TextSize preferred_size_;

  // The keys the view holds down in the keyboard.
  std::bitset<Keyboard::kKeyStateKeys> held_keys_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_MACHINE_VIEW_H_
