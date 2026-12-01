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
#include "oz3/ozzy/app/frontend_keys.h"
#include "oz3/ozzy/app/teletype_view.h"
#include "oz3/ozzy/app/view.h"
#include "oz3/ozzy/machine/ozzy.h"

namespace oz3 {

// The Ozzy itself, as a view: its screen, or without one, its teletype's
// lines, and its keyboard. It shows an Ozzy while one is attached, and says
// the Ozzy is off while none is.
//
// With a screen, the text is the screen's cells as of its last refresh, each
// character as its code point (see GetCharacterCodePoint) with its attributes,
// and the screen's cursor as a custom cursor (kCustom) while the screen draws
// it, so it blinks as the screen's does, centered in the view, with a
// single-line frame around it where there is room. Where the screen doesn't
// fit, the text says so. Without a screen, the text is the teletype's lines
// (see TeletypeView). With neither, the text says so.
class MachineView final : public View {
 public:
  // The view's name in its set.
  static constexpr std::string_view kName = "machine";

  //----------------------------------------------------------------------------
  // Construction / Destruction
  //----------------------------------------------------------------------------

  // Creates the view with no Ozzy attached.
  MachineView();
  ~MachineView() override = default;

  //----------------------------------------------------------------------------
  // Operations
  //----------------------------------------------------------------------------

  // Shows `ozzy`, which must not be null, and must outlive its attachment. No
  // Ozzy may be attached already. The teletype's lines start empty.
  void Attach(Ozzy* ozzy);

  // Stops showing the Ozzy attached, which there must be, taking the
  // teletype's last output (so a bell it printed still rings) and releasing the
  // keys it holds (see ReleaseKeys), so the view says the Ozzy is off, with
  // `exit_code` if a program shut it down with one. Called before the Ozzy
  // powers off.
  void Detach(std::optional<int> exit_code);

  // Releases every key the view holds down in the keyboard, so none stays held
  // while the program can't see its release, such as when the view loses
  // focus.
  void ReleaseKeys();

  // Returns whether the teletype printed a bell since the last call, even one
  // printed by an Ozzy since detached.
  bool TakeBell();

  //----------------------------------------------------------------------------
  // View overrides
  //----------------------------------------------------------------------------

  // Takes the teletype's output into its lines, and notes a screen's refresh,
  // each a change, whether or not the view is shown.
  void Update() override;

  // Keys are taken while an Ozzy with a keyboard is attached, and go to its
  // keyboard: typed keys, and keys pressed and released.
  bool TakesKeys() const override;
  bool HandleKey(uint16_t key) override;
  bool HandleKeyChange(const KeyChange& change) override;

  // Returns the screen's pixels as gray levels (off 0, dim 128, and bright
  // 255) as of its last refresh, each twice as tall as it is wide, or null if
  // the screen draws none, or hasn't refreshed yet.
  const ImageContent* GetImage() const override;

 protected:
  void LayOutText(TextContent& content) const override;

 private:
  //----------------------------------------------------------------------------
  // Implementation
  //----------------------------------------------------------------------------

  // Lays out the screen's picture in `content`, or the message saying it
  // doesn't fit.
  void LayOutScreen(TextContent& content) const;

  // Copies the screen's pixels into image_.
  void UpdateImage();

  Ozzy* ozzy_ = nullptr;  // The Ozzy attached, or null for none.

  // The exit code the Ozzy last shut down with, while none is attached.
  std::optional<int> exit_code_;

  // The teletype's lines, while an Ozzy without a screen is attached.
  std::optional<TeletypeView> teletype_view_;

  // The screen's frame count last shown, which is 0 until its first refresh.
  int64_t frame_count_ = 0;

  // The screen's pixels, with no levels while there are none to show.
  ImageContent image_;

  // Whether the teletype printed a bell that TakeBell hasn't returned.
  bool bell_ = false;

  // The keys the view holds down in the keyboard.
  std::bitset<Keyboard::kKeyStateKeys> held_keys_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_MACHINE_VIEW_H_
