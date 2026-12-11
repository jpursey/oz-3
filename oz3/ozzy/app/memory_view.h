// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_MEMORY_VIEW_H_
#define OZ3_OZZY_APP_MEMORY_VIEW_H_

#include <cstdint>
#include <vector>

#include "oz3/debugger/debug_location.h"
#include "oz3/ozzy/app/debug_target.h"
#include "oz3/ozzy/ui/movement.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"

namespace oz3 {

// The memory of a stopped processor ("memory"), 8 words a row from an address
// in one of its banks, each row with the kind of memory of its first word's
// page (R, W, M, or -), each word also as its bytes' characters, with the
// labels of the modules' maps, each word with a label underlined. At a stop, L
// hides and shows the labels, which are shown at first, C, D, E, S, and F go
// to where the current core's BC, BD, BE, SP, and FP point, and Shift+Left and
// Shift+Right move the address by a word. It shows its DebugTarget.
//
// ```
// 0:1000    MAIN:
// 0:1000 W  0048 0065 006C 006C 006F 0000 6548 6C6C  H.e.l.l.o...Hell
// 0:1008 W  006F 0000 0000 0000 0000 0000 0000 0000  o...............
// ```
class MemoryView final : public View {
 public:
  // The words of each row.
  static constexpr int kRowWords = 8;

  // Creates the view of `target`, which must outlive this, from 0:0000.
  explicit MemoryView(const DebugTarget* target);

  // Shows memory from `address`, whose bank must be a memory bank's index,
  // and makes it where Home goes back to. Unless the Ozzy is stopped, it is
  // shown from the next stop, and an Ozzy off goes back to 0:0000.
  void MoveTo(DebugAddress address);

  // Returns the address of the first row.
  DebugAddress GetAddress() const { return address_; }

  // Reads the target, a change only if what the view shows differs.
  void Update() override;

  bool HandleKey(uint16_t key) override;

  // As wide as a row, and a third of the rows of `max`, and at least 3 rows,
  // as the log is, within `max`.
  TextSize GetPreferredTextSize(TextSize max) const override;

 protected:
  void LayOutText(TextContent& content) const override;

 private:
  // A line of the view's text, a cell each character.
  using Line = std::vector<TextCell>;

  // Lines of the view's text, and how many of them are rows of words.
  struct Lines {
    bool operator==(const Lines&) const = default;

    std::vector<Line> lines;
    int rows = 0;
  };

  // Returns the first `count` lines of the target's memory from the view's
  // address. The target must be stopped.
  Lines ReadLines(int count) const;

  // Appends a line to `lines` for each label at `address` in its module's map,
  // and returns whether there were any.
  bool AppendLabels(DebugAddress address, std::vector<Line>& lines) const;

  // Moves `address`, the first row's, by `movement`, and returns whether it
  // was one the view moves by.
  bool MoveAddress(Movement movement, DebugAddress& address) const;

  // Moves the first row to `address`, if it isn't there.
  void SetAddress(DebugAddress address);

  // Sets the lines, a change only if they differ.
  void SetLines(Lines lines);

  const DebugTarget* const target_;
  DebugAddress address_;
  DebugAddress home_;
  bool show_labels_ = true;
  // The target's state at the last Update, which the view is drawn by.
  DebugTarget::State state_ = DebugTarget::State::kOff;

  // The lines last read, or the not stopped line, which the view reads again
  // as it lays them out at a new size at a stop. Their rows of words are a
  // page.
  mutable Lines lines_;

  // Whether the view was ever laid out, even at no rows.
  mutable bool laid_out_ = false;

  // The target's stop count, the modules stamp, the address, and whether
  // labels were shown, as the lines were last read at a stop.
  int read_stop_count_ = -1;
  int64_t read_modules_stamp_ = -1;
  DebugAddress read_address_;
  bool read_show_labels_ = true;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_MEMORY_VIEW_H_
