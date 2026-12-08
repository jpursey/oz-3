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
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"

namespace oz3 {

// The memory of a stopped processor ("memory"), from an address in one of its
// banks: 8 words a row, each row its address, the words in hexadecimal, and
// the words' bytes as characters, low byte first, with a faint "." for a byte
// that isn't printable ASCII (20h to 7Eh). A word the bank has no memory for
// is "----", with no characters. A label in the map of the module that holds
// a word gets a faint line of its own above the word's row, with the word's
// address (a label at a segment's end, past its words, gets none). It shows the
// bank's own words, so a page a device maps shows the words under the map, not
// what a program reads there.
//
// ```
// 0:1000  MAIN:
// 0:1000  0048 0065 006C 006C 006F 0000 6548 6C6C  H.e.l.l.o...Hell
// 0:1008  006F 0000 0000 0000 0000 0000 0000 0000  o...............
// ```
//
// It shows what its DebugTarget does, at each Update: the stop's memory while
// live, the last lines it read, faint, while frozen, and with none,
// DebugTarget::kNoneText. It keeps its address through them all. It takes keys
// only while live: Up and Down scroll it a row, PageUp and PageDown a page of
// the rows it shows, Ctrl+Up and Ctrl+Down a memory page (1000h words), all
// within the bank, wrapping around its end, Ctrl+Left and Ctrl+Right go to the
// same address in the previous and next bank, and Home goes back to where
// MoveTo last put it.
class MemoryView final : public View {
 public:
  // The words of each row.
  static constexpr int kRowWords = 8;

  // Creates the view of `target`, which must outlive this, from 0:0000.
  explicit MemoryView(const DebugTarget* target);

  // Shows memory from `address`, whose bank must be a memory bank's index,
  // and makes it where Home goes back to. A view that isn't live shows it
  // once it is.
  void MoveTo(DebugAddress address);

  // Returns the address of the first row.
  DebugAddress GetAddress() const { return address_; }

  // Reads the target, a change only if what the view shows differs.
  void Update() override;

  bool TakesKeys() const override;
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
  // address. The target must be live.
  Lines ReadLines(int count) const;

  // Appends a line to `lines` for each label at `address` in its module's map.
  void AppendLabels(DebugAddress address, std::vector<Line>& lines) const;

  // Moves the first row to `address`, if it isn't there.
  void SetAddress(DebugAddress address);

  // Sets whether the lines are drawn faint, a change only if it differs.
  void SetFaint(bool faint);

  // Sets the lines, a change only if they differ.
  void SetLines(Lines lines);

  const DebugTarget* const target_;
  DebugAddress address_;
  DebugAddress home_;
  bool faint_ = false;

  // The lines last read, or the none line, which a live view reads again as
  // it lays them out at a new size. Their rows of words are a page.
  mutable Lines lines_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_MEMORY_VIEW_H_
