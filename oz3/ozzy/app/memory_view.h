// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_MEMORY_VIEW_H_
#define OZ3_OZZY_APP_MEMORY_VIEW_H_

#include <cstdint>
#include <vector>

#include "oz3/core/processor.h"
#include "oz3/debugger/debug_location.h"
#include "oz3/debugger/debugger.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"

namespace oz3 {

// The memory of a stopped processor ("memory"), from an address in one of its
// banks: 8 words a row, each row its address, the words in hexadecimal, and
// the words' bytes as characters, low byte first, with a faint "." for a byte
// that isn't printable ASCII (20h to 7Eh). A word the bank has no memory for
// is "----", with no characters. A label in the map of the module that holds
// a word gets a faint line of its own above the word's row, with the word's
// address. It shows the bank's own words, so a page a device maps shows the
// words under the map, not what a program reads there.
//
// ```
// 0:1000  MAIN:
// 0:1000  0048 0065 006C 006C 006F 0000 6548 6C6C  H.e.l.l.o...Hell
// 0:1008  006F 0000 0000 0000 0000 0000 0000 0000  o...............
// ```
//
// It keeps its address through Clear and Show, so it opens where it was. While
// it has focus, Up and Down scroll it a row, PageUp and PageDown a page of the
// rows it shows, Ctrl+Up and Ctrl+Down a memory page (1000h words), all within
// the bank, wrapping around its end, Ctrl+Left and Ctrl+Right go to the same
// address in the previous and next bank, and Home goes back to where MoveTo
// last put it.
class MemoryView final : public View {
 public:
  // The words of each row.
  static constexpr int kRowWords = 8;

  MemoryView();

  // Shows the memory of `processor`, as it is now and at each Update, with
  // labels from `debugger`'s modules. The processor must be stopped (see
  // Debugger), and both must outlive the view, or be cleared first (see
  // Clear).
  void Show(const Debugger* debugger, const Processor* processor);

  // Shows nothing, and forgets the processor, keeping the address.
  void Clear();

  // Shows memory from `address`, whose bank must be a memory bank's index,
  // and makes it where Home goes back to.
  void MoveTo(DebugAddress address);

  // Returns the address of the first row.
  DebugAddress GetAddress() const { return address_; }

  // Reads the memory again, a change only if what the view shows differs.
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

  // Returns the first `count` lines the view shows from its address, or none
  // without a processor.
  Lines GetLines(int count) const;

  // Appends a line to `lines` for each label at `address` in its module's map.
  void AppendLabels(DebugAddress address, std::vector<Line>& lines) const;

  // Moves the first row to `address`, if it isn't there.
  void SetAddress(DebugAddress address);

  const Debugger* debugger_ = nullptr;
  const Processor* processor_ = nullptr;
  DebugAddress address_;
  DebugAddress home_;

  // The lines as last laid out, which Update compares with what the view shows
  // now, and whose rows of words are a page.
  mutable Lines laid_out_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_MEMORY_VIEW_H_
