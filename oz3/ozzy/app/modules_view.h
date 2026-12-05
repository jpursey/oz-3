// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_MODULES_VIEW_H_
#define OZ3_OZZY_APP_MODULES_VIEW_H_

#include <cstdint>
#include <string>
#include <vector>

#include "absl/container/flat_hash_set.h"
#include "absl/functional/any_invocable.h"
#include "oz3/debugger/debug_files.h"
#include "oz3/debugger/debugger.h"
#include "oz3/ozzy/app/code_view.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"

namespace oz3 {

// The modules of a stopped processor ("modules"), in memory order, each with
// its name and id, and under it, while it is open, the source files its map
// names, in the map's order. An open module is marked "▾", and a closed one
// "▸". One without a map has no files, and no mark. A file that doesn't read
// is faint.
//
// ```
// ▾ <BOOTROM> 0
//     boot_rom.oza
// ▸ OZOS.SYS 2
//   DATA 3
// ```
//
// The selected line is inverse. While the view has focus, Up and Down move it,
// Right opens the selected module, Left closes it, or on a file selects its
// module, and Enter shows the selected file in the code view, or the module's
// start, its first segment's first word. Modules are open until closed, and
// stay closed by name, so a module loaded again keeps how it was.
class ModulesView final : public View {
 public:
  // The columns the view prefers, within the most it is given.
  static constexpr int kPreferredColumns = 24;

  // Enter shows code in `code_view`, which must outlive this, and then calls
  // `code_shown`, which may give the code view focus.
  ModulesView(CodeView* code_view, absl::AnyInvocable<void()> code_shown);

  // Shows the modules of `debugger`, whose source files read in
  // `source_files`, if it isn't null. Each must outlive the view, or be
  // cleared first (see Clear).
  void Show(const Debugger* debugger, SourceFiles* source_files);

  // Shows nothing, and forgets the debugger, keeping the selection for the
  // next Show.
  void Clear();

  // Reads the modules again, a change only if they differ. The selection stays
  // on the same module (by id) and file where it can, or else on its module,
  // or else at the same line.
  void Update() override;

  bool TakesKeys() const override;
  bool HandleKey(uint16_t key) override;

  // kPreferredColumns wide, and as tall as it can be, within `max`.
  TextSize GetPreferredTextSize(TextSize max) const override;

 protected:
  void LayOutText(TextContent& content) const override;

 private:
  // A line of the view: a module (`file` -1), or one of its source files (an
  // index into its map's files), and its text.
  struct Line {
    int module = 0;
    int file = -1;
    std::string text;
    bool faint = false;

    bool operator==(const Line&) const = default;
  };

  // Returns the first line to show in `rows` rows, which is the top line kept
  // while the selected line is in view, and otherwise puts the selected line
  // at the top or bottom, whichever is nearer.
  int GetTopLine(int rows) const;

  // Selects line `line`, keeping it in view.
  void Select(int line);

  // Opens or closes the selected module.
  void SetOpen(bool open);

  // Shows the selected file, or the selected module's start, in the code view.
  void ShowSelected();

  CodeView* const code_view_;
  absl::AnyInvocable<void()> code_shown_;

  const Debugger* debugger_ = nullptr;
  SourceFiles* source_files_ = nullptr;

  // The names of the modules that are closed.
  absl::flat_hash_set<std::string> closed_;

  // The lines, as last read, and the top and selected lines, kept through
  // Clear, so the next Show keeps the selection.
  std::vector<Line> lines_;
  int top_line_ = 0;
  int selected_line_ = 0;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_MODULES_VIEW_H_
