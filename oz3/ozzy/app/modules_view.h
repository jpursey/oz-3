// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_MODULES_VIEW_H_
#define OZ3_OZZY_APP_MODULES_VIEW_H_

#include <cstdint>
#include <string>
#include <string_view>
#include <vector>

#include "absl/container/flat_hash_set.h"
#include "absl/functional/any_invocable.h"
#include "oz3/debugger/debug_files.h"
#include "oz3/debugger/debug_location.h"
#include "oz3/debugger/debugger.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"

namespace oz3 {

// The debugger's modules ("modules"), in memory order, each with its name and
// id, and under it, while it is open, the source files its map names, in the
// map's order. An open module is marked "▾", and a closed one "▸"; one without
// a map, or whose map names no files, has no mark. A file that doesn't read, or
// has no lines, is faint, as the code view can't show it. With no modules, as
// while the Ozzy is off, it shows kNoModulesText.
//
// ```
// ▾ <BOOTROM> 0
//     <boot_rom.oza>
// ▸ <LOADER> 1
//   DATA 3
// ```
//
// It reads only the host's debugger and source files, so it works whether or
// not the Ozzy is stopped, and follows modules as they are added and removed.
// Modules are open until closed, and stay closed by name, so a module loaded
// again keeps how it was.
//
// The selected line is inverse. While the view has focus, Up and Down move it,
// Right opens the selected module, Left closes it, or on a file selects its
// module, and Enter asks for the selected file to be shown from its start, or
// the selected module's start, its first segment's first word. Enter on a faint
// file does nothing.
class ModulesView final : public View {
 public:
  // The marks of an open module and a closed one: small triangles pointing
  // down and right.
  static constexpr char32_t kOpenMark = U'\u25BE';
  static constexpr char32_t kClosedMark = U'\u25B8';

  // The one line the view shows with no modules.
  static constexpr std::string_view kNoModulesText = "No modules are loaded.";

  // The columns the view prefers, within the most it is given.
  static constexpr int kPreferredColumns = 24;

  // What Enter calls to show a file of a module's map (the module's id, and the
  // file's index in its map), and a module's start.
  using ShowFileCallback = absl::AnyInvocable<void(int module, int file)>;
  using ShowAddressCallback = absl::AnyInvocable<void(DebugAddress address)>;

  // Creates the view of the modules of `debugger`, the host's, whose source
  // files are read from `source_files`, if it isn't null. Each must outlive
  // this. Enter calls `show_file` or `show_address`, which must be set.
  ModulesView(const Debugger* debugger, SourceFiles* source_files,
              ShowFileCallback show_file, ShowAddressCallback show_address);

  // Reads the modules, a change only if what the view shows differs. The
  // selection stays on the same module (by id) and file where it can, or else
  // on its module, or else at the same line.
  void Update() override;

  // Whether the debugger has a module, and the keys above.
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
  // at the top or bottom, whichever is nearer, leaving no rows empty that
  // lines above could fill.
  int GetTopLine(int rows) const;

  // Selects line `line`, keeping it in view.
  void Select(int line);

  // Opens or closes the selected module.
  void SetOpen(bool open);

  // Shows the selected file, or the selected module's start.
  void ShowSelected();

  const Debugger* const debugger_;
  SourceFiles* const source_files_;
  ShowFileCallback show_file_;
  ShowAddressCallback show_address_;

  // The names of the modules that are closed.
  absl::flat_hash_set<std::string> closed_;

  // The lines, as last read, and the top and selected lines.
  std::vector<Line> lines_;
  int top_line_ = 0;
  int selected_line_ = 0;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_MODULES_VIEW_H_
