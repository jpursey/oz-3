// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_CODE_VIEW_H_
#define OZ3_OZZY_APP_CODE_VIEW_H_

#include <cstdint>
#include <memory>
#include <optional>
#include <string>
#include <vector>

#include "absl/status/statusor.h"
#include "absl/types/span.h"
#include "oz3/core/processor.h"
#include "oz3/debugger/debug_files.h"
#include "oz3/debugger/debug_location.h"
#include "oz3/debugger/debugger.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/program/program_map.h"

namespace oz3 {

// The code of a stopped processor ("code"), a line each, with a column of
// marks: "→" at the current core's next instruction (or the one it is partway
// through), and "●" at a breakpoint, or "○" where every breakpoint is disabled.
//
// Where the code's module has a map and the source file reads, the lines are
// the source file's: those that wrote nothing are faint, and each that wrote
// code starts with its address. Otherwise they are the code's disassembly with
// the current core's instruction set, an instruction a line, with its address
// and any label there. The first line names the module and the file.
//
// ```
// "TEST" program
// ●→ 1003     MVQ R0, 1
//    1004     CALL FUNCTION
// ```
//
// The selected line is inverse. While the view has focus, Up and Down move it,
// Page Up and Page Down move it a page, Ctrl+Home and Ctrl+End go to the
// file's start and end (in disassembly, its segment's), Home goes back to the
// next instruction, Ctrl+Left and Ctrl+Right go to the module's previous and
// next source file that reads, in the map's order, and Tab switches between
// the source and the disassembly at the selected line. Disassembly scrolls
// back by the map's statements, or a word at a time outside them.
class CodeView final : public View {
 public:
  // The columns the view prefers, within the most it is given.
  static constexpr int kPreferredColumns = 60;

  CodeView();

  // Shows the code of `core` of `processor` at its next instruction, with
  // addresses in `debugger`'s modules, and source lines from `source_files`,
  // if it isn't null. The processor must be stopped (see Debugger), and each
  // must outlive the view, or be cleared first (see Clear).
  void Show(const Debugger* debugger, const Processor* processor,
            SourceFiles* source_files, int core);

  // Shows nothing, and forgets the processor.
  void Clear();

  // Shows the code at `address`, selecting it: its source line, where its
  // module has a map that says which and the file reads, or else its
  // disassembly. Does nothing while the view shows nothing.
  void ShowAddress(DebugAddress address);

  // Shows line `line` (from 0) of file `file` of the map of module `module`,
  // selecting it, if the module has that file and it reads. Returns whether it
  // does. Does nothing while the view shows nothing.
  bool ShowFile(int module, int file, int line);

  // Returns the selected line as a location, as relative as the view can
  // write it, with its module's name: the source line where it shows source
  // (its file named by as much of its path as names it alone in the map), the
  // nearest label and an offset where the module has a map, and the address
  // otherwise. A relative location that is in other places too (a module
  // loaded more than once) is written as the address. Returns an error for the
  // user while the view shows nothing, or if no code is at or after the
  // selected source line in its file.
  absl::StatusOr<DebugLocation> GetSelectedLocation() const;

  // Reads the breakpoints and the modules again, a change only if they
  // differ. If the module shown is gone, has a new map, or its file no longer
  // reads, it shows the core's next instruction.
  void Update() override;

  bool TakesKeys() const override;
  bool HandleKey(uint16_t key) override;

  // kPreferredColumns wide, and as tall as it can be, within `max`.
  TextSize GetPreferredTextSize(TextSize max) const override;

 protected:
  void LayOutText(TextContent& content) const override;

 private:
  // The words a source line wrote: one of its statements, from `begin` up to
  // `end` in `bank`. `starts` is set where the statement is the first the line
  // wrote at that place (not ProgramMap::Statement::continues).
  struct LineCode {
    int bank = 0;
    int begin = 0;
    int end = 0;  // Exclusive, so up to 64 Ki.
    bool starts = false;
  };

  // A module's id and map.
  struct ModuleMap {
    int id = 0;
    std::shared_ptr<const ProgramMap> map;

    bool operator==(const ModuleMap&) const = default;
  };

  // A breakpoint's address, and whether the breakpoint is enabled.
  struct BreakpointMark {
    DebugAddress address;
    bool enabled = true;

    bool operator==(const BreakpointMark&) const = default;
  };

  // Shows the disassembly at `address`, selecting it.
  void ShowDisassembly(DebugAddress address);

  // Returns the lines of the file shown, or none while it shows disassembly or
  // the file doesn't read.
  absl::Span<const std::string> GetLines() const;

  // Returns the marks of a line that wrote `code`, and the space after them:
  // the breakpoint's mark and the arrow, each a cell, or a space.
  std::string GetMarks(absl::Span<const LineCode> code) const;

  // Returns the first line to show in `rows` rows, which is the top line kept
  // while the selected line is in view, and otherwise puts the selected line a
  // third of the way down.
  int GetTopLine(int rows) const;
  DebugAddress GetTopAddress(int rows) const;

  // Returns the address of the instruction before the one at `address`: the
  // start of the statement that wrote the word before it, or that word.
  DebugAddress GetPreviousAddress(DebugAddress address) const;

  // Returns the address after the instruction at `address`.
  DebugAddress GetNextAddress(DebugAddress address) const;

  // Returns the address `count` instructions after `address`, or before it if
  // negative, as GetNextAddress and GetPreviousAddress step.
  DebugAddress StepAddress(DebugAddress address, int count) const;

  // Returns whether the selected instruction is in `rows` rows from `top`, or
  // is one of `instructions`.
  bool IsSelectedShown(DebugAddress top, int rows) const;
  bool IsSelectedIn(absl::Span<const DebugInstruction> instructions) const;

  // Moves the selected line by `lines`, back if negative, and the top line
  // with it by `scroll`, as laid out in `rows` rows.
  void MoveSource(int lines, int scroll, int rows);
  void MoveDisassembly(int lines, int scroll, int rows);

  // Goes to the start or end of the file or, in disassembly, of the segment.
  void GoToEnd(bool end);

  // Goes to the previous or next source file of the module that reads.
  void GoToFile(bool next);

  // Switches between the source and the disassembly at the selected line.
  void SwitchMode();

  // Returns the source line the word at `address` is in, if its module has a
  // map that says and the file reads: the module, the file, and the line.
  struct SourceLine {
    int module = 0;
    int file = 0;
    int line = 0;
  };
  std::optional<SourceLine> FindSourceLine(DebugAddress address) const;

  // Returns the address of the first code at or after the selected source line
  // in its file, or nullopt if there is none.
  std::optional<DebugAddress> FindLineAddress() const;

  // Reads which words each line of the file shown, of `module`, wrote.
  void ReadLineCode(const DebugModule& module);

  // Returns the first line text of the view.
  std::string GetTitle() const;

  void LayOutSource(TextContent& content) const;
  void LayOutDisassembly(TextContent& content) const;

  const Debugger* debugger_ = nullptr;
  const Processor* processor_ = nullptr;
  SourceFiles* source_files_ = nullptr;
  int core_ = 0;

  // What the view shows: a source file (`file_` from 0) or the disassembly
  // (`file_` -1). In source, the module's id, its name, and its map as it was
  // when the file was shown, kept so the view stays valid if the module is
  // removed or given another map, until Update shows the core again.
  int file_ = -1;
  int module_ = -1;
  std::string module_name_;
  std::shared_ptr<const ProgramMap> map_;

  // In source, the top and selected lines, and what each line wrote.
  int top_line_ = 0;
  int selected_line_ = 0;
  std::vector<std::vector<LineCode>> line_code_;

  // In disassembly, the top and selected instructions.
  DebugAddress top_address_;
  DebugAddress selected_address_;

  // What the view last read, to know when it changes.
  DebugAddress core_address_;
  std::vector<BreakpointMark> breakpoints_;
  std::vector<ModuleMap> modules_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_CODE_VIEW_H_
