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
#include <string_view>
#include <vector>

#include "absl/status/statusor.h"
#include "absl/types/span.h"
#include "oz3/debugger/debug_files.h"
#include "oz3/debugger/debug_location.h"
#include "oz3/debugger/debugger.h"
#include "oz3/ozzy/app/debug_target.h"
#include "oz3/ozzy/ui/movement.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/program/program_map.h"

namespace oz3 {

// The code of the debugger's modules ("code"): a module's source, or its
// disassembly at a stop, a line each, marking the current core's next
// instruction and the breakpoints. In disassembly, each label at an instruction
// is a faint line above it, which L hides and shows. It shows its DebugTarget,
// and the modules, maps, and breakpoints of its Debugger.
//
// ```
// "TEST" main.oza
// ●→ 1000     MVQ R0, 1
//    1001     CALL FUNC
// ```
class CodeView final : public View {
 public:
  // The marks: an arrow at the next instruction, and a filled circle at a
  // breakpoint, or an empty one where every breakpoint is disabled.
  static constexpr char32_t kNextMark = U'\u2192';
  static constexpr char32_t kBreakpointMark = U'\u25CF';
  static constexpr char32_t kDisabledMark = U'\u25CB';

  // Creates the view of `target`'s stops, and of the modules, maps, and
  // breakpoints of `debugger`, the host's, whose code is read only through
  // the target while it is stopped. Source lines are read from `source_files`,
  // if it isn't null. Each must outlive this.
  CodeView(const DebugTarget* target, const Debugger* debugger,
           SourceFiles* source_files);

  // Shows the current core's next instruction, selecting it, if the target is
  // stopped.
  void ShowNextInstruction();

  // Shows the code at `address`, selecting it: its source line, where its
  // module has a map that says which and the file reads, or else its
  // disassembly at a stop, or that it has no source.
  void ShowAddress(DebugAddress address);

  // Shows line `line` (from 0) of file `file` of the map of module `module`,
  // selecting it, if the module has that file and it reads. Returns whether it
  // does.
  bool ShowFile(int module, int file, int line);

  // Returns the selected line as a location, as relative as the view can write
  // it, with its module's name: the source line where it shows source (its file
  // named by its name, or by its whole path where another file of the module
  // has that name), and in disassembly, the address relative to its module as
  // GetRelativeLocation gives it: the nearest label and an offset, or its
  // segment and offset. It is the address where no module holds it, or that
  // location is in other places too. Returns the error for the user if the view
  // shows nothing, or no code is at or after the selected source line in its
  // file.
  absl::StatusOr<DebugLocation> GetSelectedLocation() const;

  // Returns the id of the module the selected line is in: the one whose source
  // it shows, or the one that holds its address in disassembly or without
  // source. Returns nullopt if the view shows nothing, or no module holds it.
  std::optional<int> GetSelectedModule() const;

  // Reads the target, the modules, and the breakpoints, a change only if what
  // the view shows differs.
  void Update() override;

  // Moves through the code shown. A key with nothing to act on, as with nothing
  // shown, does nothing, and returns false.
  bool HandleKey(uint16_t key) override;

 protected:
  void LayOutText(TextContent& content) const override;

 private:
  // What the view shows.
  enum class Content { kNothing, kSource, kNoSource, kDisassembly };

  // A breakpoint's address, and whether the breakpoint is enabled.
  struct BreakpointMark {
    DebugAddress address;
    bool enabled = true;

    bool operator==(const BreakpointMark&) const = default;
  };

  // A source line of a module: the module, the file, and the line.
  struct SourceLine {
    int module = 0;
    int file = 0;
    int line = 0;
  };

  // What disassembly was last read for, at a stop, as it is read again only
  // when one of these changes, or at the next stop.
  struct DisassemblyRead {
    DebugAddress selected;
    DebugAddress top;
    int rows = 0;
    int core = 0;

    bool operator==(const DisassemblyRead&) const = default;
  };

  // The top line of disassembly: an instruction read, and the first of its
  // label lines shown, which is its count of them where only its own line is.
  struct DisassemblyTop {
    int instruction = 0;
    int label = 0;
  };

  // Shows nothing.
  void ShowNothing();

  // Sets what the view shows, dropping all it held of source and disassembly
  // if that changes.
  void SetContent(Content content);

  // Shows the disassembly at `address`, selecting it, if the target is
  // stopped: `chosen` by the user with Tab, so kept while the modules and the
  // source files change, or else shown as the code has no source, so source
  // once it has some. Returns whether it does.
  bool ShowDisassembly(DebugAddress address, bool chosen);

  // Shows the source line the word at `address` is in, selecting it, if its
  // module has a map that says and the file reads. Returns whether it does.
  bool ShowSourceAt(DebugAddress address);

  // Returns the source line the word at `address` is in, if its module has a
  // map that says.
  std::optional<SourceLine> FindSourceLine(DebugAddress address) const;

  // Returns the lines of the file shown, or none if it shows no source or the
  // file doesn't read.
  absl::Span<const std::string> GetLines() const;

  // Reads the code each line of the file shown wrote, unless it was read for
  // that file since the modules last changed.
  void ReadLineCode();

  // Shows the core's next instruction if the target is stopped, or else
  // nothing, as the source shown is gone.
  void ShowSourceGone();

  // Each reads part of Update.
  void ReadModules();
  void ReadLines();
  void ReadDisassembly();
  void ReadBreakpoints();

  // Reads the labels at each instruction read, while they are shown, and the
  // name of the selected one's module, which the layout writes.
  void ReadLabels();

  // Reads the labels again, as they changed, with the instructions at a stop,
  // as the label lines change how many fit.
  void ReadLabelsAgain();

  // Returns how many label lines instruction `instruction` of those read has.
  int GetLabelCount(int instruction) const;

  // Returns the top line to show in `rows` rows: the selected instruction's
  // line, as many of its label lines as fit, and then at most `above` lines of
  // those read before them.
  DisassemblyTop FindTop(int above, int rows) const;

  // Reads `rows` instructions from a top that keeps the selected one in view,
  // and sets the top.
  std::vector<DebugInstruction> ReadInstructions(int rows);

  // Returns the label lines the instruction at `address` has, none while the
  // labels are hidden.
  int CountLabelLines(DebugAddress address) const;

  // Returns whether the selected address is known to start an instruction (the
  // next one, or a statement's), so decoding must reach that start, as data
  // before it, or a word partway through an instruction, can decode as others
  // that pass over it. Otherwise it is a word of whichever instruction holds
  // it.
  bool SelectedStarts() const;

  // Returns whether the instructions from `top` that `rows` rows show, with
  // their label lines, hold the selected word, and if `starts`, have an
  // instruction that starts there.
  bool Reaches(DebugAddress top, int rows, bool starts) const;

  // Returns how many lines a page of `rows` rows shows: rows of source, or the
  // instructions read that fit with their label lines.
  int GetPageLines(int rows) const;

  // Returns the rows the view's lines have below its title, as last laid
  // out, or a default before it is.
  int GetShownRows() const;

  // Returns the current core's next instruction, if the target is stopped.
  std::optional<DebugAddress> ReadNextAddress() const;

  // Returns the first line to show in `rows` rows: the top kept while the
  // selected line is in view, and otherwise the selected one a third of the way
  // down.
  int GetTopLine(int rows) const;

  // Moves the selection by `movement`, or for kStart, shows the next
  // instruction at a stop. Returns whether it was one the view takes now.
  bool HandleMovement(Movement movement);

  // Returns whether the code shown moves, showing code with no source as
  // disassembly at a stop first: source always, and disassembly at a stop.
  bool ReadyToMove();

  // Moves the selected line by `lines`, back if negative, and the top line with
  // it by `scroll`, in `rows` rows. Disassembly moves only at a stop.
  void MoveSource(int lines, int scroll, int rows);
  void MoveDisassembly(int lines, int scroll, int rows);

  // Goes to the start or end of the file or, in disassembly, of the segment.
  void GoToEnd(bool end);

  // Goes to the previous or next source file of the module that reads. Returns
  // whether it did.
  bool GoToFile(bool next);

  // Switches between the source and the disassembly at the selected line.
  // Returns whether it did.
  bool SwitchMode();

  // Returns the address of the first code at or after the selected source line
  // in its file, or nullopt if there is none.
  std::optional<DebugAddress> FindLineAddress() const;

  // Returns whether `location` is in one place, `address`.
  bool ResolvesTo(const DebugLocation& location, DebugAddress address) const;

  // Returns the address `count` instructions after `address`, or before it if
  // negative, which needs a stop.
  DebugAddress StepAddress(DebugAddress address, int count) const;

  // Returns the address of the instruction before the one at `address`: the
  // start of the statement that wrote the word before it, or that word.
  DebugAddress GetPreviousAddress(DebugAddress address) const;

  // Returns the marks of a line that wrote `code`, and the space after them:
  // the breakpoint's mark and the arrow, each a cell, or a space.
  std::string GetMarks(absl::Span<const DebugCode> code) const;

  // Returns the first line of the view's text.
  std::string GetTitle() const;

  void LayOutSource(TextContent& content) const;
  void LayOutDisassembly(TextContent& content) const;

  const DebugTarget* const target_;
  const Debugger* const debugger_;
  SourceFiles* const source_files_;

  Content content_ = Content::kNothing;

  // In source, the module's id, its name, and its map as it was when the file
  // was shown, which is kept so the view stays valid if the module is removed
  // or given another map, until Update reads it. Then the file, the selected
  // and top lines, and the code each line wrote (Debugger::GetLineRanges), with
  // the modules stamp it was read at, as it is read again only when the modules
  // change, or another file is shown.
  int module_ = -1;
  std::string module_name_;
  std::shared_ptr<const ProgramMap> map_;
  int file_ = -1;
  int selected_line_ = 0;
  int top_line_ = 0;
  DebugFileCode line_code_;
  int64_t line_code_stamp_ = -1;

  // In disassembly, or without source, the address shown. In disassembly, the
  // top instruction too, and the instructions last read, at a stop, which are
  // faint while the Ozzy runs. The top keeps the selected one in view: a third
  // of the way down when it is shown out of view, and at the top or the bottom
  // when a key moves it out.
  DebugAddress selected_address_;
  DebugAddress top_address_;
  std::vector<DebugInstruction> instructions_;
  std::string disassembly_module_;  // The selected one's, or empty.
  std::optional<DisassemblyRead> read_;
  bool faint_ = false;

  // The label lines of the instructions read, each a label's name and ":",
  // instruction i's from label_starts_[i] up to label_starts_[i + 1]. Both are
  // empty while the labels are hidden, as L hides them, which is kept until
  // the view is destroyed.
  std::vector<std::string> label_lines_;
  std::vector<int> label_starts_;
  bool show_labels_ = true;

  // Whether the disassembly shown was chosen with Tab, as each ShowDisassembly
  // sets it. It means nothing outside disassembly.
  bool chosen_ = false;

  // What the view last read, to know when it changes: the current core's next
  // instruction while the target is stopped, and the stamps of the modules, the
  // source files, and the breakpoints, which are read again only when one
  // changes. Each starts as no stamp, so the first Update reads them.
  std::optional<DebugAddress> next_;
  int64_t modules_stamp_ = -1;
  int64_t files_stamp_ = -1;
  int64_t breakpoints_stamp_ = -1;
  std::vector<BreakpointMark> breakpoints_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_CODE_VIEW_H_
