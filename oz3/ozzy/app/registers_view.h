// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_REGISTERS_VIEW_H_
#define OZ3_OZZY_APP_REGISTERS_VIEW_H_

#include <string>
#include <string_view>
#include <vector>

#include "oz3/core/cpu_core.h"
#include "oz3/core/processor.h"
#include "oz3/debugger/debugger.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"

namespace oz3 {

// The registers of a stopped processor's current core ("registers"): where it
// is (see FormatCoreState), its registers in hexadecimal, its status flags, and
// its banks, then a line for each other core saying where it is. It takes no
// keys.
//
// ```
// Core 0: at 0:100B
// R0 0000  R1 1200
// R2 0000  R3 0000
// R4 0000  R5 0000
// R6 0000  R7 0000
// IP 000B  SP 0000
// FP 0000  MB 0000
// BC 1000  BS 0000
// BD 0000  BE 0000
// ST 0014  --C-I--
// Banks C0 S0 D0 E0
// Core 1: idle
// ```
//
// The flags are ZSCOIWN, each its letter while set, or "-". Its lines are live
// only at a stop (see Show). Once the processor runs on, it keeps them, faint
// (see Freeze), and with no stop to show, at first or once the processor is
// gone (see Clear), it says so in one line (kNotStoppedText).
class RegistersView final : public View {
 public:
  // The line the view shows with no stop.
  static constexpr std::string_view kNotStoppedText = "The Ozzy isn't stopped.";

  RegistersView();

  // Shows `core` of `processor`, as it is now and at each Update, with
  // addresses in `debugger`'s modules. The processor must be stopped (see
  // Debugger), and both must outlive the view, or be let go of first (see
  // Freeze and Clear).
  void Show(const Debugger* debugger, const Processor* processor, int core);

  // Makes `core` the current core, while the view shows a stop.
  void SetCore(int core);

  // Keeps the lines of the stop the view shows, if it shows one, faint, and
  // lets go of the processor, as it runs on.
  void Freeze();

  // Lets go of any stop, and shows kNotStoppedText, as the processor is gone.
  void Clear();

  // Reads the stop again, if the view shows one, a change only if its text
  // differs.
  void Update() override;

  // As wide as the widest line and as tall as the lines, within `max`.
  TextSize GetPreferredTextSize(TextSize max) const override;

 protected:
  void LayOutText(TextContent& content) const override;

 private:
  // Returns the lines of the stop the view shows.
  std::vector<std::string> ReadLines() const;

  // Sets whether the lines are drawn faint, a change only if it differs.
  void SetFrozen(bool frozen);

  // Sets the lines, a change only if they differ.
  void SetLines(std::vector<std::string> lines);

  const Debugger* debugger_ = nullptr;
  const Processor* processor_ = nullptr;
  int core_ = 0;
  bool frozen_ = false;
  std::vector<std::string> lines_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_REGISTERS_VIEW_H_
