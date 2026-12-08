// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_REGISTERS_VIEW_H_
#define OZ3_OZZY_APP_REGISTERS_VIEW_H_

#include <string>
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
// The flags are ZSCOIWN, each its letter while set, or "-".
class RegistersView final : public View {
 public:
  RegistersView();

  // Shows `core` of `processor`, as it is now and at each Update, with
  // addresses in `debugger`'s modules. The processor must be stopped (see
  // Debugger), and both must outlive the view, or be cleared first (see
  // Clear).
  void Show(const Debugger* debugger, const Processor* processor, int core);

  // Makes `core` the current core, while the view shows a processor.
  void SetCore(int core);

  // Shows nothing, and forgets the processor.
  void Clear();

  // Reads the core again, a change only if its text differs.
  void Update() override;

  // As wide as the widest line and as tall as the lines, within `max`.
  TextSize GetPreferredTextSize(TextSize max) const override;

 protected:
  void LayOutText(TextContent& content) const override;

 private:
  const Debugger* debugger_ = nullptr;
  const Processor* processor_ = nullptr;
  int core_ = 0;
  std::vector<std::string> lines_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_REGISTERS_VIEW_H_
