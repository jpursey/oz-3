// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_REGISTERS_VIEW_H_
#define OZ3_OZZY_APP_REGISTERS_VIEW_H_

#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

#include "oz3/core/cpu_core.h"
#include "oz3/ozzy/app/debug_target.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"

namespace oz3 {

// The registers of a core ("registers"), its DebugTarget's current core unless
// moved off it: where the core is (see FormatCoreState), its registers in
// hexadecimal, its status flags, and its banks, faint while the Ozzy isn't
// stopped.
//
// ```
// Core 0: at 0:100B
// R0 0000  R1 1200  R2 0000  R3 0000
// R4 0000  R5 0000  R6 0000  R7 0000
// IP 000B  SP 0000  FP 0000  MB 0000
// BC 1000  BS 0000  BD 0000  BE 0000
// ST 0014  --C-I--
// MB C:0 S:0 D:0 E:0
// ```
class RegistersView final : public View {
 public:
  // The fewest columns in which the registers are four to a row.
  static constexpr int kWideColumns = 34;

  // The columns the view prefers. Below the code view in the Debug tab, it is
  // as wide as the code view. A longer line is cut at the view's edge.
  static constexpr int kPreferredColumns = 60;

  // Creates the view of `target`, which must outlive this.
  explicit RegistersView(const DebugTarget* target);

  // Reads the target, a change only if what the view shows differs.
  void Update() override;

  bool HandleKey(uint16_t key) override;

  // kPreferredColumns by the lines laid out for `max`, within `max`.
  TextSize GetPreferredTextSize(TextSize max) const override;

 protected:
  void LayOutText(TextContent& content) const override;

 private:
  // What the view shows.
  struct Shown {
    bool operator==(const Shown&) const = default;

    int core = 0;

    // Where the core is, after "Core N: ".
    std::string where = "off";

    // The core's registers, if they were read.
    std::optional<CpuCore::Registers> registers;

    // Whether this was read at a stop.
    bool read = false;

    bool faint = true;
  };

  // Shows the view's core with nothing read, `where` it is, a change only if
  // the view doesn't show that already.
  void ShowUnread(std::string_view where);

  // Shows the view's core at the target's stop, read only if the stop, the
  // core, or the modules changed since the view last read it.
  void ShowStop();

  // Returns what the view shows of its core at the target's stop.
  Shown ReadStop() const;

  // Returns the lines, with the registers four to a row if `wide`.
  std::vector<std::string> GetLines(bool wide) const;

  // Sets the view's core to the target's current core, if that was selected
  // since the view last looked.
  void FollowCurrentCore();

  // Sets what the view shows, a change only if it differs.
  void Show(Shown shown);

  // Scrolls the view to `scroll`, a change only if it differs.
  void SetScroll(int scroll);

  const DebugTarget* const target_;
  Shown shown_;

  // The core the view shows, and the target's core select count as the view
  // last followed it.
  int core_ = 0;
  int followed_select_count_ = 0;

  // The stop count and the modules stamp the view last read its core at.
  int read_stop_count_ = -1;
  int64_t read_modules_stamp_ = -1;

  // The first line shown, which the layout keeps within the lines.
  int scroll_ = 0;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_REGISTERS_VIEW_H_
