// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_CHOICE_VIEW_H_
#define OZ3_OZZY_APP_CHOICE_VIEW_H_

#include <cstdint>
#include <string>
#include <string_view>
#include <vector>

#include "absl/functional/any_invocable.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"

namespace oz3 {

class ChoiceView;

//==============================================================================
// ChoiceHandle
//==============================================================================

// A choice set in a ChoiceView (see ChoiceView::SetChoice), which cancels it
// as it is destroyed if it is still open, so its callback never runs once
// whatever it calls is gone. It is moved, not copied, and a default one holds
// no choice.
class ChoiceHandle final {
 public:
  ChoiceHandle() = default;
  ChoiceHandle(ChoiceHandle&& other) noexcept;
  ChoiceHandle& operator=(ChoiceHandle&& other) noexcept;
  ~ChoiceHandle();

 private:
  friend class ChoiceView;

  ChoiceHandle(ChoiceView* view, int id) : view_(view), id_(id) {}

  // Cancels the choice it holds, if it holds one.
  void Cancel();

  ChoiceView* view_ = nullptr;
  int id_ = 0;
};

//==============================================================================
// ChoiceView
//==============================================================================

// What runs once the user makes a choice, given the chosen option's index in
// the options, and its text.
using ChoiceCallback =
    absl::AnyInvocable<void(int index, std::string_view option)>;

// The choice ("choice"), with a bold border while it floats, and modal: a
// question, then the options, a line each, with the selected one in inverse.
// While shown, it takes every key: Up, Down, PageUp, PageDown, Home, and End
// move the selection, Enter closes it (see View::Close) and runs the choice's
// callback with the selected option, and Escape closes it, canceling the
// choice.
class ChoiceView final : public View {
 public:
  // The widest the choice is.
  static constexpr int kMaxColumns = 76;

  ChoiceView();

  // Sets the choice: `question`, and `options`, which must not be empty, with
  // the first selected, and `on_choose`, which Enter runs. It replaces any
  // choice that is still open, which is then never chosen. Returns the handle
  // that cancels it, which must not outlive this.
  [[nodiscard]] ChoiceHandle SetChoice(std::string_view question,
                                       std::vector<std::string> options,
                                       ChoiceCallback on_choose);

  // Returns whether a choice is open: set, and not yet chosen or canceled.
  bool IsOpen() const { return on_choose_ != nullptr; }

  bool TakesKeys() const override;
  bool HandleKey(uint16_t key) override;

  // The question's and the options' size, at most kMaxColumns wide, within
  // `max`.
  TextSize GetPreferredTextSize(TextSize max) const override;

 protected:
  void LayOutText(TextContent& content) const override;

 private:
  friend class ChoiceHandle;

  // Cancels choice `id`, if it is still open, closing the view.
  void Cancel(int id);

  // The choice, its callback until it is chosen or canceled, and its id, which
  // counts the choices set.
  std::string question_;
  std::vector<std::string> options_;
  ChoiceCallback on_choose_;
  int id_ = 0;

  // The selected option, and the first shown, which keeps it in view.
  int selected_ = 0;
  int top_ = 0;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_CHOICE_VIEW_H_
