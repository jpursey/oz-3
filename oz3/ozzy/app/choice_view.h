// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_CHOICE_VIEW_H_
#define OZ3_OZZY_APP_CHOICE_VIEW_H_

#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

#include "absl/functional/any_invocable.h"
#include "absl/status/statusor.h"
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

// What runs once the user makes a choice, given the chosen option's index:
// what a command would say, or its error for the user.
using ChoiceCallback = absl::AnyInvocable<absl::StatusOr<std::string>(int)>;

// The choice ("choice"), with a bold border while it floats, and modal: a
// question, then the options, a line each, with the selected one in inverse.
// While shown, it takes every key: Up, Down, PageUp, PageDown, Home, and End
// move the selection, and Enter chooses it, or Escape cancels the choice, each
// closing it (see View::Close).
class ChoiceView final : public View {
 public:
  // The widest the choice is.
  static constexpr int kMaxColumns = 76;

  ChoiceView();

  // Sets the choice: `question`, and `options`, which must not be empty, with
  // the first selected, and `on_choose`, which RunChosen runs once one is
  // chosen. It replaces any choice that is still open, which is then never
  // chosen. Returns the handle that cancels it, which must not outlive this.
  [[nodiscard]] ChoiceHandle SetChoice(std::string_view question,
                                       std::vector<std::string> options,
                                       ChoiceCallback on_choose);

  // Returns whether a choice is open: set, and not yet chosen or canceled.
  bool IsOpen() const { return on_choose_ != nullptr && !chosen_.has_value(); }

  // Runs the callback of the choice made with Enter, if one was made since
  // the last call, and returns what it says, or nullopt if none was.
  std::optional<absl::StatusOr<std::string>> RunChosen();

  bool TakesKeys() const override;
  bool HandleKey(uint16_t key) override;

  // The question's and the options' size, at most kMaxColumns wide, within
  // `max`.
  TextSize GetPreferredTextSize(TextSize max) const override;

 protected:
  void LayOutText(TextContent& content) const override;

 private:
  friend class ChoiceHandle;

  // Cancels choice `id`, if it is still set and its callback hasn't run, so it
  // never does, closing the view.
  void Cancel(int id);

  // Drops the choice, so its callback never runs, and closes the view.
  void DropChoice();

  // Returns the rows the options have, below the question, at `rows` rows.
  static int GetOptionRows(int rows);

  // The choice, until RunChosen runs it or it is dropped, its id, which counts
  // the choices set, and the option chosen with Enter, if one was.
  std::string question_;
  std::vector<std::string> options_;
  ChoiceCallback on_choose_;
  int id_ = 0;
  std::optional<int> chosen_;

  // The selected option, and the first shown, which keeps it in view.
  int selected_ = 0;
  int top_ = 0;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_CHOICE_VIEW_H_
