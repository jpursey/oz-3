// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_PANEL_VIEWS_H_
#define OZ3_OZZY_APP_PANEL_VIEWS_H_

#include <cstdint>
#include <deque>
#include <optional>
#include <string>
#include <string_view>

#include "oz3/ozzy/app/view.h"

namespace oz3 {

// The views of the panel, the host's controls for the machine: a log, a
// prompt, a status line, and an error. None of them knows what the machine
// is: the app writes what they say.

//==============================================================================
// LogView
//==============================================================================

// The log ("log"), below the main view with a normal border: what commands say
// and what the app does, the newest lines at the bottom, wrapped at its width.
// While it has focus, Up, Down, PageUp, PageDown, Home, and End scroll it a
// line or a page at a time, or to its oldest or newest line.
class LogView final : public View {
 public:
  // The most lines the log keeps: adding more drops the oldest.
  static constexpr int kMaxLines = 1000;

  LogView();

  // Adds each line of `text` (split at newlines) to the end of the log, which
  // scrolls it to the bottom.
  void AddLines(std::string_view text);

  bool TakesKeys() const override;
  bool HandleKey(uint16_t key) override;

  // A third of the rows of `max`, and at least 3 rows, within `max`.
  TextSize GetPreferredTextSize(TextSize max) const override;

 protected:
  void LayOutText(TextContent& content) const override;

 private:
  // Sets how many lines the log is scrolled back from the newest.
  void SetScroll(int scroll);

  std::deque<std::string> lines_;
  int scroll_ = 0;  // Lines back from the newest one at the bottom.

  // From the last layout, to bound the scrolling keys: the rows shown (a
  // page), and the most `scroll_` that still fills the view.
  mutable int page_rows_ = 0;
  mutable int max_scroll_ = 0;
};

//==============================================================================
// PromptView
//==============================================================================

// The prompt ("prompt"), below the main view in one row: `> ` and the line
// being typed, with the cursor after it, or a faint hint while it is empty. A
// line wider than the view shows its end.
//
// While it has focus, a printable character (20h to 7Eh) is added to the end,
// Backspace takes the last one off, Escape clears the line, and Enter enters
// it and clears it.
class PromptView final : public View {
 public:
  // The most characters a line holds.
  static constexpr int kMaxLineSize = 1000;

  // The hint shown while the line is empty.
  static constexpr std::string_view kHint = "help (Ctrl+H) lists the commands";

  PromptView();

  // Returns the line last entered with Enter, if one was since the last call,
  // and forgets it. A blank line isn't entered.
  std::optional<std::string> TakeLine();

  bool TakesKeys() const override;
  bool HandleKey(uint16_t key) override;

  // One row, as wide as `max`.
  TextSize GetPreferredTextSize(TextSize max) const override;

 protected:
  void LayOutText(TextContent& content) const override;

 private:
  void SetLine(std::string line);

  std::string line_;
  std::optional<std::string> entered_;
};

//==============================================================================
// StatusView
//==============================================================================

// The status ("status"), above the main view in one row: its text on the
// left, cut at its width, and the whole row in inverse.
class StatusView final : public View {
 public:
  StatusView();

  // Sets the text, which is a change only if it differs.
  void SetText(std::string_view text);

  // One row, as wide as `max`.
  TextSize GetPreferredTextSize(TextSize max) const override;

 protected:
  void LayOutText(TextContent& content) const override;

 private:
  std::string text_;
};

//==============================================================================
// ErrorView
//==============================================================================

// The error ("error"), floating with a bold border, and modal: a message,
// wrapped at most at kMaxColumns, with each line centered. While shown, it
// takes every key, and Enter or Escape dismisses it.
class ErrorView final : public View {
 public:
  // The widest the error is.
  static constexpr int kMaxColumns = 60;

  ErrorView();

  // Sets the message, which is a change only if it differs. Lines are split at
  // newlines, and wrapped between words where they can be.
  void SetMessage(std::string_view message);

  // Returns whether Enter or Escape dismissed the error since the last call.
  // The app hides it.
  bool TakeDismissed();

  bool TakesKeys() const override;
  bool HandleKey(uint16_t key) override;

  // The message's size, wrapped at most at kMaxColumns, within `max`.
  TextSize GetPreferredTextSize(TextSize max) const override;

 protected:
  void LayOutText(TextContent& content) const override;

 private:
  std::string message_;
  bool dismissed_ = false;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_PANEL_VIEWS_H_
