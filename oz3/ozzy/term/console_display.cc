// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/term/console_display.h"

#include <cstdint>
#include <string>
#include <utility>

#include "absl/strings/str_cat.h"
#include "oz3/devices/screen/screen.h"
#include "oz3/ozzy/app/teletype_view.h"
#include "oz3/ozzy/app/view.h"
#include "oz3/ozzy/term/console.h"
#include "oz3/ozzy/term/console_text.h"

namespace oz3 {

namespace {

// Returns `view` at `size` as a picture. A teletype prints only ASCII, which
// is the screen's characters' too.
ScreenPicture GetTeletypePicture(const TeletypeView& view, ConsoleSize size) {
  TextContent content;
  ResetTextContent(content, {.columns = size.columns, .rows = size.rows});
  view.LayOut(content);
  ScreenPicture picture = {.columns = size.columns, .rows = size.rows};
  picture.cells.reserve(content.cells.size());
  for (const TextCell& cell : content.cells) {
    picture.cells.push_back(static_cast<uint16_t>(cell.code_point));
  }
  if (content.cursor.has_value()) {
    picture.cursor_column = content.cursor->column;
    picture.cursor_row = content.cursor->row;
    picture.cursor_mode = ScreenCursorMode::kSlowBlink;
  }
  return picture;
}

}  // namespace

void ShowOzzyShutDown(Console& console, int exit_code) {
  const std::string lines[] = {
      absl::StrCat("Ozzy shut down, exit code ", exit_code, "."),
      "Ctrl+Alt+Q quits.",
  };
  console.Write(DrawConsoleLines(lines));
}

ConsoleDisplay::ConsoleDisplay(Ozzy* ozzy, Console* console)
    : console_(console),
      screen_(ozzy->GetScreen()),
      teletype_(ozzy->GetTeletype()) {
  if (screen_ == nullptr && teletype_ != nullptr) {
    teletype_view_.emplace();
  } else if (screen_ == nullptr) {
    const std::string lines[] = {
        "This Ozzy has neither a screen nor a teletype."};
    console_->Write(DrawConsoleLines(lines));
  }
}

void ConsoleDisplay::Update() {
  // The teletype's output is taken even when it is dropped, so it doesn't
  // fill up and stall the program writing it.
  if (teletype_ != nullptr) {
    const std::string output = teletype_->TakeOutput();
    if (teletype_view_.has_value()) {
      teletype_view_->Print(output);
      if (teletype_view_->TakeBell()) {
        console_->Write("\a");
      }
    }
  }
  if (screen_ == nullptr && !teletype_view_.has_value()) {
    return;
  }

  // Whatever is shown is drawn whole again when the console resizes, as the
  // console may lose or move what was drawn.
  const ConsoleSize size = console_->GetSize();
  const bool resized = size != size_;
  size_ = size;
  if (teletype_view_.has_value()) {
    UpdateTeletype(size, resized);
  } else {
    UpdateScreen(size, resized);
  }
}

void ConsoleDisplay::UpdateTeletype(ConsoleSize size, bool resized) {
  // The view is the console's size, so it is drawn whole after a resize.
  const int64_t change_count = teletype_view_->GetChangeCount();
  if (size.columns <= 0 || size.rows <= 0 ||
      (!resized && change_count == drawn_count_)) {
    return;
  }
  Draw(GetTeletypePicture(*teletype_view_, size), change_count,
       /*whole=*/resized);
}

void ConsoleDisplay::UpdateScreen(ConsoleSize size, bool resized) {
  // Nothing is drawn before the first refresh.
  const int64_t frame_count = screen_->GetFrameCount();
  if (frame_count == 0) {
    return;
  }
  const ScreenPicture& picture = screen_->GetPicture();
  if (size.columns < picture.columns || size.rows < picture.rows) {
    if (resized || !message_shown_) {
      ShowTooSmall(size, picture);
      message_shown_ = true;
    }
    return;
  }

  // The picture changes only at a refresh, but it is drawn whole over the
  // message, or after a resize.
  const bool whole = resized || message_shown_;
  if (!whole && frame_count == drawn_count_) {
    return;
  }
  Draw(picture, frame_count, whole);
  message_shown_ = false;
}

void ConsoleDisplay::Draw(ScreenPicture picture, int64_t count, bool whole) {
  console_->Write(DrawConsoleText(picture, whole ? nullptr : &last_));
  last_ = std::move(picture);
  drawn_count_ = count;
}

void ConsoleDisplay::ShowTooSmall(ConsoleSize size,
                                  const ScreenPicture& picture) {
  // The lines are short, as the console doesn't wrap them.
  const std::string lines[] = {
      absl::StrCat("The console is ", size.columns, " by ", size.rows, ","),
      absl::StrCat("but the screen is ", picture.columns, " by ", picture.rows,
                   "."),
      "Make the console bigger to",
      "see the screen.",
  };
  console_->Write(DrawConsoleLines(lines));
}

}  // namespace oz3
