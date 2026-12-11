// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/machine_view.h"

#include <algorithm>
#include <cstdint>
#include <string>
#include <string_view>
#include <utility>

#include "absl/log/check.h"
#include "absl/strings/str_cat.h"
#include "absl/types/span.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/devices/screen/screen.h"
#include "oz3/devices/teletype/teletype.h"
#include "oz3/ozzy/app/character_code_point.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/ui/image_content.h"
#include "oz3/ozzy/ui/keys.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"

namespace oz3 {

namespace {

// The gray level of each kScreenPixel level: off, dim, and bright.
constexpr uint8_t kPixelLevels[] = {0, 128, 255};

// A screen's pixel is twice as tall as it is wide (see ScreenPicture).
constexpr float kScreenPixelAspect = 2.0f;

// Lays out `lines`, each centered, in the middle rows of `content`.
void LayOutMessage(TextContent& content,
                   absl::Span<const std::string_view> lines) {
  const int top = (content.size.rows - static_cast<int>(lines.size())) / 2;
  for (int index = 0; index < static_cast<int>(lines.size()); ++index) {
    WriteCenteredText(content, top + index, lines[index]);
  }
}

}  // namespace

MachineView::MachineView(const DebugTarget* target)
    : View(kName), target_(target) {}

void MachineView::Attach(Ozzy* ozzy) {
  CHECK(ozzy != nullptr);
  CHECK(ozzy_ == nullptr) << "An Ozzy is already attached";
  ozzy_ = ozzy;
  stop_count_ = target_->GetStopCount();

  // The picture has the screen's size from the start, blank until the first
  // refresh or stop.
  const Screen* const screen = ozzy_->GetScreen();
  preferred_size_ = {};
  if (screen != nullptr) {
    const ScreenPicture& picture = screen->GetPicture();
    preferred_size_ = {.columns = picture.columns, .rows = picture.rows};
  }
  if (screen == nullptr && ozzy_->GetTeletype() != nullptr) {
    teletype_view_.emplace();
  }
  Changed();
}

void MachineView::Detach() {
  CHECK(ozzy_ != nullptr) << "No Ozzy is attached";
  Update();
  ReleaseKeys();
  ozzy_ = nullptr;
  teletype_view_.reset();
  frame_count_ = 0;
  has_picture_ = false;
  image_ = {};
  Changed();
}

void MachineView::SetPaused(bool paused) {
  if (paused) {
    ReleaseKeys();
  }
  paused_ = paused;
}

void MachineView::OnFocusChange(bool has_focus) {
  if (!has_focus) {
    ReleaseKeys();
  }
}

void MachineView::ReleaseKeys() {
  Keyboard* const keyboard = ozzy_ != nullptr ? ozzy_->GetKeyboard() : nullptr;
  if (keyboard != nullptr) {
    for (int key = 0; key < Keyboard::kKeyStateKeys; ++key) {
      if (held_keys_[key]) {
        keyboard->SetKeyState(key, false);
      }
    }
  }
  held_keys_.reset();
}

bool MachineView::TakeBell() { return std::exchange(bell_, false); }

void MachineView::Update() {
  if (ozzy_ == nullptr) {
    return;
  }

  // The teletype's output is taken even when it is dropped, with a screen, so
  // it doesn't fill up and stall the program writing it.
  if (Teletype* const teletype = ozzy_->GetTeletype(); teletype != nullptr) {
    const std::string output = teletype->TakeOutput();
    if (teletype_view_.has_value()) {
      const int64_t change_count = teletype_view_->GetChangeCount();
      teletype_view_->Print(output);
      if (teletype_view_->GetChangeCount() != change_count) {
        Changed();
      }
      if (teletype_view_->TakeBell()) {
        bell_ = true;
      }
    }
  }

  // While the Ozzy runs, the screen's picture changes at its refreshes. At
  // each stop, the picture is taken from the screen's memory as it is, which
  // shows what the code that ran to the stop wrote since the last refresh.
  Screen* const screen = ozzy_->GetScreen();
  if (screen == nullptr) {
    return;
  }
  const int stop_count = target_->GetStopCount();
  const int64_t frame_count = screen->GetFrameCount();
  if (stop_count == stop_count_ && frame_count == frame_count_) {
    return;
  }
  if (stop_count != stop_count_) {
    screen->TakePicture();
  }
  stop_count_ = stop_count;
  frame_count_ = frame_count;
  has_picture_ = true;
  UpdateImage();
  Changed();
}

bool MachineView::TakesKeys() const {
  return !paused_ && ozzy_ != nullptr && ozzy_->GetKeyboard() != nullptr;
}

bool MachineView::HandleKey(uint16_t key) {
  if (!TakesKeys()) {
    return false;
  }
  ozzy_->GetKeyboard()->TypeKey(key);
  return true;
}

bool MachineView::HandleKeyChange(const KeyChange& change) {
  if (!TakesKeys()) {
    return false;
  }
  ozzy_->GetKeyboard()->SetKeyState(change.key, change.held);
  if (change.key >= 0 && change.key < Keyboard::kKeyStateKeys) {
    held_keys_[change.key] = change.held;
  }
  return true;
}

TextSize MachineView::GetPreferredTextSize(TextSize max) const {
  if (preferred_size_.columns == 0) {
    return max;
  }
  return {.columns = std::min(max.columns, preferred_size_.columns),
          .rows = std::min(max.rows, preferred_size_.rows)};
}

const ImageContent* MachineView::GetImage() const {
  return image_.levels.empty() ? nullptr : &image_;
}

void MachineView::LayOutText(TextContent& content) const {
  if (ozzy_ == nullptr) {
    const std::string_view lines[] = {"The Ozzy is off.",
                                      "Ctrl+Alt+P opens the panel."};
    LayOutMessage(content, lines);
  } else if (ozzy_->GetScreen() != nullptr) {
    LayOutScreen(content);
  } else if (teletype_view_.has_value()) {
    teletype_view_->LayOut(content);
  } else {
    const std::string_view lines[] = {
        "This Ozzy has neither a screen nor a teletype."};
    LayOutMessage(content, lines);
  }
}

void MachineView::LayOutScreen(TextContent& content) const {
  // Nothing is shown before the first refresh or stop.
  if (!has_picture_) {
    return;
  }
  const ScreenPicture& picture = ozzy_->GetScreen()->GetPicture();
  const TextSize size = content.size;
  if (size.columns < picture.columns || size.rows < picture.rows) {
    const std::string room = absl::StrCat("There is room for ", size.columns,
                                          " by ", size.rows, ",");
    const std::string screen = absl::StrCat(
        "but the screen is ", picture.columns, " by ", picture.rows, ".");
    const std::string_view lines[] = {room, screen, "Make the console bigger",
                                      "to see the screen."};
    LayOutMessage(content, lines);
    return;
  }

  const TextPosition origin = {.column = (size.columns - picture.columns) / 2,
                               .row = (size.rows - picture.rows) / 2};
  std::fill(content.cells.begin(), content.cells.end(),
            TextCell{.code_point = kSurround, .attributes = kTextFaint});
  for (int row = 0; row < picture.rows; ++row) {
    const uint16_t* const cells = &picture.cells[row * picture.columns];
    TextCell* const text_cells =
        &content.cells[(origin.row + row) * size.columns + origin.column];
    for (int column = 0; column < picture.columns; ++column) {
      text_cells[column] = {
          .code_point = GetCharacterCodePoint(cells[column] & 0xFF),
          .attributes = static_cast<uint8_t>(cells[column] >> 8)};
    }
  }
  // The cursor shows only while the screen draws it, so it blinks with it.
  if (ozzy_->GetScreen()->IsCursorOn()) {
    content.cursor_mode = TextCursorMode::kCustom;
    content.cursor = {.column = origin.column + picture.cursor_column,
                      .row = origin.row + picture.cursor_row};
    content.cursor_style = picture.cursor_style;
  }
}

void MachineView::UpdateImage() {
  const ScreenPicture& picture = ozzy_->GetScreen()->GetPicture();
  if (picture.pixel_width == 0) {
    return;
  }
  image_.width = picture.pixel_width;
  image_.height = picture.pixel_height;
  image_.pixel_aspect = kScreenPixelAspect;
  image_.levels.resize(picture.pixels.size());
  for (int index = 0; index < static_cast<int>(picture.pixels.size());
       ++index) {
    image_.levels[index] = kPixelLevels[picture.pixels[index]];
  }
}

}  // namespace oz3
