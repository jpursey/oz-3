// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/machine_view.h"

#include <cstdint>
#include <optional>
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
#include "oz3/ozzy/app/frontend_keys.h"
#include "oz3/ozzy/app/view.h"
#include "oz3/ozzy/machine/ozzy.h"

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

MachineView::MachineView()
    : View(kName, ViewPlacement::kMain, ViewBorder::kNone) {}

void MachineView::Attach(Ozzy* ozzy) {
  CHECK(ozzy != nullptr);
  CHECK(ozzy_ == nullptr) << "An Ozzy is already attached";
  ozzy_ = ozzy;
  exit_code_.reset();
  if (ozzy_->GetScreen() == nullptr && ozzy_->GetTeletype() != nullptr) {
    teletype_view_.emplace();
  }
  Changed();
}

void MachineView::Detach(std::optional<int> exit_code) {
  CHECK(ozzy_ != nullptr) << "No Ozzy is attached";
  Update();
  ReleaseKeys();
  ozzy_ = nullptr;
  exit_code_ = exit_code;
  teletype_view_.reset();
  frame_count_ = 0;
  image_ = {};
  Changed();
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
  if (Screen* const screen = ozzy_->GetScreen();
      screen != nullptr && screen->GetFrameCount() != frame_count_) {
    frame_count_ = screen->GetFrameCount();
    UpdateImage();
    Changed();
  }
}

bool MachineView::TakesKeys() const {
  return ozzy_ != nullptr && ozzy_->GetKeyboard() != nullptr;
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

const ImageContent* MachineView::GetImage() const {
  return image_.levels.empty() ? nullptr : &image_;
}

void MachineView::LayOutText(TextContent& content) const {
  if (ozzy_ == nullptr) {
    const std::string off =
        exit_code_.has_value()
            ? absl::StrCat("The Ozzy shut down, exit code ", *exit_code_, ".")
            : "The Ozzy is off.";
    const std::string_view lines[] = {off, "Ctrl+Alt+P opens the panel."};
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
  // Nothing is shown before the first refresh.
  if (frame_count_ == 0) {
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
  if (size.columns >= picture.columns + 2 && size.rows >= picture.rows + 2) {
    WriteTextFrame(content, origin,
                   {.columns = picture.columns, .rows = picture.rows},
                   ViewBorder::kNormal);
  }
  // The cursor is drawn as the screen draws it this frame, so it blinks as the
  // screen's does.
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
