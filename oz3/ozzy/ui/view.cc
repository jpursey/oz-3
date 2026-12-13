// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/ui/view.h"

#include <cstdint>
#include <string_view>

#include "absl/log/check.h"
#include "oz3/ozzy/ui/keys.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view_set.h"

namespace oz3 {

//==============================================================================
// View
//==============================================================================

View::View(std::string_view name, ViewBorder border, ViewInput input)
    : name_(name), border_(border), input_(input) {}

View::~View() {
  CHECK(set_ == nullptr) << "View \"" << name_
                         << "\" destroyed while still in a ViewSet";
}

void View::Update() {}

bool View::TakesKeys() const { return false; }

bool View::HandleKey(uint16_t key) { return false; }

bool View::HandleKeyChange(const KeyChange& change) { return false; }

TextSize View::GetPreferredTextSize(TextSize max) const { return max; }

const ImageContent* View::GetImage() const { return nullptr; }

const TextContent& View::GetText(TextSize size) const {
  if (!text_current_ || text_.size != size) {
    ResetTextContent(text_, size);
    LayOutText(text_);
    DCHECK(text_.size == size &&
           static_cast<int>(text_.cells.size()) == size.columns * size.rows)
        << "LayOutText changed the size of view \"" << name_ << "\"";
    text_current_ = true;
  }
  return text_;
}

void View::Changed() {
  text_current_ = false;
  if (set_ != nullptr) {
    stamp_ = set_->NextStamp();
  }
}

void View::Reveal() {
  if (set_ != nullptr) {
    set_->Reveal(this);
  }
}

void View::Close() {
  if (set_ != nullptr) {
    set_->SetShown(this, false);
  }
}

void View::OnFocusChange(bool has_focus) {}

}  // namespace oz3
