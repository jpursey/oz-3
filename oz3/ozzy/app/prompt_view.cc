// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/prompt_view.h"

#include <algorithm>
#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/strings/ascii.h"
#include "absl/strings/str_join.h"
#include "absl/types/span.h"
#include "oz3/devices/keyboard/keyboard.h"
#include "oz3/ozzy/ui/command_registry.h"
#include "oz3/ozzy/ui/movement.h"

namespace oz3 {

namespace {

// The low byte of a typed key event, without its modifiers.
int GetKeyCode(uint16_t key) { return key & 0xFF; }

// The prompt before the line.
constexpr std::string_view kPromptText = "> ";
constexpr int kPromptColumns = static_cast<int>(kPromptText.size());

// Returns whether `key` types its character: with no modifiers but Shift, or
// with both Ctrl and Alt, as AltGr types some characters.
bool TypesCharacter(uint16_t key) {
  const int code = GetKeyCode(key);
  const uint16_t ctrl_alt = key & (kKeyCtrl | kKeyAlt);
  return code >= 0x20 && code <= 0x7E &&
         (ctrl_alt == 0 || ctrl_alt == (kKeyCtrl | kKeyAlt));
}

// Returns whether `c` is part of a word, for moving by word.
bool IsWordCharacter(char c) { return absl::ascii_isalnum(c) || c == '_'; }

// Returns the start of the word before `cursor` in `line`, passing over what
// isn't a word first.
int GetWordStart(std::string_view line, int cursor) {
  while (cursor > 0 && !IsWordCharacter(line[cursor - 1])) {
    --cursor;
  }
  while (cursor > 0 && IsWordCharacter(line[cursor - 1])) {
    --cursor;
  }
  return cursor;
}

// Returns the end of the word after `cursor` in `line`, passing over what
// isn't a word first.
int GetWordEnd(std::string_view line, int cursor) {
  const int size = static_cast<int>(line.size());
  while (cursor < size && !IsWordCharacter(line[cursor])) {
    ++cursor;
  }
  while (cursor < size && IsWordCharacter(line[cursor])) {
    ++cursor;
  }
  return cursor;
}

// Returns the start that every word of `words` (at least one) has, ignoring
// case, as the first has it.
std::string_view GetCommonStart(absl::Span<const std::string> words) {
  std::string_view start = words.front();
  for (const std::string& word : words.subspan(1)) {
    const auto end = std::mismatch(
        start.begin(), start.end(), word.begin(), word.end(),
        [](char a, char b) {
          return absl::ascii_tolower(static_cast<unsigned char>(a)) ==
                 absl::ascii_tolower(static_cast<unsigned char>(b));
        });
    start = std::string_view(start.begin(), end.first);
  }
  return start;
}

}  // namespace

PromptView::PromptView(CommandRegistry* commands, LogView* log)
    : View("prompt"), commands_(commands), log_(log) {}

std::optional<std::string> PromptView::TakeLine() {
  return std::exchange(entered_, std::nullopt);
}

bool PromptView::TakesKeys() const { return true; }

bool PromptView::HandleKey(uint16_t key) {
  if (TypesCharacter(key)) {
    if (static_cast<int>(line_.size()) < kMaxLineSize) {
      line_.insert(line_.begin() + cursor_, static_cast<char>(GetKeyCode(key)));
      Changed();
      MoveCursor(cursor_ + 1);
    }
    return true;
  }
  const int size = static_cast<int>(line_.size());
  switch (key & ~kKeyShift) {
    case kKeyBackspace:
      if (cursor_ > 0) {
        line_.erase(cursor_ - 1, 1);
        Changed();
        MoveCursor(cursor_ - 1);
      }
      return true;
    case kKeyDelete:
      if (cursor_ < size) {
        line_.erase(cursor_, 1);
        Changed();
        MoveCursor(cursor_);
      }
      return true;
    case kKeyLeft:
      MoveCursor(cursor_ - 1);
      return true;
    case kKeyRight:
      MoveCursor(cursor_ + 1);
      return true;
    case kKeyLeft | kKeyCtrl:
      MoveCursor(GetWordStart(line_, cursor_));
      return true;
    case kKeyRight | kKeyCtrl:
      MoveCursor(GetWordEnd(line_, cursor_));
      return true;
    case kKeyHome:
      MoveCursor(0);
      return true;
    case kKeyEnd:
      MoveCursor(size);
      return true;
    case kKeyTab:
      CompleteWord();
      return true;
    case kKeyUp:
      ShowHistory(history_index_ - 1);
      return true;
    case kKeyDown:
      ShowHistory(history_index_ + 1);
      return true;
    case kKeyEscape:
      ClearLine();
      return true;
    case kKeyEnter:
      if (!absl::StripAsciiWhitespace(line_).empty()) {
        entered_ = line_;
        AddHistory(line_);
      }
      ClearLine();
      return true;
    default:
      return false;
  }
}

TextSize PromptView::GetPreferredTextSize(TextSize max) const {
  return {.columns = max.columns, .rows = std::min(max.rows, 1)};
}

void PromptView::ClearLine() {
  history_index_ = static_cast<int>(history_.size());
  SetLine({});
}

void PromptView::CompleteWord() {
  CommandCompletion completion =
      commands_->Complete(std::string_view(line_).substr(0, cursor_));
  if (completion.words.empty()) {
    return;
  }

  // The word replaces what is typed of it, and the only word, which may close
  // its string, its closing quote after the cursor too.
  const int line_size = static_cast<int>(line_.size());
  int end = cursor_;
  std::string word;
  if (completion.words.size() == 1) {
    word = completion.words.front();
    // The completer may complete only the end of a word, so whether the word
    // leaves a string open is up to all of the line before it.
    const bool open =
        GetCompletionWords(line_.substr(0, completion.start) + word).last_open;
    if (!open) {
      if (word.ends_with('"') && end < line_size && line_[end] == '"') {
        ++end;
      }
      // The word's space takes the place of one that follows already, so the
      // cursor goes past it either way.
      if (end < line_size && line_[end] == ' ') {
        ++end;
      }
      word.push_back(' ');
    }
  } else {
    word = GetCommonStart(completion.words);
    if (static_cast<int>(word.size()) <= cursor_ - completion.start) {
      ListWords(completion.words);
      return;
    }
  }
  const int replaced_size = end - completion.start;
  const int size = static_cast<int>(word.size());
  if (line_size - replaced_size + size > kMaxLineSize) {
    // What doesn't fit is listed, so the Tab still shows what it may be.
    ListWords(completion.words);
    return;
  }
  if (std::string_view(line_).substr(completion.start, replaced_size) != word) {
    line_.replace(completion.start, replaced_size, word);
    Changed();
  }
  MoveCursor(completion.start + size);
}

void PromptView::ListWords(absl::Span<const std::string> words) {
  log_->AddLines(absl::StrJoin(words, "  "));
  log_->Reveal();
}

void PromptView::SetLine(std::string_view line) {
  if (line_ != line) {
    line_ = line;
    Changed();
  }
  MoveCursor(static_cast<int>(line_.size()));
}

void PromptView::MoveCursor(int cursor) {
  // Every change of the line already marks the view changed, and with it any
  // change of the first column the line's size makes.
  const int old_cursor = std::exchange(
      cursor_, std::clamp(cursor, 0, static_cast<int>(line_.size())));
  first_column_ = GetFirstColumn(GetLaidOutSize().columns - kPromptColumns);
  if (cursor_ != old_cursor) {
    Changed();
  }
}

void PromptView::ShowHistory(int index) {
  const int count = static_cast<int>(history_.size());
  if (index < 0 || index > count || index == history_index_) {
    return;
  }
  if (history_index_ == count) {
    typed_line_ = line_;
  }
  history_index_ = index;
  SetLine(index == count ? typed_line_ : history_[index]);
}

void PromptView::AddHistory(std::string_view line) {
  if (!history_.empty() && history_.back() == line) {
    return;
  }
  if (static_cast<int>(history_.size()) == kMaxHistorySize) {
    history_.erase(history_.begin());
  }
  history_.emplace_back(line);
}

int PromptView::GetFirstColumn(int columns) const {
  // The cursor may be after the line's last character, which takes a cell.
  return KeepInView(first_column_, cursor_, columns,
                    static_cast<int>(line_.size()) + 1);
}

void PromptView::LayOutText(TextContent& content) const {
  WriteText(content, {}, kPromptText);
  const int columns = content.size.columns - kPromptColumns;
  const int first = GetFirstColumn(columns);
  if (line_.empty()) {
    WriteText(content, {.column = kPromptColumns}, kHint, kTextFaint);
  } else if (columns > 0) {
    // Typed characters are ASCII, so each is a byte and a cell.
    WriteText(content, {.column = kPromptColumns},
              std::string_view(line_).substr(first, columns));
  }
  const int cursor_column = kPromptColumns + cursor_ - first;
  if (cursor_column < content.size.columns && content.size.rows > 0) {
    content.cursor_mode = TextCursorMode::kFocus;
    content.cursor = {.column = cursor_column, .row = 0};
  }
}

}  // namespace oz3
