// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/ui/completer.h"

#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "absl/strings/match.h"

namespace oz3 {

WordCompleter::WordCompleter(std::vector<std::string> words)
    : get_words_([words = std::move(words)] { return words; }) {}

WordCompleter::WordCompleter(
    absl::AnyInvocable<std::vector<std::string>() const> get_words)
    : get_words_(std::move(get_words)) {}

std::vector<std::string> WordCompleter::Complete(
    std::string_view prefix) const {
  std::vector<std::string> words = get_words_();
  std::erase_if(words, [prefix](const std::string& word) {
    return !absl::StartsWithIgnoreCase(word, prefix);
  });
  return words;
}

}  // namespace oz3
