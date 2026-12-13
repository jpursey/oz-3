// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_UI_COMPLETER_H_
#define OZ3_OZZY_UI_COMPLETER_H_

#include <string>
#include <string_view>
#include <vector>

#include "absl/functional/any_invocable.h"

namespace oz3 {

//==============================================================================
// Completer
//==============================================================================

// A kind of completion, such as of a drive or a view's name, independent of
// any command, so every command that takes that kind of word shares it (see
// CommandDef and CommandRegistry::Complete).
class Completer {
 public:
  virtual ~Completer() = default;

  // Returns the words that may replace `prefix`, what is typed of a word, in
  // the order they are listed in, once each. Each is in the form it is typed
  // (a string with its quotes), and begins with `prefix`, ignoring case.
  virtual std::vector<std::string> Complete(std::string_view prefix) const = 0;
};

//==============================================================================
// WordCompleter
//==============================================================================

// Completes to given words: those that begin with the prefix, ignoring case,
// in their order. The words are fixed, or read on each completion, for words
// that change.
class WordCompleter final : public Completer {
 public:
  explicit WordCompleter(std::vector<std::string> words);
  explicit WordCompleter(
      absl::AnyInvocable<std::vector<std::string>() const> get_words);

  std::vector<std::string> Complete(std::string_view prefix) const override;

 private:
  absl::AnyInvocable<std::vector<std::string>() const> get_words_;
};

//==============================================================================
// CompletionRequest
//==============================================================================

// What a command asks for to complete the word being typed (see CommandDef):
// the completer for its kind of word, or none for a word nothing completes,
// and the prefix to give it, which is the end of the word, viewing it. The
// completer's words replace the prefix, so a word that starts with something
// else (a drive's `A:` before a path) gives only the part after it.
struct CompletionRequest {
  const Completer* completer = nullptr;
  std::string_view prefix;
};

}  // namespace oz3

#endif  // OZ3_OZZY_UI_COMPLETER_H_
