// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_UI_VIEW_TESTING_H_
#define OZ3_OZZY_UI_VIEW_TESTING_H_

#include <cstdint>
#include <string>
#include <string_view>
#include <vector>

#include "gb/base/unicode.h"
#include "oz3/ozzy/ui/text_content.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/ozzy/ui/view_set.h"

namespace oz3 {

// Helpers for tests of views and their text content.

// Returns `text` as UTF-8, so tests can write any code point in ASCII source.
inline std::string Utf8(std::u32string_view text) { return gb::ToUtf8(text); }

// Returns content of `size`, as ResetTextContent makes it.
inline TextContent MakeContent(TextSize size) {
  TextContent content;
  ResetTextContent(content, size);
  return content;
}

// Returns the text of `row` of `content`, a cell's text after another.
inline std::string GetRowText(const TextContent& content, int row) {
  std::string text;
  for (int column = 0; column < content.size.columns; ++column) {
    gb::AppendUtf8(
        &text, content.cells[row * content.size.columns + column].code_point);
  }
  return text;
}

// Returns the text of every row of `content`.
inline std::vector<std::string> GetRows(const TextContent& content) {
  std::vector<std::string> rows;
  for (int row = 0; row < content.size.rows; ++row) {
    rows.push_back(GetRowText(content, row));
  }
  return rows;
}

// Returns the attributes of `row` of `content`.
inline std::vector<uint8_t> GetRowAttributes(const TextContent& content,
                                             int row) {
  std::vector<uint8_t> attributes;
  for (int column = 0; column < content.size.columns; ++column) {
    attributes.push_back(
        content.cells[row * content.size.columns + column].attributes);
  }
  return attributes;
}

// Returns the view of `views` named `name`, or null if it has none.
inline View* FindView(const ViewSet& views, std::string_view name) {
  for (View* const view : views.GetViews()) {
    if (view->GetName() == name) {
      return view;
    }
  }
  return nullptr;
}

// Keeps a view in a set of its own, so its changes are stamped.
class ViewInSet {
 public:
  explicit ViewInSet(View* view) : registration_(set_.Add(view, {})) {}

  // Returns whether the view changed since the last call.
  bool Changed() {
    const int64_t stamp = set_.GetStamp();
    const bool changed = stamp != last_stamp_;
    last_stamp_ = stamp;
    return changed;
  }

 private:
  ViewSet set_;
  ViewRegistration registration_;
  int64_t last_stamp_ = 0;
};

}  // namespace oz3

#endif  // OZ3_OZZY_UI_VIEW_TESTING_H_
