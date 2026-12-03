// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_UI_IMAGE_CONTENT_H_
#define OZ3_OZZY_UI_IMAGE_CONTENT_H_

#include <cstdint>
#include <vector>

namespace oz3 {

//==============================================================================
// Image content
//==============================================================================

// A view's content as an image: width * height gray levels (0 black to 255
// full), row by row from the top, which a frontend tints and scales. A pixel
// is `pixel_aspect` times as tall as it is wide. A view keeps its own, and
// updates its levels in place.
struct ImageContent {
  bool operator==(const ImageContent&) const = default;

  int width = 0;
  int height = 0;
  float pixel_aspect = 1.0f;
  std::vector<uint8_t> levels;
};

}  // namespace oz3

#endif  // OZ3_OZZY_UI_IMAGE_CONTENT_H_
