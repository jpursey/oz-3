// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_FILE_PATHS_H_
#define OZ3_OZZY_APP_FILE_PATHS_H_

#include <string>
#include <string_view>

#include "gb/file/file_system.h"

namespace oz3 {

// Returns `path` normalized, and made absolute against the current folder of
// its protocol in `file_system`, or of the default protocol if it has none, as
// gb::FileSystem does to open a relative path. Where gb::FileSystem can't open
// it (its protocol has no current folder, or a current folder that can't be
// joined onto it), it stays relative. Returns empty if `path` isn't a path.
std::string MakeAbsolutePath(gb::FileSystem* file_system,
                             std::string_view path);

}  // namespace oz3

#endif  // OZ3_OZZY_APP_FILE_PATHS_H_
