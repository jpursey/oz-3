// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/app/file_paths.h"

#include <string>
#include <string_view>

#include "gb/file/file_system.h"
#include "gb/file/path.h"

namespace oz3 {

std::string MakeAbsolutePath(gb::FileSystem* file_system,
                             std::string_view path) {
  std::string normalized = gb::NormalizePath(path);
  if (normalized.empty() || gb::IsPathAbsolute(normalized)) {
    return normalized;
  }
  std::string protocol_name;
  gb::RemoveProtocol(normalized, &protocol_name);
  if (protocol_name.empty()) {
    protocol_name = file_system->GetDefaultProtocolName();
  }
  const std::string folder = file_system->GetCurrentFolder(protocol_name);
  if (folder.empty()) {
    return normalized;
  }
  std::string absolute = gb::NormalizePath(gb::JoinPath(folder, normalized));
  return absolute.empty() ? normalized : absolute;
}

}  // namespace oz3
