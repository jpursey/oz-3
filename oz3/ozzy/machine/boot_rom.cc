// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#include "oz3/ozzy/machine/boot_rom.h"

#include <memory>
#include <string>
#include <string_view>
#include <vector>

#include "absl/algorithm/container.h"
#include "absl/log/check.h"
#include "absl/status/statusor.h"
#include "absl/strings/str_cat.h"
#include "gb/parse/parse_error.h"
#include "oz3/core/instruction_compiler.h"
#include "oz3/instructions/default_instruction_set.h"
#include "oz3/ozzy/machine/boot_rom_source.h"
#include "oz3/ozzy/machine/loader_source.h"
#include "oz3/program/bare_program.h"
#include "oz3/syntax/instruction_set_syntax.h"

namespace oz3 {

namespace {

// Assembles `source`, the Ozzy's own program named `name`, as the file `file`.
// It is a bug for it not to assemble, which the boot ROM doesn't if its code
// reaches the machine table.
std::unique_ptr<AsmProgram> AssembleOzzyProgram(std::string_view name,
                                                std::string_view file,
                                                std::string_view source) {
  std::vector<gb::ParseError> errors;
  std::unique_ptr<AsmProgram> program =
      AssembleProgram(GetDefaultSyntax(), file, std::string(source), &errors);
  std::string messages;
  for (const gb::ParseError& parse_error : errors) {
    absl::StrAppend(&messages, "\n", parse_error.FormatMessage());
  }
  CHECK(program != nullptr) << name << " doesn't assemble:" << messages;
  return program;
}

// Returns the default loader's words in a boot area.
DiskSuperblock::BootArea MakeDefaultLoaderBootArea() {
  const absl::StatusOr<BareProgram>& bare = GetDefaultLoader().GetBareProgram();
  CHECK(bare.ok()) << "The default loader isn't a bare program: "
                   << bare.status();
  CHECK_EQ(bare->contents_words, DiskSuperblock::kBootAreaWords)
      << "The default loader doesn't fill the boot area";
  DiskSuperblock::BootArea boot_area(DiskSuperblock::kBootAreaWords, 0);
  for (const Program::Segment::Data& data : bare->data) {
    CHECK_LE(data.offset + static_cast<int>(data.data.size()),
             DiskSuperblock::kBootAreaWords)
        << "The default loader has a block past the boot area";
    absl::c_copy(data.data, boot_area.begin() + data.offset);
  }
  return boot_area;
}

}  // namespace

const InstructionSetSyntax& GetDefaultSyntax() {
  static const InstructionSetSyntax* const s_syntax = [] {
    InstructionError error;
    std::unique_ptr<InstructionSetSyntax> syntax =
        InstructionSetSyntax::Create(GetDefaultInstructionSetDef(),
                                     GetDefaultInstructionSet().get(), &error);
    CHECK(syntax != nullptr) << error.message;
    return syntax.release();
  }();
  return *s_syntax;
}

std::string_view GetBootRomSource() { return kBootRomSource.GetText(); }

std::string_view GetDefaultLoaderSource() { return kLoaderSource.GetText(); }

const AsmProgram& GetBootRom() {
  static const AsmProgram* const s_boot_rom =
      AssembleOzzyProgram("The boot ROM", kBootRomFile, GetBootRomSource())
          .release();
  return *s_boot_rom;
}

const AsmProgram& GetDefaultLoader() {
  static const AsmProgram* const s_loader =
      AssembleOzzyProgram("The default loader", kDefaultLoaderFile,
                          GetDefaultLoaderSource())
          .release();
  return *s_loader;
}

const DiskSuperblock::BootArea& GetDefaultLoaderBootArea() {
  static const DiskSuperblock::BootArea* const s_boot_area =
      new DiskSuperblock::BootArea(MakeDefaultLoaderBootArea());
  return *s_boot_area;
}

}  // namespace oz3
