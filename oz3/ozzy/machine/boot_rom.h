// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_MACHINE_BOOT_ROM_H_
#define OZ3_OZZY_MACHINE_BOOT_ROM_H_

#include <array>
#include <cstdint>
#include <string_view>

#include "oz3/asm/program_assembler.h"
#include "oz3/disk/disk_superblock.h"
#include "oz3/syntax/instruction_set_syntax.h"

namespace oz3 {

// Returns the syntax of the default instruction set, which every core of an
// Ozzy runs, made the first time it is called.
const InstructionSetSyntax& GetDefaultSyntax();

// Returns the boot ROM, and its map, assembled from its built-in source (see
// kBootRomFile) the first time it is called. The boot ROM's code is a ROM
// segment at page 0 of bank 0, which ends before the machine table, and its
// stack a RAM segment at page 1 of bank 0.
const AsmProgram& GetBootRom();

// The file the boot ROM's map names for its source, boot_rom.oza built in. No
// file on the host has this name: GetBootRomSource gives its text.
inline constexpr std::string_view kBootRomFile = "<boot_rom.oza>";

// Returns the boot ROM's source, as GetBootRom assembles it.
std::string_view GetBootRomSource();

// Where the boot ROM's stack ends, in page 1 of bank 0, which the host starts
// it with as BS.
inline constexpr uint16_t kBootRomStackEnd = 0x1200;

// Where the boot ROM reads the loader to, and starts it, in bank 0.
inline constexpr uint16_t kLoaderStart = 0x1000;

// Where a loader that fails jumps to in the boot ROM, in bank 0, with its error
// code in R0.
inline constexpr uint16_t kBootRomExit = 0x0002;

// The boot signature, "BOOT" packed, which the last two words of a disk's boot
// area must be for the boot ROM to start the loader in it.
inline constexpr std::array<uint16_t, 2> kBootSignature = {0x4F42, 0x544F};

// Returns the default loader, and its map, assembled from its built-in source
// (see kDefaultLoaderFile) the first time it is called. It is a bare program
// that fills a disk's boot area, ending with the boot signature.
const AsmProgram& GetDefaultLoader();

// The file the default loader's map names for its source, loader.oza built in.
// No file on the host has this name: GetDefaultLoaderSource gives its text.
inline constexpr std::string_view kDefaultLoaderFile = "<loader.oza>";

// Returns the default loader's source, as GetDefaultLoader assembles it.
std::string_view GetDefaultLoaderSource();

// Returns the default loader's words, as a system disk's boot area holds them,
// and the boot ROM reads them to kLoaderStart.
const DiskSuperblock::BootArea& GetDefaultLoaderBootArea();

}  // namespace oz3

#endif  // OZ3_OZZY_MACHINE_BOOT_ROM_H_
