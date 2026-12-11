// Copyright (c) 2026 John Pursey
//
// Use of this source code is governed by an MIT-style License that can be found
// in the LICENSE file or at https://opensource.org/licenses/MIT.

#ifndef OZ3_OZZY_APP_DEBUG_VIEW_TESTING_H_
#define OZ3_OZZY_APP_DEBUG_VIEW_TESTING_H_

#include <cstdint>
#include <memory>
#include <string_view>
#include <utility>

#include "gtest/gtest.h"
#include "oz3/asm/program_assembler.h"
#include "oz3/core/core_types.h"
#include "oz3/core/cpu_core.h"
#include "oz3/core/processor.h"
#include "oz3/debugger/debugger.h"
#include "oz3/ozzy/app/debug_target.h"
#include "oz3/ozzy/machine/boot_rom.h"
#include "oz3/ozzy/machine/ozzy.h"
#include "oz3/ozzy/machine/ozzy_settings.h"
#include "oz3/ozzy/machine/ozzy_testing.h"
#include "oz3/ozzy/ui/view.h"
#include "oz3/program/program_loader.h"
#include "oz3/program/program_map.h"

namespace oz3 {

// What the code and memory views say while the Ozzy isn't stopped.
inline constexpr std::string_view kNotStoppedText = "The Ozzy isn't stopped.";

// Tests of the debugger's views of a DebugTarget, for an Ozzy whose debugger
// has the modules the test adds.
class DebugViewTest : public ::testing::Test {
 protected:
  // Creates the Ozzy, of `settings`, with the debugger attached, every core
  // with the default syntax, and a loader of its programs.
  void CreateOzzy(const OzzySettings& settings = {}) {
    ozzy_ = CreateTestOzzy(settings);
    ASSERT_NE(ozzy_, nullptr);
    processor_ = ozzy_->GetProcessor();
    debugger_.Attach(processor_,
                     {{.cores = kAllCores, .syntax = &GetDefaultSyntax()}});
    loader_ = std::make_unique<ProgramLoader>(processor_);
  }

  // Loads `program`, and adds it to the debugger as module `id`, named `name`,
  // on `cores`, with its map if `with_map`. Returns its handle, or
  // kInvalidHandle after a test failure.
  ProgramLoader::Handle AddModule(int id, std::string_view name,
                                  const AsmProgram& program,
                                  bool with_map = true,
                                  uint8_t cores = kAllCores) {
    const ProgramLoader::Handle handle = loader_->Load(program.GetProgram());
    if (handle == ProgramLoader::kInvalidHandle) {
      ADD_FAILURE() << "The program didn't load";
      return handle;
    }
    std::shared_ptr<const ProgramMap> map;
    if (with_map) {
      map = std::make_shared<ProgramMap>(program.GetMap());
    }
    if (!debugger_
             .AddModule(id, MakeDebugModule(name, program.GetProgram(),
                                            *loader_->GetProgram(handle),
                                            std::move(map), cores))
             .ok()) {
      ADD_FAILURE() << "The module wasn't added";
      return ProgramLoader::kInvalidHandle;
    }
    return handle;
  }

  // Starts `core` running the program loaded as `handle`.
  void StartCore(int core, ProgramLoader::Handle handle) {
    CpuCore* const cpu_core = processor_->GetCore(core);
    std::unique_ptr<Lock> lock = cpu_core->RequestLock();
    ASSERT_TRUE(lock->IsLocked());
    cpu_core->Reset(*lock, loader_->GetResetParams(handle));
  }

  // Sets the target stopped, as the processor is, with `core` the current
  // core, and updates `view`.
  void ShowStopped(View& view, int core = 0) {
    target_.SetStopped(&debugger_, processor_, core);
    view.Update();
  }

  // Sets the target running, as it powers on, and updates `view`.
  void ShowRunning(View& view) {
    target_.SetRunning();
    view.Update();
  }

  // Ends the target's stop, as the processor runs on, and updates `view`.
  void ShowEndStop(View& view) {
    target_.EndStop();
    view.Update();
  }

  // Sets the target off, and updates `view`.
  void ShowOff(View& view) {
    target_.SetOff();
    view.Update();
  }

  Debugger debugger_;
  std::unique_ptr<Ozzy> ozzy_;
  Processor* processor_ = nullptr;
  std::unique_ptr<ProgramLoader> loader_;
  DebugTarget target_;
};

}  // namespace oz3

#endif  // OZ3_OZZY_APP_DEBUG_VIEW_TESTING_H_
