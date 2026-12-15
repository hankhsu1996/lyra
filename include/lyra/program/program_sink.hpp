#pragma once

#include <filesystem>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

#include <llvm/Passes/OptimizationLevel.h>

#include "lyra/diag/sink.hpp"
#include "lyra/dpi/abi_header.hpp"
#include "lyra/driver/action_cache.hpp"
#include "lyra/driver/project_layout.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir_transform/pass.hpp"
#include "lyra/source/source_manager.hpp"
#include "lyra/support/sanitizer.hpp"

namespace lyra::program {

// How this build turns a unit into an object: how hard to compile it, whether
// for a link that optimizes it with the runtime, what the program checks of
// itself while it runs, which build of the code generator does, and what is
// asked of the rewrites of a body built for the module.
struct ObjectBuild {
  driver::OptimizationLevel optimization;
  driver::LinkTimeOptimization link_time;
  support::Sanitizer sanitizer;
  std::filesystem::path code_generator;
  mir_transform::PassOptions passes;
};

// The pipeline level LLVM runs for `optimization`, which is the one clang runs
// for the same `-O`.
auto LlvmLevelOf(driver::OptimizationLevel optimization)
    -> llvm::OptimizationLevel;

// One unit's part of the program: its object file, and the text of what the
// unit states of the foreign name space where it states anything.
struct BuiltUnit {
  driver::ActionResult object;
  std::optional<std::string> dpi_fragment;
};

// Takes one unit to its object, while the unit and every form it passed
// through are released. It reads the unit, which does not change, so several
// units may be built at once.
//
// Compiling is an action of `actions` whose inputs are the module, the code
// generator and what the module is compiled to, and a kept result of that
// action is taken instead of compiling.
// Before either, the module is checked against the runtime library this
// compiler ships, which is the library the program links: a module naming an
// entry that library does not publish is refused by name, so the absence is
// reported as an operation nobody wrote rather than as a link that cannot
// resolve a symbol. `positions` says where the unit's pieces of source are,
// which the rewrites of its bodies read where its calls were written. Whatever
// stops it is reported into `sink`, and nothing comes back.
auto BuildUnit(
    const mir::CompilationUnit& unit, const source::PresumedLocs& positions,
    const ObjectBuild& build, driver::ActionCache& actions,
    diag::DiagnosticSink& sink) -> std::optional<BuiltUnit>;

// What the program is linked from: one compiled module per unit -- an object,
// or under --lto the bitcode its link optimizes -- plus the design root's and
// the entry the program starts at, and what the units stated of the
// program's foreign name space (LRM 35), which the foreign sources are compiled
// against.
struct ProgramObjects {
  std::vector<driver::ActionResult> objects;
  std::vector<dpi::AbiFragment> dpi_fragments;
};

// Collects a design's program from its units in the order they are collected,
// which is the order the objects are linked in and named by. Finishing adds
// the design root's object, its pieces of source lying where `positions`
// says, and the entry's, which hands the runtime the program's `notices`; what
// stops that is reported into `sink`.
class ProgramSink {
 public:
  void Collect(BuiltUnit unit);

  auto Finish(
      const mir::CompilationUnit& root, const source::PresumedLocs& positions,
      std::string_view notices, const ObjectBuild& build,
      driver::ActionCache& actions,
      diag::DiagnosticSink& sink) && -> std::optional<ProgramObjects>;

 private:
  ProgramObjects program_;
};

}  // namespace lyra::program
