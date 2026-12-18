#pragma once

#include <filesystem>
#include <optional>
#include <string>
#include <string_view>
#include <vector>

#include <llvm/Passes/OptimizationLevel.h>

#include "lyra/compiler/unit_pipeline.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/dpi/abi_header.hpp"
#include "lyra/driver/action_cache.hpp"
#include "lyra/driver/project_layout.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir_transform/pass.hpp"
#include "lyra/source/source_manager.hpp"

namespace lyra::program {

// How this build turns a unit into an object: how hard to compile it, what it
// states for a debugger and what the program checks of itself while it runs,
// whether for a link that optimizes it with the runtime, which build of the
// code generator does, and what is asked of the rewrites of a body built for
// the module. The design's sources are named from `compilation_directory`,
// which is where a debugger reads one the objects name.
struct ObjectBuild {
  driver::CodeGenOptions code_gen;
  driver::LinkTimeOptimization link_time;
  std::filesystem::path code_generator;
  mir_transform::PassOptions passes;
  std::filesystem::path compilation_directory;
};

// The pipeline level LLVM runs for `optimization`, which is the one clang runs
// for the same `-O`.
auto LlvmLevelOf(driver::OptimizationLevel optimization)
    -> llvm::OptimizationLevel;

// A body's code compiled, and beside it the object defining the static data
// recording the places that code names, which the code only declares and which
// code naming none does without, as an object whose code has no line has no
// line table.
struct CompiledBody {
  driver::ActionResult code;
  std::optional<driver::ActionResult> data;
};

// One unit's part of the program: its body compiled, and the text of what the
// unit states of the foreign name space where it states anything.
struct BuiltUnit {
  CompiledBody compiled;
  std::optional<std::string> dpi_fragment;
};

// Takes one body from HIR to the object of its code and that of its static
// data, while every form it passed through is released. It reads the body,
// which does not change, so several bodies may be built at once.
//
// Taking the body to its code's object is one action of `actions`, whose
// inputs are what the lowering reads and what the code generator is asked for,
// and a kept result of it is taken instead of lowering the body at all. Within
// it, compiling the module is an action of its own, whose inputs are the
// module's text, so a body lowered again to the same module is not compiled
// again. Before either is kept, the module is checked against the runtime
// library this compiler ships, which is the library the program links: a
// module naming an entry that library does not publish is refused by name, so
// the absence is reported as an operation nobody wrote rather than as a link
// that cannot resolve a symbol. `positions` says where the body's pieces of
// source are, which only the module of its static data reads, so the code's
// object follows what the text means and not where it lies -- except in a
// build stating lines for a debugger, whose code says the line of each of its
// instructions. Whatever stops it is reported into `sink`, and nothing comes
// back.
auto BuildUnit(
    const compiler::BodyToLower& body, const source::PresumedLocs& positions,
    const ObjectBuild& build, driver::ActionCache& actions,
    diag::DiagnosticSink& sink) -> std::optional<BuiltUnit>;

// What the program is linked from: each unit's compiled code and the static
// data that code names -- each an object, or under --lto the bitcode its link
// optimizes -- plus the design root's and the entry the program starts at, and
// what the units stated of the program's foreign name space (LRM 35), which
// the foreign sources are compiled against.
struct ProgramObjects {
  std::vector<driver::ActionResult> objects;
  std::vector<dpi::AbiFragment> dpi_fragments;
};

// Collects a design's program from its units in the order they are collected,
// which is the order the objects are linked in and named by. Finishing adds
// the design root's objects, built as a unit's are, its pieces of source lying
// where `positions` says, and the entry's, which hands the runtime the
// program's `notices`; what stops that is reported into `sink`.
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
