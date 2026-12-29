#pragma once

#include <functional>
#include <optional>

#include "lyra/diag/sink.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/lowering.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/code_source.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir_transform/pass.hpp"
#include "lyra/stable_hash/fingerprint.hpp"
#include "lyra/support/combinational_updates.hpp"
#include "lyra/support/process_hints.hpp"

namespace lyra::compiler {

// One body still to be modelled semantically, with everything that work reads:
// the body's HIR, which holds every declaration of another unit the body
// depends on as its unit read it; what triggers a combinational procedure of
// its library; which hints a process states; and which rewrites run, and how
// often the result is checked. It reads no other unit's lowered artifacts, so
// bodies may be lowered in any order and in parallel, and nothing of where the
// text lies, so it reads no position of the source. A consumer that keeps what
// it makes of a body may therefore take what an earlier build kept under the
// same inputs instead of lowering it, as rustc takes a codegen unit's object
// where nothing it was built from changed.
class BodyToLower {
 public:
  BodyToLower(
      const hir::Lowering& lowered,
      support::CombinationalUpdates combinational_updates,
      support::ProcessHints process_hints,
      const mir_transform::PassOptions& passes)
      : lowered_(&lowered),
        combinational_updates_(combinational_updates),
        process_hints_(process_hints),
        passes_(&passes) {
  }

  [[nodiscard]] auto Hir() const -> const hir::CompilationUnit& {
    return lowered_->body;
  }

  // The fingerprint of every input above, so two bodies fingerprinted alike
  // are lowered alike.
  [[nodiscard]] auto InputsFingerprint() const -> stable_hash::Fingerprint;

  // The body as a semantic model. Whether the unit's instances exist as
  // objects selects the lowering: a unit that roots one composes a top class,
  // one that names only declarations composes a namespace of callables. The
  // model is rewritten as the passes ask before anything reads it. Nothing
  // comes back where the body holds what is not yet supported, and every such
  // construct the lowering reached is reported into `sink`, at the unit's own
  // pieces of source.
  [[nodiscard]] auto Lower(diag::DiagnosticSink& sink) const
      -> std::optional<mir::CompilationUnit>;

 private:
  const hir::Lowering* lowered_;
  support::CombinationalUpdates combinational_updates_;
  support::ProcessHints process_hints_;
  const mir_transform::PassOptions* passes_;
};

// Tells a run that records itself what `unit` holds as a semantic model. A
// unit modelled from its HIR is told of where it is modelled; the one composed
// for the whole design is modelled from no unit of the design, so whoever
// composes it tells of it.
void RecordSemanticForm(const mir::CompilationUnit& unit);

// The body answering `source` for `unit`, rewritten as `passes` asks, where
// the type has one.
auto BuiltTypeOperationBody(
    const mir::CompilationUnit& unit, const mir::TypeOperationTarget& source,
    const mir_transform::PassOptions& passes)
    -> std::optional<mir::CallableCode>;

// What a target finds a unit uses of the operations of types no declaration
// states them for, read off LIR as the unit grows: each call answers what the
// unit gained since the last. Which of them a realization needs is the target's
// to say, so the pipeline is handed this, as rustc's driver is handed its
// `CodegenBackend`, and names no target.
using TypeOperationCollection =
    std::function<lir::UsedTypeOperations(const lir::CompilationUnit&)>;

// Takes one unit from its semantic model into the form a session loads or a
// target compiles. Every unit has one, a namespace included: a package's
// variable initializers and its subroutines are code like any other. What the
// unit's bodies come to need of types no declaration states operations for is
// built here, rewritten as `passes` asks of a body and lowered with them, so
// the form that leaves is complete. It joins the lowering above to what
// `collection` finds, which is why it stands above the lowerings. Nothing
// comes back where the lowering reported into `sink`.
auto LowerUnitToExecutable(
    const mir::CompilationUnit& unit, const mir_transform::PassOptions& passes,
    const TypeOperationCollection& collection, diag::DiagnosticSink& sink)
    -> std::optional<lir::CompilationUnit>;

// The form defining each static datum `data` defines, which a target compiles
// beside the code naming them. The code only declares each datum, so the
// code's form reads no position, and text that only moves changes this form
// alone.
auto LowerStaticData(const mir::CompilationUnit& data) -> lir::CompilationUnit;

}  // namespace lyra::compiler
