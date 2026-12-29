#include "lyra/compiler/unit_pipeline.hpp"

#include <cstddef>
#include <format>
#include <optional>
#include <utility>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/structural_walk.hpp"
#include "lyra/base/work_counter.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/unit_definition.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/counts.hpp"
#include "lyra/lir/verify.hpp"
#include "lyra/lowering/hir_to_mir/type_operation_body.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/mir_to_lir/unit_lowerer.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/code_source.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/counts.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir_transform/pass.hpp"
#include "lyra/mir_transform/transform.hpp"
#include "lyra/profiling/time_trace.hpp"
#include "lyra/stable_hash/fingerprint.hpp"
#include "lyra/stable_hash/stable_hasher.hpp"
#include "lyra/statistics/statistics.hpp"
#include "lyra/support/process_hints.hpp"

namespace lyra::compiler {

namespace {

// How many rounds of building bodies a unit may take. Each round holds what the
// round before it used, and a body uses operations of what its type is made of,
// so the rounds a unit takes follow how deeply its types nest. A generated body
// using a type larger than its own would never end, so that stops the compile
// here, as rustc's collector stops at its recursion limit.
constexpr std::size_t kRecursionLimit = 4096;

}  // namespace

void RecordSemanticForm(const mir::CompilationUnit& unit) {
  if (statistics::Enabled()) {
    statistics::RecordCounts(unit.body_name, "mir", mir::CountsOf(unit));
    statistics::RecordNestingDepth(
        unit.body_name, "mir", mir::NestingDepthOf(unit));
  }
}

auto BodyToLower::InputsFingerprint() const -> stable_hash::Fingerprint {
  stable_hash::StableHasher hasher;
  hasher.AddFingerprint(lowered_->fingerprint);
  hasher.AddNumber(std::to_underlying(combinational_updates_));
  for (const support::ProcessHint hint : support::kEveryProcessHint) {
    hasher.AddNumber(process_hints_.States(hint) ? 1 : 0);
  }
  base::WalkStructure(hasher, *passes_);
  return hasher.Finish();
}

auto BodyToLower::Lower(diag::DiagnosticSink& sink) const
    -> std::optional<mir::CompilationUnit> {
  const hir::CompilationUnit& unit = lowered_->body;
  const profiling::TimeTraceScope traced(
      "lower to MIR", [&] { return unit.body_name; });
  const base::WorkStage stage("mir");
  statistics::RecordLowered(unit.body_name);
  lowering::hir_to_mir::UnitLowerer lowerer(
      unit, combinational_updates_, process_hints_, sink);
  auto semantic = [&] {
    if (!hir::RootsAnObject(unit.definition)) return lowerer.RunNamespace();
    if (!unit.builds_objects) return lowerer.RunUninstantiated();
    return lowerer.RunObjectRoot();
  }();
  if (!semantic) {
    return std::nullopt;
  }
  mir::CompilationUnit transformed =
      mir_transform::Transform(*std::move(semantic), *passes_);
  RecordSemanticForm(transformed);
  return transformed;
}

auto BuiltTypeOperationBody(
    const mir::CompilationUnit& unit, const mir::TypeOperationTarget& source,
    const mir_transform::PassOptions& passes)
    -> std::optional<mir::CallableCode> {
  const base::WorkStage stage("mir");
  std::optional<mir::CallableCode> built =
      lowering::hir_to_mir::MakeTypeOperationBody(unit, source);
  if (!built.has_value()) {
    return std::nullopt;
  }
  return mir_transform::TransformBody(unit, source, *std::move(built), passes);
}

auto LowerUnitToExecutable(
    const mir::CompilationUnit& unit, const mir_transform::PassOptions& passes,
    const TypeOperationCollection& collection, diag::DiagnosticSink& sink)
    -> std::optional<lir::CompilationUnit> {
  const profiling::TimeTraceScope traced(
      "lower to LIR", [&] { return unit.body_name; });
  const base::WorkStage stage("lir");
  auto lowered = lowering::mir_to_lir::UnitLowerer::LowerUnit(unit, sink);
  if (!lowered) {
    return std::nullopt;
  }
  lowering::mir_to_lir::UnitLowerer& lowerer = *lowered;
  const auto transformed_body = [&](const mir::TypeOperationTarget& source)
      -> std::optional<mir::CallableCode> {
    return BuiltTypeOperationBody(unit, source, passes);
  };
  // What a body uses comes to light once it is LIR, and a body uses others in
  // turn, so the two alternate until a round finds nothing new.
  const lir::UsedTypeOperations used_since_last = collection(lowerer.Lir());
  for (std::size_t round = 0;; ++round) {
    if (round == kRecursionLimit) {
      throw InternalError(
          std::format(
              "compiler: the bodies built for unit '{}' keep using new ones -- "
              "please report this as a bug",
              unit.body_name));
    }
    lowerer.StateTypeSteps();
    {
      const profiling::TimeTraceScope collecting(
          "collect type operations", [&] { return unit.body_name; });
      for (const lir::TypeOperation& used : used_since_last()) {
        lowerer.MarkOperationUsed(used);
      }
    }
    const bool stated = [&] {
      const profiling::TimeTraceScope building(
          "lower pending operations", [&] { return unit.body_name; });
      return lowerer.LowerPendingOperations(transformed_body);
    }();
    // What follows -- another round, or the unit handed over and checked --
    // reads every body lowered so far, which one refused leaves undefined.
    if (sink.HasErrors()) {
      return std::nullopt;
    }
    if (!stated) {
      break;
    }
  }
  lir::CompilationUnit executable = std::move(lowerer).Finish();
  lir::Verify(executable);
  if (mir_transform::VerifiesEachStep(passes.verifier)) {
    lir::VerifyStorage(executable);
  }
  if (statistics::Enabled()) {
    statistics::RecordCounts(
        executable.body_name, "lir", lir::CountsOf(executable));
  }
  return executable;
}

auto LowerStaticData(const mir::CompilationUnit& data) -> lir::CompilationUnit {
  lir::CompilationUnit defined =
      lowering::mir_to_lir::UnitLowerer::LowerStaticDataDefinitions(data);
  lir::Verify(defined);
  return defined;
}

}  // namespace lyra::compiler
