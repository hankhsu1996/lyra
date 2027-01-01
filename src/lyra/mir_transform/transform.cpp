#include "lyra/mir_transform/transform.hpp"

#include <array>
#include <format>
#include <optional>
#include <ranges>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/code_source.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/phase.hpp"
#include "lyra/mir/verify.hpp"
#include "lyra/mir_transform/bound_frames.hpp"
#include "lyra/mir_transform/elaborate_handle_derefs.hpp"
#include "lyra/mir_transform/evaluation_temporaries.hpp"
#include "lyra/mir_transform/expand_wide_integrals.hpp"
#include "lyra/mir_transform/inst_simplify.hpp"
#include "lyra/mir_transform/loop_idiom_recognize.hpp"
#include "lyra/mir_transform/merge_processes.hpp"
#include "lyra/mir_transform/merge_writes.hpp"
#include "lyra/mir_transform/outline_writes.hpp"
#include "lyra/mir_transform/pass.hpp"
#include "lyra/mir_transform/reaction.hpp"
#include "lyra/mir_transform/state_caller_locations.hpp"
#include "lyra/profiling/time_trace.hpp"

namespace lyra::mir_transform {

namespace {

// Each operator over an integral value wider than a machine operates on at
// once made a call of its type's operation, so what follows holds and orders
// the operands of a call; then each class handle opened by the library, which
// can fail; then where each call was written, handed to every callee that
// reports there, the openings included, and bound around each store that
// reports, which can be handed nothing; then an evaluation order made
// explicit, which asks no value's size, with each access of a tagged union's
// member checking the tag once its operands have run and stating where it was
// written itself; then where each value lies, in that order, so that no frame
// follows a size a design declares.
constexpr std::array kBuiltToLegalized{
    Pass{
        .name = "ExpandWideIntegrals",
        .run_on_body = ExpandWideIntegralsOnBody},
    Pass{
        .name = "ElaborateHandleDerefs",
        .run_on_body = ElaborateHandleDerefsOnBody},
    Pass{
        .name = "StateCallerLocations",
        .run_on_body = StateCallerLocationsOnBody},
    Pass{.name = "OrderEvaluation", .run_on_body = OrderEvaluationOnBody},
    Pass{
        .name = "BoundFrames",
        .run_on_body = BoundFramesOnBody,
        .run_on_unit = BoundFramesOfDeclarations}};

// A step of the pipeline: a conversion into the next phase, or an optional
// rewrite inside the phase the unit is in, which leaves it there.
using Step = std::variant<Conversion, Pass>;

// InstSimplify runs on the unit as built: a whole it reads is then still a read
// of the value, which boxing then holds wherever a frame could not. So does
// LoopIdiomRecognize, while a loop's move of a bit is still its one write of
// what it reads, before the order an evaluation needs is made explicit, and
// MergeWrites, while a statement's write of a part is the one write it makes.
// OutlineWrites follows them, since each reads a write whole, and precedes the
// conversion, which then settles in the functions it adds what it settles in
// every other: where a failure is reported, the order of an evaluation and
// where a large value lies.
// MergeProcesses reads which processes a scope registers and as what, so it
// follows SplitReactions, which gives each the body another can call.
constexpr std::array<Step, 7> kPipeline{
    Pass{.name = "InstSimplify", .run_on_body = InstSimplifyOnBody},
    Pass{.name = "LoopIdiomRecognize", .run_on_body = LoopIdiomRecognizeOnBody},
    Pass{.name = "MergeWrites", .run_on_body = MergeWritesOnBody},
    Pass{.name = "OutlineWrites", .run_on_unit = OutlineWrites},
    Conversion{.into = mir::Phase::kLegalized, .passes = kBuiltToLegalized},
    Pass{.name = "SplitReactions", .run_on_unit = SplitReactions},
    Pass{.name = "MergeProcesses", .run_on_unit = MergeProcesses},
};

auto PhaseName(mir::Phase phase) -> std::string_view {
  switch (phase) {
    case mir::Phase::kBuilt:
      return "Built";
    case mir::Phase::kLegalized:
      return "Legalized";
  }
  throw InternalError("mir_transform: unknown phase");
}

auto Runs(const Pass& optional, const PassOptions& options) -> bool {
  for (const PassOverride& asked : options.overrides | std::views::reverse) {
    if (asked.name == optional.name) {
      return asked.runs;
    }
  }
  return true;
}

auto Timed(const Pass& pass, mir::CompilationUnit unit)
    -> mir::CompilationUnit {
  const profiling::TimeTraceScope traced(pass.name, [&] { return unit.name; });
  const auto in_pass = diag::FailureContext::InPass(pass.name);
  if (pass.run_on_unit != nullptr) {
    unit = pass.run_on_unit(std::move(unit));
  }
  if (pass.run_on_body != nullptr) {
    unit = mir::RewriteEachCode(
        std::move(unit),
        [&](const mir::CompilationUnit& rewritten, const mir::CodeSource& at,
            const mir::CallableCode& code) {
          return pass.run_on_body(
              PassContext{.unit = &rewritten, .at = &at}, code);
        });
  }
  return unit;
}

// Which checks each verification makes: every check where the unit is checked
// after each step, which is a run asking to find a defect, and otherwise what
// every build checks.
auto ChecksOf(VerifierKind verifier) -> mir::Checks {
  switch (verifier) {
    case VerifierKind::kEachStep:
      return mir::Checks::kAll;
    case VerifierKind::kOutput:
    case VerifierKind::kNone:
      return mir::Checks::kEveryBuild;
  }
  throw InternalError("mir_transform: unknown verifier kind");
}

// Whether the unit is checked once, as it leaves the last rewrite.
auto VerifiesOutput(VerifierKind verifier) -> bool {
  switch (verifier) {
    case VerifierKind::kOutput:
      return true;
    case VerifierKind::kEachStep:
    case VerifierKind::kNone:
      return false;
  }
  throw InternalError("mir_transform: unknown verifier kind");
}

// Takes what `run` rewrites through the pipeline. `run` answers whether a pass
// did anything to it, `reached` is told each phase it enters, and `check` when
// the verification `options` asks is due, with the phase it is in.
template <typename Run, typename Reached, typename Check>
void WalkPipeline(
    const PassOptions& options, const Run& run, const Reached& reached,
    const Check& check) {
  mir::Phase phase = mir::Phase::kBuilt;
  const auto step_checked = [&](std::string_view when) {
    if (VerifiesEachStep(options.verifier)) {
      check(phase, when);
    }
  };
  step_checked("as lowered");
  for (const Step& step : kPipeline) {
    std::visit(
        Overloaded{
            [&](const Conversion& conversion) {
              for (const Pass& pass : conversion.passes) {
                run(pass);
              }
              phase = conversion.into;
              reached(phase);
              step_checked(
                  std::format("on reaching {}", PhaseName(conversion.into)));
            },
            [&](const Pass& optional) {
              if (Runs(optional, options) && run(optional)) {
                step_checked(std::format("after {}", optional.name));
              }
            }},
        step);
  }
  if (VerifiesOutput(options.verifier)) {
    check(phase, "as it leaves its rewrites");
  }
}

}  // namespace

auto VerifiesEachStep(VerifierKind verifier) -> bool {
  switch (verifier) {
    case VerifierKind::kEachStep:
      return true;
    case VerifierKind::kOutput:
    case VerifierKind::kNone:
      return false;
  }
  throw InternalError("mir_transform: unknown verifier kind");
}

auto TransformBody(
    const mir::CompilationUnit& unit, const mir::CodeSource& at,
    mir::CallableCode code, const PassOptions& options) -> mir::CallableCode {
  const PassContext context{.unit = &unit, .at = &at};
  const diag::FailureContext declared_at(code.span);
  WalkPipeline(
      options,
      [&](const Pass& pass) {
        if (pass.run_on_body == nullptr) {
          return false;
        }
        const auto in_pass = diag::FailureContext::InPass(pass.name);
        if (std::optional<mir::CallableCode> answer =
                pass.run_on_body(context, code)) {
          code = *std::move(answer);
        }
        return true;
      },
      [](mir::Phase) {},
      [&](mir::Phase phase, std::string_view when) {
        mir::VerifyBody(
            unit, phase, at, code, when, ChecksOf(options.verifier));
      });
  return code;
}

auto OptionalPasses() -> std::vector<std::string> {
  std::vector<std::string> names;
  for (const Step& step : kPipeline) {
    if (const auto* optional = std::get_if<Pass>(&step)) {
      names.emplace_back(optional->name);
    }
  }
  return names;
}

auto Transform(mir::CompilationUnit unit, const PassOptions& options)
    -> mir::CompilationUnit {
  const profiling::TimeTraceScope traced(
      "transform MIR", [&] { return unit.name; });
  WalkPipeline(
      options,
      [&](const Pass& pass) {
        unit = Timed(pass, std::move(unit));
        return true;
      },
      [&](mir::Phase phase) { unit.phase = phase; },
      [&](mir::Phase, std::string_view when) {
        mir::Verify(unit, when, ChecksOf(options.verifier));
      });
  return unit;
}

}  // namespace lyra::mir_transform
