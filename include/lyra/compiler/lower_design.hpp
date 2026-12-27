#pragma once

#include <cstddef>
#include <memory>
#include <optional>
#include <stop_token>
#include <string>
#include <type_traits>
#include <utility>

#include "lyra/base/parallel.hpp"
#include "lyra/base/work_counter.hpp"
#include "lyra/compiler/compile.hpp"
#include "lyra/compiler/design_root.hpp"
#include "lyra/compiler/unit_pipeline.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/hir/lowering.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lowering/hir_to_mir/design_instantiations.hpp"
#include "lyra/mir_transform/pass.hpp"
#include "lyra/profiling/time_trace.hpp"
#include "lyra/source/source_manager.hpp"
#include "lyra/source/span_table.hpp"
#include "lyra/statistics/statistics.hpp"
#include "lyra/status/status.hpp"
#include "lyra/support/scope_kind.hpp"

namespace lyra::compiler {

// What is left of a design taken all the way to the form something runs: the
// design root in that form, and where each piece of source it names lies.
struct ExecutableDesign {
  lir::CompilationUnit root;
  std::shared_ptr<const source::SpanTable> root_spans;
};

// Lowers every declared unit's lowerings to HIR and hands each on. A
// unit's lowering reads no other unit's, so as many are in flight at once as
// `width` allows; reaching one's HIR reads the front end, which they take in
// the design's order, and everything after it runs beside the others.
//
// Lowerings whose code comes out alike share one body, which is all the work
// after HIR has to run on. The body is called by the code it states and the
// first of them in the design's order compiles it, so neither depends on which
// lowering finished first, and its name on no other body of the unit.
//
// What a consumer does with a lowering is split along the same line.
// `produce` takes one to whatever the consumer wants of it, with where its
// pieces of source are, and runs beside the other units' lowering, so it reads
// nothing another one's `produce` writes.
// `consume` receives what `produce` returned one at a time, in the order the
// design lists them, so what a consumer assembles is the same whichever
// happened to finish first. What is resident is what is in flight and one copy
// of each body of the unit being lowered, so the design's size reaches the
// peak only through what a consumer chooses to hold.
//
// Every unit is lowered whatever the others reported, so one run accounts for
// the whole design. A unit's diagnostics, every gap its stages reach and not
// only the first, are kept apart from the others' while it is worked on and
// join `sink` in the order the units are listed, so what a run says is the
// same whichever unit finished first. What the work past HIR reports stands at
// pieces of the unit's own lowering, so it goes into a sink that keeps the
// lowering's spans beside it until it is shown. Whether any unit failed is
// the sink's answer. `produce` reports there too, for a consumer that finds
// what it has no form for, and answers nothing where it reported why, and then
// nothing is consumed of that unit.
//
// The compiler's own failure while it works on a unit is that unit's failure
// too. A unit reads nothing another unit writes, so one of them breaking an
// invariant says nothing about the rest: it is reported with what was being
// worked on when it broke, and the other units go on.
//
// Once an error has come to `sink` past as many as its reader asked to see, a
// unit not yet started is not lowered and none is consumed, since nothing
// either could report would be shown.
template <typename Produce, typename Consume>
void LowerToHir(
    ElaboratedDesign& design, diag::DiagnosticSink& sink, std::size_t width,
    Produce produce, Consume consume) {
  using Produced = std::invoke_result_t<
      Produce, const hir::Lowering&, const source::PresumedLocs&,
      diag::DiagnosticSink&>;
  // What one unit's work hands on: what it produced, and the diagnostics it
  // reported while producing it, which reach `sink` in the design's order.
  struct UnitResult {
    diag::DiagnosticSink diagnostics;
    Produced produced;
  };
  const profiling::StageScope stage("lower units");
  status::Pieces(design.units.LoweringCount());
  std::stop_source stop;
  base::ProduceInOrder(
      design.units.LoweringCount(), width,
      [&](std::size_t i) -> UnitResult {
        UnitResult result{.diagnostics = {}, .produced = std::nullopt};
        if (stop.stop_requested()) {
          design.units.PassOver(i);
          return result;
        }
        const std::optional<hir::Lowering> lowered = diag::ContainFailure(
            result.diagnostics,
            [&] { return design.units.LowerAt(i, result.diagnostics); });
        if (!lowered) {
          return result;
        }
        result.produced = diag::ContainFailure(
            lowered->spans, result.diagnostics,
            [&](diag::DiagnosticSink& lowering_sink) -> Produced {
              const auto in_unit =
                  diag::FailureContext::InUnit(lowered->body.source_name);
              const status::Piece piece(lowered->body.source_name);
              return produce(
                  *lowered,
                  source::PresumedLocs(*lowered->spans, *design.sources),
                  lowering_sink);
            });
        return result;
      },
      [&](UnitResult result) {
        sink.Merge(std::move(result.diagnostics));
        if (sink.TooManyErrors()) {
          stop.request_stop();
          return;
        }
        if (result.produced.has_value()) {
          consume(*std::move(result.produced));
        }
      });
}

// Models the whole design semantically, each unit rewritten as `passes` asks,
// then composes the one step no unit produces. Each body reaches `produce`
// still to be lowered, holding everything that lowering reads, so a consumer
// that keeps what it makes may take an earlier build's instead; the root is
// composed in every build. Nothing comes back when any unit failed: what is
// short of the design is not the design, and holding it to the checks a
// complete one answers would report a stated gap as a bug.
template <typename Produce, typename Consume>
auto LowerToSemantic(
    ElaboratedDesign& design, const mir_transform::PassOptions& passes,
    diag::DiagnosticSink& sink, std::size_t width, Produce produce,
    Consume consume) -> std::optional<SemanticDesign> {
  using Produced = std::invoke_result_t<
      Produce, const BodyToLower&, const source::PresumedLocs&,
      diag::DiagnosticSink&>;
  // What a lowering builds is the one fact of it the design root reads,
  // so it travels with what the consumer made of its body, where it
  // is the first of one, and the two arrive together and in the design's
  // order.
  struct Lowered {
    std::string lowering;
    lowering::hir_to_mir::LoweringMade made;
    Produced produced;
  };
  lowering::hir_to_mir::DesignInstantiations instantiations;
  LowerToHir(
      design, sink, width,
      [&](const hir::Lowering& lowered, const source::PresumedLocs& positions,
          diag::DiagnosticSink& diagnostics) -> std::optional<Lowered> {
        // Reading what a lowering makes walks its HIR, so the walk is counted
        // with the work making HIR.
        Lowered out{
            .lowering = lowered.name,
            .made =
                [&] {
                  const base::WorkStage reading_hir("hir");
                  return lowering::hir_to_mir::LoweringMade::Of(
                      lowered.body, lowered.construction, *lowered.spans);
                }(),
            .produced = std::nullopt};
        if (!lowered.compiles_its_body) return out;
        const BodyToLower body(
            lowered,
            design.combinational_updates.Of(lowered.body.definition.library),
            design.process_hints, passes);
        out.produced = produce(body, positions, diagnostics);
        if (!out.produced) {
          return std::nullopt;
        }
        return out;
      },
      [&](Lowered lowered) {
        instantiations.by_lowering.emplace(
            std::move(lowered.lowering), std::move(lowered.made));
        if (lowered.produced.has_value()) {
          consume(*std::move(lowered.produced));
        }
      });
  if (sink.HasErrors()) {
    return std::nullopt;
  }
  statistics::RecordDesignRootStart(
      {{.kind = "unit signatures",
        .held = design.units.Signatures().SignatureCount()},
       {.kind = "namespace values",
        .held = design.units.Signatures().ValuesCount()},
       {.kind = "construction records",
        .held = instantiations.by_lowering.size()},
       {.kind = "pending lowerings",
        .held = design.units.PendingLoweringCount()}});

  const auto in_unit = diag::FailureContext::InUnit(support::kDesignRootName);
  const profiling::StageScope stage("design root");
  return SynthesizeDesignRoot(
      design.units.Tops(), design.units.Signatures(), std::move(instantiations),
      design.combinational_updates, design.process_hints, passes,
      *design.sources, sink);
}

// The same design, taken one layer further: every unit reaches `produce` as
// the form something runs, and the semantic model it came from is released on
// the way.
template <typename Produce, typename Consume>
auto LowerToExecutable(
    ElaboratedDesign& design, const mir_transform::PassOptions& passes,
    const TypeOperationCollection& collection, diag::DiagnosticSink& sink,
    std::size_t width, Produce produce, Consume consume)
    -> std::optional<ExecutableDesign> {
  using Produced = std::invoke_result_t<
      Produce, lir::CompilationUnit, const source::PresumedLocs&,
      diag::DiagnosticSink&>;
  auto semantic = LowerToSemantic(
      design, passes, sink, width,
      [&](const BodyToLower& body, const source::PresumedLocs& positions,
          diag::DiagnosticSink& diagnostics) -> Produced {
        auto unit = body.Lower(diagnostics);
        if (!unit) {
          return std::nullopt;
        }
        auto executable =
            LowerUnitToExecutable(*unit, passes, collection, diagnostics);
        if (!executable) {
          return std::nullopt;
        }
        return produce(*std::move(executable), positions, diagnostics);
      },
      consume);
  if (!semantic) {
    return std::nullopt;
  }

  auto root = [&] {
    const profiling::StageScope stage("lower root to LIR");
    return WorkOnDesignRoot(
        semantic->root_spans, *design.sources, sink,
        [&](const source::PresumedLocs&, diag::DiagnosticSink& refusals) {
          return LowerUnitToExecutable(
              semantic->root, passes, collection, refusals);
        });
  }();
  if (!root) {
    return std::nullopt;
  }
  return ExecutableDesign{
      .root = *std::move(root), .root_spans = std::move(semantic->root_spans)};
}

}  // namespace lyra::compiler
