#pragma once

#include <memory>
#include <optional>
#include <span>
#include <type_traits>

#include "lyra/diag/failure_context.hpp"
#include "lyra/diag/sink.hpp"
#include "lyra/hir/unit_signatures.hpp"
#include "lyra/lowering/ast_to_hir/declared_design.hpp"
#include "lyra/lowering/hir_to_mir/design_instantiations.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir_transform/pass.hpp"
#include "lyra/source/source_manager.hpp"
#include "lyra/source/span_table.hpp"
#include "lyra/support/combinational_updates.hpp"
#include "lyra/support/process_hints.hpp"
#include "lyra/support/scope_kind.hpp"

namespace lyra::compiler {

// What is left of a design once every unit has been modelled and handed on: the
// synthesized design root, which is the one artifact no unit produced, and
// where each piece of source it names lies. Nothing of the units survives here
// -- whatever a consumer wanted of one it took while the unit was in its hands.
struct SemanticDesign {
  mir::CompilationUnit root;
  std::shared_ptr<const source::SpanTable> root_spans;
};

// Works on the design root as a unit is worked on: with where its pieces of
// source are, and with its failure its own, read through the root's spans.
template <typename Work>
auto WorkOnDesignRoot(
    const std::shared_ptr<const source::SpanTable>& root_spans,
    const source::SourceManager& sources, diag::DiagnosticSink& sink, Work work)
    -> std::invoke_result_t<
        Work, const source::PresumedLocs&, diag::DiagnosticSink&> {
  return diag::ContainFailure(
      root_spans, sink, [&](diag::DiagnosticSink& lowering_sink) {
        const auto in_unit =
            diag::FailureContext::InUnit(support::kDesignRootName);
        return work(source::PresumedLocs(*root_spans, sources), lowering_sink);
      });
}

// Writes the design-root unit: a compilation unit the compiler synthesizes
// rather than finds in the source, whose constructor elaborates the design (it
// builds the top-level units as its owned children) and installs the
// packages' storage, and which runs their initializers in its Initialize phase
// (LRM 26.2, 10.5). Being a unit, it goes on down the same vertical as the
// rest, so what it answers with is its semantic model and a caller that wants
// it executable takes it the rest of the way.
//
// It is a referrer like any other, and what the units published is the whole
// of what it reads of another unit's declarations: each top states the class
// its instances are, which types the root's handle to one, and a unit that
// roots no object is a namespace to bring up. No unit's lowered form is among
// its inputs, so a unit is finished with as soon as a backend has written it,
// and symbol resolution proper happens where it does for any program -- at link
// time.
//
// Being the unit the whole design links through, it also states every unit's
// construction table, from what `instantiations` says each unit elaborated at
// its instantiations, as a link states where each symbol resolves. Its pieces
// of source are where the tops are declared, which it numbers itself, being
// lowered from no text. What it cannot lower is reported into `sink`, and
// nothing comes back.
auto SynthesizeDesignRoot(
    std::span<const lowering::ast_to_hir::TopLevelUnit> tops,
    const hir::UnitSignatures& published,
    lowering::hir_to_mir::DesignInstantiations instantiations,
    const support::CombinationalUpdatesByLibrary& combinational_updates,
    support::ProcessHints process_hints,
    const mir_transform::PassOptions& passes,
    const source::SourceManager& sources, diag::DiagnosticSink& sink)
    -> std::optional<SemanticDesign>;

}  // namespace lyra::compiler
