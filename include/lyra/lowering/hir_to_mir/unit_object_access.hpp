#pragma once

#include <concepts>
#include <cstdint>
#include <expected>
#include <functional>
#include <span>
#include <utility>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/interface_member_access.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/published_scope_ref.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/path_select.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

class ProcessLowerer;

// The storage behind a member another unit published, reached on the object
// `object` points at, of the scope class `scope_class` records: the field this
// unit's record of that class laid the member out at. The answer is a borrowed
// pointer to that storage.
auto ReadPublishedMember(
    UnitLowerer& unit_lowerer, mir::Builder block, mir::ExprId object,
    hir::ScopeClassId scope_class, hir::PublishedMemberId member)
    -> mir::ExprId;

// Descends one path element (LRM 23.6) from the object `object` points at,
// onto what its unit published under `names`: the member at the position that
// unit's signature gave it, then one index per select, or for a loop's block
// the loop's member asked by the value the element's select evaluates to, which
// `evaluate_select` evaluates. An instance (LRM 25.3, 25.10) is reached as the
// pointer type its member holds; a generate block (LRM 27) is viewed as the
// class the element says it was published as.
auto StepThroughPublished(
    UnitLowerer& unit_lowerer, mir::Builder block, mir::ExprId object,
    const hir::PublishedScopeRef& names, std::span<const std::uint32_t> selects,
    const SelectEvaluator& evaluate_select) -> diag::Result<mir::ExprId>;

// The blocks of the loop generate construct `loop` the scope class
// `scope_class` records (LRM 27.4), on the object `object` points at, as a
// borrowed pointer to what holds them.
auto ReachPublishedLoop(
    UnitLowerer& unit_lowerer, mir::Builder block, mir::ExprId object,
    hir::ScopeClassId scope_class, hir::PublishedLoopId loop) -> mir::ExprId;

// What a `disable` of a block or task another unit published terminates (LRM
// 9.6.2), on the object `object` points at, as a borrowed pointer.
auto ReachPublishedDisableTarget(
    UnitLowerer& unit_lowerer, mir::Builder block, mir::ExprId object,
    const hir::PublishedDisableTargetLeaf& leaf) -> mir::ExprId;

// The rest of reaching the instance a virtual interface holds, given the handle
// already lowered into `steps`: the handle evaluated once, checked to hold an
// instance, and yielded.
auto ReachHeldInterface(
    mir::CompilationUnit& unit, BlockBuilder& steps, mir::Expr handle)
    -> mir::Expr;

// An interface instance reached through a virtual interface, as a pointer to
// its unit's object: the object the handle refers to, which its type names as
// an object of the unit the access was resolved against, then each step of the
// descent. Using a handle that holds null is a fatal run-time error (LRM 25.9),
// so the handle is checked before the instance is reached, and it is evaluated
// once whatever the access does with the answer -- which is why it is lowered
// here, into the steps that bind it, rather than handed in lowered.
template <ExprLowerer Lowerer>
auto HeldInterfaceObject(
    Lowerer& lowerer, const WalkFrame& frame,
    const hir::InterfaceInstanceAccessExpr& access)
    -> diag::Result<mir::ExprId> {
  if constexpr (std::same_as<Lowerer, ProcessLowerer>) {
    if (const auto bound = lowerer.HeldInterfaceBoundTo(access.handle)) {
      return *bound;
    }
  }
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  BlockBuilder steps(frame);
  auto handle_or =
      lowerer.LowerExpr(lowerer.HirExprs().Get(access.handle), steps.Frame());
  if (!handle_or) return std::unexpected(std::move(handle_or.error()));
  mir::Builder block = frame.Builder();
  mir::ExprId reached = BuildObjectPointer(
      unit, block,
      block.Add(ReachHeldInterface(unit, steps, *std::move(handle_or))));
  const SelectEvaluator evaluate_select = EvaluateSelectsIn(lowerer, frame);
  for (const hir::PublishedStep& step : access.steps) {
    auto next = StepThroughPublished(
        lowerer.Owner(), block, reached, step.names, step.selects,
        evaluate_select);
    if (!next) return std::unexpected(std::move(next.error()));
    reached = *next;
  }
  return reached;
}

// Runs `visit` for every scope of the design hierarchy whose class is the one
// `scope_class` records or extends it -- each instance a virtual interface of
// that class can name (LRM 25.9) -- handed the frame of a loop appended to
// `frame`'s block and the scope, which a published member is reached on as on
// any object of its class. The hierarchy is complete once the design is built,
// so this runs where the design activates or later.
void ForEachScopeOfClass(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    hir::ScopeClassId scope_class,
    const std::function<void(const WalkFrame&, mir::ExprId)>& visit);

// An interface instance named as a value (LRM 25.9), given a pointer to its
// object: the reference a virtual interface of `type` holds, converted from
// that address.
auto InterfaceValueOf(
    mir::CompilationUnit& unit, mir::Builder block, mir::ExprId object,
    mir::TypeId type) -> mir::Expr;

// The instance at the end of the route `id`, as the scope the run knows every
// instance as: what a call handing the run an instance a name reaches -- a
// task acting on the scopes it names, a foreign call's declaring scope --
// passes.
template <ExprLowerer Lowerer>
auto ScopeAtRouteEnd(
    Lowerer& lowerer, const WalkFrame& frame, hir::RoutedObjectRefId id)
    -> mir::ExprId {
  return ObjectAs(
      frame.Builder(), lowerer.EnclosingScopeLowerer().RouteEnd(frame, id),
      lowerer.Owner().Unit().builtins.scope_ptr);
}

}  // namespace lyra::lowering::hir_to_mir
