#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"

#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/assertion_control.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::lowering::hir_to_mir {

auto DeclareStaticCell(const StaticStorageOwner& owner, mir::TypeId cell_type)
    -> StaticStorageHome {
  return std::visit(
      Overloaded{
          [&](const InstanceStorage& instance) -> StaticStorageHome {
            return InstanceFieldHome{
                .field = mir::ClassFieldTarget{
                    .owner = instance.owner,
                    .slot = instance.shape->AddField(cell_type)}};
          },
          [&](const ClassStorage& cls) -> StaticStorageHome {
            return ClassCellHome{
                .owner = cls.owner,
                .property = cls.shape->static_properties.Add(
                    mir::StaticPropertyDecl{.type = cell_type})};
          },
          [&](const UnitStorage& unit) -> StaticStorageHome {
            return UnitCellHome{
                .variable = unit.variables->Add(
                    mir::StaticVariableDecl{
                        .type = cell_type, .defining_unit = std::nullopt})};
          },
          [&](const RunTimeClassStorage& run_time_class) -> StaticStorageHome {
            return RunTimeClassStaticsHome{
                .field = mir::ClassFieldTarget{
                    .owner = run_time_class.owner,
                    .slot = run_time_class.fields->Add(
                        mir::FieldDecl{.type = cell_type})}};
          }},
      owner);
}

auto BindBodyCells(
    const UnitLowerer& unit_lowerer,
    const base::Registry<hir::ProceduralScopeDecl, hir::ProceduralScopeId>&
        scopes,
    const StaticStorageOwner& owner, const hir::ProceduralBody& body)
    -> StaticCellBindings {
  StaticCellBindings bindings;
  const mir::TypeId control_type = mir::LibraryTypeOf(
      unit_lowerer.Unit().types, support::LibraryDecl::kAssertionControl);
  const mir::TypeId attempts_type = mir::LibraryTypeOf(
      unit_lowerer.Unit().types, support::LibraryDecl::kEvaluationAttempts);
  // Descends the body's lexical scope tree, since a declaration states its
  // scope only by sitting in it, carrying the scopes passed on the way down.
  std::vector<hir::ProceduralScopeId> enclosing;
  const auto bind = [&](const auto& self_ref,
                        hir::ProceduralScopeId scope_id) -> void {
    const hir::ProceduralScopeDecl& scope = scopes.Get(scope_id);
    enclosing.push_back(scope_id);
    for (const hir::ControlledAssertionId assertion :
         scope.controlled_assertions) {
      bindings.push_back(
          StaticCellBinding{
              .of =
                  AssertionControlCell{
                      .assertion = assertion, .within = enclosing},
              .scope = scope_id,
              .home = DeclareStaticCell(owner, control_type),
              .cell_type = control_type});
      if (support::InfoOf(body.controlled_assertions.Get(assertion).type)
              .holds_attempts) {
        bindings.push_back(
            StaticCellBinding{
                .of = ConcurrentAttemptsCell{.assertion = assertion},
                .scope = scope_id,
                .home = DeclareStaticCell(owner, attempts_type),
                .cell_type = attempts_type});
      }
    }
    for (const hir::ProceduralScopeId child : scope.child_scopes) {
      self_ref(self_ref, child);
    }
    enclosing.pop_back();
  };
  bind(bind, body.root_scope);
  for (const hir::ExprId call : SampledValueCalls(body.exprs)) {
    for (KeptPiece& kept : KeptPieces(body, call)) {
      // What keeps a piece is filled at every tick of its clock by a process
      // of the instance, so only a body the design hierarchy replicates has
      // one to fill it (LRM 16.9.3); a body anywhere else that keeps one was
      // refused before its statics are bound.
      if (!std::holds_alternative<InstanceStorage>(owner)) {
        throw InternalError(
            "BindBodyCells: a sampled value function keeps a piece in a "
            "body outside the design hierarchy -- please report this as a "
            "bug");
      }
      const mir::TypeId cell_type =
          SampledHistoryTypeOf(unit_lowerer, body.exprs.Get(kept.piece).type);
      bindings.push_back(
          StaticCellBinding{
              .of = SampledHistoryCell{.call = call, .kept = std::move(kept)},
              .scope = body.root_scope,
              .home = DeclareStaticCell(owner, cell_type),
              .cell_type = cell_type});
    }
  }
  return bindings;
}

auto SampledHistoryTypeOf(const UnitLowerer& unit_lowerer, hir::TypeId value)
    -> mir::TypeId {
  return mir::LibraryTypeOf(
      unit_lowerer.Unit().types, support::LibraryDecl::kSampledHistory,
      unit_lowerer.TranslateType(value));
}

auto InstanceFieldOf(const StaticCellBinding& binding)
    -> mir::ClassFieldTarget {
  const auto* home = std::get_if<InstanceFieldHome>(&binding.home);
  if (home == nullptr) {
    throw InternalError(
        "InstanceFieldOf: a static-lifetime cell of a body outside the design "
        "hierarchy was asked for its field, but no object holds one -- please "
        "report this as a bug");
  }
  return home->field;
}

auto BuildStaticStorageAccess(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const StaticStorageHome& home, mir::TypeId cell_type,
    mir::EnclosingHops hops) -> mir::Expr {
  return std::visit(
      Overloaded{
          [&](const InstanceFieldHome& instance) {
            return BuildStructuralFieldAccessExpr(
                frame, unit, hops, instance.field, cell_type);
          },
          [&](const ClassCellHome& cls) {
            return mir::Expr{
                .data =
                    mir::ReferenceExpr{
                        .target =
                            mir::StaticPropertyRef{
                                .owner = cls.owner, .prop = cls.property}},
                .type = cell_type};
          },
          [&](const UnitCellHome& namespace_cell) {
            return mir::Expr{
                .data =
                    mir::ReferenceExpr{
                        .target =
                            mir::StaticVariableRef{
                                .variable = namespace_cell.variable}},
                .type = cell_type};
          },
          [&](const RunTimeClassStaticsHome& statics) {
            return BuildRunTimeClassStaticAccess(
                unit, frame.Builder(), BuildOwnRunTimeClass(frame, unit),
                statics.field, cell_type);
          }},
      home);
}

auto BuildRunTimeClassStaticAccess(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::ExprId run_time_class, mir::ClassFieldTarget field,
    mir::TypeId cell_type) -> mir::Expr {
  const mir::ExprId held = block.Add(
      mir::MakeBuiltinCall(
          unit, block.Body(), support::BuiltinFn::kRunTimeClassStatics,
          std::nullopt, {run_time_class}, mir::ObjectRootPointer(unit.types)));
  const mir::TypeId statics_pointer = unit.types.Intern(
      mir::Type{mir::PointerType{
          .pointee =
              unit.types.Intern(mir::Type{mir::ObjectType{.of = field.owner}}),
          .ownership = mir::PointerOwnership::kBorrowed,
          .mutability = support::Mutability::kMutable}});
  return mir::MakeFieldAccessExpr(
      BuildObjectDeref(
          unit, block,
          block.Add(
              mir::Expr{
                  .data = mir::CastExpr{.operand = held},
                  .type = statics_pointer})),
      field, cell_type);
}

auto BuildStaticStorageAddress(
    mir::CompilationUnit& unit, mir::Builder block, const WalkFrame& frame,
    const StaticStorageHome& home, mir::TypeId cell_type) -> mir::Expr {
  const mir::ExprId place = block.Add(BuildStaticStorageAccess(
      unit, frame, home, cell_type, mir::EnclosingHops{}));
  return mir::MakeAddressOfExpr(
      place, unit.types.Intern(
                 mir::Type{mir::PointerType{
                     .pointee = cell_type,
                     .ownership = mir::PointerOwnership::kBorrowed}}));
}

auto BuildStaticStorageAddress(
    mir::CompilationUnit& unit, mir::Builder block, const WalkFrame& frame,
    const StaticCellBinding& cell) -> mir::Expr {
  return BuildStaticStorageAddress(
      unit, block, frame, cell.home, cell.cell_type);
}

void KeptHistories::Add(
    hir::ExprId call, KeptPiece kept, StaticStorageHome home,
    mir::TypeId cell_type) {
  by_call_[call].push_back(
      Cell{.kept = std::move(kept), .home = home, .cell_type = cell_type});
}

auto KeptHistories::PiecesOf(hir::ExprId call) const -> std::vector<KeptPiece> {
  std::vector<KeptPiece> pieces;
  if (const auto found = by_call_.find(call); found != by_call_.end()) {
    for (const Cell& cell : found->second) pieces.push_back(cell.kept);
  }
  return pieces;
}

auto KeptHistories::CellOf(
    const mir::CompilationUnit& unit, const WalkFrame& frame, hir::ExprId call,
    const KeptPiece& kept) const -> mir::Expr {
  if (const auto found = by_call_.find(call); found != by_call_.end()) {
    for (const Cell& cell : found->second) {
      if (cell.kept != kept) continue;
      return BuildStaticStorageAccess(
          unit, frame, cell.home, cell.cell_type, mir::EnclosingHops{});
    }
  }
  throw InternalError(
      "KeptHistories::CellOf: a history keeps a piece it was given no cell "
      "for -- please report this as a bug");
}

}  // namespace lyra::lowering::hir_to_mir
