#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"

#include <algorithm>
#include <functional>
#include <map>
#include <memory>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/hir/assertion.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/process.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/attempts_layout.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/concurrent_assertion.hpp"
#include "lyra/lowering/hir_to_mir/kept_piece.hpp"
#include "lyra/lowering/hir_to_mir/named_scope.hpp"
#include "lyra/lowering/hir_to_mir/sampled_places.hpp"
#include "lyra/lowering/hir_to_mir/saved_operands.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/class.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/enclosing_hops.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/assertion_control.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// The concurrent assertions of a body, each by its control. One a procedure
// holds has instances that save what they read where its statement is reached
// (LRM 16.14.6.1), and one a scope declares has none.
struct HeldAssertions {
  std::map<hir::ControlledAssertionId, hir::ConcurrentAssertion> by_control;
  bool in_procedure = false;
};

// The table `id` of `layout` as its cell has it.
auto TableCellOf(const AttemptsLayout& layout, LaidTableId id)
    -> EvaluationTableCell {
  const LaidTable& table = layout.tables[id.value];
  EvaluationTableCell cell{
      .words = table.words,
      .queues = table.queues,
      .keeps_values =
          std::ranges::contains(layout.values, id, &KeptValue::table),
      .inner = {}};
  for (const LaidTableId inner : table.inner) {
    cell.inner.push_back(TableCellOf(layout, inner));
  }
  return cell;
}

}  // namespace

auto KeptValueType(
    const UnitLowerer& unit_lowerer, const hir::ProceduralBody& body,
    const AttemptsLayout& layout, KeptValueId value) -> mir::TypeId {
  return std::visit(
      Overloaded{
          [&](hir::ProceduralVarId var) {
            return unit_lowerer.TranslateType(
                body.code.procedural_vars.Get(var).type);
          },
          [&](RepetitionCountId) {
            return unit_lowerer.Unit().builtins.int_type;
          },
          [&](SavedOperandId saved) {
            return unit_lowerer.TranslateType(
                TypeOfSaved(body, layout.matured->saved[saved.value]));
          }},
      layout.values[value.value].source);
}

void KeepAttemptsCells(
    const UnitLowerer& unit_lowerer, const hir::ProceduralBody& body,
    hir::ControlledAssertionId control, const AttemptsLayout& layout,
    const std::function<void(AttemptsTableCell, mir::TypeId)>& keep) {
  const auto keep_table_cell = [&](auto of, mir::TypeId cell_type) {
    keep(AttemptsTableCell{.assertion = control, .of = of}, cell_type);
  };
  const mir::TypeId word = unit_lowerer.Unit().builtins.machine_word;
  keep_table_cell(
      TableCellOf(layout, kAttemptsTable),
      mir::LibraryTypeOf(
          unit_lowerer.Unit().types, support::LibraryDecl::kEvaluationTable));
  if (layout.steps_without_tick) {
    for (const hir::AssertionClockId clock : layout.clocks) {
      keep_table_cell(AttemptsTickedCell{.clock = clock}, word);
    }
    keep_table_cell(AttemptsSteppedAtCell{}, word);
  }
  for (const KeptValueId value : layout.ValueIds()) {
    const mir::TypeId cell_type = mir::DynamicArrayOf(
        unit_lowerer.Unit().types,
        KeptValueType(unit_lowerer, body, layout, value));
    keep_table_cell(
        KeptValueCell{.value = value, .as_before = false}, cell_type);
    if (layout.values[value.value].kept_as_before) {
      keep_table_cell(
          KeptValueCell{.value = value, .as_before = true}, cell_type);
    }
  }
}

namespace {

// Declares in `owner` the cell of each piece the sampled value functions of
// `code` keep (LRM 16.9.3), handing `keep` the call, the piece, the cell's home
// and its type.
template <class Keep>
void DeclareHistories(
    const UnitLowerer& unit_lowerer, const StaticStorageOwner& owner,
    const hir::ExpressionArenas& code, const Keep& keep) {
  for (const hir::ExprId call : SampledValueCalls(code.exprs)) {
    const diag::FailureContext at(code.exprs.Get(call).span);
    for (KeptPiece& kept :
         KeptPieces(unit_lowerer.Hir().scope_classes, code, call)) {
      const mir::TypeId cell_type = SampledHistoryTypeOf(
          unit_lowerer, code.exprs.Get(kept.piece).type, kept.kept_as);
      keep(
          call, std::move(kept), DeclareStaticCell(owner, cell_type),
          cell_type);
    }
  }
}

auto BindCells(
    const UnitLowerer& unit_lowerer,
    const base::Registry<hir::ProceduralScopeDecl, hir::ProceduralScopeId>&
        scopes,
    const StaticStorageOwner& owner, const hir::ProceduralBody& body,
    const HeldAssertions& held) -> StaticCellBindings {
  StaticCellBindings bindings;
  const auto keep = [&](auto of, hir::ProceduralScopeId scope_id,
                        mir::TypeId cell_type) {
    bindings.push_back(
        StaticCellBinding{
            .of = std::move(of),
            .scope = scope_id,
            .home = DeclareStaticCell(owner, cell_type),
            .cell_type = cell_type});
  };
  // Descends the body's lexical scope tree, since a declaration states its
  // scope only by sitting in it, carrying the scopes passed on the way down.
  std::vector<hir::ProceduralScopeId> enclosing;
  const auto lay_out = [&](hir::ControlledAssertionId control)
      -> std::shared_ptr<const AttemptsLayout> {
    const hir::ConcurrentAssertion& assertion = held.by_control.at(control);
    std::optional<std::vector<SavedOperand>> saved;
    if (held.in_procedure) {
      saved = SavedOperandsOf(body, scopes, enclosing, assertion);
    }
    std::optional<AttemptsLayout> layout =
        AttemptsLayoutOf(unit_lowerer.Hir(), body, assertion, std::move(saved));
    if (!layout.has_value()) return nullptr;
    return std::make_shared<const AttemptsLayout>(*std::move(layout));
  };
  const auto bind_attempts = [&](hir::ControlledAssertionId control,
                                 const AttemptsLayout& layout,
                                 hir::ProceduralScopeId scope_id) {
    KeepAttemptsCells(
        unit_lowerer, body, control, layout,
        [&](AttemptsTableCell of, mir::TypeId cell_type) {
          keep(std::move(of), scope_id, cell_type);
        });
    const mir::TypeId word = unit_lowerer.Unit().builtins.machine_word;
    keep(
        AttemptsTableCell{.assertion = control, .of = AttemptsGenerationCell{}},
        scope_id, word);
    if (layout.steps_without_tick) {
      keep(
          AttemptsTableCell{.assertion = control, .of = AttemptsStepDueCell{}},
          scope_id, word);
    }
    if (layout.evaluates_between_ticks) {
      keep(
          AttemptsTableCell{.assertion = control, .of = AttemptsInFlightCell{}},
          scope_id, unit_lowerer.Unit().builtins.event);
    }
  };
  const auto bind = [&](const auto& self_ref,
                        hir::ProceduralScopeId scope_id) -> void {
    const hir::ProceduralScopeDecl& scope = scopes.Get(scope_id);
    enclosing.push_back(scope_id);
    for (const hir::ControlledAssertionId assertion :
         scope.controlled_assertions) {
      const hir::ControlledAssertionDecl& decl =
          body.controlled_assertions.Get(assertion);
      const diag::FailureContext at(decl.span);
      const std::shared_ptr<const AttemptsLayout> attempts =
          support::InfoOf(decl.type).keeps_attempts ? lay_out(assertion)
                                                    : nullptr;
      keep(
          AssertionControlCell{
              .assertion = assertion,
              .within = enclosing,
              .attempts = attempts},
          scope_id,
          mir::LibraryTypeOf(
              unit_lowerer.Unit().types,
              support::LibraryDecl::kAssertionControl));
      if (attempts != nullptr && !attempts->answered_as_begun) {
        bind_attempts(assertion, *attempts, scope_id);
      }
    }
    for (const hir::ProceduralScopeId child : scope.child_scopes) {
      self_ref(self_ref, child);
    }
    enclosing.pop_back();
  };
  bind(bind, body.root_scope);
  DeclareHistories(
      unit_lowerer, owner, body.code,
      [&](hir::ExprId call, KeptPiece kept, StaticStorageHome home,
          mir::TypeId cell_type) {
        bindings.push_back(
            StaticCellBinding{
                .of = SampledHistoryCell{.call = call, .kept = std::move(kept)},
                .scope = body.root_scope,
                .home = home,
                .cell_type = cell_type});
      });
  if (std::vector<NamedScope> named = NamedScopesOf(scopes, body);
      !named.empty()) {
    keep(
        CancellableBodyCell{.scopes = std::move(named)}, body.root_scope,
        mir::LibraryTypeOf(
            unit_lowerer.Unit().types, support::LibraryDecl::kCancellableBody));
  }
  return bindings;
}

}  // namespace

auto ActivationPositionType(const mir::TypePool& types) -> mir::TypeId {
  return mir::BorrowedPointerTo(
      types,
      mir::LibraryTypeOf(types, support::LibraryDecl::kCancellationTarget),
      support::Mutability::kMutable);
}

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
  HeldAssertions held{.by_control = {}, .in_procedure = true};
  for (const hir::StmtId id : body.stmts.Ids()) {
    if (const std::optional<hir::ConcurrentAssertion> assertion =
            hir::ConcurrentAssertionOf(body.stmts.Get(id).data)) {
      held.by_control.emplace(hir::ControlOf(*assertion), *assertion);
    }
  }
  return BindCells(unit_lowerer, scopes, owner, body, held);
}

auto BindProcessCells(
    const UnitLowerer& unit_lowerer,
    const base::Registry<hir::ProceduralScopeDecl, hir::ProceduralScopeId>&
        scopes,
    const StaticStorageOwner& owner, const hir::Process& process)
    -> StaticCellBindings {
  StaticCellBindings bindings =
      BindBodyCells(unit_lowerer, scopes, owner, process.body);
  if (std::holds_alternative<hir::FinalProcess>(process.kind)) return bindings;
  const bool enters_a_scope =
      std::ranges::any_of(bindings, [&](const StaticCellBinding& binding) {
        const auto* named = std::get_if<CancellableBodyCell>(&binding.of);
        return named != nullptr &&
               EntersNamedScope(named->scopes, process.body, process.root_stmt);
      });
  if (!enters_a_scope) return bindings;
  const mir::TypePool& types = unit_lowerer.Unit().types;
  const auto keep = [&](auto of, mir::TypeId cell_type) {
    bindings.push_back(
        StaticCellBinding{
            .of = of,
            .scope = process.body.root_scope,
            .home = DeclareStaticCell(owner, cell_type),
            .cell_type = cell_type});
  };
  keep(ProcessPositionCell{}, ActivationPositionType(types));
  keep(
      ProcessActivationCell{},
      mir::LibraryTypeOf(types, support::LibraryDecl::kCancellableActivation));
  return bindings;
}

auto BindAssertionCells(
    const UnitLowerer& unit_lowerer,
    const base::Registry<hir::ProceduralScopeDecl, hir::ProceduralScopeId>&
        scopes,
    const StaticStorageOwner& owner,
    const hir::ConcurrentAssertionDecl& assertion) -> StaticCellBindings {
  return BindCells(
      unit_lowerer, scopes, owner, assertion.action,
      HeldAssertions{
          .by_control =
              {{hir::ControlOf(assertion.assertion), assertion.assertion}},
          .in_procedure = false});
}

auto AttemptsCellsOf(
    const StaticCellBindings& statics, hir::ControlledAssertionId assertion)
    -> AttemptsCells {
  AttemptsCells cells;
  for (const StaticCellBinding& binding : statics) {
    const auto* cell = std::get_if<AttemptsTableCell>(&binding.of);
    if (cell == nullptr || cell->assertion != assertion) continue;
    cells.Add(
        *cell, AttemptsCell{.at = binding.home, .type = binding.cell_type});
  }
  return cells;
}

void AttemptsCells::Add(const AttemptsTableCell& of, AttemptsCell cell) {
  std::visit(
      Overloaded{
          [&](const EvaluationTableCell&) { table = cell; },
          [&](const KeptValueCell& value) {
            (value.as_before ? values_before : values)
                .emplace(value.value, cell);
          },
          [&](const AttemptsGenerationCell&) { generation = cell; },
          [&](const AttemptsTickedCell& tick) {
            ticked.emplace(tick.clock, cell);
          },
          [&](const AttemptsStepDueCell&) { step_due = cell; },
          [&](const AttemptsSteppedAtCell&) { stepped_at = cell; },
          [&](const AttemptsInFlightCell&) { in_flight = cell; }},
      of.of);
}

auto AttemptsCellPlace(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const AttemptsCell& cell) -> mir::ExprId {
  mir::Builder block = frame.Builder();
  return std::visit(
      Overloaded{
          [&](const StaticStorageHome& home) {
            return block.Add(BuildStaticStorageAccess(
                unit, frame, home, cell.type, mir::EnclosingHops{}));
          },
          [&](const BindingOriginId& pointer) {
            const mir::ExprId held = block.Add(frame.bindings->MakeBindingPlace(
                frame.bindings->EnsureCarrier(pointer), block));
            return block.Add(mir::MakeDerefExpr(block.Read(held), cell.type));
          }},
      cell.at);
}

auto SampledHistoryTypeOf(
    const UnitLowerer& unit_lowerer, hir::TypeId value, const KeptAs& kept_as)
    -> mir::TypeId {
  const auto history_of = [&](mir::TypeId kept) {
    return mir::LibraryTypeOf(
        unit_lowerer.Unit().types, support::LibraryDecl::kSampledHistory, kept);
  };
  return std::visit(
      Overloaded{
          [&](const KeptAsValue&) {
            return history_of(unit_lowerer.TranslateType(value));
          },
          [&](const KeptTick&) {
            return history_of(unit_lowerer.Unit().builtins.bit1);
          },
          [&](const MemberOfEveryScope&) {
            return mir::LibraryTypeOf(
                unit_lowerer.Unit().types,
                support::LibraryDecl::kSampledHistories);
          }},
      kept_as);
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

auto BuildRunTimeClassStatics(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::ExprId run_time_class) -> mir::ExprId {
  return block.Add(
      mir::MakeBuiltinCall(
          unit, block.Body(), support::BuiltinFn::kRunTimeClassStatics,
          std::nullopt, {run_time_class}, mir::ObjectRootPointer(unit.types)));
}

auto BuildRunTimeClassStaticAccess(
    const mir::CompilationUnit& unit, mir::Builder block,
    mir::ExprId run_time_class, mir::ClassFieldTarget field,
    mir::TypeId cell_type) -> mir::Expr {
  const mir::ExprId held =
      BuildRunTimeClassStatics(unit, block, run_time_class);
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

auto BuildResolvedStaticAccess(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    hir::ResolvedStaticId position, mir::TypeId cell_type) -> mir::Expr {
  mir::Builder block = frame.Builder();
  const mir::ExprId erased = block.Add(
      mir::MakeBuiltinCall(
          unit, block.Body(), support::BuiltinFn::kRunTimeClassResolvedStatic,
          std::nullopt,
          {BuildOwnRunTimeClass(frame, unit),
           mir::BuildMachineCount(unit, block, position.value)},
          mir::ErasedPointer(unit.types, support::Mutability::kMutable)));
  return mir::MakeDerefExpr(
      block.Add(
          mir::Expr{
              .data = mir::CastExpr{.operand = erased},
              .type = mir::BorrowedPointerTo(
                  unit.types, cell_type, support::Mutability::kMutable)}),
      cell_type);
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

auto DeclareScopeHistories(
    const UnitLowerer& unit_lowerer, const StaticStorageOwner& owner,
    const hir::ExpressionArenas& code) -> KeptHistories {
  KeptHistories histories;
  DeclareHistories(
      unit_lowerer, owner, code,
      [&](hir::ExprId call, KeptPiece kept, StaticStorageHome home,
          mir::TypeId cell_type) {
        histories.Add(call, std::move(kept), home, cell_type);
      });
  return histories;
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
