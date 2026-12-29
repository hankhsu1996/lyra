#include "lyra/lowering/hir_to_mir/sensitivity_wait.hpp"

#include <algorithm>
#include <array>
#include <concepts>
#include <cstdint>
#include <expected>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/derived_position_id.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/procedural_var.hpp"
#include "lyra/hir/reads_storage_only.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/access_summary.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/closure_builder.hpp"
#include "lyra/lowering/hir_to_mir/endpoint.hpp"
#include "lyra/lowering/hir_to_mir/expression/references.hpp"
#include "lyra/lowering/hir_to_mir/lvalue.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/statement/timing.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/subroutine_call.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/storage_part.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/access_summary.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/combinational_updates.hpp"
#include "lyra/support/event_edge.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// The member a routed leaf ends at, reached from the scope the route is counted
// from: a scope's own lowering is that scope, and a procedural body's is the
// scope enclosing the body. Only a route asks.
auto BindRouted(
    const StructuralScopeLowerer& scope, const WalkFrame& frame,
    const hir::RoutedValueRef& reference) -> MemberPlace {
  return BindEndpoint(scope, frame, reference);
}
auto BindRouted(
    const ProcessLowerer& process, const WalkFrame& frame,
    const hir::RoutedValueRef& reference) -> MemberPlace {
  return BindEndpoint(process.EnclosingScopeLowerer(), frame, reference);
}

// Where a wait on the storage `place` names enrols, and what a report names
// it by: the wrapper standing for that storage answers (LRM 9.4.2), so the
// same storage is watched the same however the place was reached -- by its
// route, as a body's own variable, through a reference, through a virtual
// interface. Appends to `block` and returns the watched place's id.
auto WatchedPlaceOf(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId place)
    -> mir::ExprId {
  const mir::Type& storage = unit.types.Get(block.Get(place).type);
  if (!storage.Defines(support::BuiltinFn::kReportsTo)) {
    throw InternalError(
        "WatchedPlaceOf: a wait names no variable, net or reference, so no "
        "write to it is ever told");
  }
  return block.Add(
      mir::MakeCallExpr(
          mir::Direct{
              .target = support::BuiltinFn::kReportsTo, .receiver = place},
          {},
          mir::LibraryTypeOf(unit.types, support::LibraryDecl::kWatchedPlace)));
}

// The storage of a variable the running body declares, as the place a wait on
// it watches: its cell, or for a `ref` formal the reference (LRM 13.5.2). Only
// a procedural body declares one.
template <typename Lowerer>
auto BodyVariablePlace(
    Lowerer& lowerer, const WalkFrame& frame, mir::Builder block,
    const hir::ProceduralVarRef& var) -> mir::ExprId {
  if constexpr (!std::same_as<Lowerer, ProcessLowerer>) {
    throw InternalError(
        "BodyVariablePlace: a wait outside a procedural body named a variable "
        "of one");
  } else {
    const hir::ProceduralVarDecl& decl =
        lowerer.HirBody().procedural_vars.Get(var.var);
    const WalkFrame block_frame = frame.WithBlock(&block.Body());
    auto lowered = LowerHirPrimaryExprProc(
        lowerer, block_frame, hir::Primary{var},
        lowerer.Owner().TranslateType(decl.type));
    if (!lowered) {
      throw InternalError(
          "BodyVariablePlace: a variable the body declares failed to lower as "
          "the storage a wait enrols on");
    }
    return block.Add(*std::move(lowered));
  }
}

}  // namespace

template <typename Lowerer>
auto BuildObservableCellExpr(
    mir::Builder block, const WalkFrame& frame,
    const mir::CompilationUnit& unit, Lowerer& lowerer,
    const hir::ValueTarget& cell) -> mir::ExprId {
  return std::visit(
      Overloaded{
          [&](const hir::RoutedValueRef& reference) -> mir::ExprId {
            return block.Add(EndpointCellExpr(
                frame, unit, BindRouted(lowerer, frame, reference)));
          },
          [&](const hir::NamespaceValueRef& pkg) -> mir::ExprId {
            return block.Add(LowerNamespaceValueRefExpr(lowerer.Owner(), pkg));
          },
          [&](const hir::StaticPropertyRef& property) -> mir::ExprId {
            return block.Add(
                LowerStaticPropertyRefExpr(lowerer, frame, property));
          },
      },
      cell);
}

auto BuildReportCall(
    const mir::CompilationUnit& unit, mir::Builder block, mir::LocalId report,
    support::BuiltinFn entry, std::vector<mir::ExprId> arguments,
    mir::TypeId type) -> mir::ExprId {
  for (mir::ExprId& argument : arguments) {
    argument = block.AsValue(unit.types, argument);
  }
  const mir::ExprId object = BuildObjectDeref(
      unit, block, block.LocalPlace(report, unit.builtins.access_report_ptr));
  return block.Add(
      mir::MakeRuntimeCall(
          unit, block, mir::Direct{.target = entry, .receiver = object},
          std::move(arguments), type));
}

auto DeclareReport(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    support::BuiltinFn factory) -> mir::LocalId {
  mir::Builder block = frame.Builder();
  const mir::ExprId report = MaterializedTemporary(
      frame, block.Add(
                 mir::MakeCallExpr(
                     mir::Direct{.target = factory}, {},
                     unit.builtins.access_report)));
  return DeclareLocal(
      frame,
      block.Add(
          mir::MakeAddressOfExpr(report, unit.builtins.access_report_ptr)));
}

namespace {

// The select naming the part `part` watches, none where it is the whole cell.
auto SelectOf(const hir::PrefixPart& part) -> std::optional<hir::ExprId> {
  return std::visit(
      Overloaded{
          [](const hir::WholeCell&) -> std::optional<hir::ExprId> {
            return std::nullopt;
          },
          [](const hir::PrefixSelect& select) -> std::optional<hir::ExprId> {
            return select.prefix;
          }},
      part);
}

// The part a leaf watches, as a wait's trigger and a report are handed it (LRM
// 9.4.2, 9.4.3, 9.2.2.2.1): one array of machine integers, the steps from the
// place to the part, empty for the whole place; then the run of positions
// inside what the steps reach. A named event and an object are watched whole,
// having no bits at all.
struct PartOperands {
  mir::ExprId steps;
  mir::ExprId first;
  mir::ExprId count;
};

// `part` as machine integers, each position the scope derives for the object
// read by `derived`.
template <typename Derived>
auto OperandsWith(
    const mir::CompilationUnit& unit, mir::Builder block,
    const hir::PartPositions& part, const Derived& derived) -> PartOperands {
  const auto operand = [&](const hir::SettledPosition& position) {
    return std::visit(
        Overloaded{
            [&](std::int64_t number) {
              return mir::BuildMachineIntLiteral(unit, block, number);
            },
            [&](hir::DerivedPositionId id) { return derived(id); }},
        position);
  };
  std::vector<mir::ExprId> steps;
  steps.reserve(part.steps.size());
  for (const hir::SettledPosition& step : part.steps) {
    steps.push_back(operand(step));
  }
  return PartOperands{
      .steps = mir::BuildMachineIntArray(unit, block, std::move(steps)),
      .first = operand(part.first),
      .count = operand(part.count)};
}

// `part` as a leaf of the code `lowerer` lowers at `frame` watches it, a
// position the scope derives read from the object the code runs on.
template <typename Lowerer>
auto OperandsOf(
    Lowerer& lowerer, const WalkFrame& frame, mir::Builder block,
    const hir::PartPositions& part) -> PartOperands {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  return OperandsWith(unit, block, part, [&](hir::DerivedPositionId derived) {
    return lowerer.EnclosingScopeLowerer().DerivedPosition(
        frame.WithBlock(&block.Body()), derived);
  });
}

// The whole of a place, which no select names.
auto WholeOperands(const mir::CompilationUnit& unit, mir::Builder block)
    -> PartOperands {
  return OperandsWith(
      unit, block, hir::PositionsOf(hir::WholeCell{}),
      [](hir::DerivedPositionId) -> mir::ExprId {
        throw InternalError(
            "WholeOperands: the whole of a place has a position a scope "
            "derives -- please report this as a bug");
      });
}

// The trigger a wait enrols on the part `operands` names of what `place`
// reports to, reaching which is an event as `observation` says, and that waits
// for `edge` of the part's least significant bit (LRM 9.4.2).
auto ConstructTrigger(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId place,
    mir::LocalId observation, const PartOperands& operands,
    support::EventEdge edge) -> mir::ExprId {
  return block.Add(
      mir::MakeCallExpr(
          mir::Construct{},
          {place, block.ReadLocal(observation, unit.builtins.observation),
           operands.steps, operands.first, operands.count,
           mir::BuildMachineIntLiteral(
               unit, block, std::int64_t{std::to_underlying(edge)})},
          unit.builtins.trigger));
}

// The cell `cell` names as a report is told of it and a wait enrols on it --
// a cell elaboration sealed, or a variable the running body declares: where a
// write there is reported, which part of it, and the select whose value a
// leaf compares where no write says whether that part changed.
struct ReportedCell {
  mir::ExprId storage;
  hir::PartPositions part;
  std::optional<hir::ExprId> compared;
};

template <typename Lowerer>
auto ReportedCellOf(
    Lowerer& lowerer, const WalkFrame& frame, const hir::StaticPrefix& cell)
    -> ReportedCell {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  const mir::ExprId storage = std::visit(
      Overloaded{
          [&](const hir::ValueTarget& sealed) -> mir::ExprId {
            return BuildObservableCellExpr(block, frame, unit, lowerer, sealed);
          },
          [&](const hir::ProceduralVarRef& var) -> mir::ExprId {
            return BodyVariablePlace(lowerer, frame, block, var);
          }},
      cell.cell);
  hir::PartPositions part = hir::PositionsOf(cell.part);
  const bool change_told = part.change_told;
  return ReportedCell{
      .storage = storage,
      .part = std::move(part),
      .compared = change_told ? std::nullopt : SelectOf(cell.part)};
}

// One leaf of the wait: the place it watches, what decides whether what happens
// there is an event, and which bits of that place's packed encoding it reads.
// A change of its part is decided by being reached where a write says whether
// the part changed, and otherwise by the watch of the part's value.
template <typename Lowerer>
auto BuildTriggerExpr(
    mir::Builder block, const WalkFrame& frame,
    const mir::CompilationUnit& unit, Lowerer& lowerer,
    const hir::StaticPrefix& static_prefix,
    const std::variant<mir::LocalId, ChangeOfItsPart>& decided_by,
    support::EventEdge edge) -> diag::Result<mir::ExprId> {
  const WalkFrame block_frame = frame.WithBlock(&block.Body());
  const ReportedCell cell = ReportedCellOf(lowerer, block_frame, static_prefix);
  auto observation = std::visit(
      Overloaded{
          [](mir::LocalId given) -> diag::Result<mir::LocalId> {
            return given;
          },
          [&](const ChangeOfItsPart& change) -> diag::Result<mir::LocalId> {
            if (!cell.compared.has_value()) return change.reaching;
            return DeclarePartObservation(lowerer, block_frame, *cell.compared);
          }},
      decided_by);
  if (!observation) return std::unexpected(std::move(observation.error()));
  return ConstructTrigger(
      unit, block, WatchedPlaceOf(unit, block, cell.storage), *observation,
      OperandsOf(lowerer, block_frame, block, cell.part), edge);
}

// The leaf watching for the event `event` holds to be triggered: the place the
// object it names reports a trigger to, read once where the wait is built, and
// the whole of that place, since a trigger has no bits.
auto BuildEventTriggerExpr(
    mir::Builder block, const mir::CompilationUnit& unit,
    const HeldEvent& event, mir::LocalId observation) -> mir::ExprId {
  const mir::ExprId reports_to = block.Add(
      mir::MakeCallExpr(
          mir::Direct{
              .target = support::BuiltinFn::kEventReportsTo,
              .receiver = block.LocalPlace(event.handle, unit.builtins.event)},
          {},
          mir::LibraryTypeOf(unit.types, support::LibraryDecl::kWatchedPlace)));
  return ConstructTrigger(
      unit, block, reports_to, observation, WholeOperands(unit, block),
      support::EventEdge::kAnyChange);
}

// Appends `entry(arguments)`, acting on the report, to `block`.
void ActOnReport(
    const mir::CompilationUnit& unit, mir::Builder block, mir::LocalId report,
    support::BuiltinFn entry, std::vector<mir::ExprId> arguments) {
  block.AppendStmt(
      mir::ExprStmt{
          .expr = BuildReportCall(
              unit, block, report, entry, std::move(arguments),
              unit.builtins.void_type)});
}

// Tells the report the place `storage` was read, the part `part` names of it.
void ReportPartRead(
    const mir::CompilationUnit& unit, mir::Builder block, mir::LocalId report,
    mir::ExprId storage, const PartOperands& part) {
  ActOnReport(
      unit, block, report, support::BuiltinFn::kAccessReportAdd,
      {WatchedPlaceOf(unit, block, storage), part.steps, part.first,
       part.count});
}

// The storage and part `cell` names, as what a body accesses states it. Such
// a cell is one elaboration sealed: a variable an activation declares lives
// only as long as the activation, which a record of the body outlasts, and no
// list of what a body accesses names one.
template <typename Lowerer>
auto StatedCellOf(
    Lowerer& lowerer, const WalkFrame& frame, const hir::StaticPrefix& cell)
    -> ReportedCell {
  std::visit(
      Overloaded{
          [](const hir::ValueTarget&) {},
          [](const hir::ProceduralVarRef&) {
            throw InternalError(
                "StatedCellOf: what a body accesses names a variable an "
                "activation of it declares -- please report this as a bug");
          }},
      cell.cell);
  return ReportedCellOf(lowerer, frame, cell);
}

// `value` as the evaluation `frame` is lowering goes on to read through it,
// having had `state` state it as reached, where the evaluation is handed a
// report (LRM 9.4.2). A body is handed one only by an evaluation, so the
// statement is made where the report is there. The value is held where that
// statement can name it too: in storage that outlasts the statement declaring
// the local and has an address of its own, by a pointer to it, which copies
// nothing, and anything else -- a value, a place inside one made here, which
// ends with that statement, or a place with no address -- in the local,
// evaluated into it once.
template <typename State>
auto Reported(
    const mir::CompilationUnit& unit, const WalkFrame& frame, mir::ExprId value,
    State state) -> mir::ExprId {
  const std::optional<mir::LocalId> report = frame.ReportingTo();
  if (!report.has_value()) {
    return value;
  }
  mir::Builder block = frame.Builder();
  const auto* copy = std::get_if<mir::CopyExpr>(&block.Get(value).data);
  const mir::ExprId place = copy != nullptr ? copy->place : value;
  const bool names_a_place = mir::IsPlace(block.Get(value).data);
  const bool by_pointer = mir::IsPlace(block.Get(place).data) &&
                          mir::WholeLiesInStorage(block.Body(), place) &&
                          mir::HasAnAddressOfItsOwn(unit, block.Body(), place);
  const mir::TypeId type = block.Get(place).type;
  const mir::TypeId held_type =
      by_pointer ? unit.types.Intern(
                       mir::Type{mir::PointerType{
                           .pointee = type,
                           .ownership = mir::PointerOwnership::kBorrowed,
                           .mutability = support::Mutability::kReadOnly}})
                 : type;
  const mir::LocalId held = DeclareLocal(
      frame, by_pointer ? block.Add(mir::MakeAddressOfExpr(place, held_type))
                        : block.AsValue(unit.types, value));
  const auto named_in = [&](mir::Builder at) {
    const mir::ExprId lies =
        by_pointer ? at.Deref(unit.types, at.ReadLocal(held, held_type), type)
                   : at.LocalPlace(held, type);
    return names_a_place ? lies : at.Read(lies);
  };
  mir::Block reporting;
  mir::Builder reporting_builder = block.Into(reporting);
  state(reporting_builder, *report, named_in(reporting_builder));
  const mir::ExprId handed = BuildReportHanded(unit, block, *report);
  block.AppendIfThen(handed, std::move(reporting));
  return named_in(block);
}

}  // namespace

auto BuildReportHanded(
    const mir::CompilationUnit& unit, mir::Builder block, mir::LocalId report)
    -> mir::ExprId {
  const mir::ExprId lhs =
      block.ReadLocal(report, unit.builtins.access_report_ptr);
  const mir::ExprId rhs = block.Add(
      mir::Expr{
          .data = mir::NullLiteral{}, .type = unit.builtins.access_report_ptr});
  return block.Add(
      mir::MakeBinary(
          unit, block.Body(), mir::BinaryOp::kInequality, lhs, rhs,
          unit.builtins.machine_bool));
}

auto BuildReportHandedOn(
    const mir::CompilationUnit& unit, const WalkFrame& frame) -> mir::ExprId {
  mir::Builder block = frame.Builder();
  const mir::TypeId report = unit.builtins.access_report_ptr;
  return std::visit(
      Overloaded{
          [&](PotentiallyEvaluated) {
            return block.Add(
                mir::Expr{.data = mir::NullLiteral{}, .type = report});
          },
          [&](const ReportingEvaluation& reporting) {
            return block.ReadLocal(reporting.report, report);
          },
          // A constant function call made where the design is elaborated
          // hands a report of its own, so each such call starts afresh (LRM
          // 13.4.3).
          [&](ConstantEvaluated) {
            const mir::ExprId held = MaterializedTemporary(
                frame, block.Add(
                           mir::MakeCallExpr(
                               mir::Direct{
                                   .target = support::BuiltinFn::
                                       kAccessReportForConstantEvaluation},
                               {}, unit.builtins.access_report)));
            return block.Add(mir::MakeAddressOfExpr(held, report));
          },
          [&](const ImmediateFunctionContext& within) {
            return block.ReadLocal(within.report, report);
          }},
      frame.evaluation_context);
}

auto ClosureFrameWithin(
    UnitLowerer& unit_lowerer, const WalkFrame& outer, ClosureBuilder& closure,
    const EvaluationContext& context) -> WalkFrame {
  const WalkFrame& inner = closure.Frame();
  const auto captured = [&](mir::LocalId report) {
    const mir::TypeId pointer = unit_lowerer.Unit().builtins.access_report_ptr;
    const mir::ExprId held = SnapshotValueIntoClosure(
        unit_lowerer, outer, closure,
        outer.Builder().ReadLocal(report, pointer));
    return DeclareLocal(inner, held);
  };
  return std::visit(
      Overloaded{
          [&](PotentiallyEvaluated) -> WalkFrame { return inner; },
          [&](const ReportingEvaluation& reporting) -> WalkFrame {
            return inner.WithEvaluationContext(
                ReportingEvaluation{.report = captured(reporting.report)});
          },
          [&](ConstantEvaluated) -> WalkFrame {
            return inner.WithEvaluationContext(ConstantEvaluated{});
          },
          [&](const ImmediateFunctionContext& immediate) -> WalkFrame {
            return inner.WithEvaluationContext(
                ImmediateFunctionContext{.report = captured(immediate.report)});
          }},
      context);
}

auto ReportedObject(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::ExprId object) -> mir::ExprId {
  return Reported(
      unit, frame, object,
      [&](mir::Builder at, mir::LocalId report, mir::ExprId held) {
        ActOnReport(
            unit, at, report, support::BuiltinFn::kAccessReportAddObject,
            {held});
      });
}

auto ReportedPlace(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::ExprId pointer) -> mir::ExprId {
  return Reported(
      unit, frame, pointer,
      [&](mir::Builder at, mir::LocalId report, mir::ExprId held) {
        const mir::ExprId storage = at.Deref(
            unit.types, held,
            unit.types.Get(at.Get(held).type).Get<mir::PointerType>().pointee);
        ReportPartRead(unit, at, report, storage, WholeOperands(unit, at));
      });
}

template <typename Lowerer>
void ReportCells(
    Lowerer& lowerer, const WalkFrame& frame, mir::LocalId report,
    std::span<const hir::StaticPrefix> cells) {
  mir::Builder block = frame.Builder();
  for (const hir::StaticPrefix& cell : cells) {
    const ReportedCell read = ReportedCellOf(lowerer, frame, cell);
    ReportPartRead(
        lowerer.Owner().Unit(), block, report, read.storage,
        OperandsOf(lowerer, frame, block, read.part));
  }
}

template <typename Lowerer>
auto StateSummary(
    Lowerer& lowerer, AccessSummaryBuilder& record,
    const hir::AccessSummary& summary) -> diag::Result<void> {
  if (summary.unreportable.has_value()) {
    record.Refuse(summary.unreportable->why, summary.unreportable->span);
    return {};
  }
  const WalkFrame& frame = record.Frame();
  for (const hir::StaticPrefix& cell : summary.reads) {
    const ReportedCell read = StatedCellOf(lowerer, frame, cell);
    if (!read.compared.has_value()) {
      record.AddRead(read.storage, read.part);
      continue;
    }
    const hir::ExprId select = *read.compared;
    auto compared =
        record.AddCompared(read.storage, read.part, [&](const WalkFrame& at) {
          return DeclarePartObservation(lowerer, at, select);
        });
    if (!compared) return compared;
  }
  for (const hir::StaticPrefix& cell : summary.declared_statics) {
    const ReportedCell declared = StatedCellOf(lowerer, frame, cell);
    record.AddDeclaredStatic(declared.storage, declared.part);
  }
  for (const hir::WrittenPart& written : summary.writes) {
    const ReportedCell cell = StatedCellOf(lowerer, frame, written.prefix);
    record.AddWritten(cell.storage, cell.part, written.lands, written.reach);
  }
  for (const hir::CallMade& made : summary.calls) {
    auto entered = ResolveBodiesEntered(lowerer, frame, made.call);
    if (!entered) return std::unexpected(std::move(entered.error()));
    for (const ResolvedCallee& callee : *entered) {
      record.AddCall(callee, made.in_action);
    }
  }
  return {};
}

void StateBodyAccesses(
    const mir::CompilationUnit& unit, mir::Builder block, mir::LocalId report,
    support::BuiltinFn entry, mir::ExprId summary,
    std::optional<mir::ExprId> on) {
  const mir::TypeId erased = mir::ErasedPointer(unit.types);
  ActOnReport(
      unit, block, report, entry,
      {summary,
       on.has_value()
           ? block.Add(
                 mir::Expr{
                     .data = mir::CastExpr{.operand = *on}, .type = erased})
           : block.Add(mir::Expr{.data = mir::NullLiteral{}, .type = erased})});
}

auto DeclareObservation(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::Builder block, support::BuiltinFn entry,
    std::vector<mir::ExprId> arguments) -> mir::LocalId {
  const WalkFrame block_frame = frame.WithBlock(&block.Body());
  return DeclareLocal(
      block_frame, block.Add(
                       mir::MakeCallExpr(
                           mir::Direct{.target = entry}, std::move(arguments),
                           unit.builtins.observation)));
}

auto WaitReuseBlock(
    const WalkFrame& frame, mir::Builder stop_block,
    std::span<const hir::StaticPrefix> cells, const hir::CompilationUnit& unit,
    const base::Arena<hir::Expr, hir::ExprId>& exprs,
    std::span<const hir::ExprId> evaluated, bool evaluates_where_reached)
    -> std::optional<mir::Builder> {
  const bool watches_a_body_variable =
      std::ranges::any_of(cells, [](const hir::StaticPrefix& cell) {
        return std::visit(
            Overloaded{
                [](const hir::ValueTarget&) { return false; },
                [](const hir::ProceduralVarRef&) { return true; }},
            cell.cell);
      });
  const bool evaluates_a_body_variable =
      !std::ranges::all_of(evaluated, [&](hir::ExprId expr) {
        return hir::ReadsElaboratedStorageOnly(unit, exprs, expr);
      });
  if (watches_a_body_variable || evaluates_a_body_variable ||
      evaluates_where_reached) {
    return std::nullopt;
  }
  return ReusedWaitBlock(frame, stop_block);
}

auto ReusedWaitBlock(const WalkFrame& frame, mir::Builder stop_block)
    -> std::optional<mir::Builder> {
  if (frame.loop_preheader != nullptr) {
    return stop_block.Into(*frame.loop_preheader);
  }
  if (frame.in_source_statements) {
    return std::nullopt;
  }
  return stop_block.Into(frame.bindings->RootBlock());
}

namespace {

// The trigger watching `leaf`, built in `target_block`: what a wait on the
// leaf enrols.
template <typename Lowerer>
auto BuildTrigger(
    mir::Builder target_block, const WalkFrame& frame, Lowerer& lowerer,
    const ObservedLeaf& leaf) -> diag::Result<mir::ExprId> {
  auto& unit = lowerer.Owner().Unit();
  return std::visit(
      Overloaded{
          [&](const hir::StaticPrefix& static_prefix)
              -> diag::Result<mir::ExprId> {
            return BuildTriggerExpr(
                target_block, frame, unit, lowerer, static_prefix,
                leaf.observation, leaf.edge);
          },
          [&](const HeldEvent& event) -> diag::Result<mir::ExprId> {
            const mir::LocalId observation = std::visit(
                Overloaded{
                    [](mir::LocalId given) { return given; },
                    [](const ChangeOfItsPart&) -> mir::LocalId {
                      throw InternalError(
                          "BuildTrigger: a leaf watching for an event to be "
                          "triggered was given a change of a part to watch "
                          "for -- please report this as a bug");
                    }},
                leaf.observation);
            return BuildEventTriggerExpr(
                target_block, unit, event, observation);
          }},
      leaf.watched);
}

}  // namespace

template <typename Lowerer>
auto BuildTriggerArray(
    mir::Builder target_block, const WalkFrame& frame, Lowerer& lowerer,
    std::span<const ObservedLeaf> leaves) -> diag::Result<mir::ExprId> {
  auto& unit = lowerer.Owner().Unit();
  std::vector<mir::ExprId> triggers;
  triggers.reserve(leaves.size());
  for (const ObservedLeaf& leaf : leaves) {
    auto trigger = BuildTrigger(target_block, frame, lowerer, leaf);
    if (!trigger) return std::unexpected(std::move(trigger.error()));
    triggers.push_back(*trigger);
  }
  const mir::TypeId triggers_type =
      mir::MachineArrayOf(unit.types, unit.builtins.trigger, triggers.size());
  return target_block.Add(
      mir::Expr{
          .data = mir::CompositeExpr{.parts = std::move(triggers)},
          .type = triggers_type});
}

namespace {

// The wait the runtime's `entry` builds on `leaves`, in `storage_block`, and
// the stop at it for `stop_block`.
template <typename Lowerer>
auto BuildLeafWaitStmt(
    support::BuiltinFn entry, mir::Builder storage_block,
    mir::Builder stop_block, const WalkFrame& frame, Lowerer& lowerer,
    std::span<const ObservedLeaf> leaves) -> diag::Result<mir::Stmt> {
  const WalkFrame storage_frame = frame.WithBlock(&storage_block.Body());
  auto triggers =
      BuildTriggerArray(storage_block, storage_frame, lowerer, leaves);
  if (!triggers) return std::unexpected(std::move(triggers.error()));
  const mir::TypeId wait_type =
      mir::WaitBuiltBy(lowerer.Owner().Unit().types, entry);
  const mir::LocalId wait = DeclareLocal(
      storage_frame,
      storage_block.Add(
          mir::MakeCallExpr(
              mir::Direct{.target = entry}, {*triggers}, wait_type)));
  return BuildParkStmt(
      lowerer.Owner(), stop_block, HeldWait{.local = wait, .type = wait_type});
}

}  // namespace

template <typename Lowerer>
auto BuildWaitOnStmt(
    mir::Builder storage_block, mir::Builder stop_block, const WalkFrame& frame,
    Lowerer& lowerer, std::span<const ObservedLeaf> leaves)
    -> diag::Result<mir::Stmt> {
  return BuildLeafWaitStmt(
      support::BuiltinFn::kWaitOn, storage_block, stop_block, frame, lowerer,
      leaves);
}

template <typename Lowerer>
auto BuildWaitUntilStmt(
    mir::Builder storage_block, mir::Builder stop_block, const WalkFrame& frame,
    Lowerer& lowerer, std::span<const ObservedLeaf> leaves)
    -> diag::Result<mir::Stmt> {
  return BuildLeafWaitStmt(
      support::BuiltinFn::kWaitUntil, storage_block, stop_block, frame, lowerer,
      leaves);
}

auto BuildValueChangeLeaves(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::Builder block, std::span<const hir::StaticPrefix> sensitivity)
    -> std::vector<ObservedLeaf> {
  const mir::LocalId reaching = DeclareObservation(
      unit, frame, block, support::BuiltinFn::kObservationOnReaching, {});
  std::vector<ObservedLeaf> leaves;
  leaves.reserve(sensitivity.size());
  for (const hir::StaticPrefix& static_prefix : sensitivity) {
    leaves.push_back(
        ObservedLeaf{
            .watched = static_prefix,
            .observation = ChangeOfItsPart{.reaching = reaching}});
  }
  return leaves;
}

auto BuildStorageChangeTrigger(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::Builder block, mir::ExprId storage) -> mir::ExprId {
  const mir::LocalId observation = DeclareObservation(
      unit, frame, block, support::BuiltinFn::kObservationOnReaching, {});
  const mir::ExprId place = WatchedPlaceOf(unit, block, storage);
  return ConstructTrigger(
      unit, block, place, observation, WholeOperands(unit, block),
      support::EventEdge::kAnyChange);
}

template <typename Lowerer>
auto BuildValueChangeTrigger(
    mir::Builder block, const WalkFrame& frame, Lowerer& lowerer,
    const hir::PrefixCell& watched) -> diag::Result<mir::ExprId> {
  const std::array whole{
      hir::StaticPrefix{.cell = watched, .part = hir::WholeCell{}}};
  const std::vector<ObservedLeaf> leaves =
      BuildValueChangeLeaves(lowerer.Owner().Unit(), frame, block, whole);
  return BuildTrigger(block, frame, lowerer, leaves.front());
}

namespace {

// The wait the runtime's `entry` builds on the variables `sensitivity_list`
// names, a change to any of them being the event, and the stop at it.
template <typename Lowerer>
auto BuildSensitivityWaitStmt(
    support::BuiltinFn entry, mir::Builder stop_block, const WalkFrame& frame,
    Lowerer& lowerer, std::span<const hir::StaticPrefix> sensitivity_list)
    -> diag::Result<mir::Stmt> {
  return BuildStopAtWait(
      frame, stop_block, sensitivity_list, lowerer.Owner().Hir(),
      lowerer.HirExprs(), {}, false,
      [&](mir::Builder storage, mir::Builder stop) {
        const std::vector<ObservedLeaf> leaves = BuildValueChangeLeaves(
            lowerer.Owner().Unit(), frame.WithBlock(&storage.Body()), storage,
            sensitivity_list);
        return BuildLeafWaitStmt(entry, storage, stop, frame, lowerer, leaves);
      });
}

}  // namespace

template <typename Lowerer>
auto BuildValueChangeWaitStmt(
    mir::Builder stop_block, const WalkFrame& frame, Lowerer& lowerer,
    std::span<const hir::StaticPrefix> sensitivity_list)
    -> diag::Result<mir::Stmt> {
  return BuildSensitivityWaitStmt(
      support::BuiltinFn::kWaitOn, stop_block, frame, lowerer,
      sensitivity_list);
}

template <typename Lowerer>
auto BuildContinuousWaitStmt(
    mir::Builder stop_block, const WalkFrame& frame, Lowerer& lowerer,
    std::span<const hir::StaticPrefix> sensitivity_list)
    -> diag::Result<mir::Stmt> {
  return BuildSensitivityWaitStmt(
      support::BuiltinFn::kWaitContinuouslyOn, stop_block, frame, lowerer,
      sensitivity_list);
}

auto HoldImplicitList(
    const WalkFrame& frame, const ProcessLowerer& lowerer,
    mir::ConstantId summary) -> HeldWait {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  const mir::LocalId pointer = DeclareReport(
      unit, frame, support::BuiltinFn::kAccessReportForImplicitList);
  StateBodyAccesses(
      unit, block, pointer, support::BuiltinFn::kAccessReportReportAccesses,
      mir::BuildConstantAddress(unit, summary, block),
      block.Read(block.Add(MakeSelfRefExpr(frame))));
  ActOnReport(
      unit, block, pointer,
      support::BuiltinFn::kAccessReportSettleAsImplicitList, {});
  const support::BuiltinFn waiting = [&] {
    switch (lowerer.Owner().CombinationalUpdates()) {
      case support::CombinationalUpdates::kPerChange:
        return support::BuiltinFn::kWaitPerChangeOnImplicitList;
      case support::CombinationalUpdates::kPerInterval:
        return support::BuiltinFn::kWaitPerIntervalOnImplicitList;
    }
    throw InternalError("HoldImplicitList: unknown combinational updates");
  }();
  const mir::TypeId wait_type = mir::WaitBuiltBy(unit.types, waiting);
  return HeldWait{
      .local = DeclareLocal(
          frame,
          block.Add(
              mir::MakeCallExpr(
                  mir::Direct{.target = waiting},
                  {block.ReadLocal(pointer, unit.builtins.access_report_ptr)},
                  wait_type))),
      .type = wait_type};
}

auto StateDriveWritten(
    const StructuralScopeLowerer& lowerer, AccessSummaryBuilder& record,
    const DriveDestination& destination, const DriveWrites& writes)
    -> diag::Result<void> {
  const WalkFrame& frame = record.Frame();
  return std::visit(
      Overloaded{
          [&](std::span<const hir::StaticPrefix> parts) -> diag::Result<void> {
            for (const hir::StaticPrefix& part : parts) {
              const ReportedCell cell = StatedCellOf(lowerer, frame, part);
              const hir::WrittenPart write = hir::WriteOf(
                  part, support::WriteLands::kAsTheBodyRuns,
                  support::WriteReach::kWhole);
              record.AddWritten(
                  cell.storage, cell.part, write.lands, write.reach);
            }
            return {};
          },
          [&](WholeDestination) -> diag::Result<void> {
            const mir::CompilationUnit& unit = lowerer.Owner().Unit();
            auto named = destination(frame);
            if (!named) return std::unexpected(std::move(named.error()));
            for (const AccessPath& place :
                 PlacesWritten(unit, frame.Builder(), *named)) {
              std::visit(
                  Overloaded{
                      [&](mir::ExprId storage) {
                        record.AddWritten(
                            storage, hir::PositionsOf(hir::WholeCell{}),
                            support::WriteLands::kAsTheBodyRuns,
                            support::WriteReach::kWhole);
                      },
                      [](const ObjectProperty&) {}},
                  place.owner);
            }
            return {};
          }},
      writes);
}

// One instantiation per lowering a wait is built in.
template auto BuildObservableCellExpr(
    mir::Builder, const WalkFrame&, const mir::CompilationUnit&,
    ProcessLowerer&, const hir::ValueTarget&) -> mir::ExprId;
template auto BuildObservableCellExpr(
    mir::Builder, const WalkFrame&, const mir::CompilationUnit&,
    const StructuralScopeLowerer&, const hir::ValueTarget&) -> mir::ExprId;
template auto StateSummary(
    ProcessLowerer&, AccessSummaryBuilder&, const hir::AccessSummary&)
    -> diag::Result<void>;
template auto StateSummary(
    const StructuralScopeLowerer&, AccessSummaryBuilder&,
    const hir::AccessSummary&) -> diag::Result<void>;
template auto BuildValueChangeTrigger(
    mir::Builder, const WalkFrame&, ProcessLowerer&, const hir::PrefixCell&)
    -> diag::Result<mir::ExprId>;
template auto BuildTriggerArray(
    mir::Builder, const WalkFrame&, ProcessLowerer&,
    std::span<const ObservedLeaf>) -> diag::Result<mir::ExprId>;
template auto BuildTriggerArray(
    mir::Builder, const WalkFrame&, const StructuralScopeLowerer&,
    std::span<const ObservedLeaf>) -> diag::Result<mir::ExprId>;
template auto BuildWaitOnStmt(
    mir::Builder, mir::Builder, const WalkFrame&, ProcessLowerer&,
    std::span<const ObservedLeaf>) -> diag::Result<mir::Stmt>;
template auto BuildWaitOnStmt(
    mir::Builder, mir::Builder, const WalkFrame&, const StructuralScopeLowerer&,
    std::span<const ObservedLeaf>) -> diag::Result<mir::Stmt>;
template auto BuildWaitUntilStmt(
    mir::Builder, mir::Builder, const WalkFrame&, ProcessLowerer&,
    std::span<const ObservedLeaf>) -> diag::Result<mir::Stmt>;
template void ReportCells(
    ProcessLowerer&, const WalkFrame&, mir::LocalId,
    std::span<const hir::StaticPrefix>);
template void ReportCells(
    const StructuralScopeLowerer&, const WalkFrame&, mir::LocalId,
    std::span<const hir::StaticPrefix>);
template auto BuildValueChangeWaitStmt(
    mir::Builder, const WalkFrame&, ProcessLowerer&,
    std::span<const hir::StaticPrefix>) -> diag::Result<mir::Stmt>;
template auto BuildValueChangeWaitStmt(
    mir::Builder, const WalkFrame&, const StructuralScopeLowerer&,
    std::span<const hir::StaticPrefix>) -> diag::Result<mir::Stmt>;
template auto BuildContinuousWaitStmt(
    mir::Builder, const WalkFrame&, ProcessLowerer&,
    std::span<const hir::StaticPrefix>) -> diag::Result<mir::Stmt>;
template auto BuildContinuousWaitStmt(
    mir::Builder, const WalkFrame&, const StructuralScopeLowerer&,
    std::span<const hir::StaticPrefix>) -> diag::Result<mir::Stmt>;

}  // namespace lyra::lowering::hir_to_mir
