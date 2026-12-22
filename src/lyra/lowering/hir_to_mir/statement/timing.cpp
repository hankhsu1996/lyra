#include "lyra/lowering/hir_to_mir/statement/timing.hpp"

#include <algorithm>
#include <array>
#include <expected>
#include <functional>
#include <optional>
#include <span>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/reads_storage_only.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/closure_builder.hpp"
#include "lyra/lowering/hir_to_mir/condition.hpp"
#include "lyra/lowering/hir_to_mir/default_value.hpp"
#include "lyra/lowering/hir_to_mir/deferred_effect.hpp"
#include "lyra/lowering/hir_to_mir/endpoint.hpp"
#include "lyra/lowering/hir_to_mir/expression/calls.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/select_position.hpp"
#include "lyra/lowering/hir_to_mir/sensitivity_wait.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/statement/loops.hpp"
#include "lyra/lowering/hir_to_mir/value_operations.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/callable_bounds.hpp"
#include "lyra/support/event_edge.hpp"
#include "lyra/support/library_decl.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// The shape every timed statement takes (LRM 9.4): a fresh child scope holding
// a prepended wait or control statement followed by the lowered body. The four
// timing forms differ only in that control statement; `build_wait` produces it
// and may lower whatever it needs into the child block, which is where a
// controlled body's own wait keeps the values it evaluated on the way in.
auto LowerTimedWaitWrapper(
    ProcessLowerer& process, WalkFrame frame, std::optional<std::string> label,
    hir::StmtId inner_stmt, auto build_wait) -> diag::Result<mir::Stmt> {
  mir::Block child_block;
  mir::Builder child_block_builder(child_block, frame.span);
  const WalkFrame child_frame = frame.WithBlock(&child_block);
  auto wait_or = build_wait(child_block_builder, child_frame);
  if (!wait_or) return std::unexpected(std::move(wait_or.error()));
  child_block_builder.AppendStmt(*std::move(wait_or));
  const hir::Stmt& inner_hir = process.HirBody().stmts.Get(inner_stmt);
  auto inner_or = process.LowerStmt(inner_hir, child_frame);
  if (!inner_or) return std::unexpected(std::move(inner_or.error()));
  child_block_builder.AppendStmt(*std::move(inner_or));
  const mir::BlockId scope_id =
      frame.Builder().AddScope(std::move(child_block));
  return mir::Stmt{
      .label = std::move(label), .data = mir::BlockStmt{.scope = scope_id}};
}

// The LRM 9.4.2.3 `iff` qualifier, as the closure that answers it whenever what
// it gates moves. It answers whether the qualifier holds, by the standard's own
// truth rule (LRM 12.4), because that rule is the language's and belongs where
// the expression is compiled rather than in the runtime that reads the answer.
template <ExprLowerer Lowerer>
auto BuildConditionClosure(
    Lowerer& lowerer, WalkFrame frame, mir::Builder block,
    hir::ExprId condition) -> diag::Result<mir::ExprId> {
  auto& unit = lowerer.Owner().Unit();
  ClosureBuilder closure(unit, frame, support::ClosureKind::kFn);
  auto cond_or =
      lowerer.LowerExpr(lowerer.HirExprs().Get(condition), closure.Frame());
  if (!cond_or) return std::unexpected(std::move(cond_or.error()));
  mir::Builder body = closure.Body();
  const mir::ExprId raw_id = body.Add(*std::move(cond_or));
  return BuildKeptClosure(
      unit, block, closure.Build(ReduceToCondition(unit, body, raw_id)));
}

// Whether the event `edge` names occurred between `before` and `now` (LRM
// 9.4.2): any change of its bits, or an edge of the one bit an edge
// reads, which LRM 9.4.2 Table 9-2 states: leaving 0 is a posedge and leaving
// 1 a negedge whatever the destination, and from x or z only arrival at 1 or
// 0 names one.
auto BuildEventOccurred(
    const mir::CompilationUnit& unit, mir::Builder block,
    support::EventEdge edge, mir::LocalId before, mir::LocalId now,
    mir::TypeId type) -> mir::ExprId {
  const auto is = [&](mir::LocalId bit, bool one) {
    const mir::ExprId read = block.ReadLocal(bit, type);
    const mir::ExprId literal = ConvertToType(
        unit, block, mir::BuildBit1Literal(unit, block, one), type);
    return BuildBitIdentity(unit, block, read, literal);
  };
  const auto leaves = [&](bool one) {
    const std::array left{
        is(before, one), BuildConditionNot(unit, block, is(now, one))};
    const std::array arrived{
        BuildConditionNot(unit, block, is(before, !one)), is(now, !one)};
    const std::array either{
        AllHold(unit, block, left), AllHold(unit, block, arrived)};
    return AnyHolds(unit, block, either);
  };
  switch (edge) {
    case support::EventEdge::kAnyChange: {
      const mir::ExprId was = block.ReadLocal(before, type);
      const mir::ExprId is_now = block.ReadLocal(now, type);
      return BuildConditionNot(
          unit, block, BuildBitIdentity(unit, block, was, is_now));
    }
    case support::EventEdge::kPosedge:
      return leaves(false);
    case support::EventEdge::kNegedge:
      return leaves(true);
    case support::EventEdge::kBothEdges: {
      const std::array either{leaves(false), leaves(true)};
      return AnyHolds(unit, block, either);
    }
  }
  throw InternalError("BuildEventOccurred: unknown event edge");
}

// What an event control reads of the expression it watches (LRM 9.4.2), as a
// value of the block the expression was lowered into: an edge is a transition
// of the least significant bit, which is that bit as a `logic` whatever type
// the expression has, and any other event is a change anywhere in the value.
auto BuildWatchedValue(
    const mir::CompilationUnit& unit, mir::Builder block,
    support::EventEdge edge, mir::ExprId value) -> mir::ExprId {
  if (!support::IsAnEdge(edge)) {
    return value;
  }
  const std::optional<mir::TypeId> bit_type =
      LeastSignificantBitType(unit, block.Get(value).type);
  if (!bit_type.has_value()) {
    throw InternalError(
        "BuildWatchedValue: an edge is watched on a value that is not "
        "integral, which the front end refuses -- please report this as a "
        "bug");
  }
  return ConvertToType(
      unit, block, BuildLeastSignificantBit(unit, block, value, *bit_type),
      mir::PackedVectorOf(unit.types, 1, mir::IntegralStateKind::kFourState));
}

// The value `lower_value` builds in the frame it is handed, evaluated as the
// evaluation that states what it reaches in `report`. Foreign code reads
// SystemVerilog data only through the exported functions it calls (LRM
// 35.5.3), so an exported function called while the evaluation runs reports
// there too; on every way out of the evaluation it stops being the one in
// progress.
auto EvaluatedReporting(
    const UnitLowerer& unit_lowerer, const WalkFrame& frame,
    mir::LocalId report, auto lower_value) -> diag::Result<mir::ExprId> {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  const auto on_the_report = [&](mir::Builder at, support::BuiltinFn entry) {
    at.AppendStmt(
        mir::ExprStmt{
            .expr = BuildReportCall(
                unit, at, report, entry,
                {at.Add(BuildCurrentRuntimeCallExpr(unit_lowerer.Unit()))},
                unit.builtins.void_type)});
  };
  mir::Builder block = frame.Builder();
  on_the_report(block, support::BuiltinFn::kAccessReportBeginEvaluation);
  mir::Block evaluated;
  mir::Builder evaluated_builder = block.Into(evaluated);
  auto value = lower_value(frame.WithBlock(&evaluated));
  if (!value) return std::unexpected(std::move(value.error()));
  const mir::ExprId answer = evaluated_builder.AsValue(unit.types, *value);
  const mir::TypeId type = evaluated.exprs.Get(answer).type;
  const mir::LocalId held =
      DeclareLocal(frame, block.Add(BuildDefaultValueExpr(unit, block, type)));
  evaluated_builder.AppendStmt(
      mir::ExprStmt{
          .expr = evaluated_builder.Add(
              mir::MakeAssignExpr(
                  unit.builtins, evaluated_builder.LocalPlace(held, type),
                  answer))});
  mir::Block cleanup;
  on_the_report(
      evaluated_builder.Into(cleanup),
      support::BuiltinFn::kAccessReportEndEvaluation);
  block.AppendFinally(std::move(evaluated), std::move(cleanup));
  return block.ReadLocal(held, type);
}

// What an entry's leaves watch: the cells a value change reads, or the object
// an event named where the control was reached.
using EntryWatches =
    std::variant<std::span<const hir::StaticPrefix>, HeldEvent>;

// What the watch of one entry reads where it is asked, evaluated in the
// closure's body (`now`); what it keeps before it is first asked, built where
// the wait is; what it keeps of what it read; and whether what it kept and what
// it reads now differ by an occurrence of the entry.
struct EntryReading {
  EntryWatches watches;
  mir::ExprId now;
  mir::ExprId kept_first;
  std::function<mir::ExprId(mir::Builder, mir::ExprId)> kept_of;
  std::function<mir::ExprId(mir::Builder, mir::LocalId, mir::LocalId)>
      occurred_between;
};

// What a watch keeps of a value it read where it keeps the value itself.
const auto kKeepsTheValue = [](mir::Builder, mir::ExprId value) {
  return value;
};

// A value change's reading: the value of `signal`, or the least significant
// bit of it where `edge` names one, with every cell of `cells` it reads and
// every place it reaches beyond them stated in the report where the waiting
// process decides the wait, as it reaches each.
template <ExprLowerer Lowerer>
auto ReadingOfValueChange(
    Lowerer& lowerer, const WalkFrame& frame, const WalkFrame& evaluation,
    hir::ExprId signal, support::EventEdge edge,
    std::span<const hir::StaticPrefix> cells) -> diag::Result<EntryReading> {
  auto& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  const auto watched_part =
      [&](const WalkFrame& at) -> diag::Result<mir::ExprId> {
    auto value_or = lowerer.LowerExpr(lowerer.HirExprs().Get(signal), at);
    if (!value_or) return std::unexpected(std::move(value_or.error()));
    mir::Builder at_block = at.Builder();
    return BuildWatchedValue(
        unit, at_block, edge, at_block.Add(*std::move(value_or)));
  };
  diag::Result<mir::ExprId> now = [&]() -> diag::Result<mir::ExprId> {
    const std::optional<mir::LocalId> reported_to = evaluation.ReportingTo();
    if (!reported_to.has_value()) {
      return watched_part(evaluation);
    }
    ReportCells(lowerer, evaluation, *reported_to, cells);
    return EvaluatedReporting(
        lowerer.Owner(), evaluation, *reported_to, watched_part);
  }();
  if (!now) return std::unexpected(std::move(now.error()));
  const mir::TypeId type = evaluation.current_block->exprs.Get(*now).type;
  // A handle is watched for which object it names (LRM 9.4.2), and the watch
  // keeps that as a weak reference, so that watching an object does not keep
  // it (LRM 8.29): one that expires has changed into whatever is read next.
  if (const auto* handle =
          unit.types.Get(type).template As<mir::ManagedRefType>();
      handle != nullptr && !support::IsAnEdge(edge)) {
    const mir::TypeId weak = unit.types.Intern(
        mir::Type{mir::LibraryType{
            .decl = support::LibraryDecl::kWeakReference,
            .args = {handle->pointee}}});
    return EntryReading{
        .watches = cells,
        .now = *now,
        .kept_first = block.Add(BuildDefaultValueExpr(unit, block, weak)),
        .kept_of =
            [weak](mir::Builder at, mir::ExprId value) {
              return at.Add(
                  mir::MakeCallExpr(
                      mir::Direct{
                          .target = support::BuiltinFn::kWeakDowngrade,
                          .receiver = value},
                      {}, weak));
            },
        .occurred_between =
            [unit = &unit, weak, type](
                mir::Builder at, mir::LocalId before, mir::LocalId now) {
              const mir::ExprId kept = at.ReadLocal(before, weak);
              const mir::ExprId current = at.ReadLocal(now, type);
              return BuildConditionNot(
                  *unit, at,
                  at.Add(
                      mir::MakeCallExpr(
                          mir::Direct{
                              .target = support::BuiltinFn::kWeakRefersTo,
                              .receiver = kept},
                          {current}, unit->builtins.machine_bool)));
            },
    };
  }
  return EntryReading{
      .watches = cells,
      .now = *now,
      .kept_first = block.Add(BuildDefaultValueExpr(unit, block, type)),
      .kept_of = kKeepsTheValue,
      .occurred_between =
          [unit = &unit, edge, type](
              mir::Builder at, mir::LocalId before, mir::LocalId now) {
            return BuildEventOccurred(*unit, at, edge, before, now, type);
          },
  };
}

// An event's reading: how many times the object the event named where the
// control was reached has been triggered, which moves with each trigger (LRM
// 15.5.2). The event is evaluated once, there, and the closure holds a share
// of what it named, so the object lasts as long as the wait does (LRM
// 15.5.5.2) and an assignment to the event afterwards reaches only a later
// wait (LRM 15.5.5.1). Where the waiting process decides the wait, reading the
// count states the object in the report, so the wait is put on it.
auto ReadingOfHeldEvent(
    UnitLowerer& unit_lowerer, const WalkFrame& frame, ClosureBuilder& closure,
    const WalkFrame& evaluation, mir::ExprId event) -> EntryReading {
  auto& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();
  const mir::LocalId handle = DeclareLocal(frame, event);
  const BodyBindingRef held = SnapshotBindingIntoClosure(
      unit_lowerer, frame, closure,
      block.ReadLocal(handle, unit.builtins.event));
  mir::Builder body = closure.Body();
  const mir::TypeId count = unit.builtins.machine_int64;
  const mir::ExprId receiver =
      body.Add(closure.Bindings().MakeBindingPlace(held, body));
  const mir::ExprId report = BuildReportHandedOn(unit, evaluation);
  return EntryReading{
      .watches = HeldEvent{.handle = handle},
      .now = body.Add(
          mir::MakeCallExpr(
              mir::Direct{
                  .target = support::BuiltinFn::kEventOccurrences,
                  .receiver = receiver},
              {report}, count)),
      .kept_first = mir::BuildMachineIntLiteral(unit, block, 0),
      .kept_of = kKeepsTheValue,
      .occurred_between =
          [unit = &unit, count](
              mir::Builder at, mir::LocalId before, mir::LocalId now) {
            const mir::ExprId lhs = at.ReadLocal(now, count);
            const mir::ExprId rhs = at.ReadLocal(before, count);
            return at.Add(
                mir::MakeBinary(
                    *unit, at.Body(), mir::BinaryOp::kInequality, lhs, rhs,
                    unit->builtins.machine_bool));
          },
  };
}

template <ExprLowerer Lowerer>
auto ReadingOfNamedEventTrigger(
    Lowerer& lowerer, const WalkFrame& frame, ClosureBuilder& closure,
    const WalkFrame& evaluation, const hir::NamedEventTrigger& trigger)
    -> diag::Result<EntryReading> {
  auto event_or =
      lowerer.LowerExpr(lowerer.HirExprs().Get(trigger.event), frame);
  if (!event_or) return std::unexpected(std::move(event_or.error()));
  return ReadingOfHeldEvent(
      lowerer.Owner(), frame, closure, evaluation,
      frame.Builder().Add(*std::move(event_or)));
}

// One entry of an event control, armed where its wait is built: what its leaves
// watch, and the observation it is watched through (LRM 9.4.2), which every
// leaf of the entry names, since what is being watched for is one thing.
struct ArmedEntry {
  EntryWatches watches;
  mir::LocalId observation;
};

// Reads an entry's occurrence, in the closure that watches it and that
// closure's evaluation frame.
using OccurrenceReader = std::function<diag::Result<EntryReading>(
    ClosureBuilder& closure, const WalkFrame& evaluation)>;

// The watch of an occurrence `read` reads, as a closure built in `frame`'s
// block, and what the leaves watching for it watch.
struct OccurrenceWatch {
  EntryWatches watches;
  mir::ExprId closure;
};

// The watch keeps what it last read, and is asked either to arm -- to take
// what it reads now as that -- or whether an occurrence happened between what
// it keeps and what it reads now; either way what it read becomes what it
// keeps. It compares as what it reads does, so the runtime asking it knows no
// type.
//
// Each evaluation is `evaluated_as`: where the waiting process decides the
// wait, one that states what it reaches in a report of `frame`'s body.
template <ExprLowerer Lowerer>
auto BuildOccurrenceWatch(
    Lowerer& lowerer, const WalkFrame& frame, const OccurrenceReader& read,
    const EvaluationContext& evaluated_as) -> diag::Result<OccurrenceWatch> {
  auto& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();

  ClosureBuilder closure(unit, frame, support::ClosureKind::kFnMut);
  const mir::LocalId arming = closure.AddParam(unit.builtins.machine_bool);
  const WalkFrame evaluation =
      ClosureFrameWithin(lowerer.Owner(), frame, closure, evaluated_as);
  auto reading = read(closure, evaluation);
  if (!reading) return std::unexpected(std::move(reading.error()));
  mir::Builder body = closure.Body();
  const mir::TypeId watched = body.Get(reading->now).type;

  const BodyBindingRef previous = SnapshotBindingIntoClosure(
      lowerer.Owner(), frame, closure, reading->kept_first);
  const mir::LocalId now = DeclareLocal(evaluation, reading->now);
  const mir::LocalId before = DeclareLocal(
      evaluation,
      body.Add(closure.Bindings().MakeBindingPlace(previous, body)));
  const mir::LocalId occurred = DeclareLocal(
      evaluation,
      body.Add(
          mir::Expr{
              .data =
                  mir::ConditionalExpr{
                      .condition =
                          body.ReadLocal(arming, unit.builtins.machine_bool),
                      .then_value = BuildMachineBool(unit, body, false),
                      .else_value =
                          reading->occurred_between(body, before, now)},
              .type = unit.builtins.machine_bool}));
  const mir::ExprId kept_place =
      body.Add(closure.Bindings().MakeBindingPlace(previous, body));
  const mir::ExprId kept_value =
      reading->kept_of(body, body.ReadLocal(now, watched));
  body.AppendStmt(
      mir::ExprStmt{
          .expr = body.Add(
              mir::MakeAssignExpr(unit.builtins, kept_place, kept_value))});

  return OccurrenceWatch{
      .watches = reading->watches,
      .closure = BuildKeptClosure(
          unit, block,
          closure.Build(body.ReadLocal(occurred, unit.builtins.machine_bool)))};
}

// Arms an entry whose occurrence `read` reads, evaluated as `evaluated_as`
// says. Its observation holds the entry's watch and, where the source wrote
// one, its `iff` qualifier `condition`.
template <ExprLowerer Lowerer>
auto ArmOccurrence(
    Lowerer& lowerer, WalkFrame frame, const OccurrenceReader& read,
    std::optional<hir::ExprId> condition, const EvaluationContext& evaluated_as)
    -> diag::Result<ArmedEntry> {
  auto& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  auto watch = BuildOccurrenceWatch(lowerer, frame, read, evaluated_as);
  if (!watch) return std::unexpected(std::move(watch.error()));
  std::vector<mir::ExprId> arguments{watch->closure};
  support::BuiltinFn observation = support::BuiltinFn::kObservationOfWatch;
  if (condition.has_value()) {
    auto qualifier = BuildConditionClosure(lowerer, frame, block, *condition);
    if (!qualifier) return std::unexpected(std::move(qualifier.error()));
    arguments.push_back(*qualifier);
    observation = support::BuiltinFn::kObservationOfWatchQualified;
  }
  return ArmedEntry{
      .watches = watch->watches,
      .observation = DeclareObservation(
          unit, frame, block, observation, std::move(arguments))};
}

// Arms `entry`, an entry of an event control the source wrote.
template <ExprLowerer Lowerer>
auto ArmEntry(
    Lowerer& lowerer, WalkFrame frame, const hir::EventEntry& entry,
    const EvaluationContext& evaluated_as) -> diag::Result<ArmedEntry> {
  return ArmOccurrence(
      lowerer, frame,
      [&](ClosureBuilder& closure,
          const WalkFrame& evaluation) -> diag::Result<EntryReading> {
        return std::visit(
            Overloaded{
                [&](const hir::ValueChange& change) {
                  return ReadingOfValueChange(
                      lowerer, frame, evaluation, change.signal, change.edge,
                      change.cells);
                },
                [&](const hir::NamedEventTrigger& trigger) {
                  return ReadingOfNamedEventTrigger(
                      lowerer, frame, closure, evaluation, trigger);
                }},
            entry.occurrence);
      },
      entry.condition, evaluated_as);
}

// LRM 9.4.1 `#N`. The wait is built at the stop by a free-function call whose
// argument vector states the runtime handle, the amount of time the design
// asked to wait, and the enclosing scope's time unit and precision powers (LRM
// 3.14.2); the runtime rounds that amount to the scope's precision (LRM
// 3.14.1) and scales it to the design-global tick (LRM 3.14.3). The amount is
// evaluated here, where the statement is reached, so a later write to anything
// it read does not reach a wait already under way. The front end has already
// refused an amount that is neither integral nor real (a delay expression must
// be numeric), so the two entries the amount's type picks between are the
// whole of what arrives.
auto BuildDelayWaitStmt(
    ProcessLowerer& process, WalkFrame frame, mir::Builder block,
    const hir::DelayControl& d) -> diag::Result<mir::Stmt> {
  auto& unit = process.Owner().Unit();
  auto duration_or =
      process.LowerExpr(process.HirBody().exprs.Get(d.duration), frame);
  if (!duration_or) return std::unexpected(std::move(duration_or.error()));
  DelayRead read = ReadDelayAmount(
      unit, block, block.Add(*std::move(duration_or)), process.Resolution(),
      {.integral = support::BuiltinFn::kDelay,
       .real = support::BuiltinFn::kDelayReal});
  read.operands.insert(
      read.operands.begin(),
      block.Add(BuildCurrentRuntimeCallExpr(process.Owner().Unit())));
  const mir::ExprId wait_id = block.Add(
      mir::MakeCallExpr(
          mir::Direct{.target = read.entry}, std::move(read.operands),
          mir::WaitBuiltBy(unit.types, read.entry)));
  return BuildStopStmt(
      process.Owner(), frame.WithBlock(&block.Body()), wait_id);
}

// The expressions an event control evaluates when what it watches moves: what
// each value change watches, and the qualifier gating each entry where the
// source wrote one (LRM 9.4.2, 9.4.2.3). An event is evaluated where the
// control is reached and not again (LRM 15.5.1, 15.5.5.1), so its qualifier is
// the whole of what its entry evaluates then.
auto EvaluatedBy(const hir::EventControl& ec) -> std::vector<hir::ExprId> {
  std::vector<hir::ExprId> evaluated;
  for (const hir::EventEntry& entry : ec.entries) {
    std::visit(
        Overloaded{
            [&](const hir::ValueChange& change) {
              evaluated.push_back(change.signal);
            },
            [](const hir::NamedEventTrigger&) {}},
        entry.occurrence);
    if (entry.condition.has_value()) {
      evaluated.push_back(*entry.condition);
    }
  }
  return evaluated;
}

// Who evaluates an event control's expressions when what it watches changes,
// which is the one question that separates the two ways an event control is
// built. The waiting process does (LRM 4.5), and that is what the control
// means. Where every one of them only reads storage, the change may evaluate
// them where it happens instead: a schedule LRM 4.7 permits, which nothing
// such an evaluation does can tell from the process evaluating them, and which
// spares resuming the process to learn that a change was no event.
auto ChangeDecides(
    const base::Arena<hir::Expr, hir::ExprId>& exprs,
    std::span<const hir::ExprId> evaluated) -> bool {
  return std::ranges::all_of(evaluated, [&](hir::ExprId expr) {
    return hir::ReadsStorageOnly(exprs, expr);
  });
}

// `entry` acting on the observation `observation` holds, answering `type`.
auto ObservationCall(
    const mir::CompilationUnit& unit, mir::Builder block,
    support::BuiltinFn entry, mir::LocalId observation, mir::TypeId type)
    -> mir::ExprId {
  const mir::ExprId held =
      block.LocalPlace(observation, unit.builtins.observation);
  return block.Add(
      mir::MakeCallExpr(
          mir::Direct{.target = entry, .receiver = held}, {}, type));
}

// `while (none of observations fires) { waiting }`: the waiting process asks
// each observation after every candidacy, evaluating it there (LRM 4.5). Each
// answers one or zero, so their union is nonzero exactly where one of them
// fired; every one is asked, since each is a part of one event expression and
// each moves what it measures from.
auto WaitUntilOneFires(
    const mir::CompilationUnit& unit, mir::Builder block,
    std::span<const mir::LocalId> observations, mir::Block waiting)
    -> mir::Stmt {
  const auto fires = [&](mir::LocalId observation) {
    return ObservationCall(
        unit, block, support::BuiltinFn::kObservationFires, observation,
        unit.builtins.machine_int64);
  };
  mir::ExprId fired = fires(observations.front());
  for (const mir::LocalId observation : observations.subspan(1)) {
    fired = block.Add(
        mir::MakeBinary(
            unit, block.Body(), mir::BinaryOp::kBitwiseOr, fired,
            fires(observation), unit.builtins.machine_int64));
  }
  const mir::ExprId none = block.Add(
      mir::MakeBinary(
          unit, block.Body(), mir::BinaryOp::kEquality, fired,
          mir::BuildMachineIntLiteral(unit, block, 0),
          unit.builtins.machine_bool));
  return mir::Stmt{
      .label = std::nullopt,
      .data = mir::WhileStmt{
          .condition = none, .scope = block.AddScope(std::move(waiting))}};
}

// `elements`, each built in `block` from one local, as a machine array of
// `element` -- the form a span crosses into a runtime entry as.
auto LocalsAsArray(
    mir::CompilationUnit& unit, mir::Builder block, mir::TypeId element,
    std::span<const mir::LocalId> locals, const auto& element_of)
    -> mir::ExprId {
  std::vector<mir::ExprId> parts;
  parts.reserve(locals.size());
  for (const mir::LocalId local : locals) {
    parts.push_back(element_of(local));
  }
  return block.Add(
      mir::Expr{
          .data = mir::CompositeExpr{.parts = std::move(parts)},
          .type = mir::MachineArrayOf(unit.types, element, locals.size())});
}

// The reports `count` waited evaluations state into, nothing stated yet, and
// the wait `maker` builds on what they reach, which watches nothing until a
// stop has it watch: each declared where `frame` reuses a wait, so a stop
// reached again takes no storage once it has watched the most places it ever
// does, and in `outer` where a statement the source wrote stops once.
struct HeldRecollectingWait {
  std::vector<mir::LocalId> reports;
  HeldWait wait;
};
auto HoldRecollectingWait(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    mir::Builder outer, support::BuiltinFn maker, std::size_t count)
    -> HeldRecollectingWait {
  mir::Builder held = ReusedWaitBlock(frame, outer).value_or(outer);
  const WalkFrame held_frame = frame.WithBlock(&held.Body());
  std::vector<mir::LocalId> reports;
  reports.reserve(count);
  for (std::size_t i = 0; i < count; ++i) {
    reports.push_back(DeclareReport(
        unit, held_frame,
        support::BuiltinFn::kAccessReportForWaitedEvaluation));
  }
  const mir::TypeId wait_type = mir::WaitBuiltBy(unit.types, maker);
  const mir::LocalId wait = DeclareLocal(
      held_frame,
      held.Add(mir::MakeCallExpr(mir::Direct{.target = maker}, {}, wait_type)));
  return HeldRecollectingWait{
      .reports = std::move(reports),
      .wait = HeldWait{.local = wait, .type = wait_type}};
}

// Appends `body` to `outer`, after which every report of `reports` is emptied
// on every way out, so nothing the last evaluation reached is held past the
// statement that waited on it -- an object it was handed whole among them,
// which a weak reference could otherwise still reach (LRM 8.30).
void AppendLettingReportsGo(
    const mir::CompilationUnit& unit, mir::Builder outer,
    std::span<const mir::LocalId> reports, mir::Block body) {
  mir::Block cleanup;
  mir::Builder cleanup_builder = outer.Into(cleanup);
  for (const mir::LocalId report : reports) {
    cleanup_builder.AppendStmt(
        mir::ExprStmt{
            .expr = BuildReportCall(
                unit, cleanup_builder, report,
                support::BuiltinFn::kAccessReportClear, {},
                unit.builtins.void_type)});
  }
  outer.AppendFinally(std::move(body), std::move(cleanup));
}

// An event control its process decides (LRM 4.5, 9.4.2): a change to anything
// an evaluation reached resumes the process, which evaluates every expression
// of the control once more -- learning whether that was an event and what each
// reaches now -- and waits again on what they reached where it was not. The
// first evaluation is made before any wait and gives what later ones are
// measured from, so it is no event.
template <ExprLowerer Lowerer>
auto BuildProcessDecidedEventWaitStmt(
    Lowerer& lowerer, WalkFrame frame, mir::Builder block,
    const hir::EventControl& ec) -> diag::Result<mir::Stmt> {
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Block outer;
  mir::Builder outer_builder = block.Into(outer);
  const HeldRecollectingWait held = HoldRecollectingWait(
      unit, frame.WithBlock(&outer), outer_builder,
      support::BuiltinFn::kWaitRecollecting, ec.entries.size());

  // The observations are made where the control is reached, since each
  // evaluates what it watches there -- a held event among them -- and end
  // with the statement.
  mir::Block own;
  mir::Builder own_builder = block.Into(own);
  const WalkFrame own_frame = frame.WithBlock(&own);
  std::vector<mir::LocalId> observations;
  observations.reserve(ec.entries.size());
  for (std::size_t i = 0; i < ec.entries.size(); ++i) {
    auto armed = ArmEntry(
        lowerer, own_frame, ec.entries[i],
        ReportingEvaluation{.report = held.reports[i]});
    if (!armed) return std::unexpected(std::move(armed.error()));
    observations.push_back(armed->observation);
  }

  mir::Block waiting;
  mir::Builder waiting_builder = frame.Builder().Into(waiting);
  const mir::ExprId reports_id = LocalsAsArray(
      unit, waiting_builder, unit.builtins.access_report_ptr, held.reports,
      [&](mir::LocalId report) {
        return waiting_builder.ReadLocal(
            report, unit.builtins.access_report_ptr);
      });
  const mir::TypeId observation_ptr = unit.types.Intern(
      mir::Type{mir::PointerType{
          .pointee = unit.builtins.observation,
          .ownership = mir::PointerOwnership::kBorrowed,
          .mutability = support::Mutability::kReadOnly}});
  const mir::ExprId observations_id = LocalsAsArray(
      unit, waiting_builder, observation_ptr, observations,
      [&](mir::LocalId observation) {
        return waiting_builder.Add(
            mir::MakeAddressOfExpr(
                waiting_builder.LocalPlace(
                    observation, unit.builtins.observation),
                observation_ptr));
      });
  waiting_builder.AppendStmt(
      mir::ExprStmt{
          .expr = waiting_builder.Add(
              mir::MakeCallExpr(
                  mir::Direct{
                      .target = support::BuiltinFn::kWaitRecollectingWatch,
                      .receiver = waiting_builder.LocalPlace(
                          held.wait.local, held.wait.type)},
                  {reports_id, observations_id}, unit.builtins.void_type))});
  waiting_builder.AppendStmt(
      BuildParkStmt(lowerer.Owner(), waiting_builder, held.wait));
  own_builder.AppendStmt(
      WaitUntilOneFires(unit, own_builder, observations, std::move(waiting)));
  AppendLettingReportsGo(unit, outer_builder, held.reports, std::move(own));
  return mir::Stmt{
      .label = std::nullopt,
      .data = mir::BlockStmt{.scope = block.AddScope(std::move(outer))}};
}

// An event control a change decides (LRM 4.7, 9.4.2): one wait, built where
// everything it watches and `evaluated` -- the expressions its observations
// evaluate at the change -- exists, each leaf watching for what the
// observation of its entry decides.
template <ExprLowerer Lowerer>
auto BuildChangeDecidedEventWaitStmt(
    Lowerer& lowerer, WalkFrame frame, mir::Builder block,
    const hir::EventControl& ec, std::span<const hir::ExprId> evaluated)
    -> diag::Result<mir::Stmt> {
  std::vector<hir::StaticPrefix> cells;
  bool evaluates_where_reached = false;
  for (const hir::EventEntry& entry : ec.entries) {
    std::visit(
        Overloaded{
            [&](const hir::ValueChange& change) {
              cells.insert(
                  cells.end(), change.cells.begin(), change.cells.end());
            },
            [&](const hir::NamedEventTrigger&) {
              evaluates_where_reached = true;
            }},
        entry.occurrence);
  }
  return BuildStopAtWait(
      frame, block, cells, lowerer.HirExprs(), evaluated,
      evaluates_where_reached,
      [&](mir::Builder storage, mir::Builder stop) -> diag::Result<mir::Stmt> {
        auto leaves =
            BuildEventLeaves(lowerer, frame.WithBlock(&storage.Body()), ec);
        if (!leaves) return std::unexpected(std::move(leaves.error()));
        return BuildWaitOnStmt(storage, stop, frame, lowerer, *leaves);
      });
}

// The edge the leaf of an entry waiting for `change` waits for: where the
// entry's operand is the one part the entry reads, the entry's own, which is
// an edge of that part's least significant bit (LRM 9.4.2); otherwise any
// change, the entry's observation deciding what an edge of its operand is.
auto EdgeOfItsPart(
    const base::Arena<hir::Expr, hir::ExprId>& exprs,
    const hir::ValueChange& change) -> support::EventEdge {
  if (change.cells.size() != 1) {
    return support::EventEdge::kAnyChange;
  }
  const hir::StaticPrefix& cell = change.cells.front();
  const bool operand_is_the_part = std::visit(
      Overloaded{
          [&](const hir::WholeCell&) {
            return CellNamedWhole(exprs.Get(change.signal)) == cell.cell;
          },
          [&](const hir::PrefixSelect& select) {
            return select.prefix == change.signal;
          }},
      cell.part);
  return operand_is_the_part ? change.edge : support::EventEdge::kAnyChange;
}

}  // namespace

// LRM 15.5.1: triggering reaches RuntimeEffects to wake what waits on the
// object the event names. The engine handle rides after the event, the way
// every runtime effect threads it.
auto BuildTriggerCallExpr(
    UnitLowerer& unit_lowerer, mir::Builder block, mir::ExprId event_id)
    -> mir::Expr {
  const mir::ExprId runtime_id =
      block.Add(BuildCurrentRuntimeCallExpr(unit_lowerer.Unit()));
  return mir::Expr{
      .data =
          mir::CallExpr{
              .callee =
                  mir::Direct{
                      .target = support::BuiltinFn::kTrigger,
                      .receiver = event_id},
              .arguments = {runtime_id},
          },
      .type = unit_lowerer.Unit().builtins.void_type};
}

template <ExprLowerer Lowerer>
auto BuildEventObjectWaitStmt(
    Lowerer& lowerer, WalkFrame frame, mir::Builder block, mir::ExprId event)
    -> diag::Result<mir::Stmt> {
  auto armed = ArmOccurrence(
      lowerer, frame,
      [&](ClosureBuilder& closure,
          const WalkFrame& evaluation) -> diag::Result<EntryReading> {
        return ReadingOfHeldEvent(
            lowerer.Owner(), frame, closure, evaluation, event);
      },
      std::nullopt, PotentiallyEvaluated{});
  if (!armed) return std::unexpected(std::move(armed.error()));
  const std::array leaves{ObservedLeaf{
      .watched = std::get<HeldEvent>(armed->watches),
      .observation = armed->observation}};
  return BuildWaitOnStmt(block, block, frame, lowerer, leaves);
}

template auto BuildEventObjectWaitStmt(
    ProcessLowerer&, WalkFrame, mir::Builder, mir::ExprId)
    -> diag::Result<mir::Stmt>;
template auto BuildEventObjectWaitStmt(
    const StructuralScopeLowerer&, WalkFrame, mir::Builder, mir::ExprId)
    -> diag::Result<mir::Stmt>;

auto ChangeDecides(
    const base::Arena<hir::Expr, hir::ExprId>& exprs,
    const hir::EventControl& ec) -> bool {
  return ChangeDecides(exprs, EvaluatedBy(ec));
}

template <ExprLowerer Lowerer>
auto BuildEventLeaves(
    Lowerer& lowerer, const WalkFrame& frame, const hir::EventControl& ec)
    -> diag::Result<std::vector<ObservedLeaf>> {
  std::vector<ObservedLeaf> leaves;
  for (const hir::EventEntry& entry : ec.entries) {
    const support::EventEdge edge = std::visit(
        Overloaded{
            [&](const hir::ValueChange& change) {
              return EdgeOfItsPart(lowerer.HirExprs(), change);
            },
            [](const hir::NamedEventTrigger&) {
              return support::EventEdge::kAnyChange;
            }},
        entry.occurrence);
    // A write finds an edge of the one part an entry reads from what its bit
    // held before and after (LRM 9.4.2), so an entry on such an edge with no
    // qualifier has nothing left to decide, and holds nothing to decide it.
    auto armed = std::visit(
        Overloaded{
            [&](const hir::ValueChange& change) -> diag::Result<ArmedEntry> {
              if (support::IsAnEdge(edge) && !entry.condition.has_value()) {
                return ArmedEntry{
                    .watches = std::span(change.cells),
                    .observation = DeclareObservation(
                        lowerer.Owner().Unit(), frame, frame.Builder(),
                        support::BuiltinFn::kObservationOnReaching, {})};
              }
              return ArmEntry(lowerer, frame, entry, PotentiallyEvaluated{});
            },
            [&](const hir::NamedEventTrigger&) -> diag::Result<ArmedEntry> {
              return ArmEntry(lowerer, frame, entry, PotentiallyEvaluated{});
            }},
        entry.occurrence);
    if (!armed) return std::unexpected(std::move(armed.error()));
    std::visit(
        Overloaded{
            [&](std::span<const hir::StaticPrefix> cells) {
              for (const hir::StaticPrefix& cell : cells) {
                leaves.push_back(
                    ObservedLeaf{
                        .watched = cell,
                        .observation = armed->observation,
                        .edge = edge});
              }
            },
            [&](const HeldEvent& event) {
              leaves.push_back(
                  ObservedLeaf{
                      .watched = event, .observation = armed->observation});
            }},
        armed->watches);
  }
  return leaves;
}

template auto BuildEventLeaves(
    ProcessLowerer&, const WalkFrame&, const hir::EventControl&)
    -> diag::Result<std::vector<ObservedLeaf>>;
template auto BuildEventLeaves(
    const StructuralScopeLowerer&, const WalkFrame&, const hir::EventControl&)
    -> diag::Result<std::vector<ObservedLeaf>>;

template <ExprLowerer Lowerer>
auto DeclarePartObservation(
    Lowerer& lowerer, const WalkFrame& frame, hir::ExprId part)
    -> diag::Result<mir::LocalId> {
  auto watch = BuildOccurrenceWatch(
      lowerer, frame,
      [&](ClosureBuilder&,
          const WalkFrame& evaluation) -> diag::Result<EntryReading> {
        return ReadingOfValueChange(
            lowerer, frame, evaluation, part, support::EventEdge::kAnyChange,
            {});
      },
      PotentiallyEvaluated{});
  if (!watch) return std::unexpected(std::move(watch.error()));
  return DeclareObservation(
      lowerer.Owner().Unit(), frame, frame.Builder(),
      support::BuiltinFn::kObservationOfPart, {watch->closure});
}

template auto DeclarePartObservation(
    ProcessLowerer&, const WalkFrame&, hir::ExprId)
    -> diag::Result<mir::LocalId>;
template auto DeclarePartObservation(
    const StructuralScopeLowerer&, const WalkFrame&, hir::ExprId)
    -> diag::Result<mir::LocalId>;

template <ExprLowerer Lowerer>
auto BuildEventWaitStmt(
    Lowerer& lowerer, WalkFrame frame, mir::Builder block,
    const hir::EventControl& ec) -> diag::Result<mir::Stmt> {
  const std::vector<hir::ExprId> evaluated = EvaluatedBy(ec);
  if (ChangeDecides(lowerer.HirExprs(), evaluated)) {
    return BuildChangeDecidedEventWaitStmt(
        lowerer, frame, block, ec, evaluated);
  }
  return BuildProcessDecidedEventWaitStmt(lowerer, frame, block, ec);
}

template auto BuildEventWaitStmt(
    ProcessLowerer&, WalkFrame, mir::Builder, const hir::EventControl&)
    -> diag::Result<mir::Stmt>;
template auto BuildEventWaitStmt(
    const StructuralScopeLowerer&, WalkFrame, mir::Builder,
    const hir::EventControl&) -> diag::Result<mir::Stmt>;

namespace {

// LRM 15.5.3: whether the object the event value `event` names has been
// triggered in this time step, in `frame`'s block.
auto BuildTriggeredCallExpr(
    const mir::CompilationUnit& unit, const WalkFrame& frame, mir::ExprId event)
    -> mir::ExprId {
  mir::Builder block = frame.Builder();
  return block.Add(BuildBuiltinMethodCall(
      unit, block, support::BuiltinFn::kTriggered, event,
      {BuildReportHandedOn(unit, frame)}, unit.builtins.bit1));
}

// How many occurrences of an event a count of `count` waits out when it is
// counted from this time step's occurrence where `occurred`, a value whether
// the event has been triggered in this time step, says there was one, and from
// the next otherwise (LRM 14.11, 14.16): `count` either way, except that a
// count of none then waits for that next one. A machine integer, in the block
// `frame` writes.
auto BuildCyclesWaited(
    const mir::CompilationUnit& unit, const WalkFrame& frame, mir::ExprId count,
    mir::ExprId occurred) -> mir::ExprId {
  mir::Builder block = frame.Builder();
  const mir::TypeId machine = unit.builtins.machine_int64;
  const mir::LocalId waits = DeclareLocal(
      frame, BuildToInt64Call(
                 unit, block,
                 ConvertToType(unit, block, count, unit.builtins.int_type)));
  // Both questions are asked here: none counted, and no occurrence yet in this
  // time step.
  const mir::ExprId none = mir::BuildMachineIntComparison(
      unit, block, mir::BinaryOp::kEquality, block.ReadLocal(waits, machine),
      mir::BuildMachineIntLiteral(unit, block, 0));
  const mir::ExprId not_yet =
      BuildConditionNot(unit, block, ReduceToCondition(unit, block, occurred));
  const std::array conditions{none, not_yet};
  const mir::ExprId waits_for_next = AllHold(unit, block, conditions);
  mir::Block next;
  mir::Builder next_block = block.Into(next);
  AssignLocal(
      unit, next_block, waits,
      mir::BuildMachineIntLiteral(unit, next_block, 1));
  block.AppendIfThen(waits_for_next, std::move(next));
  return block.ReadLocal(waits, machine);
}

// LRM 14.11 `##n`: the occurrences of the clocking block's event the count
// waits out, the event read once, where the delay is reached, both for whether
// it has occurred in this time step and for what is waited on.
auto BuildCycleDelayWaitStmt(
    ProcessLowerer& process, const WalkFrame& frame, mir::Builder block,
    const hir::CycleDelay& delay) -> diag::Result<mir::Stmt> {
  const mir::CompilationUnit& unit = process.Owner().Unit();
  const auto& exprs = process.HirBody().exprs;
  auto count = process.LowerExpr(exprs.Get(delay.count), frame);
  if (!count) return std::unexpected(std::move(count.error()));
  auto event = process.LowerExpr(exprs.Get(delay.event), frame);
  if (!event) return std::unexpected(std::move(event.error()));
  const mir::LocalId held = DeclareLocal(frame, block.Add(*std::move(event)));
  return BuildOccurrencesWaitStmt(
      process, frame, block.Add(*std::move(count)),
      [&](mir::Builder in, const WalkFrame&) {
        return in.ReadLocal(held, unit.builtins.event);
      });
}

}  // namespace

template <ExprLowerer Lowerer>
auto BuildOccurrencesWaitStmt(
    Lowerer& lowerer, const WalkFrame& frame, mir::ExprId count,
    const EventRead& event) -> diag::Result<mir::Stmt> {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  const mir::ExprId waits = BuildCyclesWaited(
      unit, frame, count,
      BuildTriggeredCallExpr(unit, frame, event(block, frame)));
  mir::Block each;
  mir::Builder each_block = block.Into(each);
  const WalkFrame each_frame = frame.WithBlock(&each);
  auto wait = BuildEventObjectWaitStmt(
      lowerer, each_frame, each_block, event(each_block, each_frame));
  if (!wait) return std::unexpected(std::move(wait.error()));
  each_block.AppendStmt(*std::move(wait));
  return BuildRepeatLoopStmt(
      unit, frame, waits,
      frame.bindings->DeclareAnonymous(unit.builtins.machine_int64),
      block.AddScope(std::move(each)));
}

template auto BuildOccurrencesWaitStmt(
    ProcessLowerer&, const WalkFrame&, mir::ExprId, const EventRead&)
    -> diag::Result<mir::Stmt>;
template auto BuildOccurrencesWaitStmt(
    const StructuralScopeLowerer&, const WalkFrame&, mir::ExprId,
    const EventRead&) -> diag::Result<mir::Stmt>;

auto LowerTimedStmt(
    ProcessLowerer& process, WalkFrame frame, std::optional<std::string> label,
    const hir::TimedStmt& t) -> diag::Result<mir::Stmt> {
  return LowerTimedWaitWrapper(
      process, frame, std::move(label), t.stmt,
      [&](mir::Builder block, WalkFrame inner) -> diag::Result<mir::Stmt> {
        return std::visit(
            Overloaded{
                [&](const hir::DelayControl& d) {
                  return BuildDelayWaitStmt(process, inner, block, d);
                },
                [&](const hir::EventControl& ec) {
                  return BuildEventWaitStmt(process, inner, block, ec);
                },
                // LRM 9.4.2.2 `@*`: the wait is sensitive to the variables the
                // controlled statement reads rather than to the value of an
                // expression, a change of any of them being the event.
                [&](const hir::ImplicitEventControl& ie) {
                  return BuildValueChangeWaitStmt(
                      block, inner, process, ie.sensitivity_list);
                },
                [&](const hir::CycleDelay& c) {
                  return BuildCycleDelayWaitStmt(process, inner, block, c);
                }},
            t.timing);
      });
}

// LRM 15.5.1 `-> e;` and `->> [ delay_or_event_control ] e;`. The nonblocking
// form is the trigger made a deferred effect, and like every one it reads what
// it needs where the statement is reached: the object the event names then is
// the one triggered where the effect lands, whatever the event names by then.
auto LowerEventTriggerStmt(
    ProcessLowerer& process, WalkFrame frame, std::optional<std::string> label,
    const hir::EventTriggerStmt& et) -> diag::Result<mir::Stmt> {
  mir::Builder block = frame.Builder();
  const hir::Expr& event_hir = process.HirBody().exprs.Get(et.event);

  auto effect_or = std::visit(
      Overloaded{
          [&](const hir::ImmediateEffect&) -> diag::Result<mir::Expr> {
            auto event_or = process.LowerAsPlace(event_hir, frame);
            if (!event_or) return std::unexpected(std::move(event_or.error()));
            return BuildTriggerCallExpr(
                process.Owner(), block, block.Add(*std::move(event_or)));
          },
          [&](const hir::NonBlockingEffect& deferred)
              -> diag::Result<mir::Expr> {
            return BuildDeferredEffect(
                process, frame, deferred.control,
                [&](ClosureBuilder& closure) -> diag::Result<mir::ExprId> {
                  auto event_or = process.LowerExpr(event_hir, frame);
                  if (!event_or) {
                    return std::unexpected(std::move(event_or.error()));
                  }
                  const BodyBindingRef held = SnapshotBindingIntoClosure(
                      process.Owner(), frame, closure,
                      block.Add(*std::move(event_or)));
                  return closure.Body().Add(closure.Bindings().MakeBindingPlace(
                      held, closure.Body()));
                },
                [&](mir::Builder body, const mir::ExprId& event) {
                  body.AppendStmt(
                      mir::ExprStmt{
                          .expr = body.Add(BuildTriggerCallExpr(
                              process.Owner(), body, event))});
                });
          }},
      et.timing);
  if (!effect_or) return std::unexpected(std::move(effect_or.error()));
  return mir::Stmt{
      .label = std::move(label),
      .data = mir::ExprStmt{.expr = block.Add(*std::move(effect_or))}};
}

// LRM 9.4.3 `wait (cond) body`.
auto LowerWaitStmt(
    ProcessLowerer& process, WalkFrame frame, std::optional<std::string> label,
    const hir::WaitStmt& w) -> diag::Result<mir::Stmt> {
  const hir::ProceduralBody& hir_proc = process.HirBody();
  mir::CompilationUnit& unit = process.Owner().Unit();
  mir::Block wrapper;
  mir::Builder wrapper_builder = frame.Builder().Into(wrapper);
  const WalkFrame wrapper_frame = frame.WithBlock(&wrapper);

  // The loop is what reads the condition, so what this waits for is the loop
  // getting to read it again -- which is also the rule LRM 9.7 gives a `wait`
  // that is started after being stopped, and why it is not the wait an event
  // control makes over the same reads. Each test states what it reached, and
  // the loop has the wait watch that.
  const HeldRecollectingWait held = HoldRecollectingWait(
      unit, wrapper_frame, wrapper_builder, support::BuiltinFn::kWaitUntil, 1);
  const mir::LocalId report = held.reports.front();
  mir::Block loop;
  mir::Builder loop_builder = wrapper_builder.Into(loop);
  const WalkFrame loop_frame = frame.WithBlock(&loop);

  // The loop runs while the condition is not true, and "not true" is decided
  // after the condition has been reduced to a predicate, never before. A
  // four-state `!` answers unknown for an unknown operand, and reducing that
  // answer yields false -- so negating first would run no iteration at all for
  // exactly the condition LRM 9.4.3 says must block.
  BlockBuilder test(loop_frame);
  const WalkFrame test_frame =
      test.Frame().WithEvaluationContext(ReportingEvaluation{.report = report});
  ReportCells(process, test_frame, report, w.cells);
  auto cond_id = EvaluatedReporting(
      process.Owner(), test_frame, report,
      [&](const WalkFrame& at) -> diag::Result<mir::ExprId> {
        auto cond_or = process.LowerExpr(hir_proc.exprs.Get(w.cond), at);
        if (!cond_or) return std::unexpected(std::move(cond_or.error()));
        return at.Builder().Add(*std::move(cond_or));
      });
  if (!cond_id) return std::unexpected(std::move(cond_id.error()));
  mir::Builder test_block = test.Body();
  const mir::ExprId not_yet = BuildConditionNot(
      unit, test_block, ReduceToCondition(unit, test_block, *cond_id));
  const mir::ExprId waiting_id = loop_builder.Add(test.Build(not_yet));

  mir::Block inner_block;
  mir::Builder inner_block_builder = test_block.Into(inner_block);
  const mir::ExprId reports_id = LocalsAsArray(
      unit, inner_block_builder, unit.builtins.access_report_ptr, held.reports,
      [&](mir::LocalId reported) {
        return inner_block_builder.ReadLocal(
            reported, unit.builtins.access_report_ptr);
      });
  inner_block_builder.AppendStmt(
      mir::ExprStmt{
          .expr = inner_block_builder.Add(
              mir::MakeCallExpr(
                  mir::Direct{
                      .target = support::BuiltinFn::kWaitUntilWatch,
                      .receiver = inner_block_builder.LocalPlace(
                          held.wait.local, held.wait.type)},
                  {reports_id}, unit.builtins.void_type))});
  inner_block_builder.AppendStmt(
      BuildParkStmt(process.Owner(), inner_block_builder, held.wait));

  const mir::BlockId inner_scope_id =
      loop_builder.AddScope(std::move(inner_block));

  loop_builder.AppendStmt(
      mir::WhileStmt{.condition = waiting_id, .scope = inner_scope_id});

  // Nothing the last test read is held while the body runs.
  AppendLettingReportsGo(unit, wrapper_builder, held.reports, std::move(loop));
  mir::Block whole;
  mir::Builder whole_builder(whole, frame.span);
  whole_builder.AppendStmt(
      mir::BlockStmt{.scope = whole_builder.AddScope(std::move(wrapper))});
  const hir::Stmt& body_hir = hir_proc.stmts.Get(w.body);
  auto body_or = process.LowerStmt(body_hir, frame.WithBlock(&whole));
  if (!body_or) {
    return std::unexpected(std::move(body_or.error()));
  }
  whole_builder.AppendStmt(*std::move(body_or));

  const mir::BlockId whole_scope_id =
      frame.Builder().AddScope(std::move(whole));

  return mir::Stmt{
      .label = std::move(label),
      .data = mir::BlockStmt{.scope = whole_scope_id}};
}

}  // namespace lyra::lowering::hir_to_mir
