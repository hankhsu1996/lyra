#include "lyra/lowering/hir_to_mir/sampled_history.hpp"

#include <algorithm>
#include <array>
#include <expected>
#include <functional>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/interface_member_access.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/clocking_event_processes.hpp"
#include "lyra/lowering/hir_to_mir/default_value.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/operators.hpp"
#include "lyra/lowering/hir_to_mir/expression/selects.hpp"
#include "lyra/lowering/hir_to_mir/kept_piece.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/sampled_places.hpp"
#include "lyra/lowering/hir_to_mir/select_position.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/sensitivity_wait.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_object_access.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/condition.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/integral_constant.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/value_operations.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/support/system_subroutine.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// Calls `visit` in each scope of the class `member` names, with that scope's
// frame and the member as that scope holds it.
void ForEachMemberOfEveryScope(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const MemberOfEveryScope& member,
    const std::function<void(const WalkFrame&, mir::ExprId)>& visit) {
  ForEachScopeOfClass(
      unit_lowerer, frame, member.scope_class,
      [&](const WalkFrame& at, mir::ExprId scope) {
        visit(
            at,
            at.Builder().Add(HeldMemberPlace(
                unit_lowerer, at, scope, member.scope_class, member.member)));
      });
}

// A value change function asks one of two questions (LRM 16.9.3). `$stable` and
// `$changed` ask whether the whole sampled value is the one the prior tick
// settled, under case equality so an x or a z compares as itself. `$rose` and
// `$fell` ask whether the least significant bit reached a particular value:
// it holds now and did not at the prior tick.
struct WholeValueComparison {
  hir::BinaryOp op;
};
struct BitReachedComparison {
  bool reached_one;
};
using ValueChangeComparison =
    std::variant<WholeValueComparison, BitReachedComparison>;

auto ComparisonOf(support::ValueChangeReading reading)
    -> ValueChangeComparison {
  switch (reading) {
    case support::ValueChangeReading::kUnchanged:
      return WholeValueComparison{.op = hir::BinaryOp::kCaseEquality};
    case support::ValueChangeReading::kChanged:
      return WholeValueComparison{.op = hir::BinaryOp::kCaseInequality};
    case support::ValueChangeReading::kRoseToOne:
      return BitReachedComparison{.reached_one = true};
    case support::ValueChangeReading::kFellToZero:
      return BitReachedComparison{.reached_one = false};
  }
  throw InternalError("ComparisonOf: unknown value change reading");
}

// How far back the sampled value function `call` reaches: `$past`'s tick
// count, which settles before the program runs and reads nothing as of any
// tick, and the most recent strictly prior tick for a value change function
// (LRM 16.9.3).
template <ExprLowerer Lowerer>
auto LowerTicksBack(Lowerer& lowerer, const WalkFrame& frame, hir::ExprId call)
    -> diag::Result<mir::Expr> {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  const auto& as_call =
      std::get<hir::CallExpr>(lowerer.HirExprs().Get(call).data);
  if (std::holds_alternative<hir::ValueChangeRef>(as_call.callee)) {
    return mir::MakeIntegralLiteral(
        unit, unit.builtins.int_type,
        mir::IntegralConstant{.value_words = {1}, .state_words = {}});
  }
  // How far back it reaches is an elaboration-time constant expression (LRM
  // 16.9.3), so a function it calls is a constant function call.
  return lowerer.LowerExpr(
      lowerer.HirExprs().Get(*as_call.arguments.at(1)),
      frame.WithReadsAsOf(ReadsAsOf::kNow)
          .WithPriorTicks({})
          .WithEvaluationContext(ConstantEvaluated{}));
}

// How far back `call` reaches, as the machine count an entry takes.
template <ExprLowerer Lowerer>
auto TicksBackCount(Lowerer& lowerer, const WalkFrame& frame, hir::ExprId call)
    -> diag::Result<mir::ExprId> {
  mir::Builder block = frame.Builder();
  auto back_or = LowerTicksBack(lowerer, frame, call);
  if (!back_or) return std::unexpected(std::move(back_or.error()));
  return mir::BuildToInt64Call(
      lowerer.Owner().Unit(), block, block.Add(*std::move(back_or)));
}

// The sampled value function among `lowerer`'s expressions that `call` is.
template <ExprLowerer Lowerer>
auto SampledCallIdOf(const Lowerer& lowerer, const hir::CallExpr& call)
    -> hir::ExprId {
  for (const hir::ExprId id : SampledValueCalls(lowerer.HirExprs())) {
    if (&std::get<hir::CallExpr>(lowerer.HirExprs().Get(id).data) == &call) {
      return id;
    }
  }
  throw InternalError(
      "SampledCallIdOf: a sampled value function is not among the expressions "
      "it is lowered with");
}

// The piece `kept` read through the sampled value function inside the operand
// that `kept` names first, which that function's history holds.
auto ReadThroughInner(const KeptPiece& kept) -> KeptPiece {
  return KeptPiece{
      .piece = kept.piece,
      .through = {kept.through.begin() + 1, kept.through.end()},
      .kept_as = kept.kept_as};
}

// The cell of the member a kept piece reaches through a virtual interface, on
// the instance the handle names where the piece is read.
template <ExprLowerer Lowerer>
auto HeldMemberCell(
    Lowerer& lowerer, const WalkFrame& frame, hir::ExprId piece,
    const MemberOfEveryScope& kept_member) -> diag::Result<mir::ExprId> {
  const auto& access = std::get<hir::InterfaceMemberAccessExpr>(
      lowerer.HirExprs().Get(piece).data);
  auto object = HeldInterfaceObject(lowerer, frame, access.instance);
  if (!object) return std::unexpected(std::move(object.error()));
  return frame.Builder().Add(HeldMemberPlace(
      lowerer.Owner(), frame, *object, kept_member.scope_class,
      kept_member.member));
}

template <ExprLowerer Lowerer>
auto PriorTickRead(
    Lowerer& lowerer, const WalkFrame& frame, hir::ExprId call,
    const KeptPiece& kept) -> diag::Result<mir::Expr>;

// The value a call made in `kept` at the tick the history of `call` names, or,
// where that many ticks have not happened, its default sampled value: the piece
// evaluated here over the defaults of what it reads, since a call is made as
// the expression is evaluated (LRM 16.5.1). `recorded` is where the history
// keeps the value.
template <ExprLowerer Lowerer>
auto RecordedOrMadeHere(
    Lowerer& lowerer, const WalkFrame& frame, hir::ExprId call,
    const KeptPiece& kept, mir::Expr recorded) -> diag::Result<mir::Expr> {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  auto happened_or = PriorTickRead(
      lowerer, frame, call,
      KeptPiece{
          .piece = SampledOperandOf(lowerer.HirExprs().Get(call)),
          .through = {},
          .kept_as = KeptTick{}});
  if (!happened_or) return std::unexpected(std::move(happened_or.error()));
  const mir::ExprId happened = mir::ReduceToCondition(
      unit, block,
      block.Add(block.AsValue(unit.types, *std::move(happened_or))));
  const mir::ExprId value =
      block.Add(block.AsValue(unit.types, std::move(recorded)));
  const mir::TypeId type = block.Get(value).type;

  std::vector<hir::ExprId> ticks = kept.through;
  ticks.insert(ticks.begin(), call);
  BlockBuilder made(frame);
  auto made_or = lowerer.LowerExpr(
      lowerer.HirExprs().Get(kept.piece),
      made.Frame().WithPriorTicks(ticks).WithDefaultSampledValue());
  if (!made_or) return std::unexpected(std::move(made_or.error()));
  const mir::ExprId default_value = made.Body().Add(*std::move(made_or));
  return mir::Expr{
      .data =
          mir::ConditionalExpr{
              .condition = happened,
              .then_value = value,
              .else_value = block.Add(made.Build(default_value))},
      .type = type};
}

// What the history of `call` holds of `kept` at the tick the call names,
// counting from 1 for the most recent (LRM 16.9.3): the piece's value, or what
// the member of the instance a virtual interface names now held then. The
// history answers with a reference to where it keeps that, so a read of a part
// of it reaches only that part, as a read of a sampled value does.
template <ExprLowerer Lowerer>
auto PriorTickRead(
    Lowerer& lowerer, const WalkFrame& frame, hir::ExprId call,
    const KeptPiece& kept) -> diag::Result<mir::Expr> {
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  const mir::ExprId cell =
      block.Add(lowerer.Histories().CellOf(unit, frame, call, kept));
  auto back_or = TicksBackCount(lowerer, frame, call);
  if (!back_or) return std::unexpected(std::move(back_or.error()));
  const mir::ExprId back = *back_or;
  const auto read_only = [&](mir::TypeId value) {
    return unit.types.Intern(
        mir::Type{mir::ReferenceType{
            .referent = value, .mutability = support::Mutability::kReadOnly}});
  };
  const auto at = [&](support::BuiltinFn entry, mir::TypeId value,
                      std::vector<mir::ExprId> arguments) {
    return mir::MakeDerefExpr(
        block.Add(
            mir::MakeCallExpr(
                mir::Direct{.target = entry, .receiver = cell},
                std::move(arguments), read_only(value))),
        value);
  };
  const auto value_at_tick = [&] {
    return at(
        support::BuiltinFn::kSampledHistoryAt,
        unit.types.Get(block.Get(cell).type).ValueType(), {back});
  };
  return std::visit(
      Overloaded{
          [&](const KeptAsValue& value) -> diag::Result<mir::Expr> {
            if (!value.makes_a_call) return value_at_tick();
            return RecordedOrMadeHere(
                lowerer, frame, call, kept, value_at_tick());
          },
          [&](const KeptTick&) -> diag::Result<mir::Expr> {
            return value_at_tick();
          },
          // The member the read names now, as the reference a history of
          // variables finds it by.
          [&](const MemberOfEveryScope& kept_member)
              -> diag::Result<mir::Expr> {
            auto member_or =
                HeldMemberCell(lowerer, frame, kept.piece, kept_member);
            if (!member_or)
              return std::unexpected(std::move(member_or.error()));
            const mir::ExprId reference = BuildReferenceArg(
                unit, block, *member_or, block.Get(*member_or).type);
            return at(
                support::BuiltinFn::kSampledHistoriesAt,
                unit.types.Get(block.Get(reference).type).ValueType(),
                {reference, back});
          }},
      kept.kept_as);
}

// What a history records of a piece it keeps the value of at a tick of its
// clock: the piece's sampled value now, or, for a piece read through a sampled
// value function inside the operand, what that function's history holds of it
// at its own tick count.
template <ExprLowerer Lowerer>
auto KeptValue(Lowerer& lowerer, const WalkFrame& frame, const KeptPiece& kept)
    -> diag::Result<mir::ExprId> {
  mir::Builder block = frame.Builder();
  if (kept.through.empty()) {
    auto value_or = lowerer.LowerExpr(
        lowerer.HirExprs().Get(kept.piece),
        frame.WithReadsAsOf(ReadsAsOf::kPreponed).WithPriorTicks({}));
    if (!value_or) return std::unexpected(std::move(value_or.error()));
    return block.Add(*std::move(value_or));
  }
  auto kept_or = PriorTickRead(
      lowerer, frame, kept.through.front(), ReadThroughInner(kept));
  if (!kept_or) return std::unexpected(std::move(kept_or.error()));
  return block.Add(
      block.AsValue(lowerer.Owner().Unit().types, *std::move(kept_or)));
}

// A call of the history entry `entry` on `cell`, as a statement of `block`.
void AppendHistoryCall(
    const mir::CompilationUnit& unit, mir::Builder block,
    support::BuiltinFn entry, mir::ExprId cell,
    std::vector<mir::ExprId> arguments) {
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeCallExpr(
                  mir::Direct{.target = entry, .receiver = cell},
                  std::move(arguments), unit.builtins.void_type))});
}

// What a history of whether each tick happened holds of one.
auto TickHappenedLiteral(
    const mir::CompilationUnit& unit, mir::Builder block, bool happened)
    -> mir::ExprId {
  return mir::BuildIntegralLiteral(
      unit, block, unit.builtins.bit1,
      mir::IntegralConstant{
          .value_words = {happened ? 1ULL : 0ULL}, .state_words = {}});
}

// Records in the history of `call`, in `frame`'s block, what `piece` is there.
template <ExprLowerer Lowerer>
auto AppendRecord(
    Lowerer& reader, const WalkFrame& frame, hir::ExprId call,
    const KeptPiece& piece) -> diag::Result<void> {
  mir::CompilationUnit& unit = reader.Owner().Unit();
  mir::Builder block = frame.Builder();
  const mir::ExprId cell =
      block.Add(reader.Histories().CellOf(unit, frame, call, piece));
  auto value_or = KeptValue(reader, frame, piece);
  if (!value_or) return std::unexpected(std::move(value_or.error()));
  AppendHistoryCall(
      unit, block, support::BuiltinFn::kSampledHistoryPush, cell, {*value_or});
  return {};
}

// Has each tick of the clock of the sampled value function `id` record what
// the function keeps, whether or not anything reads it there. A history owes
// nothing before the first tick, since a read reaching further back than the
// ticks that have happened answers the default sampled value (LRM 16.9.3).
template <ExprLowerer Lowerer>
auto RecordAtEachTick(
    Lowerer& reader, ClockingEventProcesses& processes, hir::ExprId id)
    -> diag::Result<void> {
  mir::CompilationUnit& unit = reader.Owner().Unit();
  const hir::Expr& call = reader.HirExprs().Get(id);
  auto tick_or = processes.AtTick(reader, *SampledClockOf(call));
  if (!tick_or) return std::unexpected(std::move(tick_or.error()));
  const WalkFrame tick = tick_or->WithSpan(call.span);
  mir::Builder ticked = tick.Builder();
  for (const KeptPiece& piece : reader.Histories().PiecesOf(id)) {
    auto recorded = std::visit(
        Overloaded{
            [&](const KeptAsValue& value) -> diag::Result<void> {
              switch (value.recorded) {
                case RecordedWhen::kNever:
                  return {};
                case RecordedWhen::kAtTheTick:
                  return AppendRecord(reader, tick, id, piece);
                case RecordedWhen::kAsTheStepEnds:
                  // What a history inside holds is of a tick whose step is
                  // over.
                  if (!piece.through.empty()) {
                    return AppendRecord(reader, tick, id, piece);
                  }
                  return KeepForRegion(
                      reader.Owner(), tick,
                      support::BuiltinFn::kPostponedEffects,
                      [&](const WalkFrame& postponed) {
                        return AppendRecord(reader, postponed, id, piece);
                      });
              }
              throw InternalError("RecordAtEachTick: unknown RecordedWhen");
            },
            [&](const KeptTick&) -> diag::Result<void> {
              AppendHistoryCall(
                  unit, ticked, support::BuiltinFn::kSampledHistoryPush,
                  ticked.Add(reader.Histories().CellOf(unit, tick, id, piece)),
                  {TickHappenedLiteral(unit, ticked, true)});
              return {};
            },
            [&](const MemberOfEveryScope&) -> diag::Result<void> {
              const mir::ExprId cell =
                  ticked.Add(reader.Histories().CellOf(unit, tick, id, piece));
              AppendHistoryCall(
                  unit, ticked, support::BuiltinFn::kSampledHistoriesPush, cell,
                  {});
              return {};
            }},
        piece.kept_as);
    if (!recorded) return std::unexpected(std::move(recorded.error()));
  }
  return {};
}

// Sizes the history of variables `cell` holds for `piece`, read `depth` ticks
// back: directly, or, for a piece read through a sampled value function inside
// the operand, through that function's history and how far back it reads.
template <ExprLowerer Lowerer>
auto InstallVariables(
    Lowerer& reader, const WalkFrame& activate_frame, const KeptPiece& piece,
    mir::ExprId cell, mir::ExprId depth) -> diag::Result<void> {
  mir::CompilationUnit& unit = reader.Owner().Unit();
  mir::Builder block = activate_frame.Builder();
  if (piece.through.empty()) {
    AppendHistoryCall(
        unit, block, support::BuiltinFn::kSampledHistoriesInstall, cell,
        {depth});
    return {};
  }
  const hir::ExprId inner_call = piece.through.front();
  auto inner_back = TicksBackCount(reader, activate_frame, inner_call);
  if (!inner_back) return std::unexpected(std::move(inner_back.error()));
  const mir::ExprId inner = block.Add(reader.Histories().CellOf(
      unit, activate_frame, inner_call, ReadThroughInner(piece)));
  AppendHistoryCall(
      unit, block, support::BuiltinFn::kSampledHistoriesInstallThrough, cell,
      {depth, inner, *inner_back});
  return {};
}

// The default sampled value of a piece (LRM 16.5.1), where the design
// activates: what the variables it reads hold there. A sampled value function
// in the operand answers the default of its own operand before any tick, so a
// piece read through one has the default it has read alone.
//
// No call is made here, where the object or the history a function reaches may
// not exist yet. A read finds the value a call makes only at a tick that
// happened, so its history starts out holding any value of the type.
template <ExprLowerer Lowerer>
auto DefaultValue(
    Lowerer& reader, const WalkFrame& activate_frame, const KeptPiece& piece,
    const KeptAsValue& kept_as) -> diag::Result<mir::ExprId> {
  const mir::CompilationUnit& unit = reader.Owner().Unit();
  mir::Builder block = activate_frame.Builder();
  const hir::Expr& expr = reader.HirExprs().Get(piece.piece);
  if (kept_as.makes_a_call) {
    return block.Add(BuildDefaultValueExpr(
        unit, block, reader.Owner().TranslateType(expr.type)));
  }
  auto value_or = reader.LowerExpr(
      expr, activate_frame.WithReadsAsOf(ReadsAsOf::kPreponed)
                .WithPriorTicks({})
                .WithDefaultSampledValue());
  if (!value_or) return std::unexpected(std::move(value_or.error()));
  return block.Add(*std::move(value_or));
}

// Fills each piece's history with its default sampled value (LRM 16.5.1). That
// is the answer the standard requires of a read reaching further back than the
// ticks that have happened, so a history that starts full has no empty case
// and keeps no count of them. The members a read through a virtual interface
// chooses among, one in every scope of its class, are filled the same way,
// each by the runtime from the member itself, once armed.
template <ExprLowerer Lowerer>
auto InstallHistory(
    Lowerer& reader, const WalkFrame& activate_frame, hir::ExprId id)
    -> diag::Result<void> {
  mir::CompilationUnit& unit = reader.Owner().Unit();
  mir::Builder block = activate_frame.Builder();
  for (const KeptPiece& piece : reader.Histories().PiecesOf(id)) {
    auto depth_or = TicksBackCount(reader, activate_frame, id);
    if (!depth_or) return std::unexpected(std::move(depth_or.error()));
    const mir::ExprId cell =
        block.Add(reader.Histories().CellOf(unit, activate_frame, id, piece));
    const auto fill_with = [&](mir::ExprId value) {
      AppendHistoryCall(
          unit, block, support::BuiltinFn::kSampledHistoryInstall, cell,
          {value, *depth_or});
    };
    auto installed = std::visit(
        Overloaded{
            [&](const KeptAsValue& kept_as) -> diag::Result<void> {
              auto value_or =
                  DefaultValue(reader, activate_frame, piece, kept_as);
              if (!value_or) {
                return std::unexpected(std::move(value_or.error()));
              }
              fill_with(*value_or);
              return {};
            },
            [&](const KeptTick&) -> diag::Result<void> {
              fill_with(TickHappenedLiteral(unit, block, false));
              return {};
            },
            [&](const MemberOfEveryScope& kept_member) -> diag::Result<void> {
              auto sized = InstallVariables(
                  reader, activate_frame, piece, cell, *depth_or);
              if (!sized) return sized;
              ForEachMemberOfEveryScope(
                  reader.Owner(), activate_frame, kept_member,
                  [&](const WalkFrame& at, mir::ExprId member) {
                    mir::Builder each = at.Builder();
                    const mir::TypeId member_type = each.Get(member).type;
                    each.AppendStmt(
                        mir::ExprStmt{
                            .expr = each.Add(
                                mir::MakeCallExpr(
                                    mir::Direct{
                                        .target = support::BuiltinFn::
                                            kSampledHistoriesKeep,
                                        .receiver =
                                            each.Add(reader.Histories().CellOf(
                                                unit, at, id, piece)),
                                        .type_arguments = {unit.types
                                                               .Get(member_type)
                                                               .ValueType()}},
                                    {BuildReferenceArg(
                                        unit, each, member, member_type)},
                                    unit.builtins.void_type))});
                  });
              return {};
            }},
        piece.kept_as);
    if (!installed) return std::unexpected(std::move(installed.error()));
  }
  return {};
}

// The prior ticks the operand of `call` is read through: the ones the call
// stands inside, then its own.
auto PriorTicksOfOperand(const WalkFrame& frame, hir::ExprId call)
    -> std::vector<hir::ExprId> {
  std::vector<hir::ExprId> through(
      frame.prior_ticks.begin(), frame.prior_ticks.end());
  through.push_back(call);
  return through;
}

}  // namespace

void ArmSampledPlaces(
    const StructuralScopeLowerer& scope, const WalkFrame& activate_frame,
    const SampledPlaces& places) {
  const mir::CompilationUnit& unit = scope.Owner().Unit();
  mir::Builder block = activate_frame.Builder();
  for (const hir::ValueTarget& sampled : places.Cells()) {
    const mir::ExprId cell =
        BuildObservableCellExpr(block, activate_frame, unit, scope, sampled);
    block.AppendStmt(
        mir::ExprStmt{
            .expr = block.Add(
                mir::MakeCellArmSamplingCallExpr(
                    cell, unit.builtins.void_type))});
  }
  for (const MemberOfEveryScope& sampled : places.Members()) {
    ForEachMemberOfEveryScope(
        scope.Owner(), activate_frame, sampled,
        [&](const WalkFrame& at, mir::ExprId cell) {
          mir::Builder in = at.Builder();
          in.AppendStmt(
              mir::ExprStmt{
                  .expr = in.Add(
                      mir::MakeCellArmSamplingCallExpr(
                          cell, unit.builtins.void_type))});
        });
  }
}

template <ExprLowerer Lowerer>
auto KeepSampledHistories(
    Lowerer& reader, ClockingEventProcesses& processes,
    const WalkFrame& activate_frame) -> std::vector<diag::Result<mir::Stmt>> {
  std::vector<diag::Result<mir::Stmt>> fills;
  // A history kept through another reads that one's, so each is filled after
  // the histories of the calls inside its operand, which the arena holds
  // before it.
  std::vector<hir::ExprId> filled;
  for (const hir::ExprId id : SampledValueCalls(reader.HirExprs())) {
    const diag::FailureContext at(reader.HirExprs().Get(id).span);
    const std::vector<KeptPiece> kept = reader.Histories().PiecesOf(id);
    // An operand keeping no piece reads only what answers as it is now, at
    // every tick alike (LRM 16.5.1), so it has no tick to record.
    if (kept.empty()) continue;
    for (const KeptPiece& piece : kept) {
      for (const hir::ExprId inner : piece.through) {
        if (std::ranges::find(filled, inner) == filled.end()) {
          throw InternalError(
              "KeepSampledHistories: a history is read through one not yet "
              "filled -- please report this as a bug");
        }
      }
    }
    filled.push_back(id);
    if (auto recorded = RecordAtEachTick(reader, processes, id); !recorded) {
      fills.emplace_back(std::unexpected(std::move(recorded.error())));
      continue;
    }
    BlockBuilder fill(activate_frame);
    if (auto installed = InstallHistory(reader, fill.Frame(), id); !installed) {
      fills.emplace_back(std::unexpected(std::move(installed.error())));
      continue;
    }
    fills.emplace_back(fill.BuildStatement());
  }
  return fills;
}

template <ExprLowerer Lowerer>
auto ReadOfKeptPiece(
    Lowerer& lowerer, const hir::Expr& expr, const WalkFrame& frame)
    -> std::optional<diag::Result<mir::Expr>> {
  if (frame.prior_ticks.empty()) return std::nullopt;
  const hir::ExprId outermost = frame.prior_ticks.front();
  const std::span<const hir::ExprId> rest = frame.prior_ticks.subspan(1);
  for (const KeptPiece& kept : lowerer.Histories().PiecesOf(outermost)) {
    if (&lowerer.HirExprs().Get(kept.piece) != &expr) continue;
    if (!std::ranges::equal(kept.through, rest)) continue;
    // Whether the tick happened is asked beside a piece, never in its place,
    // and a default sampled value is evaluated through every call.
    if (std::holds_alternative<KeptTick>(kept.kept_as)) continue;
    if (const auto* value = std::get_if<KeptAsValue>(&kept.kept_as);
        value != nullptr && value->makes_a_call &&
        frame.default_sampled_value) {
      continue;
    }
    return PriorTickRead(lowerer, frame, outermost, kept);
  }
  return std::nullopt;
}

template <ExprLowerer Lowerer>
auto LowerPastValueCall(
    Lowerer& lowerer, const WalkFrame& frame, const hir::CallExpr& call)
    -> diag::Result<mir::Expr> {
  if (call.arguments.size() != 2 || !call.arguments.front().has_value()) {
    throw InternalError(
        "LowerPastValueCall: a prior-tick read states its operand and how far "
        "back it reaches");
  }
  const std::vector<hir::ExprId> through =
      PriorTicksOfOperand(frame, SampledCallIdOf(lowerer, call));
  return lowerer.LowerExpr(
      lowerer.HirExprs().Get(*call.arguments.front()),
      frame.WithPriorTicks(through));
}

template <ExprLowerer Lowerer>
auto LowerValueChangeCall(
    Lowerer& lowerer, const WalkFrame& frame, const hir::CallExpr& call,
    const hir::ValueChangeRef& ref, mir::TypeId result_type,
    source::SpanId span) -> diag::Result<mir::Expr> {
  if (call.arguments.size() != 1 || !call.arguments.front().has_value()) {
    throw InternalError(
        "LowerValueChangeCall: a value change function states the expression "
        "whose change it reports");
  }
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  const hir::Expr& operand = lowerer.HirExprs().Get(*call.arguments.front());

  // The current side is the sampled value of this time step, which is what
  // `$sampled` answers with and is read the same way (LRM 16.9.3). The prior
  // side is the same operand as of the most recent tick, answered from the
  // history as `$past` is.
  auto current_or =
      lowerer.LowerExpr(operand, frame.WithReadsAsOf(ReadsAsOf::kPreponed));
  if (!current_or) return std::unexpected(std::move(current_or.error()));
  const mir::ExprId current = block.Add(*std::move(current_or));
  const std::vector<hir::ExprId> through =
      PriorTicksOfOperand(frame, SampledCallIdOf(lowerer, call));
  auto prior_or = lowerer.LowerExpr(operand, frame.WithPriorTicks(through));
  if (!prior_or) return std::unexpected(std::move(prior_or.error()));
  const mir::ExprId prior = block.Add(*std::move(prior_or));
  const mir::TypeId value_type = block.Get(prior).type;

  return std::visit(
      Overloaded{
          [&](const WholeValueComparison& whole) -> diag::Result<mir::Expr> {
            return BuildMirBinaryExpr(
                unit, block, whole.op, current, prior, result_type);
          },
          [&](const BitReachedComparison& bit) -> diag::Result<mir::Expr> {
            const std::optional<mir::TypeId> bit_type =
                LeastSignificantBitType(unit, value_type);
            if (!bit_type.has_value()) {
              return diag::Fail(
                  span, diag::DiagCode::kUnsupportedExpressionForm,
                  "'{}' reports on the least significant bit, which a value "
                  "of this type does not have",
                  support::ValueChangeReadingName(ref.reading));
            }
            const mir::ExprId target = mir::BuildIntegralLiteral(
                unit, block, *bit_type,
                mir::IntegralConstant{
                    .value_words = {bit.reached_one ? 1ULL : 0ULL},
                    .state_words = {}});
            const mir::ExprId reached = block.Add(BuildMirBinaryExpr(
                unit, block, hir::BinaryOp::kCaseEquality,
                BuildLeastSignificantBit(unit, block, current, *bit_type),
                target, result_type));
            const mir::ExprId held_before = block.Add(BuildMirBinaryExpr(
                unit, block, hir::BinaryOp::kCaseInequality,
                BuildLeastSignificantBit(unit, block, prior, *bit_type), target,
                result_type));
            return block.Get(BuildMirLogicalAnd(
                unit, block, result_type, std::array{reached, held_before}));
          }},
      ComparisonOf(ref.reading));
}

template auto KeepSampledHistories(
    ProcessLowerer&, ClockingEventProcesses&, const WalkFrame&)
    -> std::vector<diag::Result<mir::Stmt>>;
template auto KeepSampledHistories(
    const StructuralScopeLowerer&, ClockingEventProcesses&, const WalkFrame&)
    -> std::vector<diag::Result<mir::Stmt>>;
template auto ReadOfKeptPiece(
    ProcessLowerer&, const hir::Expr&, const WalkFrame&)
    -> std::optional<diag::Result<mir::Expr>>;
template auto ReadOfKeptPiece(
    const StructuralScopeLowerer&, const hir::Expr&, const WalkFrame&)
    -> std::optional<diag::Result<mir::Expr>>;
template auto LowerPastValueCall(
    ProcessLowerer&, const WalkFrame&, const hir::CallExpr&)
    -> diag::Result<mir::Expr>;
template auto LowerPastValueCall(
    const StructuralScopeLowerer&, const WalkFrame&, const hir::CallExpr&)
    -> diag::Result<mir::Expr>;
template auto LowerValueChangeCall(
    ProcessLowerer&, const WalkFrame&, const hir::CallExpr&,
    const hir::ValueChangeRef&, mir::TypeId, source::SpanId)
    -> diag::Result<mir::Expr>;
template auto LowerValueChangeCall(
    const StructuralScopeLowerer&, const WalkFrame&, const hir::CallExpr&,
    const hir::ValueChangeRef&, mir::TypeId, source::SpanId)
    -> diag::Result<mir::Expr>;

}  // namespace lyra::lowering::hir_to_mir
