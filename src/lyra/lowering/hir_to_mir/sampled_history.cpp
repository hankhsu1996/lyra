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
#include "lyra/diag/failure_context.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/closure_builder.hpp"
#include "lyra/lowering/hir_to_mir/expression/operators.hpp"
#include "lyra/lowering/hir_to_mir/expression/selects.hpp"
#include "lyra/lowering/hir_to_mir/kept_piece.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/select_position.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/sensitivity_wait.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/statement/timing.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/synthesized_body.hpp"
#include "lyra/lowering/hir_to_mir/unit_object_access.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/support/callable_bounds.hpp"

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
  return BuildToInt64Call(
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
  return std::visit(
      Overloaded{
          [&](const KeptAsValue&) -> diag::Result<mir::Expr> {
            return at(
                support::BuiltinFn::kSampledHistoryAt,
                unit.types.Get(block.Get(cell).type).ValueType(), {back});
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
// clock, and is filled with before the first: the piece's sampled value now,
// or, for a piece read through a sampled value function inside the operand,
// what that function's history holds of it at its own tick count.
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

// The process keeping one history. LRM 14.7 already describes the sampling
// agent as an always procedure -- one copy per instance of the scope declaring
// it -- and a history has to record every tick of its clock whether or not
// anything is reading it, so it is lowered as one.
template <ExprLowerer Lowerer>
auto LowerSampler(Lowerer& reader, const WalkFrame& ctor_frame, hir::ExprId id)
    -> diag::Result<mir::CallableCode> {
  mir::CompilationUnit& unit = reader.Owner().Unit();
  const hir::Expr& call = reader.HirExprs().Get(id);
  const std::vector<KeptPiece> kept = reader.Histories().PiecesOf(id);
  // What runs it is what `ctor_frame` stands on, whichever of its bodies reads
  // the history.
  return ScopeExecution(
      reader.Owner(), ctor_frame, call.span,
      [&](const WalkFrame& body_frame) -> diag::Result<void> {
        mir::Builder body_block = body_frame.Builder();
        // The tick comes first. A continuous assignment evaluates before its
        // first wait because it owes a value at time zero; a history owes
        // none, because it was installed full of the default sampled value
        // the standard asks for until a tick has happened (LRM 16.9.3).
        auto wait_or = BuildEventWaitStmt(
            reader, body_frame, body_block, *SampledClockOf(call));
        if (!wait_or) return std::unexpected(std::move(wait_or.error()));
        body_block.AppendStmt(*std::move(wait_or));

        // What the tick settles is taken here rather than where the answer is
        // used, and recorded in the Postponed region of this same time step,
        // so the tick a reader in this step sees is never this one -- which is
        // what makes "strictly prior" hold by construction rather than by
        // anyone's ordering.
        ClosureBuilder closure(unit, body_frame, support::ClosureKind::kFn);
        for (const KeptPiece& piece : kept) {
          const mir::ExprId cell = closure.Body().Add(
              reader.Histories().CellOf(unit, closure.Frame(), id, piece));
          auto recorded = std::visit(
              Overloaded{
                  [&](const KeptAsValue&) -> diag::Result<void> {
                    auto settled_or = KeptValue(reader, body_frame, piece);
                    if (!settled_or) {
                      return std::unexpected(std::move(settled_or.error()));
                    }
                    const mir::ExprId captured = SnapshotValueIntoClosure(
                        reader.Owner(), body_frame, closure, *settled_or);
                    AppendHistoryCall(
                        unit, closure.Body(),
                        support::BuiltinFn::kSampledHistoryPush, cell,
                        {captured});
                    return {};
                  },
                  // Each member is taken whole where the tick settles, and
                  // what was taken recorded with the rest.
                  [&](const MemberOfEveryScope&) -> diag::Result<void> {
                    AppendHistoryCall(
                        unit, body_block,
                        support::BuiltinFn::kSampledHistoriesTake,
                        body_block.Add(reader.Histories().CellOf(
                            unit, body_frame, id, piece)),
                        {});
                    AppendHistoryCall(
                        unit, closure.Body(),
                        support::BuiltinFn::kSampledHistoriesCommit, cell, {});
                    return {};
                  }},
              piece.kept_as);
          if (!recorded) return std::unexpected(std::move(recorded.error()));
        }
        mir::Expr keeper = BuildRegionEffectsCallExpr(
            reader.Owner(), body_block, support::BuiltinFn::kPostponedEffects);
        body_block.AppendStmt(
            mir::ExprStmt{
                .expr = body_block.Add(BuildEmplacedClosure(
                    unit, body_frame, std::move(keeper),
                    closure.BuildVoid()))});
        return {};
      });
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

// Fills each piece's history with what the piece is now, which where the
// design activates is its default sampled value (LRM 16.5.1): the answer the
// standard requires of a read reaching further back than the ticks that have
// happened, so a history that starts full has no empty case and keeps no
// count of them. The members a read through a virtual interface chooses among,
// one in every scope of its class, are filled the same way, each by the
// runtime from the member itself, once armed.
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
    auto installed = std::visit(
        Overloaded{
            [&](const KeptAsValue&) -> diag::Result<void> {
              auto value_or = KeptValue(reader, activate_frame, piece);
              if (!value_or) {
                return std::unexpected(std::move(value_or.error()));
              }
              AppendHistoryCall(
                  unit, block, support::BuiltinFn::kSampledHistoryInstall, cell,
                  {*value_or, *depth_or});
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
    Lowerer& reader, const WalkFrame& ctor_frame,
    const WalkFrame& activate_frame)
    -> std::vector<diag::Result<HistorySampler>> {
  std::vector<diag::Result<HistorySampler>> samplers;
  // A history kept through another reads that one's, so each is filled after
  // the histories of the calls inside its operand, which the arena holds
  // before it.
  std::vector<hir::ExprId> filled;
  for (const hir::ExprId id : SampledValueCalls(reader.HirExprs())) {
    const diag::FailureContext at(reader.HirExprs().Get(id).span);
    const std::vector<KeptPiece> kept = reader.Histories().PiecesOf(id);
    // An operand keeping no piece reads only what answers as it is now, at
    // every tick alike (LRM 16.5.1), so nothing has a tick to record and no
    // process runs for it.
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
    auto sampler_or = LowerSampler(reader, ctor_frame, id);
    if (!sampler_or) {
      samplers.emplace_back(std::unexpected(std::move(sampler_or.error())));
      continue;
    }
    BlockBuilder fill(activate_frame);
    if (auto installed = InstallHistory(reader, fill.Frame(), id); !installed) {
      samplers.emplace_back(std::unexpected(std::move(installed.error())));
      continue;
    }
    samplers.emplace_back(
        HistorySampler{
            .code = *std::move(sampler_or),
            .fill = fill.BuildStatement(),
            .written_at = reader.HirExprs().Get(id).span});
  }
  return samplers;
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

  // Each side evaluates the operand here, as the sampled value of its own time
  // step: each makes the calls it reaches and reads each constant cast as it
  // is now (LRM 16.5.1). The current side is the sampled value of this time
  // step, which is what `$sampled` answers with and is read the same way (LRM
  // 16.9.3).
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
    ProcessLowerer&, const WalkFrame&, const WalkFrame&)
    -> std::vector<diag::Result<HistorySampler>>;
template auto KeepSampledHistories(
    const StructuralScopeLowerer&, const WalkFrame&, const WalkFrame&)
    -> std::vector<diag::Result<HistorySampler>>;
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
