#include "lyra/lowering/hir_to_mir/clocking_block.hpp"

#include <array>
#include <cstdint>
#include <expected>
#include <map>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/hir/clocking_block.hpp"
#include "lyra/hir/clocking_block_id.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/callee_interface.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/closure_builder.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/sensitivity_wait.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/statement/timing.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/synthesized_body.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/condition.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/value_operations.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/callable_bounds.hpp"
#include "lyra/support/region.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// The cell `field` of the scope's own object, as a place of `frame`'s block.
auto OwnCell(
    const StructuralScopeLowerer& lowerer, mir::Builder block,
    const WalkFrame& frame, mir::ClassFieldTarget field) -> mir::ExprId {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  return BuildOwnFieldExpr(
      unit_lowerer.Unit(), block, frame, field,
      FieldTypeOf(unit_lowerer, field));
}

// What the cell `field` holds, a value of `value_type`.
auto ReadOwnCell(
    const StructuralScopeLowerer& lowerer, mir::Builder block,
    const WalkFrame& frame, mir::ClassFieldTarget field, mir::TypeId value_type)
    -> mir::ExprId {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  return block.Read(block.Add(block.WrapperContents(
      unit.types, OwnCell(lowerer, block, frame, field), value_type)));
}

// `value` stored into the cell `field`, as a statement of `block`.
void StoreOwnCell(
    const StructuralScopeLowerer& lowerer, mir::Builder block,
    const WalkFrame& frame, mir::ClassFieldTarget field, mir::ExprId value) {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  const mir::ExprId cell = OwnCell(lowerer, block, frame, field);
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(BuildStoreExpr(
              unit, block, AccessPath{.owner = cell, .descent = {}}, value))});
}

// The region of its slot a clocking input skewed by a delay keeps the copy of
// its signal in, and the one the sample an event of that slot reads of the copy
// is taken in, placed there behind the copy's updates for the slot: whichever
// region the event came in and whichever region set the scope's code runs in,
// the sample reads what the slot's updates left (LRM 14.13).
constexpr support::Region kSkewedCopyRegion = support::Region::kActive;

// `region` as the position of `support::Region` a runtime entry takes.
auto RegionOperand(
    const mir::CompilationUnit& unit, mir::Builder block,
    support::Region region) -> mir::ExprId {
  return mir::BuildMachineIntLiteral(
      unit, block, static_cast<std::int64_t>(region));
}

// The region `region` itself of the slot the amount `amount` names in the
// scope's time unit, handed to `entries` with that scope's unit and precision
// powers (LRM 9.4.1).
auto RegionAfterArguments(
    const StructuralScopeLowerer& lowerer, mir::Builder block,
    mir::ExprId region, mir::ExprId amount, DelayEntries entries) -> DelayRead {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  DelayRead read =
      ReadDelayAmount(unit, block, amount, lowerer.Resolution(), entries);
  read.operands.insert(read.operands.begin(), region);
  return read;
}

// Whether the one-bit field `field` of the scope's own object is set, as a
// condition.
auto OwnBitIsSet(
    const StructuralScopeLowerer& lowerer, mir::Builder block,
    const WalkFrame& frame, mir::ClassFieldTarget field) -> mir::ExprId {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  return ReduceToCondition(
      unit, block,
      block.AsValue(unit.types, OwnCell(lowerer, block, frame, field)));
}

// The one-bit field `field` of the scope's own object set to `set`.
void SetOwnBit(
    const StructuralScopeLowerer& lowerer, mir::Builder block,
    const WalkFrame& frame, mir::ClassFieldTarget field, bool set) {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeAssignExpr(
                  unit.builtins, OwnCell(lowerer, block, frame, field),
                  ConvertToType(
                      unit, block,
                      mir::BuildIntLiteral(unit, block, set ? 1 : 0),
                      unit.builtins.bit1)))});
}

// The trigger of the event the cell `event` holds, as a statement of `frame`'s
// block.
void TriggerOwnEvent(
    const StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    mir::ClassFieldTarget event) {
  mir::Builder block = frame.Builder();
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(BuildTriggerCallExpr(
              lowerer.Owner(), block,
              ReadOwnCell(
                  lowerer, block, frame, event,
                  lowerer.Owner().Unit().builtins.event)))});
}

// The sample `input` takes at its block's clocking event stored into the
// input's cell, as a statement of `frame`'s block.
auto StoreClockingSample(
    const StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    ClockingInputRef input) -> diag::Result<void> {
  const hir::Clockvar& clockvar = lowerer.HirScope()
                                      .clocking_blocks.Get(input.block)
                                      .clockvars.Get(input.clockvar);
  auto value = LowerClockingSample(lowerer, frame, input);
  if (!value) return std::unexpected(std::move(value.error()));
  mir::Builder block = frame.Builder();
  StoreOwnCell(
      lowerer, block, frame,
      lowerer.TranslateStructuralDataObject(clockvar.input->sample),
      block.Add(*std::move(value)));
  return {};
}

// The sample `input` takes at its block's clocking event, for an input skewed
// by the delay `skew`, kept as a deferred effect of the event's slot, as a
// statement of `frame`'s block. It is taken in the region the copy it reads is
// kept in, behind the copy's updates, unless the skew is no step of the
// scope's precision, read and rounded as a delay control's amount is; that one
// is taken in the Observed region, where LRM 14.4 samples an input of an
// explicit `#0` skew.
auto KeepSkewedSample(
    const StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    ClockingInputRef input, const hir::DelaySkew& skew) -> diag::Result<void> {
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  ClosureBuilder sample(unit, frame, support::ClosureKind::kFn);
  RunDeferredBodyOnNoThread(lowerer.Owner(), frame, sample);
  auto stored = StoreClockingSample(lowerer, sample.Frame(), input);
  if (!stored) return std::unexpected(std::move(stored.error()));
  auto amount = lowerer.Expressions().LowerExpr(
      lowerer.HirScope().code.exprs.Get(skew.delay.duration), frame);
  if (!amount) return std::unexpected(std::move(amount.error()));
  const mir::ExprId no_step = mir::BuildMachineIntComparison(
      unit, block, mir::BinaryOp::kEquality,
      BuildDelayTicks(
          unit, block, block.Add(*std::move(amount)), lowerer.Resolution()),
      mir::BuildMachineWord(unit, block, 0));
  const mir::ExprId region = mir::BuildMachineIntConditional(
      unit, block, no_step,
      RegionOperand(unit, block, support::Region::kObserved),
      RegionOperand(unit, block, kSkewedCopyRegion));
  // A delay of none: the event's own slot.
  auto [entry, arguments] = RegionAfterArguments(
      lowerer, block, region, mir::BuildIntLiteral(unit, block, 0),
      {.integral = support::BuiltinFn::kRegionEffectsAfter,
       .real = support::BuiltinFn::kRegionEffectsAfterReal});
  mir::Expr keeper = BuildRegionEffectsCallExpr(
      lowerer.Owner(), block, entry, std::move(arguments));
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(BuildEmplacedClosure(
              unit, frame, std::move(keeper), sample.BuildVoid()))});
  return {};
}

// LRM 14.16.2: what the drives of one output onto a variable give it in one
// Re-NBA pass reaches the variable as one value, the last each gave its part,
// and the passes stay apart. A drive that has reached the pass keeps, if none
// has yet, an effect for the end of it, then waits for that effect to let it
// write the driving variable: the effect first sets the driving variable to
// what the signal holds then, so what no drive wrote is what the signal had,
// wakes every drive of the pass inside the occurrence in the order each began
// to wait, and puts what they left onto the signal in one write.
auto BuildPassCommitStmt(
    const StructuralScopeLowerer& lowerer, const WalkFrame& outer_frame,
    const hir::Clockvar& output, const PassCommitFields& commit)
    -> diag::Result<mir::Stmt> {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  const hir::StructuralScope& hir_scope = lowerer.HirScope();
  const mir::ClassFieldTarget driving =
      lowerer.TranslateStructuralDataObject(output.output->driving);
  const mir::TypeId value_type = unit_lowerer.TranslateType(
      hir_scope.structural_data_objects.Get(output.output->driving).type);
  mir::Block steps;
  mir::Builder body = outer_frame.Builder().Into(steps);
  const WalkFrame frame = outer_frame.WithBlock(&steps);
  mir::Block first;
  mir::Builder first_block = body.Into(first);
  const WalkFrame first_frame = frame.WithBlock(&first);

  SetOwnBit(lowerer, first_block, first_frame, commit.kept, true);
  auto kept = KeepForRegion(
      unit_lowerer, first_frame, support::BuiltinFn::kPassEndEffects,
      [&](const WalkFrame& end_frame) -> diag::Result<void> {
        mir::Builder end = end_frame.Builder();
        auto signal = lowerer.Expressions().LowerAccessPath(
            hir_scope.code.exprs.Get(output.signal), end_frame);
        if (!signal) return std::unexpected(std::move(signal.error()));
        const ReadThenWritten settled =
            ReadThenWrite(unit, end_frame, *std::move(signal));
        StoreOwnCell(lowerer, end, end_frame, driving, settled.incoming);
        TriggerOwnEvent(lowerer, end_frame, commit.applying);
        end.AppendStmt(
            mir::ExprStmt{
                .expr = end.Add(BuildStoreExpr(
                    unit, end, settled.place,
                    ReadOwnCell(
                        lowerer, end, end_frame, driving, value_type)))});
        SetOwnBit(lowerer, end, end_frame, commit.kept, false);
        return {};
      });
  if (!kept) return std::unexpected(std::move(kept.error()));
  body.AppendIfThen(
      BuildConditionNot(
          unit, body, OwnBitIsSet(lowerer, body, frame, commit.kept)),
      std::move(first));

  ExprLowerer expr_lowerer = lowerer.Expressions();
  auto applied = BuildEventObjectWaitStmt(
      expr_lowerer, frame, body,
      ReadOwnCell(lowerer, body, frame, commit.applying, unit.builtins.event));
  if (!applied) return std::unexpected(std::move(applied.error()));
  body.AppendStmt(*std::move(applied));
  return mir::Stmt{
      .data = mir::BlockStmt{
          .scope = outer_frame.Builder().AddScope(std::move(steps))}};
}

}  // namespace

auto ClockingInputReadBy(
    const StructuralScopeLowerer& scope, const hir::Expr& expr)
    -> std::optional<ClockingInputRef> {
  const auto* primary = std::get_if<hir::PrimaryExpr>(&expr.data);
  const auto* routed = primary == nullptr
                           ? nullptr
                           : std::get_if<hir::RoutedValueRef>(&primary->data);
  if (routed == nullptr) return std::nullopt;
  const hir::StructuralScope& hir_scope = scope.HirScope();
  const hir::ValueRoute& route = hir_scope.routes.values.Get(routed->id);
  const auto* own = std::get_if<hir::InUnitBase>(&route.base);
  const auto* leaf = std::get_if<hir::StructuralDataObjectLeaf>(&route.leaf);
  if (own == nullptr || own->hops.value != 0 || !route.steps.empty() ||
      leaf == nullptr) {
    return std::nullopt;
  }
  return scope.ClockingInputSampling(leaf->object);
}

auto ClockingInputsBySignal(const hir::StructuralScope& scope)
    -> std::map<hir::StructuralDataObjectId, ClockingInputRef> {
  std::map<hir::StructuralDataObjectId, ClockingInputRef> by_signal;
  for (const hir::ClockingBlockId block : scope.clocking_blocks.Ids()) {
    const hir::ClockingBlockDecl& decl = scope.clocking_blocks.Get(block);
    for (const hir::ClockvarId at : decl.clockvars.Ids()) {
      const hir::Clockvar& clockvar = decl.clockvars.Get(at);
      if (clockvar.input.has_value()) {
        by_signal.try_emplace(
            clockvar.input->sample,
            ClockingInputRef{.block = block, .clockvar = at});
      }
    }
  }
  return by_signal;
}

auto LowerClockingSample(
    const StructuralScopeLowerer& scope, const WalkFrame& frame,
    ClockingInputRef input) -> diag::Result<mir::Expr> {
  const hir::StructuralScope& hir_scope = scope.HirScope();
  const hir::Clockvar& clockvar =
      hir_scope.clocking_blocks.Get(input.block).clockvars.Get(input.clockvar);
  return std::visit(
      Overloaded{
          // `#1step` takes the signal's sampled value (LRM 16.5.1).
          [&](const hir::OneStepSkew&) -> diag::Result<mir::Expr> {
            return scope.Expressions().LowerExpr(
                hir_scope.code.exprs.Get(clockvar.signal),
                frame.WithReadsAsOf(ReadsAsOf::kPreponed));
          },
          // A delay takes the copy kept that far behind the signal.
          [&](const hir::DelaySkew&) -> diag::Result<mir::Expr> {
            const mir::TypeId type = scope.Owner().TranslateType(
                hir_scope.structural_data_objects.Get(clockvar.input->sample)
                    .type);
            mir::Builder block = frame.Builder();
            return mir::MakeCopyExpr(
                block.Add(block.WrapperContents(
                    scope.Owner().Unit().types,
                    OwnCell(
                        scope, block, frame,
                        *scope.ClockingFieldsOf(input.block)
                             .clockvars.Get(input.clockvar)
                             .copy),
                    type)),
                type);
          }},
      clockvar.input->skew);
}

auto LowerClockingSampler(
    const StructuralScopeLowerer& lowerer, const WalkFrame& ctor_frame,
    hir::ClockingBlockId id) -> diag::Result<mir::CallableCode> {
  const hir::StructuralScope& hir_scope = lowerer.HirScope();
  const hir::ClockingBlockDecl& block = hir_scope.clocking_blocks.Get(id);
  const ClockingFields& fields = lowerer.ClockingFieldsOf(id);
  return ScopeExecution(
      lowerer.Owner(), ctor_frame, block.span,
      [&](const WalkFrame& each) -> diag::Result<void> {
        mir::Builder each_block = each.Builder();
        ExprLowerer expr_lowerer = lowerer.Expressions();
        auto waited =
            BuildEventWaitStmt(expr_lowerer, each, each_block, block.event);
        if (!waited) return std::unexpected(std::move(waited.error()));
        each_block.AppendStmt(*std::move(waited));
        TriggerOwnEvent(lowerer, each, fields.occurrence);

        for (const hir::ClockvarId at : block.clockvars.Ids()) {
          const hir::Clockvar& clockvar = block.clockvars.Get(at);
          const diag::FailureContext at_clockvar(clockvar.span);
          if (!clockvar.input.has_value()) continue;
          const ClockingInputRef input{.block = id, .clockvar = at};
          auto stored = std::visit(
              Overloaded{
                  // What the time step before left is settled, so it is
                  // stored as the event is processed.
                  [&](const hir::OneStepSkew&) -> diag::Result<void> {
                    return StoreClockingSample(lowerer, each, input);
                  },
                  // The copy a delay reads is updated by effects of its own,
                  // so its sample is one too, placed behind them.
                  [&](const hir::DelaySkew& skew) -> diag::Result<void> {
                    return KeepSkewedSample(lowerer, each, input, skew);
                  }},
              clockvar.input->skew);
          if (!stored) return std::unexpected(std::move(stored.error()));
        }

        return KeepForRegion(
            lowerer.Owner(), each, support::BuiltinFn::kObservedEffects,
            [&](const WalkFrame& observed) -> diag::Result<void> {
              TriggerOwnEvent(
                  lowerer, observed,
                  lowerer.TranslateStructuralDataObject(block.block_event));
              return {};
            });
      });
}

auto LowerClockingFollower(
    const StructuralScopeLowerer& lowerer, const WalkFrame& ctor_frame,
    hir::ClockingBlockId id, hir::ClockvarId clockvar)
    -> diag::Result<mir::CallableCode> {
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  const hir::StructuralScope& hir_scope = lowerer.HirScope();
  const hir::Clockvar& followed =
      hir_scope.clocking_blocks.Get(id).clockvars.Get(clockvar);
  const auto* skew = std::get_if<hir::DelaySkew>(&followed.input->skew);
  if (skew == nullptr) {
    throw InternalError(
        "LowerClockingFollower: only an input skewed by a delay keeps a copy");
  }
  const mir::ClassFieldTarget copy =
      *lowerer.ClockingFieldsOf(id).clockvars.Get(clockvar).copy;
  return ScopeExecution(
      lowerer.Owner(), ctor_frame, followed.span,
      [&](const WalkFrame& each) -> diag::Result<void> {
        mir::Builder each_block = each.Builder();
        auto value = lowerer.Expressions().LowerExpr(
            hir_scope.code.exprs.Get(followed.signal), each);
        if (!value) return std::unexpected(std::move(value.error()));
        auto amount = lowerer.Expressions().LowerExpr(
            hir_scope.code.exprs.Get(skew->delay.duration), each);
        if (!amount) return std::unexpected(std::move(amount.error()));
        auto [entry, arguments] = RegionAfterArguments(
            lowerer, each_block,
            RegionOperand(unit, each_block, kSkewedCopyRegion),
            each_block.Add(*std::move(amount)),
            {.integral = support::BuiltinFn::kRegionEffectsAfter,
             .real = support::BuiltinFn::kRegionEffectsAfterReal});
        ClosureBuilder update(unit, each, support::ClosureKind::kFn);
        const mir::ExprId taken = SnapshotValueIntoClosure(
            lowerer.Owner(), each, update, each_block.Add(*std::move(value)));
        StoreOwnCell(lowerer, update.Body(), update.Frame(), copy, taken);
        mir::Expr keeper = BuildRegionEffectsCallExpr(
            lowerer.Owner(), each_block, entry, std::move(arguments));
        each_block.AppendStmt(
            mir::ExprStmt{
                .expr = each_block.Add(BuildEmplacedClosure(
                    unit, each, std::move(keeper), update.BuildVoid()))});
        ExprLowerer expr_lowerer = lowerer.Expressions();
        auto waited = BuildValueChangeWaitStmt(
            each_block, each, expr_lowerer, followed.signal_reads);
        if (!waited) return std::unexpected(std::move(waited.error()));
        each_block.AppendStmt(*std::move(waited));
        return {};
      });
}

auto LowerClockingLanding(
    const StructuralScopeLowerer& lowerer, const WalkFrame& ctor_frame,
    hir::ClockingOutputLanding landing) -> diag::Result<mir::CallableCode> {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  const hir::StructuralScope& hir_scope = lowerer.HirScope();
  const hir::ClockingBlockDecl& block =
      hir_scope.clocking_blocks.Get(landing.block);
  const hir::Clockvar& output = block.clockvars.Get(landing.clockvar);
  const ClockingFields& fields = lowerer.ClockingFieldsOf(landing.block);
  const mir::ClassFieldTarget occurrence = fields.occurrence;
  const std::optional<PassCommitFields>& commit =
      fields.clockvars.Get(landing.clockvar).commit;
  const std::array params{unit.builtins.longint_type};
  const mir::TypeId completion = CompletionPayloadType(unit, {});
  // The skew is waited out from the occurrence the drive matured at, which is
  // when this goes on; a delay of none is that occurrence's own slot.
  const auto delay_amount = [&](mir::Builder body, const WalkFrame& frame,
                                const std::optional<hir::DelayControl>& delay)
      -> diag::Result<mir::ExprId> {
    if (!delay.has_value()) return mir::BuildIntLiteral(unit, body, 0);
    auto amount = lowerer.Expressions().LowerExpr(
        hir_scope.code.exprs.Get(delay->duration), frame);
    if (!amount) return std::unexpected(std::move(amount.error()));
    return body.Add(*std::move(amount));
  };
  return ScopeCoroutine(
      unit_lowerer, ctor_frame, output.span, params, completion,
      [&](const WalkFrame& frame,
          std::span<const mir::LocalId> taken) -> diag::Result<void> {
        mir::Builder body = frame.Builder();
        ExprLowerer expr_lowerer = lowerer.Expressions();
        auto matured = BuildOccurrencesWaitStmt(
            expr_lowerer, frame,
            BuildToInt64Call(
                unit, body,
                body.ReadLocal(taken[0], unit.builtins.longint_type)),
            [&](mir::Builder in, const WalkFrame& at) {
              return ReadOwnCell(
                  lowerer, in, at, occurrence, unit.builtins.event);
            });
        if (!matured) return std::unexpected(std::move(matured.error()));
        body.AppendStmt(*std::move(matured));
        auto amount = std::visit(
            Overloaded{
                [&](const hir::NoSkew&) -> diag::Result<mir::ExprId> {
                  return delay_amount(body, frame, std::nullopt);
                },
                [&](const hir::DelaySkew& skew) -> diag::Result<mir::ExprId> {
                  return delay_amount(body, frame, skew.delay);
                },
                // The next such edge of the clocking event's own signal, and
                // the delay after it where the skew writes one.
                [&](const hir::EdgeSkew& skew) -> diag::Result<mir::ExprId> {
                  const auto* clock =
                      block.event.entries.size() == 1
                          ? std::get_if<hir::ValueChange>(
                                &block.event.entries.front().occurrence)
                          : nullptr;
                  if (clock == nullptr) {
                    throw InternalError(
                        "LowerClockingLanding: an output skewed by an edge is "
                        "carried only where the clocking event is an edge of "
                        "one signal");
                  }
                  hir::ValueChange edge = *clock;
                  edge.edge = skew.edge;
                  auto waited = BuildEventWaitStmt(
                      expr_lowerer, frame, body,
                      hir::EventControl{
                          .entries = {hir::EventEntry{
                              .occurrence = std::move(edge),
                              .condition = std::nullopt}}});
                  if (!waited) {
                    return std::unexpected(std::move(waited.error()));
                  }
                  body.AppendStmt(*std::move(waited));
                  return delay_amount(body, frame, skew.delay);
                }},
            output.output->skew);
        if (!amount) return std::unexpected(std::move(amount.error()));
        auto [entry, arguments] = RegionAfterArguments(
            lowerer, body, RegionOperand(unit, body, support::Region::kReNba),
            *amount,
            {.integral = support::BuiltinFn::kResumeInRegionAfter,
             .real = support::BuiltinFn::kResumeInRegionAfterReal});
        const mir::ExprId resumed = body.Add(
            mir::MakeRuntimeCall(
                unit, body, mir::Direct{.target = entry}, std::move(arguments),
                mir::WaitBuiltBy(unit.types, entry)));
        body.AppendStmt(BuildStopStmt(unit_lowerer, frame, resumed));
        if (commit.has_value()) {
          auto committed = BuildPassCommitStmt(lowerer, frame, output, *commit);
          if (!committed) {
            return std::unexpected(std::move(committed.error()));
          }
          body.AppendStmt(*std::move(committed));
        }
        body.AppendStmt(
            mir::ReturnStmt{
                .value = body.Add(
                    mir::Expr{
                        .data = mir::CompositeExpr{.parts = {}},
                        .type = completion})});
        return {};
      });
}

}  // namespace lyra::lowering::hir_to_mir
