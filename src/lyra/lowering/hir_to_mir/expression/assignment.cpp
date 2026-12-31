#include "lyra/lowering/hir_to_mir/expression/assignment.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/inc_dec_op.hpp"
#include "lyra/hir/reads_storage_only.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/closure_builder.hpp"
#include "lyra/lowering/hir_to_mir/deferred_effect.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/operators.hpp"
#include "lyra/lowering/hir_to_mir/expression/saved_values.hpp"
#include "lyra/lowering/hir_to_mir/lvalue.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/frame_size.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/same_expression.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/callable_bounds.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// What a deferred update does with two operands that are the same expression.
enum class AlikeOperands : std::uint8_t {
  // Evaluating one may do more than read, as a call does, so each is evaluated
  // and kept.
  kKeptApart,
  // Everything the update is made of only reads, so nothing changes what
  // another reads and the two are one value, kept once.
  kKeptOnce,
};

// What a deferred update keeps of the statements it is made of: each value one
// of them reads, evaluated where the statement is reached and captured by the
// closure performing the update (LRM 10.4.2).
class KeptOperands {
 public:
  KeptOperands(
      UnitLowerer& unit_lowerer, ClosureBuilder& closure, AlikeOperands alike)
      : unit_lowerer_(&unit_lowerer), closure_(&closure), alike_(alike) {
  }

  [[nodiscard]] auto Closure() const -> ClosureBuilder& {
    return *closure_;
  }

  // The value `operand` has where `outer` is lowering, as the body reads it.
  auto Value(const WalkFrame& outer, mir::ExprId operand) -> mir::ExprId {
    const mir::Builder outer_block = outer.Builder();
    // A constant is the same value whenever the body runs, so the body states
    // it itself.
    const mir::Expr& value = outer_block.Get(operand);
    if (mir::IsConstant(value.data)) return BodyAt(outer).Add(value);
    return BodyAt(outer).Read(Place(outer, operand));
  }

  // The same as the place it is kept in, for one a path is rooted at.
  auto Place(const WalkFrame& outer, mir::ExprId operand) -> mir::ExprId {
    mir::Builder body = BodyAt(outer);
    return body.Add(
        closure_->Bindings().MakeBindingPlace(Binding(outer, operand), body));
  }

  // What builds into the body from the statement `outer` is lowering.
  [[nodiscard]] auto BodyAt(const WalkFrame& outer) const -> mir::Builder {
    return closure_->Body().At(outer.span);
  }

 private:
  struct Kept {
    mir::ExprId operand;
    BodyBindingRef binding;
  };

  auto Binding(const WalkFrame& outer, mir::ExprId operand) -> BodyBindingRef {
    switch (alike_) {
      case AlikeOperands::kKeptApart:
        return SnapshotBindingIntoClosure(
            *unit_lowerer_, outer, *closure_, operand);
      case AlikeOperands::kKeptOnce: {
        const auto known = std::ranges::find_if(kept_, [&](const Kept& kept) {
          return mir::IsSameExpression(
              *outer.current_block, kept.operand, operand);
        });
        if (known != kept_.end()) return known->binding;
        const BodyBindingRef binding = SnapshotBindingIntoClosure(
            *unit_lowerer_, outer, *closure_, operand);
        kept_.push_back(Kept{.operand = operand, .binding = binding});
        return binding;
      }
    }
    throw InternalError("KeptOperands: unknown way alike operands are kept");
  }

  UnitLowerer* unit_lowerer_;
  ClosureBuilder* closure_;
  AlikeOperands alike_;
  std::vector<Kept> kept_;
};

// The owner of a target as the body reaches it, evaluated once at submit time
// and captured (LRM 10.4.2). A target may not be automatic, so the storage it
// names lives for the whole run, and the body writes it as an assignment
// written there would. What reaches that storage may not: a `ref static`
// argument of an automatic subroutine is a reference its frame holds (LRM
// 13.5.2). So a place that is a reference is captured as the reference itself,
// as a move closure captures the pointer it would dereference, and any other
// place is captured as its address. A property of an object is reached on its
// object, so the write the body makes is opened on that object then and is the
// one that tells it: a handle's value is captured, and the object the running
// body is entered on is the body's own receiver, which carries a share of it
// as a lambda naming a member captures `this`, so the update keeps the object
// it lands on alive however long it waits.
auto FrozenOwner(
    mir::CompilationUnit& unit, const WalkFrame& outer_frame,
    KeptOperands& kept, const PathOwner& owner) -> PathOwner {
  mir::Builder outer_block = outer_frame.Builder();
  mir::Builder body = kept.BodyAt(outer_frame);
  const auto object_in_closure = [&](const ObjectProperty& property) {
    switch (property.object_is) {
      case ObjectIs::kThis:
        return body.Add(MakeSelfRefExpr(kept.Closure().Frame()));
      case ObjectIs::kOperand:
        return kept.Value(outer_frame, property.object);
    }
    throw InternalError("FrozenOwner: unknown way an object is reached");
  };
  return std::visit(
      Overloaded{
          [&](mir::ExprId place) -> PathOwner {
            const mir::TypeId type = outer_block.Get(place).type;
            if (unit.types.Get(type).Borrows()) {
              return kept.Place(
                  outer_frame, outer_block.AsValue(unit.types, place));
            }
            const mir::ExprId address = outer_block.Add(
                mir::MakeAddressOfExpr(
                    place,
                    mir::BorrowedPointerTo(
                        unit.types, type, support::Mutability::kMutable)));
            return body.Deref(
                unit.types, kept.Value(outer_frame, address), type);
          },
          [&](const ObjectProperty& property) -> PathOwner {
            return ObjectProperty{
                .object = object_in_closure(property),
                .object_is = property.object_is,
                .property = property.property,
                .type = property.type};
          }},
      owner);
}

// Rebuilds a target's descent onto its frozen owner. The descent is restated
// over the capture with every coordinate snapshotted by value, so the body
// writes the part the statement named at submit time (LRM 10.4.2).
auto FreezeTarget(
    mir::CompilationUnit& unit, const WalkFrame& outer_frame,
    KeptOperands& kept, const AccessPath& target) -> AccessPath {
  AccessPath frozen = target;
  frozen.owner = FrozenOwner(unit, outer_frame, kept, target.owner);
  frozen.descent.ForEachOperand([&](mir::ExprId& coordinate) {
    coordinate = kept.Value(outer_frame, coordinate);
  });
  return frozen;
}

// What a deferred update writes, and where it writes it, once both are frozen
// into a closure's environment: the value is snapshotted, then the navigation
// to the place's owner is evaluated where the statement is reached and
// captured as the owner above, and the descent above it is restated over that
// capture with its coordinates snapshotted. LRM 10.4.2 settles both there,
// however much later the update runs, in an order it leaves open, and the
// value runs first as it does for every other write.
auto FreezeShare(
    mir::CompilationUnit& unit, const WalkFrame& outer_frame,
    KeptOperands& kept, const Share& share_in_outer) -> Share {
  const mir::ExprId value = kept.Value(outer_frame, share_in_outer.value);
  return Share{
      .place = FreezeTarget(unit, outer_frame, kept, share_in_outer.place),
      .value = value};
}

auto FreezeShares(
    mir::CompilationUnit& unit, const WalkFrame& outer_frame,
    KeptOperands& kept, std::span<const Share> shares) -> std::vector<Share> {
  std::vector<Share> frozen;
  frozen.reserve(shares.size());
  for (const Share& share : shares) {
    frozen.push_back(FreezeShare(unit, outer_frame, kept, share));
  }
  return frozen;
}

// Writes each of `frozen` in `body`, the body of the update keeping them.
void StoreEach(
    const mir::CompilationUnit& unit, mir::Builder body,
    std::span<const Share> frozen) {
  for (const Share& share : frozen) {
    body.AppendStmt(
        mir::ExprStmt{
            .expr = body.Add(
                BuildStoreExpr(unit, body, share.place, share.value))});
  }
}

// The stores one nonblocking assignment makes, as one update due later. The
// source wrote one statement, so however many places it writes they are frozen
// together and due at one placement, which is what makes a control on the
// assignment read once and land every share in the same slot (LRM 9.4.5,
// 10.4.2).
auto BuildDeferredStores(
    ExprLowerer& lowerer, WalkFrame frame,
    const std::optional<hir::NonBlockingControl>& control,
    std::span<const Share> shares) -> diag::Result<mir::Expr> {
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  return BuildDeferredEffect(
      lowerer, frame, control,
      [&](ClosureBuilder& closure) -> diag::Result<std::vector<Share>> {
        KeptOperands kept(lowerer.Owner(), closure, AlikeOperands::kKeptApart);
        return FreezeShares(unit, frame, kept, shares);
      },
      [&](mir::Builder body, const std::vector<Share>& frozen) {
        StoreEach(unit, body, frozen);
      });
}

// What the nonblocking assignment `assign` writes in each place, and where,
// evaluated in `frame`, where its statement is reached (LRM 10.4.2). What a
// join takes is evaluated once, before any member is, since a member may
// evaluate what its path computes where it is named.
auto DeferredShares(
    ExprLowerer& lowerer, const WalkFrame& frame, const hir::AssignExpr& assign)
    -> diag::Result<std::vector<Share>> {
  auto rhs = lowerer.LowerExpr(lowerer.HirExprs().Get(assign.rhs), frame);
  if (!rhs) return std::unexpected(std::move(rhs.error()));
  mir::ExprId value = frame.Builder().Add(*std::move(rhs));
  const hir::Expr& lhs = lowerer.HirExprs().Get(assign.lhs);
  if (IsJoin(lowerer, lhs)) value = EvaluatedOnce(frame, value);
  auto target = LowerLvalue(lowerer, lhs, frame);
  if (!target) return std::unexpected(std::move(target.error()));
  return Shares(lowerer, frame, *target, value);
}

// The most bytes one closure keeps for the updates of several statements. What
// a closure costs the run is worth some twenty small writes, so by here each
// statement's part of it is small. One this large, with the addresses its last
// statement adds, lies in the storage the run keeps effects in rather than in
// an allocation of its own, which would cost more than sharing saves.
constexpr std::size_t kMostBytesKeptTogether = 512;

// The operator an increment or a decrement applies to what its target holds,
// with one as the other operand (LRM 11.4.2).
auto StepOperator(hir::IncDecOp op) -> hir::BinaryOp {
  switch (op) {
    case hir::IncDecOp::kPreInc:
    case hir::IncDecOp::kPostInc:
      return hir::BinaryOp::kAdd;
    case hir::IncDecOp::kPreDec:
    case hir::IncDecOp::kPostDec:
      return hir::BinaryOp::kSub;
  }
  throw InternalError("StepOperator: unknown increment or decrement operator");
}

auto One(const mir::CompilationUnit& unit, mir::Builder block, mir::TypeId type)
    -> mir::ExprId {
  return ConvertToType(unit, block, mir::BuildIntLiteral(unit, block, 1), type);
}

// What an assignment operator computes from what its target held and its
// operand (LRM 11.4.1): the operator carried out at the type its operands fix
// between them (LRM 11.6.1 Table 11-21, 11.8.1). What the target held is an
// operand of that operator, so it is taken to that type as a context-determined
// operand is (LRM 11.8.2). The answer is of that type, and assigning it is
// what brings it to the target's.
auto AppliedTo(
    mir::CompilationUnit& unit, mir::Builder block,
    const hir::CompoundAssignOperator& compound, mir::TypeId applied_at,
    mir::ExprId held, mir::ExprId operand) -> mir::ExprId {
  return block.Add(BuildMirBinaryExpr(
      unit, block, compound.op,
      ConvertToPropagatedType(unit, block, held, applied_at), operand,
      applied_at));
}

// Where an assignment writes and what it stores there: the right-hand side
// into the target, or, for a compound one, the operator applied to what the
// target held (LRM 11.4.1), with the target reached once for the read and the
// write. The target's index expressions run first, as written, then what the
// operator applies, and only then is the target reached, as rustc forms a
// built-in assign-op's place only after its operand: nothing of the design
// runs while the access is open, so nothing can end what it reached.
struct AssignedStore {
  AccessPath target;
  mir::ExprId stored;
};

auto StoreOf(
    UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const hir::AssignExpr& assign, AccessPath target, mir::ExprId rhs)
    -> AssignedStore {
  if (!assign.compound.has_value()) {
    return AssignedStore{.target = std::move(target), .stored = rhs};
  }
  AccessPath settled = Settled(unit_lowerer.Unit(), frame, std::move(target));
  const mir::ExprId operand = EvaluatedOnce(frame, rhs);
  ReadThenWritten reached =
      ReadModifyWrite(unit_lowerer.Unit(), frame, std::move(settled));
  const mir::ExprId applied = AppliedTo(
      unit_lowerer.Unit(), frame.Builder(), *assign.compound,
      unit_lowerer.TranslateType(assign.compound->applied_at), reached.incoming,
      operand);
  return AssignedStore{.target = std::move(reached.place), .stored = applied};
}

// An increment or a decrement of a join, as steps of `frame`'s block: the
// members reached and read together, the step applied at `type`, and each
// member given its share of the result (LRM 11.4.2, 11.4.12). Answers what the
// members held before and after.
struct SteppedJoin {
  mir::ExprId before;
  mir::ExprId after;
};

auto StepJoin(
    ExprLowerer& lowerer, const WalkFrame& frame, const hir::IncDecExpr& inc,
    const hir::Expr& target, std::optional<mir::TypeId> type)
    -> diag::Result<SteppedJoin> {
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  auto lvalue = LowerLvalue(lowerer, target, frame);
  if (!lvalue) return std::unexpected(std::move(lvalue.error()));
  auto reached = ReadModifyWrite(lowerer.Owner(), frame, *std::move(lvalue));
  if (!reached) return std::unexpected(std::move(reached.error()));
  const mir::TypeId stepped_at = type.value_or(reached->lvalue.type);
  const mir::ExprId before = EvaluatedOnce(
      frame, ConvertToType(unit, block, reached->incoming, stepped_at));
  const mir::ExprId after = EvaluatedOnce(
      frame, block.Add(BuildMirBinaryExpr(
                 unit, block, StepOperator(inc.op), before,
                 One(unit, block, stepped_at), stepped_at)));
  auto stored = AppendStores(lowerer, frame, reached->lvalue, after);
  if (!stored) return std::unexpected(std::move(stored.error()));
  return SteppedJoin{.before = before, .after = after};
}

}  // namespace

auto AssignToJoin(
    ExprLowerer& lowerer, const WalkFrame& frame, const hir::AssignExpr& assign,
    const hir::Expr& lhs) -> diag::Result<mir::ExprId> {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();

  auto rhs_or = lowerer.LowerExpr(lowerer.HirExprs().Get(assign.rhs), frame);
  if (!rhs_or) return std::unexpected(std::move(rhs_or.error()));
  // What is stored is evaluated once, before any member is written, which is
  // what makes `{a, b} = {b, a}` swap, and it is the assignment's value (LRM
  // 11.3.6). A plain assignment's value runs before its target, and a member
  // may evaluate what its path computes where it is named, so the value is
  // held before any member is.
  mir::ExprId value = block.Add(*std::move(rhs_or));
  if (!assign.compound.has_value()) {
    value = EvaluatedOnce(frame, value);
  }
  auto lvalue_or = LowerLvalue(lowerer, lhs, frame);
  if (!lvalue_or) return std::unexpected(std::move(lvalue_or.error()));
  Lvalue lvalue = *std::move(lvalue_or);

  // An assignment operator applies to what the members hold together, with
  // every member reached once for the read and the write (LRM 11.4.1): the
  // members' index expressions first, then what it applies, then the members.
  if (assign.compound.has_value()) {
    ForEachPlace(lvalue, [&](AccessPath& place) {
      place = Settled(unit, frame, std::move(place));
    });
    const mir::ExprId operand = EvaluatedOnce(frame, value);
    auto reached = ReadModifyWrite(unit_lowerer, frame, std::move(lvalue));
    if (!reached) return std::unexpected(std::move(reached.error()));
    lvalue = std::move(reached->lvalue);
    value = EvaluatedOnce(
        frame, AppliedTo(
                   unit, block, *assign.compound,
                   unit_lowerer.TranslateType(assign.compound->applied_at),
                   reached->incoming, operand));
  }

  auto written = AppendStores(lowerer, frame, lvalue, value);
  if (!written) return std::unexpected(std::move(written.error()));
  return value;
}

auto OnlySchedulesAnUpdate(
    const ExprLowerer& lowerer, const hir::AssignExpr& assign) -> bool {
  const auto* deferred = std::get_if<hir::NonBlockingEffect>(&assign.timing);
  if (deferred == nullptr || deferred->control.has_value()) return false;
  const auto only_reads = [&](hir::ExprId expr) {
    return hir::ReadsStorageOnly(
        lowerer.Owner().Hir(), lowerer.HirExprs(), expr);
  };
  // Cutting a stream into a target's parts may find too few bits (LRM
  // 11.4.14.3).
  return !std::holds_alternative<hir::StreamingConcatExpr>(
             lowerer.HirExprs().Get(assign.lhs).data) &&
         only_reads(assign.rhs) && only_reads(assign.lhs);
}

auto LowerUpdates(
    ExprLowerer& lowerer, const WalkFrame& frame,
    std::span<const ScheduledUpdate> updates)
    -> diag::Result<std::vector<mir::Stmt>> {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  const auto value_bytes = [&](const ScheduledUpdate& update) {
    return mir::CaptureBytesOf(
        unit, unit_lowerer.TranslateType(
                  lowerer.HirExprs().Get(update.assign->rhs).type));
  };
  std::vector<mir::Stmt> lowered;
  while (!updates.empty()) {
    const source::SpanId first = updates.front().span;
    BlockBuilder steps(frame.WithSpan(first));
    AppendScheduleAfterReturnRequirement(unit_lowerer, steps.Frame());
    ClosureBuilder closure(unit, steps.Frame(), support::ClosureKind::kFn);
    KeptOperands kept(unit_lowerer, closure, AlikeOperands::kKeptOnce);
    std::size_t count = 0;
    for (const ScheduledUpdate& update : updates) {
      const bool fits = closure.CapturedBytes() + value_bytes(update) <=
                        kMostBytesKeptTogether;
      if (count > 0 && !fits) break;
      const diag::FailureContext at(update.span);
      const WalkFrame stated = steps.Frame().WithSpan(update.span);
      auto shares = diag::WithFallbackSpan(
          DeferredShares(lowerer, stated, *update.assign), update.span);
      if (!shares) return std::unexpected(std::move(shares.error()));
      StoreEach(
          unit, kept.BodyAt(stated), FreezeShares(unit, stated, kept, *shares));
      ++count;
    }
    mir::Builder inside = steps.Body();
    inside.AppendStmt(
        mir::ExprStmt{
            .expr = inside.Add(KeepInThisSlot(
                lowerer, steps.Frame(), count, closure.BuildVoid()))});
    mir::Stmt scheduling = steps.BuildStatement();
    scheduling.span = first;
    lowered.push_back(std::move(scheduling));
    updates = updates.subspan(count);
  }
  return lowered;
}

auto LowerHirAssignWrite(
    ExprLowerer& lowerer, WalkFrame frame, const hir::AssignExpr& a)
    -> diag::Result<mir::Expr> {
  if (a.compound.has_value() &&
      std::holds_alternative<hir::NonBlockingEffect>(a.timing)) {
    throw InternalError(
        "LowerHirAssignWrite: compound assignment with non-blocking timing "
        "is not a legal SV form (LRM A.6.2 grammar)");
  }
  const hir::Expr& lhs = lowerer.HirExprs().Get(a.lhs);
  // A drive's target and its landing reach one instance through a virtual
  // interface, evaluated once for both (LRM 14.16).
  std::vector<BoundExpr> bound;
  if (const auto handle = DriveHandleOf(lowerer, a)) {
    auto saved = SaveValues(lowerer, std::span(&*handle, 1), frame);
    if (!saved) return std::unexpected(std::move(saved.error()));
    bound = *std::move(saved);
    frame = frame.WithBoundExprs(bound);
  }
  // What a write to the target is belongs to the store, and what belongs here
  // is when it takes place, which only a nonblocking assignment puts off (LRM
  // 10.4.2).
  if (const auto* deferred = std::get_if<hir::NonBlockingEffect>(&a.timing)) {
    auto shares = DeferredShares(lowerer, frame, a);
    if (!shares) return std::unexpected(std::move(shares.error()));
    return BuildDeferredStores(lowerer, frame, deferred->control, *shares);
  }
  // A write to one place is the store itself. A write to a join takes several
  // steps, so it is a sequence of them standing where the expression does.
  if (IsJoin(lowerer, lhs)) {
    BlockBuilder steps(frame);
    auto value = AssignToJoin(lowerer, steps.Frame(), a, lhs);
    if (!value) return std::unexpected(std::move(value.error()));
    return steps.Build(*value);
  }
  mir::Builder block = frame.Builder();

  auto rhs_or = lowerer.LowerExpr(lowerer.HirExprs().Get(a.rhs), frame);
  if (!rhs_or) return std::unexpected(std::move(rhs_or.error()));
  const mir::ExprId rhs_id = block.Add(*std::move(rhs_or));
  auto lhs_or = lowerer.LowerLhsExpr(lhs, frame);
  if (!lhs_or) return std::unexpected(std::move(lhs_or.error()));

  // The store brings what is stored to the target's type.
  const auto [target, stored] =
      StoreOf(lowerer.Owner(), frame, a, *std::move(lhs_or), rhs_id);
  return BuildStoreExpr(lowerer.Owner().Unit(), block, target, stored);
}

auto LowerHirAssignExpr(
    ExprLowerer& lowerer, WalkFrame frame, const hir::AssignExpr& a,
    mir::TypeId result_type) -> diag::Result<mir::Expr> {
  if (!std::holds_alternative<hir::ImmediateEffect>(a.timing)) {
    throw InternalError(
        "LowerHirAssignExpr: a nonblocking assignment is a statement and has "
        "no value (LRM 10.4.2) -- please report this as a bug");
  }
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  BlockBuilder steps(frame);
  mir::Builder body = steps.Body();
  const hir::Expr& lhs = lowerer.HirExprs().Get(a.lhs);
  if (IsJoin(lowerer, lhs)) {
    auto value = AssignToJoin(lowerer, steps.Frame(), a, lhs);
    if (!value) return std::unexpected(std::move(value.error()));
    return steps.Build(ConvertToType(unit, body, *value, result_type));
  }

  auto rhs_or = lowerer.LowerExpr(lowerer.HirExprs().Get(a.rhs), steps.Frame());
  if (!rhs_or) return std::unexpected(std::move(rhs_or.error()));
  const mir::ExprId rhs_id = body.Add(*std::move(rhs_or));
  auto target_or = lowerer.LowerLhsExpr(lhs, steps.Frame());
  if (!target_or) return std::unexpected(std::move(target_or.error()));

  // What the assignment stores is its value (LRM 11.3.6), so that is computed
  // once, held, and both written and yielded; the target read again after the
  // write would answer differently where the write is dropped.
  const auto [target, stored] =
      StoreOf(lowerer.Owner(), steps.Frame(), a, *std::move(target_or), rhs_id);
  const mir::LocalId value = DeclareLocal(
      steps.Frame(), ConvertToType(unit, body, stored, result_type));
  const auto read_value = [&] { return body.ReadLocal(value, result_type); };
  body.AppendStmt(
      mir::ExprStmt{
          .expr = body.Add(BuildStoreExpr(unit, body, target, read_value()))});
  return steps.Build(read_value());
}

auto LowerHirIncDecWrite(
    ExprLowerer& lowerer, WalkFrame frame, const hir::IncDecExpr& inc)
    -> diag::Result<mir::Expr> {
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  const hir::Expr& target = lowerer.HirExprs().Get(inc.target);
  if (IsJoin(lowerer, target)) {
    BlockBuilder steps(frame);
    auto stepped = StepJoin(lowerer, steps.Frame(), inc, target, std::nullopt);
    if (!stepped) return std::unexpected(std::move(stepped.error()));
    return steps.Build(stepped->after);
  }
  auto target_or = lowerer.LowerLhsExpr(target, frame);
  if (!target_or) return std::unexpected(std::move(target_or.error()));
  // The target is reached once for the read and the write (LRM 11.4.2).
  const ReadThenWritten reached =
      ReadModifyWrite(lowerer.Owner().Unit(), frame, *std::move(target_or));
  const mir::TypeId type = block.Get(reached.incoming).type;
  return BuildStoreExpr(
      unit, block, reached.place,
      block.Add(BuildMirBinaryExpr(
          unit, block, StepOperator(inc.op), reached.incoming,
          One(unit, block, type), type)));
}

auto LowerHirIncDecExpr(
    ExprLowerer& lowerer, WalkFrame frame, const hir::IncDecExpr& inc,
    mir::TypeId result_type) -> diag::Result<mir::Expr> {
  mir::CompilationUnit& unit = lowerer.Owner().Unit();
  BlockBuilder steps(frame);
  mir::Builder body = steps.Body();
  const bool yields_before =
      inc.op == hir::IncDecOp::kPostInc || inc.op == hir::IncDecOp::kPostDec;
  const hir::Expr& target = lowerer.HirExprs().Get(inc.target);
  if (IsJoin(lowerer, target)) {
    auto stepped = StepJoin(lowerer, steps.Frame(), inc, target, result_type);
    if (!stepped) return std::unexpected(std::move(stepped.error()));
    return steps.Build(yields_before ? stepped->before : stepped->after);
  }
  auto target_or = lowerer.LowerLhsExpr(target, steps.Frame());
  if (!target_or) return std::unexpected(std::move(target_or.error()));

  // The value before the step and the value after it are both held, since a
  // postfix form yields the first and the write stores the second (LRM
  // 11.4.2), and the target is reached once for the read and the write.
  const ReadThenWritten reached = ReadModifyWrite(
      lowerer.Owner().Unit(), steps.Frame(), *std::move(target_or));
  const mir::LocalId before = DeclareLocal(
      steps.Frame(), ConvertToType(unit, body, reached.incoming, result_type));
  const auto read = [&](mir::LocalId local) {
    return body.ReadLocal(local, result_type);
  };
  const mir::ExprId lhs = read(before);
  const mir::ExprId rhs = One(unit, body, result_type);
  const mir::LocalId after = DeclareLocal(
      steps.Frame(),
      body.Add(BuildMirBinaryExpr(
          unit, body, StepOperator(inc.op), lhs, rhs, result_type)));
  body.AppendStmt(
      mir::ExprStmt{
          .expr = body.Add(
              BuildStoreExpr(unit, body, reached.place, read(after)))});
  return steps.Build(read(yields_before ? before : after));
}

}  // namespace lyra::lowering::hir_to_mir
