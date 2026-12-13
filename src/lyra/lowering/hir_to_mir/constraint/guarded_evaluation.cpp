#include <algorithm>
#include <cstddef>
#include <expected>
#include <functional>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/component_index.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/case_keyword.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/place.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/condition.hpp"
#include "lyra/lowering/hir_to_mir/constraint/constraint_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/constraint/constraint_writer.hpp"
#include "lyra/lowering/hir_to_mir/default_value.hpp"
#include "lyra/lowering/hir_to_mir/expression/evaluation_domain.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/operators.hpp"
#include "lyra/lowering/hir_to_mir/expression/selects.hpp"
#include "lyra/lowering/hir_to_mir/predicate.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/value_operations.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/value_parts.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// The handle `id` reads a property through or calls a method on, where the
// object it names may be none: `this` names the object the constraint is
// evaluated in, and the object a call of `randomize()` is made on is one (LRM
// 8.4, 18.7).
auto HandleReadThrough(const ConstraintWriter& w, hir::ExprId id)
    -> std::optional<hir::ExprId> {
  const hir::Expr& expr = HirExpr(w, id);
  std::optional<hir::ExprId> handle;
  if (const auto* e = std::get_if<hir::ClassPropertyAccessExpr>(&expr.data)) {
    handle = e->base_value;
  } else if (const auto* call = std::get_if<hir::CallExpr>(&expr.data)) {
    if (const auto* method = std::get_if<hir::MethodCallRef>(&call->callee)) {
      handle = method->receiver;
    }
  }
  if (!handle.has_value()) {
    return std::nullopt;
  }
  const auto* primary =
      std::get_if<hir::PrimaryExpr>(&HirExpr(w, *handle).data);
  if (primary != nullptr &&
      (std::holds_alternative<hir::ThisHandle>(primary->data) ||
       std::holds_alternative<hir::RandomizedObject>(primary->data))) {
    return std::nullopt;
  }
  return handle;
}

// A read that may meet an error of its own (LRM 18.5.12): a property read or a
// method call through a handle, which has no object to act on where the handle
// is null (LRM 8.4), and a member read of a tagged union, which has no value
// where the tag names another member (LRM 11.9).
struct HandleRead {
  hir::ExprId handle;
};
struct TaggedMemberRead {
  hir::ExprId tagged;
  base::ComponentIndex member;
};
using FallibleRead = std::variant<HandleRead, TaggedMemberRead>;

// The read `id` is, where it may meet an error of its own.
auto FallibleReadOf(const ConstraintWriter& w, hir::ExprId id)
    -> std::optional<FallibleRead> {
  if (const std::optional<hir::ExprId> handle = HandleReadThrough(w, id)) {
    return HandleRead{.handle = *handle};
  }
  const auto* member = std::get_if<hir::MemberAccessExpr>(&HirExpr(w, id).data);
  if (member == nullptr) {
    return std::nullopt;
  }
  const UnitLowerer& owner = w.Lowerer().Owner();
  if (!TagRequiredByMember(
           owner, owner.Hir().types.Get(HirExpr(w, member->base_value).type),
           member->field_index)
           .has_value()) {
    return std::nullopt;
  }
  return TaggedMemberRead{
      .tagged = member->base_value, .member = member->field_index};
}

// Whether the union `tagged` lies among the bits of a variable of the problem
// whose value the call may choose -- a packed structure or array holding it,
// never a tagged union, which is never random (LRM 18.4) -- bits the problem
// holds whatever member the tag names.
auto LiesInBitsOfVariable(const ConstraintWriter& w, hir::ExprId tagged)
    -> bool {
  const std::optional<hir::Projection> projection =
      hir::ProjectionOf(w.Lowerer().HirExprs(), tagged);
  if (!projection.has_value() || !IsIntegral(w, projection->from)) {
    return false;
  }
  const hir::ExprId whole = projection->from;
  return (NamesVariable(w, whole) &&
          MayHoldChosenValue(w, HirExpr(w, whole).type)) ||
         LiesInBitsOfVariable(w, whole);
}

// The read reaching the part `id` carries out, where it may meet an error of
// its own. A member of a union lying among the bits of a variable of the
// problem is a place among those bits, reached without reading the tag, which
// only a read of the member's value tests (LRM 7.3.2, 11.9).
auto ReachingReadOf(const ConstraintWriter& w, hir::ExprId id)
    -> std::optional<FallibleRead> {
  std::optional<FallibleRead> read = FallibleReadOf(w, id);
  if (read.has_value()) {
    if (const auto* tag = std::get_if<TaggedMemberRead>(&*read);
        tag != nullptr && LiesInBitsOfVariable(w, tag->tagged)) {
      return std::nullopt;
    }
  }
  return read;
}

// Whether reaching the part `name` carries out a read, or evaluates a position
// it is selected at or the value a static member is named through, that may
// meet an error of its own.
auto ReachMayMeetError(const ConstraintWriter& w, hir::ExprId name) -> bool {
  const Reach reach = ReachOf(w, name);
  if (reach.ignored.has_value() && MayMeetError(w, *reach.ignored)) {
    return true;
  }
  return std::ranges::any_of(
      reach.projections, [&](const hir::Projection& step) {
        return ReachingReadOf(w, step.select).has_value() ||
               std::ranges::any_of(
                   PositionsOf(w, step), [&](const Position& position) {
                     return MayMeetError(w, position.expr);
                   });
      });
}

// `then` written where each of `ids` can be evaluated, and `cannot` where one
// cannot.
auto WhereEachEvaluable(
    const ConstraintWriter& w, std::span<const hir::ExprId> ids,
    const PartStatement& then, const ErrorStatement& cannot)
    -> diag::Result<void> {
  if (ids.empty()) {
    return then(w);
  }
  return WhereEvaluable(
      w, ids.front(),
      [&](const ConstraintWriter& at) {
        return WhereEachEvaluable(at, ids.subspan(1), then, cannot);
      },
      cannot);
}

// `then` written with `id` bound to its value, evaluated once where the frame
// does not bind it already.
auto WithHeld(
    const ConstraintWriter& w, hir::ExprId id, const PartStatement& then)
    -> diag::Result<void> {
  if (w.Frame().Binds(id)) {
    return then(w);
  }
  auto value = Evaluated(w, id);
  if (!value) return std::unexpected(std::move(value.error()));
  return WithBound(w, id, *value, then);
}

// `then` written where the handle `handle` names an object, and `absent` where
// it names none (LRM 8.4). The handle is evaluated once and bound for `then`,
// so every read through it reaches the object tested.
auto WhereObjectIsNamed(
    const ConstraintWriter& w, hir::ExprId handle, const PartStatement& then,
    const PartStatement& absent) -> diag::Result<void> {
  return WithHeld(
      w, handle, [&](const ConstraintWriter& at) -> diag::Result<void> {
        auto held = Evaluated(at, handle);
        if (!held) return std::unexpected(std::move(held.error()));
        mir::CompilationUnit& unit = at.Unit();
        mir::Builder block = at.Block();
        const mir::ExprId is_null = ReduceToCondition(
            unit, block,
            BuildCaseEquality(
                unit, block, *held,
                block.Add(
                    mir::Expr{
                        .data = mir::NullLiteral{},
                        .type = MirTypeOf(at, handle)})));
        return WhereHolds(
            at, BuildConditionNot(unit, block, is_null), then, absent);
      });
}

// `then` written where the read `read` that `id` carries out succeeds, and
// `absent` where what it reads is not there, handed the error the read is: a
// handle naming no object (LRM 8.4), a tag naming another member (LRM 11.9).
// The handle or the union is evaluated once and bound for `then`, so the value
// tested is the one read. Where there is no such read, `then` is written as
// it is.
auto WhereReadSucceeds(
    const ConstraintWriter& w, hir::ExprId id,
    const std::optional<FallibleRead>& read, const PartStatement& then,
    const ErrorStatement& absent) -> diag::Result<void> {
  if (!read.has_value()) {
    return then(w);
  }
  return std::visit(
      Overloaded{
          [&](const HandleRead& r) {
            return WhereObjectIsNamed(
                w, r.handle, then, [&](const ConstraintWriter& in) {
                  return absent(in, NoObjectTerm(in, id));
                });
          },
          [&](const TaggedMemberRead& r) {
            return WithHeld(
                w, r.tagged,
                [&](const ConstraintWriter& at) -> diag::Result<void> {
                  auto held = Evaluated(at, r.tagged);
                  if (!held) return std::unexpected(std::move(held.error()));
                  mir::Builder block = at.Block();
                  const mir::ExprId holds = BuildHoldsMember(
                      at.Lowerer().Owner(), block, *held,
                      HirExpr(at, r.tagged).type, r.member,
                      hir::CaseKeyword::kCase);
                  return WhereHolds(
                      at, ReduceToCondition(at.Unit(), block, holds), then,
                      [&](const ConstraintWriter& in) {
                        return absent(in, WrongTagTerm(in, id));
                      });
                });
          }},
      *read);
}

// Whether `expr` evaluates an operand only where the ones before it leave its
// value open -- `&&`, `||`, `->` and `?:` -- so that what an error one of its
// operands meets does to its value is its own to say (LRM 11.3.5, 18.5.12).
auto MayLeaveAnOperandUnevaluated(const hir::Expr& expr) -> bool {
  if (const auto* binary = std::get_if<hir::BinaryExpr>(&expr.data)) {
    return hir::SkipsAnOperand(binary->op);
  }
  return std::holds_alternative<hir::ConditionalExpr>(expr.data);
}

// Whether the evaluation `failure` keeps has met an error, as a condition of
// the body.
auto HasFailed(const ConstraintWriter& w, const EvaluationFailure& failure)
    -> mir::ExprId {
  mir::Builder block = w.Block();
  return ReduceToCondition(
      w.Unit(), block,
      block.ReadLocal(failure.failed, w.Unit().builtins.machine_bool));
}

// The statements recording in `failure` that the evaluation met `error`.
void RecordFailure(
    const ConstraintWriter& w, const EvaluationFailure& failure,
    mir::ExprId error) {
  w.Assign(failure.failed, w.Unit().builtins.machine_bool, w.Bool(true));
  w.AssignTerm(failure.error, error);
}

// `then` written with `id`, whose value the program decides by a search
// through its operands or a selection among them, bound to that value, and
// `cannot` handed the error its evaluation meets where it meets one (LRM
// 11.4.7, 11.4.11, 18.5.12).
auto WhereGuardedEvaluable(
    const ConstraintWriter& w, hir::ExprId id, const PartStatement& then,
    const ErrorStatement& cannot) -> diag::Result<void> {
  mir::CompilationUnit& unit = w.Unit();
  const EvaluationFailure failure{
      .failed = w.Bind(unit.builtins.machine_bool, w.Bool(false)),
      .error = w.Bind(unit.builtins.machine_int64, w.Machine(0))};
  const GuardedLowerer lowerer(w, failure);
  auto value = LowerAndAddOperand(lowerer, w.Frame(), id);
  if (!value) return std::unexpected(std::move(value.error()));
  const mir::TypeId type = w.Block().Get(*value).type;
  const mir::LocalId held = w.Bind(type, *value);
  return WhereHolds(
      w, HasFailed(w, failure),
      [&](const ConstraintWriter& at) {
        return cannot(at, at.ReadTerm(failure.error));
      },
      [&](const ConstraintWriter& at) {
        return WithBound(at, id, at.Block().ReadLocal(held, type), then);
      });
}

// `then` written where each read the name `name` is reached through can be
// carried out, `missing` where one finds nothing to read -- a handle naming no
// object (LRM 8.4), a tag naming another member (LRM 11.9) -- handed the error
// that read is, and `cannot` where a position it is selected at, or the value
// a static member is named through, cannot be evaluated (LRM 18.5.12). The
// way is taken from where it begins outward, each handle on it, and each union
// whose tag a read on it tests, evaluated once and bound for what follows, and
// a part the frame binds is reached already.
auto WhereReadsOnTheWaySucceed(
    const ConstraintWriter& w, hir::ExprId name, const PartStatement& then,
    const ErrorStatement& missing, const ErrorStatement& cannot)
    -> diag::Result<void> {
  if (!ReachMayMeetError(w, name)) {
    return then(w);
  }
  const Reach reach = ReachOf(w, name);
  const std::span<const hir::Projection> steps = reach.projections;
  // `then` written past the `taken` selects nearest where the way begins.
  std::function<diag::Result<void>(const ConstraintWriter&, std::size_t)> past =
      [&](const ConstraintWriter& at, std::size_t taken) -> diag::Result<void> {
    if (taken == steps.size()) {
      return then(at);
    }
    const hir::Projection& step = steps[steps.size() - 1 - taken];
    std::vector<hir::ExprId> positions;
    for (const Position& position : PositionsOf(w, step)) {
      positions.push_back(position.expr);
    }
    const PartStatement next = [&, taken](const ConstraintWriter& in) {
      return past(in, taken + 1);
    };
    return WhereEachEvaluable(
        at, positions,
        [&](const ConstraintWriter& in) {
          return WhereReadSucceeds(
              in, step.select, ReachingReadOf(in, step.select), next, missing);
        },
        cannot);
  };
  const PartStatement walk = [&](const ConstraintWriter& at) {
    return past(at, 0);
  };
  if (!reach.ignored.has_value()) {
    return walk(w);
  }
  return WhereEvaluable(w, *reach.ignored, walk, cannot);
}

// What evaluating `evaluation`, of type `type`, gives where the evaluation
// `failure` keeps has met no error, and the default of `type` where it has: a
// selection past an operand that met an error evaluates nothing more.
auto UnlessFailed(
    const ConstraintWriter* writer, EvaluationFailure failure,
    Evaluation evaluation, mir::TypeId type) -> Evaluation {
  return [writer, failure, evaluation = std::move(evaluation),
          type](const WalkFrame& at) -> diag::Result<mir::ExprId> {
    const ConstraintWriter w = writer->At(at);
    mir::Builder block = w.Block();
    const mir::LocalId given =
        w.Bind(type, block.Add(BuildDefaultValueExpr(w.Unit(), block, type)));
    auto stated = WhereHolds(
        w, HasFailed(w, failure), StatesNothing(),
        [&](const ConstraintWriter& in) -> diag::Result<void> {
          auto value = evaluation(in.Frame());
          if (!value) return std::unexpected(std::move(value.error()));
          in.Assign(given, type, *value);
          return {};
        });
    if (!stated) return std::unexpected(std::move(stated.error()));
    return block.ReadLocal(given, type);
  };
}

}  // namespace

auto MayMeetError(const ConstraintWriter& w, hir::ExprId id) -> bool {
  if (w.Frame().Binds(id)) {
    return false;
  }
  if (FallibleReadOf(w, id).has_value()) {
    return true;
  }
  return std::ranges::any_of(
      OperandsEvaluated(w, id),
      [&](hir::ExprId operand) { return MayMeetError(w, operand); });
}

auto ReachingEvaluates(const ConstraintWriter& w, hir::ExprId name) -> bool {
  return ReachMayMeetError(w, name) || TemporaryOf(w, name).has_value();
}

auto WhereEvaluable(
    const ConstraintWriter& w, hir::ExprId id, const PartStatement& then,
    const ErrorStatement& cannot) -> diag::Result<void> {
  if (!MayMeetError(w, id)) {
    return then(w);
  }
  if (MayLeaveAnOperandUnevaluated(HirExpr(w, id))) {
    return WhereGuardedEvaluable(w, id, then, cannot);
  }
  return WhereEachEvaluable(
      w, OperandsEvaluated(w, id),
      [&](const ConstraintWriter& at) {
        return WhereReadSucceeds(at, id, FallibleReadOf(at, id), then, cannot);
      },
      cannot);
}

auto WhereNamed(
    const ConstraintWriter& w, hir::ExprId name, const PartStatement& then,
    const ErrorStatement& missing, const ErrorStatement& cannot)
    -> diag::Result<void> {
  const std::optional<hir::ExprId> computed = TemporaryOf(w, name);
  if (!computed.has_value()) {
    return WhereReadsOnTheWaySucceed(w, name, then, missing, cannot);
  }
  return WhereEvaluable(
      w, *computed,
      [&](const ConstraintWriter& at) -> diag::Result<void> {
        if (auto r = WantVariables(at, *computed); !r) return r;
        return WithHeld(at, *computed, [&](const ConstraintWriter& held) {
          return WhereReadsOnTheWaySucceed(held, name, then, missing, cannot);
        });
      },
      cannot);
}

auto WhereReachable(
    const ConstraintWriter& w, hir::ExprId name, const PartStatement& then,
    const ErrorStatement& missing, const ErrorStatement& cannot)
    -> diag::Result<void> {
  const std::optional<PositionedElement> element = PositionedElementOf(w, name);
  if (!element.has_value()) {
    return WhereNamed(w, name, then, missing, cannot);
  }
  return WhereNamed(
      w, element->from,
      [&](const ConstraintWriter& at) {
        return WhereEvaluable(at, element->index.expr, then, cannot);
      },
      missing, cannot);
}

auto EvaluatedTerm(
    const ConstraintWriter& w, hir::ExprId id, const PartForm& form)
    -> diag::Result<mir::ExprId> {
  if (!MayMeetError(w, id)) {
    return form(w);
  }
  return TermStated(w, [&](mir::LocalId result) {
    return WhereEvaluable(
        w, id, Assigning(result, form), AssigningError(result));
  });
}

auto ReachedTerm(
    const ConstraintWriter& w, hir::ExprId name, const PartForm& form)
    -> diag::Result<mir::ExprId> {
  if (!ReachingEvaluates(w, name)) {
    return form(w);
  }
  return TermStated(w, [&](mir::LocalId result) {
    return WhereReachable(
        w, name, Assigning(result, form), AssigningError(result),
        AssigningError(result));
  });
}

// An operand that met an error is read as the operator's identity, which
// decides nothing, and the search keeps that error only where no operand
// decides it: `0 && E` and `E && 0` are 0, and `E && 1` is E (LRM 18.5.12,
// Figure 18-3). Each operand is evaluated with the failure cleared, so what
// it records is its own, and a failure met before the search stays.
auto GuardedDomain::Search(
    SettledBy rule, std::span<const Predicate> terms, mir::TypeId type) const
    -> diag::Result<Value> {
  bool settled_by_true = false;
  switch (rule) {
    case SettledBy::kTrueTerm:
      settled_by_true = true;
      break;
    case SettledBy::kFalseTerm:
      break;
    case SettledBy::kTermNotTrue:
      return ConcreteDomain::Search(rule, terms, type);
  }
  const ConstraintWriter w = writer_->At(Frame());
  mir::CompilationUnit& unit = w.Unit();
  const mir::TypeId boolean = unit.builtins.machine_bool;
  const mir::TypeId machine = unit.builtins.machine_int64;
  const EvaluationFailure failure = failure_;
  const EvaluationFailure before{
      .failed = w.Bind(boolean, w.Block().ReadLocal(failure.failed, boolean)),
      .error = w.Bind(machine, w.ReadTerm(failure.error))};
  const EvaluationFailure met{
      .failed = w.Bind(boolean, w.Bool(false)),
      .error = w.Bind(machine, w.Machine(0))};
  std::vector<Predicate> guarded;
  guarded.reserve(terms.size());
  for (const Predicate& term : terms) {
    const mir::TypeId truth_type = mir::OneBitAnswerType(unit, {&term.type, 1});
    guarded.push_back(
        Predicate{
            .type = truth_type,
            .evaluate = [writer = writer_, &term, failure, met, truth_type,
                         settled_by_true](
                            const WalkFrame& at) -> diag::Result<mir::ExprId> {
              const ConstraintWriter in = writer->At(at);
              mir::CompilationUnit& at_unit = in.Unit();
              in.Assign(
                  failure.failed, at_unit.builtins.machine_bool,
                  in.Bool(false));
              auto value = term.evaluate(at);
              if (!value) return value;
              auto noted = WhereHolds(
                  in, HasFailed(in, failure),
                  [&](const ConstraintWriter& failed) {
                    return WhereHolds(
                        failed, HasFailed(failed, met), StatesNothing(),
                        [&](const ConstraintWriter& first)
                            -> diag::Result<void> {
                          RecordFailure(
                              first, met, first.ReadTerm(failure.error));
                          return {};
                        });
                  },
                  StatesNothing());
              if (!noted) return std::unexpected(std::move(noted.error()));
              mir::Builder block = in.Block();
              const mir::ExprId identity = ConvertToType(
                  at_unit, block,
                  mir::BuildBit1Literal(at_unit, block, !settled_by_true),
                  truth_type);
              return ConcreteDomain(at_unit, at)
                  .Chosen(
                      HasFailed(in, failure), identity,
                      BuildTruth(at_unit, block, *value));
            }});
  }
  auto answer = BuildSearch(unit, Frame(), rule, guarded, type);
  if (!answer) return std::unexpected(std::move(answer.error()));
  mir::Builder block = w.Block();
  const mir::LocalId held = w.Bind(type, *answer);
  const mir::ExprId truth =
      BuildTruth(unit, block, block.ReadLocal(held, type));
  const mir::ExprId decided = settled_by_true
                                  ? BuildIsKnownTrue(unit, block, truth)
                                  : BuildIsKnownFalse(unit, block, truth);
  w.Assign(failure.failed, boolean, block.ReadLocal(before.failed, boolean));
  w.AssignTerm(failure.error, w.ReadTerm(before.error));
  auto kept = WhereHolds(
      w, decided, StatesNothing(), [&](const ConstraintWriter& open) {
        return WhereHolds(
            open, HasFailed(open, before), StatesNothing(),
            [&](const ConstraintWriter& clean) {
              return WhereHolds(
                  clean, HasFailed(clean, met),
                  [&](const ConstraintWriter& failed) -> diag::Result<void> {
                    RecordFailure(failed, failure, failed.ReadTerm(met.error));
                    return {};
                  },
                  StatesNothing());
            });
      });
  if (!kept) return std::unexpected(std::move(kept.error()));
  return mir::MakeCopyExpr(block.LocalPlace(held, type), type);
}

// A predicate that met an error leaves the selection that error, so nothing
// after it is evaluated (LRM 18.5.12, Figure 18-3).
auto GuardedDomain::Select(
    std::span<const SelectionArm> arms, const Evaluation& otherwise,
    mir::TypeId type) const -> diag::Result<Value> {
  std::vector<SelectionArm> guarded;
  guarded.reserve(arms.size());
  for (const SelectionArm& arm : arms) {
    guarded.push_back(
        SelectionArm{
            .predicate =
                Predicate{
                    .type = arm.predicate.type,
                    .evaluate = UnlessFailed(
                        writer_, failure_, arm.predicate.evaluate,
                        arm.predicate.type)},
            .value = UnlessFailed(writer_, failure_, arm.value, type)});
  }
  return ConcreteDomain::Select(
      guarded, UnlessFailed(writer_, failure_, otherwise, type), type);
}

auto GuardedLowerer::DomainAt(const WalkFrame& frame) const -> GuardedDomain {
  return {*writer_, writer_->Unit(), frame, failure_};
}

// A search or a selection says what an error an operand meets does to it, so
// it is the shared handler carried out by the guarded domain. Any other form
// that may meet an error is evaluated where its operands and its own read
// allow it, and gives its type's default where they do not.
auto GuardedLowerer::LowerOperand(hir::ExprId id, WalkFrame frame) const
    -> diag::Result<mir::Expr> {
  const ConstraintWriter w = writer_->At(frame);
  const hir::Expr& expr = HirExpr(w, id);
  if (!MayMeetError(w, id)) {
    return w.Lowerer().LowerExpr(expr, frame);
  }
  const mir::TypeId type = MirTypeOf(w, id);
  if (MayLeaveAnOperandUnevaluated(expr)) {
    const WalkFrame at = frame.WithSpan(expr.span);
    if (const auto* searched = std::get_if<hir::BinaryExpr>(&expr.data)) {
      return LowerHirBinaryExpr(*this, at, *searched, type);
    }
    return LowerHirConditionalExpr(
        *this, at, std::get<hir::ConditionalExpr>(expr.data), type);
  }
  mir::Builder block = w.Block();
  const mir::LocalId given =
      w.Bind(type, block.Add(BuildDefaultValueExpr(w.Unit(), block, type)));
  auto stated = WhereEvaluable(
      w, id,
      [&](const ConstraintWriter& at) -> diag::Result<void> {
        auto value = Evaluated(at, id);
        if (!value) return std::unexpected(std::move(value.error()));
        at.Assign(given, type, *value);
        return {};
      },
      [&](const ConstraintWriter& at, mir::ExprId error) -> diag::Result<void> {
        RecordFailure(at, failure_, error);
        return {};
      });
  if (!stated) return std::unexpected(std::move(stated.error()));
  return mir::MakeCopyExpr(block.LocalPlace(given, type), type);
}

auto GuardedLowerer::LowerNamedOperand(hir::ExprId id, WalkFrame frame) const
    -> diag::Result<mir::Expr> {
  return LowerOperand(id, std::move(frame));
}

auto GuardedLowerer::HirExprs() const
    -> const base::Arena<hir::Expr, hir::ExprId>& {
  return writer_->Lowerer().HirExprs();
}

auto GuardedLowerer::Owner() const -> UnitLowerer& {
  return writer_->Lowerer().Owner();
}

auto ExpressionPredicate(const GuardedLowerer& lowerer, hir::ExprId id)
    -> Predicate {
  return Predicate{
      .type = MirTypeOf(*lowerer.writer_, id),
      .evaluate = [&lowerer,
                   id](const WalkFrame& at) -> diag::Result<mir::ExprId> {
        return LowerAndAddOperand(lowerer, at, id);
      }};
}

auto ClauseSeriesPredicate(
    const GuardedLowerer& lowerer, const WalkFrame& declared_in,
    std::span<const hir::ConditionClause> clauses) -> Predicate {
  return SeriesWithoutPatterns(lowerer, declared_in, clauses);
}

}  // namespace lyra::lowering::hir_to_mir
