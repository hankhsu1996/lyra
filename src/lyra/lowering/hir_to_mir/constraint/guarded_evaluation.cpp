#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <functional>
#include <optional>
#include <ranges>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/component_index.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/case_keyword.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/interface_member_access.hpp"
#include "lyra/hir/pattern.hpp"
#include "lyra/hir/place.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/constraint/constraint_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/constraint/constraint_writer.hpp"
#include "lyra/lowering/hir_to_mir/default_value.hpp"
#include "lyra/lowering/hir_to_mir/expression/evaluation_domain.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/operators.hpp"
#include "lyra/lowering/hir_to_mir/expression/selects.hpp"
#include "lyra/lowering/hir_to_mir/predicate.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/value_operations.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/condition.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/value_parts.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

using support::BuiltinFn;

// The handle `id` reads a property through, calls a method on or asks a
// constraint block's mode through, where it may be null (LRM 8.4): `this` names
// the object the constraint is evaluated in, and the object a call of
// `randomize()` is made on is one (LRM 18.7).
auto HandleReadThrough(const ConstraintWriter& w, hir::ExprId id)
    -> std::optional<hir::ExprId> {
  const hir::Expr& expr = HirExpr(w, id);
  std::optional<hir::ExprId> handle;
  if (const auto* e = std::get_if<hir::ClassPropertyAccessExpr>(&expr.data)) {
    handle = e->base_value;
  } else if (
      const auto* mode = std::get_if<hir::ConstraintModeGetExpr>(&expr.data)) {
    if (const auto* block =
            std::get_if<hir::ConstraintBlockMode>(&mode->target)) {
      handle = block->object;
    }
  } else if (const auto* call = std::get_if<hir::CallExpr>(&expr.data)) {
    if (const auto* method = std::get_if<hir::MethodCallRef>(&call->callee)) {
      handle = method->receiver;
    }
  }
  if (!handle.has_value()) {
    return std::nullopt;
  }
  const auto* primary = std::get_if<hir::PrimaryExpr>(
      &HirExpr(w, hir::HandleBeforeConversion(w.Lowerer().HirExprs(), *handle))
           .data);
  if (primary != nullptr &&
      (std::holds_alternative<hir::ThisHandle>(primary->data) ||
       std::holds_alternative<hir::RandomizedObject>(primary->data))) {
    return std::nullopt;
  }
  return handle;
}

// The virtual interface that evaluating `id` tests for null: the one `id`
// reaches a component through, or calls a subroutine through. One named again
// was tested by the call that evaluated it.
auto VirtualInterfaceReadThrough(const ConstraintWriter& w, hir::ExprId id)
    -> std::optional<hir::ExprId> {
  const hir::Expr& expr = HirExpr(w, id);
  const hir::InterfaceInstanceAccessExpr* instance =
      std::get_if<hir::InterfaceInstanceAccessExpr>(&expr.data);
  if (const auto* member =
          std::get_if<hir::InterfaceMemberAccessExpr>(&expr.data)) {
    instance = &member->instance;
  } else if (const auto* call = std::get_if<hir::CallExpr>(&expr.data)) {
    instance = hir::HeldInstanceOf(call->callee);
  }
  if (instance == nullptr) return std::nullopt;
  const auto* primary =
      std::get_if<hir::PrimaryExpr>(&HirExpr(w, instance->handle).data);
  if (primary != nullptr &&
      std::holds_alternative<hir::OpaqueValueRef>(primary->data)) {
    return std::nullopt;
  }
  return instance->handle;
}

// A read that may meet an error of its own (LRM 18.5.12): a property read or a
// method call through a handle, which has no object to act on where the handle
// is null (LRM 8.4), a read of a component through a virtual interface, which
// has no instance to read where it is null (LRM 25.9), and a member read of a
// tagged union, which has no value where the tag names another member (LRM
// 11.9).
struct HandleRead {
  hir::ExprId handle;
};
struct InterfaceRead {
  hir::ExprId virtual_interface;
};
struct TaggedMemberRead {
  hir::ExprId tagged;
  base::ComponentIndex member;
};
using FallibleRead = std::variant<HandleRead, InterfaceRead, TaggedMemberRead>;

// The read `id` is, where it may meet an error of its own.
auto FallibleReadOf(const ConstraintWriter& w, hir::ExprId id)
    -> std::optional<FallibleRead> {
  if (const std::optional<hir::ExprId> handle = HandleReadThrough(w, id)) {
    return HandleRead{.handle = *handle};
  }
  if (const std::optional<hir::ExprId> virtual_interface =
          VirtualInterfaceReadThrough(w, id)) {
    return InterfaceRead{.virtual_interface = *virtual_interface};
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

// Whether the value `id` gives may not be there to read: random variables it is
// computed from are yet to be chosen (LRM 18.5.11), or evaluating it meets an
// error (LRM 18.5.12).
auto MayBeUnreadable(const ConstraintWriter& w, hir::ExprId id) -> bool {
  return MentionsVariable(w, id) || MayMeetError(w, id);
}

// The selects of `reach` as far as the first one at a position the call may
// choose, the nearest where the way begins first.
auto SelectsBeforeChoice(const ConstraintWriter& w, const Reach& reach)
    -> std::vector<hir::Projection> {
  std::vector<hir::Projection> out;
  for (const hir::Projection& step : std::views::reverse(reach.projections)) {
    if (std::ranges::any_of(PositionsOf(w, step), &Position::chosen)) {
      break;
    }
    out.push_back(step);
  }
  return out;
}

// Whether the way `reach` takes, as far as the first position the call may
// choose, carries out a read that may meet an error of its own, or is taken by
// a value -- a position, the one a static member is named through -- that may
// not be there to read.
auto WayMayFail(const ConstraintWriter& w, const Reach& reach) -> bool {
  if (reach.ignored.has_value() && MayBeUnreadable(w, *reach.ignored)) {
    return true;
  }
  return std::ranges::any_of(
      SelectsBeforeChoice(w, reach), [&](const hir::Projection& step) {
        return ReachingReadOf(w, step.select).has_value() ||
               std::ranges::any_of(
                   PositionsOf(w, step), [&](const Position& position) {
                     return MayBeUnreadable(w, position.expr);
                   });
      });
}

// `then` written where each of `ids` can be evaluated, and `cannot` where one
// cannot.
auto WhereEachEvaluable(
    const ConstraintWriter& w, std::span<const hir::ExprId> ids,
    const PartStatement& then, const TermStatement& cannot)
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

// `then` written where `handle`, a class handle or a virtual interface, is not
// null, and `absent` where it is (LRM 8.4, 25.9). The handle is evaluated once
// and bound for `then`, so every read through it reaches what was tested.
auto WhereNotNull(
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
// handle or a virtual interface that is null (LRM 8.4, 25.9), a tag naming
// another member (LRM 11.9). The handle or the union is evaluated once and
// bound for `then`, so the value tested is the one read. Where there is no such
// read, `then` is written as it is.
auto WhereReadSucceeds(
    const ConstraintWriter& w, hir::ExprId id,
    const std::optional<FallibleRead>& read, const PartStatement& then,
    const TermStatement& absent) -> diag::Result<void> {
  if (!read.has_value()) {
    return then(w);
  }
  return std::visit(
      Overloaded{
          [&](const HandleRead& r) {
            return WhereNotNull(
                w, r.handle, then, [&](const ConstraintWriter& in) {
                  return absent(in, NoObjectTerm(in, id));
                });
          },
          [&](const InterfaceRead& r) {
            return WhereNotNull(
                w, r.virtual_interface, then, [&](const ConstraintWriter& in) {
                  return absent(in, NoInterfaceTerm(in, id));
                });
          },
          [&](const TaggedMemberRead& r) {
            return WithHeld(
                w, r.tagged,
                [&](const ConstraintWriter& at) -> diag::Result<void> {
                  auto held = at.Lowerer().LowerAsPlace(
                      HirExpr(at, r.tagged), at.Frame());
                  if (!held) return std::unexpected(std::move(held.error()));
                  mir::Builder block = at.Block();
                  const mir::ExprId holds = BuildHoldsMember(
                      at.Lowerer().Owner(), block, block.Add(*std::move(held)),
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
    const TermStatement& cannot) -> diag::Result<void> {
  const EvaluationFailure failure{
      .failed = w.Bind(w.Bool(false)), .error = w.Bind(w.Machine(0))};
  const GuardedLowerer lowerer(w, failure);
  auto value = LowerAndAddOperand(lowerer, w.Frame(), id);
  if (!value) return std::unexpected(std::move(value.error()));
  const mir::TypeId type = w.Block().Get(*value).type;
  const mir::LocalId held = w.Bind(*value);
  return WhereHolds(
      w, HasFailed(w, failure),
      [&](const ConstraintWriter& at) {
        return cannot(at, at.ReadTerm(failure.error));
      },
      [&](const ConstraintWriter& at) {
        return WithBound(at, id, at.Block().ReadLocal(held, type), then);
      });
}

// `then` written with `id` bound to its value, evaluated once, where each
// random variable it is computed from is chosen and evaluating it meets no
// error, and `cannot` handed what stands otherwise, `width` bits wide, for a
// part a name reaches by that value (LRM 18.5.11, 18.5.12).
auto WhereHeld(
    const ConstraintWriter& w, hir::ExprId id, std::int64_t width,
    const PartStatement& then, const TermStatement& cannot)
    -> diag::Result<void> {
  const TermStatement unnamed = [&](const ConstraintWriter& at,
                                    mir::ExprId why) {
    return cannot(at, UnnamedPart(at, why, width));
  };
  return WhereComputed(
      w, id, 1,
      [&](const ConstraintWriter& computed) {
        return WhereEvaluable(
            computed, id,
            [&](const ConstraintWriter& at) { return WithHeld(at, id, then); },
            unnamed);
      },
      unnamed);
}

// The same with `id` bound only where random variables it is computed from make
// its value one the program computes, which the call then computes once.
auto WhereReadable(
    const ConstraintWriter& w, hir::ExprId id, std::int64_t width,
    const PartStatement& then, const TermStatement& cannot)
    -> diag::Result<void> {
  return MentionsVariable(w, id) ? WhereHeld(w, id, width, then, cannot)
                                 : WhereEvaluable(w, id, then, cannot);
}

// `then` written where each read the way to `name` carries out finds something
// to read, `missing` where one does not, and `cannot` where a value the way is
// taken by cannot be read, as reaching a name hands them. The way is taken from
// where it begins outward, each handle on it, and each union whose tag a read
// on it tests, evaluated once and bound for what follows, and a part the frame
// binds is reached already.
auto WhereReadsOnTheWaySucceed(
    const ConstraintWriter& w, hir::ExprId name, std::int64_t width,
    const PartStatement& then, const TermStatement& missing,
    const TermStatement& cannot) -> diag::Result<void> {
  const Reach reach = ReachOf(w, name);
  if (!WayMayFail(w, reach)) {
    return then(w);
  }
  const std::vector<hir::Projection> steps = SelectsBeforeChoice(w, reach);
  // `then` written past the first `taken` selects.
  std::function<diag::Result<void>(const ConstraintWriter&, std::size_t)> past =
      [&](const ConstraintWriter& at, std::size_t taken) -> diag::Result<void> {
    if (taken == steps.size()) {
      return then(at);
    }
    const hir::Projection& step = steps[taken];
    const PartStatement rest = [&](const ConstraintWriter& after) {
      return past(after, taken + 1);
    };
    PartStatement read = [&](const ConstraintWriter& in) {
      return WhereReadSucceeds(
          in, step.select, ReachingReadOf(in, step.select),
          [&](const ConstraintWriter& after) {
            // A step a call takes gives a value and no place, so what lies past
            // it is a part of that value, held.
            return std::holds_alternative<hir::CallExpr>(
                       HirExpr(after, step.select).data)
                       ? WithHeld(after, step.select, rest)
                       : rest(after);
          },
          missing);
    };
    const std::vector<Position> positions = PositionsOf(w, step);
    for (const Position& position : std::views::reverse(positions)) {
      read = [&, after = std::move(read)](const ConstraintWriter& in) {
        return WhereReadable(in, position.expr, width, after, cannot);
      };
    }
    return read(at);
  };
  const PartStatement walk = [&](const ConstraintWriter& at) {
    return past(at, 0);
  };
  if (!reach.ignored.has_value()) {
    return walk(w);
  }
  return WhereReadable(w, *reach.ignored, width, walk, cannot);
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
        w.Bind(block.Add(BuildDefaultValueExpr(w.Unit(), block, type)));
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

// The values the program computes on the way to a variable of the problem that
// evaluating `id` reads, each added to `out` once, where computing it ahead
// changes nothing else: `always` says whether `id` is always evaluated, and
// where it may not be, an error the value meets may be none the constraint
// meets, so only a value that meets none is added (LRM 11.3.5, 18.5.12).
void AddTemporaries(
    const ConstraintWriter& w, hir::ExprId id, bool always,
    std::vector<hir::ExprId>& out) {
  always = always && !MayLeaveAnOperandUnevaluated(HirExpr(w, id));
  for (const hir::ExprId operand : OperandsEvaluated(w, id)) {
    if (std::ranges::contains(out, operand)) {
      continue;
    }
    const std::optional<hir::ExprId> sized = SizedArray(w, operand);
    if (sized.has_value() || NamesVariable(w, operand)) {
      const std::optional<hir::ExprId> value =
          TemporaryOf(w, sized.value_or(operand));
      if (value.has_value() && !std::ranges::contains(out, *value) &&
          (always || !MayMeetError(w, *value))) {
        out.push_back(*value);
      }
    }
    AddTemporaries(w, operand, always, out);
  }
}

// `then` written with each of `values` bound to its value, computed once. One
// that is not known yet is read by the computation `computation` as such, and
// one that cannot be evaluated is recorded in `failure`; either is bound to its
// type's default, through which no variable is reached.
auto WithEachComputed(
    const ConstraintWriter& w, std::span<const hir::ExprId> values,
    mir::LocalId computation, const std::optional<EvaluationFailure>& failure,
    const PartStatement& then) -> diag::Result<void> {
  if (values.empty()) {
    return then(w);
  }
  const hir::ExprId value = values.front();
  const mir::TypeId type = MirTypeOf(w, value);
  mir::Builder block = w.Block();
  const mir::LocalId held =
      w.Bind(block.Add(BuildDefaultValueExpr(w.Unit(), block, type)));
  // An error reads no variable, and a value not known leaves `computation` not
  // ready, where no failure is asked for, so either is recorded as both.
  const TermStatement record = [&](const ConstraintWriter& at,
                                   mir::ExprId why) -> diag::Result<void> {
    const mir::LocalId unread = at.Bind(why);
    AddRead(at, computation, at.ReadTerm(unread));
    if (failure.has_value()) {
      RecordFailure(at, *failure, at.ReadTerm(unread));
    }
    return {};
  };
  auto computed = WhereComputed(
      w, value, 1,
      [&](const ConstraintWriter& ready) {
        return WhereEvaluable(
            ready, value,
            [&](const ConstraintWriter& at) -> diag::Result<void> {
              auto given = Evaluated(at, value);
              if (!given) return std::unexpected(std::move(given.error()));
              at.Assign(held, type, *given);
              return {};
            },
            record);
      },
      record);
  if (!computed) return computed;
  return WithBound(
      w, value, w.Block().ReadLocal(held, type),
      [&](const ConstraintWriter& at) {
        return WithEachComputed(
            at, values.subspan(1), computation, failure, then);
      });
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
  return WayMayFail(w, ReachOf(w, name)) || TemporaryOf(w, name).has_value();
}

auto WhereEvaluable(
    const ConstraintWriter& w, hir::ExprId id, const PartStatement& then,
    const TermStatement& cannot) -> diag::Result<void> {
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
    const ConstraintWriter& w, hir::ExprId name, std::int64_t width,
    const PartStatement& then, const TermStatement& missing,
    const TermStatement& cannot) -> diag::Result<void> {
  const PartStatement walk = [&](const ConstraintWriter& at) {
    return WhereReadsOnTheWaySucceed(at, name, width, then, missing, cannot);
  };
  const std::optional<hir::ExprId> temporary = TemporaryOf(w, name);
  if (!temporary.has_value()) {
    return walk(w);
  }
  return WhereHeld(w, *temporary, width, walk, cannot);
}

auto WhereReachable(
    const ConstraintWriter& w, hir::ExprId name, std::int64_t width,
    const PartStatement& then, const TermStatement& missing,
    const TermStatement& cannot) -> diag::Result<void> {
  const std::optional<PositionedElement> element = PositionedElementOf(w, name);
  if (!element.has_value()) {
    return WhereNamed(w, name, width, then, missing, cannot);
  }
  return WhereNamed(
      w, element->from, width,
      [&](const ConstraintWriter& at) {
        return element->index.chosen
                   ? then(at)
                   : WhereReadable(
                         at, element->index.expr, width, then, cannot);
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
        w, id, Assigning(result, form), AssigningTerm(result));
  });
}

auto ReachedTerm(
    const ConstraintWriter& w, hir::ExprId name, std::int64_t width,
    const PartForm& form) -> diag::Result<mir::ExprId> {
  if (!ReachingEvaluates(w, name)) {
    return form(w);
  }
  return TermStated(w, [&](mir::LocalId result) {
    return WhereReachable(
        w, name, width, Assigning(result, form), AssigningTerm(result),
        AssigningTerm(result));
  });
}

auto WhereComputed(
    const ConstraintWriter& w, hir::ExprId id, std::int64_t width,
    const PartStatement& then, const TermStatement& cannot)
    -> diag::Result<void> {
  if (!MentionsVariable(w, id)) {
    return then(w);
  }
  const mir::CompilationUnit& unit = w.Unit();
  const mir::LocalId computation =
      w.Bind(w.Term(BuiltinFn::kConstraintComputation, {}));
  std::vector<hir::ExprId> values;
  AddTemporaries(w, id, true, values);
  std::optional<EvaluationFailure> failure;
  if (std::ranges::any_of(
          values, [&](hir::ExprId value) { return MayMeetError(w, value); })) {
    failure = EvaluationFailure{
        .failed = w.Bind(w.Bool(false)), .error = w.Bind(w.Machine(0))};
  }
  return WithEachComputed(
      w, values, computation, failure,
      [&](const ConstraintWriter& named) -> diag::Result<void> {
        if (auto r = AddReadsOfOperands(named, computation, id); !r) return r;
        return WhereHolds(
            named,
            named.Call(
                BuiltinFn::kConstraintComputationReady,
                {named.Problem(), named.ReadTerm(computation)},
                unit.builtins.machine_bool),
            [&](const ConstraintWriter& ready) -> diag::Result<void> {
              if (!failure.has_value()) {
                return then(ready);
              }
              return WhereHolds(
                  ready, HasFailed(ready, *failure),
                  [&](const ConstraintWriter& at) {
                    return cannot(at, at.ReadTerm(failure->error));
                  },
                  then);
            },
            [&](const ConstraintWriter& at) {
              return cannot(
                  at, at.Term(
                          BuiltinFn::kConstraintComputationUnknown,
                          {at.ReadTerm(computation), at.Machine(width)}));
            });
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
  const EvaluationFailure failure = failure_;
  const EvaluationFailure before{
      .failed = w.Bind(w.Block().ReadLocal(failure.failed, boolean)),
      .error = w.Bind(w.ReadTerm(failure.error))};
  const EvaluationFailure met{
      .failed = w.Bind(w.Bool(false)), .error = w.Bind(w.Machine(0))};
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
  const mir::LocalId held = w.Bind(*answer);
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
      w.Bind(block.Add(BuildDefaultValueExpr(w.Unit(), block, type)));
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
