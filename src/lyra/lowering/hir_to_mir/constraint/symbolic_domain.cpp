#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <format>
#include <functional>
#include <optional>
#include <span>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/conversion.hpp"
#include "lyra/hir/unary_op.hpp"
#include "lyra/lowering/hir_to_mir/constraint/constraint_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/constraint/constraint_writer.hpp"
#include "lyra/lowering/hir_to_mir/expression/bit_values.hpp"
#include "lyra/lowering/hir_to_mir/expression/evaluation_domain.hpp"
#include "lyra/lowering/hir_to_mir/predicate.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/integral_constant.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

using support::BuiltinFn;

// `value` held to `type`: the bits of it that fit, extended where `type` is
// wider by `extend_signed`'s rule (LRM 11.8.2, 11.8.3).
auto Resized(
    const ConstraintWriter& w, SymbolicValue value, mir::TypeId type,
    bool extend_signed) -> diag::Result<SymbolicValue> {
  if (!IsIntegralType(w, value.type) || !IsIntegralType(w, type)) {
    return Unsupported(
        w.Frame().span,
        "a conversion to or from a type that is not integral in a constraint "
        "is not yet supported");
  }
  return SymbolicValue{
      .term = w.Term(
          BuiltinFn::kConstraintResize,
          {value.term, w.Machine(WidthOfType(w, type)), w.Bool(extend_signed)}),
      .type = type};
}

// `tests` joined by the logical operator `join`, its identity `identity` where
// there are none, as the program folds them.
auto LogicallyJoined(
    const ConstraintWriter& w, BuiltinFn join, bool identity,
    std::span<const SymbolicValue> tests, mir::TypeId type) -> SymbolicValue {
  if (tests.empty()) {
    return SymbolicValue{
        .term = NumberTermOfWidth(w, identity ? 1 : 0, WidthOfType(w, type)),
        .type = type};
  }
  mir::ExprId joined = tests.front().term;
  for (const SymbolicValue& test : tests.subspan(1)) {
    joined = w.Term(join, {joined, test.term});
  }
  return SymbolicValue{.term = joined, .type = type};
}

// Whether the condition whose term is `condition` leaves out what it selects
// where it holds `truth`, as a condition of the body: where the description
// holds it at the other truth, or where it has no value, which selects nothing
// (LRM 11.4.11, 18.5.12).
auto Unselected(const ConstraintWriter& w, mir::ExprId condition, bool truth)
    -> mir::ExprId {
  return w.Call(
      BuiltinFn::kConstraintUnselected, {w.Problem(), condition, w.Bool(truth)},
      w.Unit().builtins.machine_bool);
}

// The term `form` makes of an operand evaluated only where `decided`, a
// condition of the body, does not hold. Where it holds, the operand before
// this one, whose term is `decider`, gives the operation its answer, which
// reads this operand no further, so this one is never evaluated and its term
// is `decider`'s (LRM 11.3.5, 11.4.11, 18.5.12).
auto TermUnlessDecided(
    const ConstraintWriter& w, mir::ExprId decided, mir::ExprId decider,
    const PartForm& form) -> diag::Result<mir::ExprId> {
  const mir::LocalId result = w.Bind(decider);
  if (auto r = WhereHolds(w, decided, StatesNothing(), Assigning(result, form));
      !r) {
    return std::unexpected(std::move(r.error()));
  }
  return w.ReadTerm(result);
}

// The answer alone of the search `SearchTerms` makes.
auto SearchTerm(
    const ConstraintWriter& w, SettledBy rule, std::span<const Predicate> terms)
    -> diag::Result<mir::ExprId> {
  auto searched = SearchTerms(w, rule, terms);
  if (!searched) return std::unexpected(std::move(searched.error()));
  return w.ReadTerm(searched->answer);
}

// The term of the selection among `arms`, tried in order, and `otherwise`
// where none is selected (LRM 11.4.11): an arm's value is evaluated only where
// its predicate may select it, and what follows only where the predicate may
// pass the selection on, so neither is where the predicate has no value (LRM
// 18.5.12).
auto SelectionTerm(
    const ConstraintWriter& w, std::span<const SelectionArm> arms,
    const Evaluation& otherwise) -> diag::Result<mir::ExprId> {
  if (arms.empty()) {
    return otherwise(w.Frame());
  }
  auto condition = arms.front().predicate.evaluate(w.Frame());
  if (!condition) return condition;
  const mir::LocalId held = w.Bind(*condition);
  auto selected = TermUnlessDecided(
      w, Unselected(w, w.ReadTerm(held), true), w.ReadTerm(held),
      [&](const ConstraintWriter& at) {
        return arms.front().value(at.Frame());
      });
  if (!selected) return selected;
  auto rest = TermUnlessDecided(
      w, Unselected(w, w.ReadTerm(held), false), w.ReadTerm(held),
      [&](const ConstraintWriter& at) {
        return SelectionTerm(at, arms.subspan(1), otherwise);
      });
  if (!rest) return rest;
  return w.Term(
      BuiltinFn::kConstraintSelect, {w.ReadTerm(held), *selected, *rest});
}

// `base ** exponent` by squaring: each bit of the exponent multiplies in the
// square it stands for where it is set.
auto PowerTerm(
    const ConstraintWriter& w, mir::ExprId base, mir::ExprId exponent,
    std::int64_t width, std::int64_t exponent_width) -> mir::ExprId {
  const mir::LocalId result = w.Bind(NumberTermOfWidth(w, 1, width));
  mir::LocalId square = w.Bind(base);
  const mir::LocalId bits = w.Bind(exponent);
  for (std::int64_t k = 0; k < exponent_width; ++k) {
    const mir::ExprId bit = w.Term(
        BuiltinFn::kConstraintSlice,
        {w.ReadTerm(bits), NumberTerm(w, k), w.Machine(1)});
    const mir::ExprId times = w.Term(
        BuiltinFn::kConstraintMultiply,
        {w.ReadTerm(result), w.ReadTerm(square)});
    w.AssignTerm(
        result,
        w.Term(BuiltinFn::kConstraintSelect, {bit, times, w.ReadTerm(result)}));
    square = w.Bind(w.Term(
        BuiltinFn::kConstraintMultiply,
        {w.ReadTerm(square), w.ReadTerm(square)}));
  }
  return w.ReadTerm(result);
}

// `base ** exponent` as Table 11-4 gives it (LRM 11.4.3), the result as wide as
// `base` and of its type. A signed exponent below zero takes no bits of the
// squaring: it makes 1 of a base of 1, 1 or -1 of a base of -1 as the
// exponent is even or odd, and 0 of any other base, a base of 0 included,
// which Table 11-4 makes x and a constraint, being two-state, reads as 0 (LRM
// 18.3).
auto PowerOfTerm(
    const ConstraintWriter& w, SymbolicValue base, SymbolicValue exponent)
    -> mir::ExprId {
  const std::int64_t width = WidthOfType(w, base.type);
  const std::int64_t exponent_width = WidthOfType(w, exponent.type);
  const mir::LocalId held_base = w.Bind(base.term);
  const mir::LocalId held_exponent = w.Bind(exponent.term);
  const mir::ExprId squared = PowerTerm(
      w, w.ReadTerm(held_base), w.ReadTerm(held_exponent), width,
      exponent_width);
  if (!IsSignedType(w, exponent.type)) {
    return squared;
  }
  const auto at_width = [&](std::int64_t value) {
    return NumberTermOfWidth(w, value, width);
  };
  const auto base_is = [&](std::int64_t value) {
    return w.Term(
        BuiltinFn::kConstraintEqual, {w.ReadTerm(held_base), at_width(value)});
  };
  const mir::ExprId odd = w.Term(
      BuiltinFn::kConstraintSlice,
      {w.ReadTerm(held_exponent), NumberTerm(w, 0), w.Machine(1)});
  const mir::ExprId of_minus_one =
      w.Term(BuiltinFn::kConstraintSelect, {odd, at_width(-1), at_width(1)});
  const mir::ExprId other_than_one =
      IsSignedType(w, base.type) ? w.Term(
                                       BuiltinFn::kConstraintSelect,
                                       {base_is(-1), of_minus_one, at_width(0)})
                                 : at_width(0);
  const mir::ExprId negative = w.Term(
      BuiltinFn::kConstraintSelect, {base_is(1), at_width(1), other_than_one});
  const mir::ExprId below_zero = w.Term(
      BuiltinFn::kConstraintLess,
      {w.ReadTerm(held_exponent), NumberTermOfWidth(w, 0, exponent_width),
       w.Bool(true)});
  return w.Term(BuiltinFn::kConstraintSelect, {below_zero, negative, squared});
}

// A value as wide as `value`, none of whose bits is set, which reads `value`
// all the same.
auto NoBitOf(const ConstraintWriter& w, const SymbolicValue& value)
    -> mir::ExprId {
  return w.Term(
      BuiltinFn::kConstraintBitwiseAnd,
      {value.term, NumberTermOfWidth(w, 0, WidthOfType(w, value.type))});
}

}  // namespace

auto HeldAs(const ConstraintWriter& w, mir::ExprId term, bool truth)
    -> mir::ExprId {
  return w.Call(
      BuiltinFn::kConstraintHeldAs, {w.Problem(), term, w.Bool(truth)},
      w.Unit().builtins.machine_bool);
}

auto SearchTerms(
    const ConstraintWriter& w, SettledBy rule, std::span<const Predicate> terms)
    -> diag::Result<SearchedTerms> {
  auto first = terms.front().evaluate(w.Frame());
  if (!first) return std::unexpected(std::move(first.error()));
  SearchedTerms searched{.answer = w.Bind(*first), .operands = {}};
  searched.operands.push_back(searched.answer);
  for (const Predicate& term : terms.subspan(1)) {
    const mir::LocalId so_far = searched.answer;
    const auto [decided, combine] = [&] -> std::pair<mir::ExprId, BuiltinFn> {
      switch (rule) {
        case SettledBy::kTrueTerm:
          return {
              HeldAs(w, w.ReadTerm(so_far), true),
              BuiltinFn::kConstraintLogicalOr};
        case SettledBy::kFalseTerm:
          return {
              HeldAs(w, w.ReadTerm(so_far), false),
              BuiltinFn::kConstraintLogicalAnd};
        case SettledBy::kTermNotTrue:
          return {
              Unselected(w, w.ReadTerm(so_far), true),
              BuiltinFn::kConstraintLogicalAnd};
      }
      std::unreachable();
    }();
    auto next = TermUnlessDecided(
        w, decided, w.ReadTerm(so_far),
        [&](const ConstraintWriter& at) { return term.evaluate(at.Frame()); });
    if (!next) return std::unexpected(std::move(next.error()));
    const mir::LocalId operand = w.Bind(*next);
    searched.operands.push_back(operand);
    searched.answer =
        w.Bind(w.Term(combine, {w.ReadTerm(so_far), w.ReadTerm(operand)}));
  }
  return searched;
}

auto SymbolicDomain::Add(Value value) -> Operand {
  return value;
}

auto SymbolicDomain::Evaluated(Operand operand) -> mir::ExprId {
  return operand.term;
}

auto SymbolicDomain::Get(Operand operand) -> Value {
  return operand;
}

auto SymbolicDomain::TypeOf(Operand operand) -> mir::TypeId {
  return operand.type;
}

auto SymbolicDomain::Unary(hir::UnaryOp op, Value operand, mir::TypeId type)
    const -> diag::Result<Value> {
  const ConstraintWriter w = writer_->At(frame_);
  const auto of = [&](BuiltinFn fn, mir::ExprId x) { return w.Term(fn, {x}); };
  const mir::ExprId a = operand.term;
  const mir::ExprId term = [&] {
    switch (op) {
      case hir::UnaryOp::kPlus:
        return a;
      case hir::UnaryOp::kMinus:
        return of(BuiltinFn::kConstraintNegate, a);
      case hir::UnaryOp::kBitwiseNot:
        return of(BuiltinFn::kConstraintBitwiseNot, a);
      case hir::UnaryOp::kLogicalNot:
        return of(BuiltinFn::kConstraintLogicalNot, a);
      case hir::UnaryOp::kReductionAnd:
        return of(BuiltinFn::kConstraintReduceAnd, a);
      case hir::UnaryOp::kReductionOr:
        return of(BuiltinFn::kConstraintReduceOr, a);
      case hir::UnaryOp::kReductionXor:
        return of(BuiltinFn::kConstraintReduceXor, a);
      case hir::UnaryOp::kReductionNand:
        return of(
            BuiltinFn::kConstraintBitwiseNot,
            of(BuiltinFn::kConstraintReduceAnd, a));
      case hir::UnaryOp::kReductionNor:
        return of(
            BuiltinFn::kConstraintBitwiseNot,
            of(BuiltinFn::kConstraintReduceOr, a));
      case hir::UnaryOp::kReductionXnor:
        return of(
            BuiltinFn::kConstraintBitwiseNot,
            of(BuiltinFn::kConstraintReduceXor, a));
    }
    std::unreachable();
  }();
  return Value{.term = term, .type = type};
}

// An operation is signed where both its operands are (LRM 11.8.1); a shift
// takes the signedness of the value it shifts alone (LRM 11.4.10).
auto SymbolicDomain::Binary(
    hir::BinaryOp op, Operand lhs, Operand rhs, mir::TypeId type) const
    -> diag::Result<Value> {
  const ConstraintWriter w = writer_->At(frame_);
  const mir::ExprId a = lhs.term;
  const mir::ExprId b = rhs.term;
  const bool is_signed = IsSignedType(w, lhs.type) && IsSignedType(w, rhs.type);
  const auto two = [&](BuiltinFn fn, mir::ExprId x, mir::ExprId y) {
    return w.Term(fn, {x, y});
  };
  const auto signed_two = [&](BuiltinFn fn, mir::ExprId x, mir::ExprId y) {
    return w.Term(fn, {x, y, w.Bool(is_signed)});
  };
  const auto negate = [&](mir::ExprId x) {
    return w.Term(BuiltinFn::kConstraintLogicalNot, {x});
  };
  const mir::ExprId term = [&] {
    switch (op) {
      case hir::BinaryOp::kAdd:
        return two(BuiltinFn::kConstraintAdd, a, b);
      case hir::BinaryOp::kSub:
        return two(BuiltinFn::kConstraintSubtract, a, b);
      case hir::BinaryOp::kMul:
        return two(BuiltinFn::kConstraintMultiply, a, b);
      case hir::BinaryOp::kDiv:
        return signed_two(BuiltinFn::kConstraintDivide, a, b);
      case hir::BinaryOp::kMod:
        return signed_two(BuiltinFn::kConstraintRemainder, a, b);
      case hir::BinaryOp::kPower:
        return PowerOfTerm(w, lhs, rhs);
      case hir::BinaryOp::kBitwiseAnd:
        return two(BuiltinFn::kConstraintBitwiseAnd, a, b);
      case hir::BinaryOp::kBitwiseOr:
        return two(BuiltinFn::kConstraintBitwiseOr, a, b);
      case hir::BinaryOp::kBitwiseXor:
        return two(BuiltinFn::kConstraintBitwiseXor, a, b);
      case hir::BinaryOp::kBitwiseXnor:
        return w.Term(
            BuiltinFn::kConstraintBitwiseNot,
            {two(BuiltinFn::kConstraintBitwiseXor, a, b)});
      // A constraint is two-state (LRM 18.3), where every equality is the
      // equality. The source cannot write a case or wildcard one there, but a
      // set membership compares each value that is not a range by wildcard
      // equality (LRM 11.4.13).
      case hir::BinaryOp::kEquality:
      case hir::BinaryOp::kCaseEquality:
      case hir::BinaryOp::kWildcardEquality:
        return two(BuiltinFn::kConstraintEqual, a, b);
      case hir::BinaryOp::kInequality:
      case hir::BinaryOp::kCaseInequality:
      case hir::BinaryOp::kWildcardInequality:
        return negate(two(BuiltinFn::kConstraintEqual, a, b));
      case hir::BinaryOp::kLessThan:
        return signed_two(BuiltinFn::kConstraintLess, a, b);
      case hir::BinaryOp::kGreaterThan:
        return signed_two(BuiltinFn::kConstraintLess, b, a);
      case hir::BinaryOp::kLessEqual:
        return negate(signed_two(BuiltinFn::kConstraintLess, b, a));
      case hir::BinaryOp::kGreaterEqual:
        return negate(signed_two(BuiltinFn::kConstraintLess, a, b));
      case hir::BinaryOp::kLogicalAnd:
      case hir::BinaryOp::kLogicalOr:
      case hir::BinaryOp::kLogicalImplication:
        throw InternalError(
            "SymbolicDomain::Binary: the operator may leave its second operand "
            "unevaluated, so it is built before both are lowered -- please "
            "report this as a bug");
      case hir::BinaryOp::kLogicalEquivalence:
        return two(
            BuiltinFn::kConstraintEqual, Condition(lhs).term,
            Condition(rhs).term);
      case hir::BinaryOp::kLogicalShiftLeft:
      case hir::BinaryOp::kArithmeticShiftLeft:
        return two(BuiltinFn::kConstraintShiftLeft, a, b);
      case hir::BinaryOp::kLogicalShiftRight:
        return w.Term(BuiltinFn::kConstraintShiftRight, {a, b, w.Bool(false)});
      case hir::BinaryOp::kArithmeticShiftRight:
        return w.Term(
            BuiltinFn::kConstraintShiftRight,
            {a, b, w.Bool(IsSignedType(w, lhs.type))});
    }
    std::unreachable();
  }();
  return Value{.term = term, .type = type};
}

auto SymbolicDomain::Negated(Predicate predicate) const -> Predicate {
  return Predicate{
      .type = predicate.type,
      .evaluate = [writer = writer_, truth = std::move(predicate.evaluate)](
                      const WalkFrame& at) -> diag::Result<mir::ExprId> {
        auto term = truth(at);
        if (!term) return term;
        return writer->At(at).Term(BuiltinFn::kConstraintLogicalNot, {*term});
      }};
}

auto SymbolicDomain::Series(std::vector<Predicate> terms) const -> Predicate {
  return Predicate{
      .type = writer_->Unit().builtins.bit1,
      .evaluate = [writer = writer_, terms = std::move(terms)](
                      const WalkFrame& at) -> diag::Result<mir::ExprId> {
        return SearchTerm(writer->At(at), SettledBy::kTermNotTrue, terms);
      }};
}

auto SymbolicDomain::Search(
    SettledBy rule, std::span<const Predicate> terms, mir::TypeId type) const
    -> diag::Result<Value> {
  auto term = SearchTerm(writer_->At(frame_), rule, terms);
  if (!term) return std::unexpected(std::move(term.error()));
  return Value{.term = *term, .type = type};
}

auto SymbolicDomain::Select(
    std::span<const SelectionArm> arms, const Evaluation& otherwise,
    mir::TypeId type) const -> diag::Result<Value> {
  auto term = SelectionTerm(writer_->At(frame_), arms, otherwise);
  if (!term) return std::unexpected(std::move(term.error()));
  return Value{.term = *term, .type = type};
}

// A term declares nothing a later statement could outlive, so the steps of an
// expression are terms made where it is written.
auto SymbolicDomain::Block(
    const std::function<diag::Result<Operand>(const WalkFrame&)>& steps) const
    -> diag::Result<Value> {
  return steps(frame_);
}

auto SymbolicDomain::Held(Operand operand) const -> Operand {
  const ConstraintWriter w = writer_->At(frame_);
  const mir::LocalId held = w.Bind(operand.term);
  return Operand{.term = w.ReadTerm(held), .type = operand.type};
}

// A constraint's values are two-state (LRM 18.3), so a value is true where any
// of its bits is set.
auto SymbolicDomain::Condition(Operand operand) const -> Operand {
  const ConstraintWriter w = writer_->At(frame_);
  if (WidthOfType(w, operand.type) == 1) {
    return operand;
  }
  return Operand{
      .term = w.Term(BuiltinFn::kConstraintReduceOr, {operand.term}),
      .type = w.Unit().builtins.bit1};
}

auto SymbolicDomain::Chosen(
    Operand condition, Operand if_true, Operand otherwise) const -> Operand {
  return Operand{
      .term = writer_->At(frame_).Term(
          BuiltinFn::kConstraintSelect,
          {condition.term, if_true.term, otherwise.term}),
      .type = if_true.type};
}

auto SymbolicDomain::AnyOf(
    std::span<const Operand> tests, mir::TypeId type) const -> Operand {
  return LogicallyJoined(
      writer_->At(frame_), BuiltinFn::kConstraintLogicalOr, false, tests, type);
}

auto SymbolicDomain::AllOf(
    std::span<const Operand> tests, mir::TypeId type) const -> Operand {
  return LogicallyJoined(
      writer_->At(frame_), BuiltinFn::kConstraintLogicalAnd, true, tests, type);
}

auto SymbolicDomain::AtType(Operand operand, mir::TypeId type) const
    -> diag::Result<Operand> {
  return ValueConversion(operand, type);
}

auto SymbolicDomain::Convert(
    hir::ConversionKind kind, Operand operand, mir::TypeId type) const
    -> diag::Result<Value> {
  const ConstraintWriter w = writer_->At(frame_);
  switch (kind) {
    // An operand the expression's type is propagated to is extended as that
    // type is signed (LRM 11.8.2).
    case hir::ConversionKind::kPropagated:
      return Resized(
          w, operand, type, IsIntegralType(w, type) && IsSignedType(w, type));
    case hir::ConversionKind::kImplicit:
    case hir::ConversionKind::kExplicit:
    case hir::ConversionKind::kConstCast:
      return ValueConversion(operand, type);
    // Integral bits read back as a value of an integral type are those bits
    // (LRM 6.24.3). A stream reaches a conversion in a constraint only as the
    // operand of a cast (LRM 11.4.14), which the front end holds to the type's
    // own width, so the bits fill the type exactly.
    case hir::ConversionKind::kBitstreamCast:
    case hir::ConversionKind::kStreamingConcat: {
      if (!IsIntegralType(w, operand.type) || !IsIntegralType(w, type)) {
        throw InternalError(
            "SymbolicDomain::Convert: a bit-stream cast between types that are "
            "not both integral is computed by the program, never by the solver "
            "-- please report this as a bug");
      }
      if (WidthOfType(w, type) != WidthOfType(w, operand.type)) {
        throw InternalError(
            "SymbolicDomain::Convert: bits read back as a type of another "
            "width, which the front end refuses for a cast -- please report "
            "this as a bug");
      }
      return Value{.term = operand.term, .type = type};
    }
    case hir::ConversionKind::kCondition:
      return Value{.term = Condition(operand).term, .type = type};
  }
  std::unreachable();
}

// A value converted as an assignment converts it is extended as its own type
// is signed (LRM 10.7, 11.8.3).
auto SymbolicDomain::ValueConversion(Operand operand, mir::TypeId type) const
    -> diag::Result<Value> {
  if (operand.type == type) {
    return operand;
  }
  const ConstraintWriter w = writer_->At(frame_);
  return Resized(
      w, operand, type,
      IsIntegralType(w, operand.type) && IsSignedType(w, operand.type));
}

// A constraint's values are two-state (LRM 18.3), so the bits joined are too.
auto SymbolicDomain::JoinBits(std::span<const Operand> parts) const
    -> diag::Result<Operand> {
  const ConstraintWriter w = writer_->At(frame_);
  mir::ExprId joined = parts.front().term;
  std::int64_t width = WidthOfType(w, parts.front().type);
  for (const Operand& part : parts.subspan(1)) {
    joined = w.Term(BuiltinFn::kConstraintConcatenate, {joined, part.term});
    width += WidthOfType(w, part.type);
  }
  return Operand{
      .term = joined,
      .type = mir::PackedVectorOf(
          w.Unit().types, static_cast<std::uint64_t>(width),
          mir::IntegralStateKind::kTwoState)};
}

auto SymbolicDomain::ReplicateBits(Operand run, mir::TypeId type) const
    -> diag::Result<Value> {
  // The copies are joined by doubling, so a replication costs terms in the
  // logarithm of its count rather than one per copy.
  const ConstraintWriter w = writer_->At(frame_);
  std::int64_t copies = WidthOfType(w, type) / WidthOfType(w, run.type);
  mir::LocalId doubled = w.Bind(run.term);
  std::optional<mir::LocalId> joined;
  for (;;) {
    if ((copies & 1) != 0) {
      joined = w.Bind(
          joined.has_value() ? w.Term(
                                   BuiltinFn::kConstraintConcatenate,
                                   {w.ReadTerm(*joined), w.ReadTerm(doubled)})
                             : w.ReadTerm(doubled));
    }
    copies >>= 1;
    if (copies == 0) {
      break;
    }
    doubled = w.Bind(w.Term(
        BuiltinFn::kConstraintConcatenate,
        {w.ReadTerm(doubled), w.ReadTerm(doubled)}));
  }
  return Value{.term = w.ReadTerm(*joined), .type = type};
}

auto SymbolicDomain::ReversedBlocks(
    Operand stream, std::uint64_t block_bits) const -> Value {
  if (block_bits == 0) {
    return stream;
  }
  const ConstraintWriter w = writer_->At(frame_);
  return Value{
      .term = w.Term(
          BuiltinFn::kConstraintReverseBlocks,
          {stream.term, w.Machine(static_cast<std::int64_t>(block_bits))}),
      .type = stream.type};
}

auto SymbolicDomain::Constant(
    const mir::IntegralConstant& value, mir::TypeId type) const -> Value {
  const ConstraintWriter w = writer_->At(frame_);
  return Value{
      .term = w.Term(
          BuiltinFn::kConstraintConstant,
          {mir::BuildIntegralLiteral(w.Unit(), w.Block(), type, value)}),
      .type = type};
}

auto SymbolicDomain::Integer(std::int64_t value) const -> Operand {
  const ConstraintWriter w = writer_->At(frame_);
  const mir::TypeId type = w.Unit().builtins.int_type;
  return Operand{
      .term = NumberTermOfWidth(w, value, WidthOfType(w, type)), .type = type};
}

// What is counted is the ones of a value holding a one wherever `value` holds
// a bit counted. A constraint's values are two-state (LRM 18.3), so x and z
// name no bit. Each of these values still reads `value`, whose evaluation may
// meet an error (LRM 18.5.12).
auto SymbolicDomain::CountBits(Operand value, BitValues counted) const
    -> Operand {
  const ConstraintWriter w = writer_->At(frame_);
  const bool zeros = counted.Has(false, false);
  const bool ones = counted.Has(true, false);
  const mir::ExprId matching = [&] {
    if (zeros && ones) {
      return w.Term(
          BuiltinFn::kConstraintBitwiseOr,
          {value.term, NumberTermOfWidth(w, -1, WidthOfType(w, value.type))});
    }
    if (zeros) {
      return w.Term(BuiltinFn::kConstraintBitwiseNot, {value.term});
    }
    if (ones) {
      return value.term;
    }
    return NoBitOf(w, value);
  }();
  return Operand{
      .term = w.Term(BuiltinFn::kConstraintCountOnes, {matching}),
      .type = w.Unit().builtins.int_type};
}

// A constraint's values are two-state (LRM 18.3), so none of its bits is.
auto SymbolicDomain::AnyUnknown(Operand value) const -> Operand {
  const ConstraintWriter w = writer_->At(frame_);
  return Operand{
      .term = w.Term(BuiltinFn::kConstraintReduceOr, {NoBitOf(w, value)}),
      .type = w.Unit().builtins.bit1};
}

// A name is characters, which the solver does not hold, so the program computes
// whatever reads one and it never reaches a term.
auto SymbolicDomain::MemberName(Operand value, mir::TypeId enumeration)
    -> Value {
  throw InternalError(
      std::format(
          "SymbolicDomain::MemberName: the name of a value of type {} in the "
          "enumeration {} reached a term -- please report this as a bug",
          value.type.value, enumeration.value));
}

// The place the value has among the members, moved by the count and wrapped,
// and the member at the place that gives: each a choice among the members, as
// the solver reads a table at a position it chooses. A constraint's values are
// two-state (LRM 18.3), so the value is never at a member holding x or z.
auto SymbolicDomain::SteppedMember(
    StepDirection step, Operand value, Operand count,
    mir::TypeId enumeration) const -> Value {
  const ConstraintWriter w = writer_->At(frame_);
  const std::vector<mir::EnumMember>& members =
      w.Unit().types.Get(enumeration).Get<mir::EnumType>().members;
  const auto size = static_cast<std::int64_t>(members.size());
  const auto member_term = [&](const mir::EnumMember& member) {
    return Constant(member.value, enumeration).term;
  };
  const mir::LocalId from = w.Bind(value.term);
  const mir::ExprId wide_count = w.Term(
      BuiltinFn::kConstraintResize,
      {count.term, w.Machine(64), w.Bool(IsSignedType(w, count.type))});
  const mir::LocalId steps = w.Bind(w.Term(
      BuiltinFn::kConstraintRemainder,
      {wide_count, NumberTerm(w, size), w.Bool(false)}));
  const mir::LocalId is_member = w.Bind(NumberTermOfWidth(w, 0, 1));
  const mir::LocalId place = w.Bind(NumberTerm(w, 0));
  for (std::int64_t at = 0; at < size; ++at) {
    const mir::EnumMember& candidate = members[static_cast<std::size_t>(at)];
    if (std::ranges::any_of(
            candidate.value.state_words,
            [](std::uint64_t word) { return word != 0; })) {
      continue;
    }
    const mir::LocalId here = w.Bind(w.Term(
        BuiltinFn::kConstraintEqual,
        {w.ReadTerm(from), member_term(candidate)}));
    w.AssignTerm(
        is_member, w.Term(
                       BuiltinFn::kConstraintLogicalOr,
                       {w.ReadTerm(is_member), w.ReadTerm(here)}));
    w.AssignTerm(
        place, w.Term(
                   BuiltinFn::kConstraintSelect,
                   {w.ReadTerm(here), NumberTerm(w, at), w.ReadTerm(place)}));
  }
  const mir::ExprId forward = [&] {
    switch (step) {
      case StepDirection::kNext:
        return w.ReadTerm(steps);
      case StepDirection::kPrev:
        return w.Term(
            BuiltinFn::kConstraintSubtract,
            {NumberTerm(w, size), w.ReadTerm(steps)});
    }
    std::unreachable();
  }();
  const mir::LocalId reached = w.Bind(w.Term(
      BuiltinFn::kConstraintRemainder,
      {w.Term(BuiltinFn::kConstraintAdd, {w.ReadTerm(place), forward}),
       NumberTerm(w, size), w.Bool(false)}));
  const std::int64_t width = WidthOfType(w, enumeration);
  const mir::LocalId member = w.Bind(NumberTermOfWidth(w, 0, width));
  for (std::int64_t at = 0; at < size; ++at) {
    w.AssignTerm(
        member, w.Term(
                    BuiltinFn::kConstraintSelect,
                    {w.Term(
                         BuiltinFn::kConstraintEqual,
                         {w.ReadTerm(reached), NumberTerm(w, at)}),
                     member_term(members[static_cast<std::size_t>(at)]),
                     w.ReadTerm(member)}));
  }
  return Value{
      .term = w.Term(
          BuiltinFn::kConstraintSelect,
          {w.ReadTerm(is_member), w.ReadTerm(member),
           NumberTermOfWidth(w, 0, width)}),
      .type = enumeration};
}

// A value the solver does not hold is computed by the program before any term
// reads it, so a null handle never reaches a term.
auto SymbolicDomain::Null(mir::TypeId type) -> diag::Result<Value> {
  throw InternalError(
      std::format(
          "SymbolicDomain::Null: a null handle of type {} reached a term, "
          "which the program computes -- please report this as a bug",
          type.value));
}

}  // namespace lyra::lowering::hir_to_mir
