#include <algorithm>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <initializer_list>
#include <map>
#include <optional>
#include <ranges>
#include <set>
#include <span>
#include <string_view>
#include <unordered_set>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/constraint_problem.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/randomize_text.hpp"
#include "lyra/runtime/randomize_work.hpp"
#include "lyra/runtime/value_set.hpp"
#include "lyra/value/enumeration.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::runtime {

namespace {

constexpr std::uint32_t kWordBits = 64;
constexpr std::uint32_t kIntWidth = 32;
// A size is never negative, so it lies below this.
constexpr std::int64_t kSizeEnd = std::int64_t{1} << (kSizeWidth - 1);

[[noreturn]] void FailNeverTold() {
  throw InternalError(
      "ConstraintProblem: a text names something it never told -- please "
      "report this as a bug");
}

[[noreturn]] void FailNoValue() {
  throw InternalError(
      "ConstraintProblem: a term with no value is read -- please report this "
      "as a bug");
}

// The one of `told`, which a text tells in the order of their places, told at
// `place`.
template <class T>
auto ToldAt(std::vector<T>& told, Place place) -> T& {
  const std::optional<std::size_t> index = IndexToldAt(told, place);
  if (!index.has_value()) {
    FailNeverTold();
  }
  return told[*index];
}

// How many bits of `of` are ones, as an `int`: the ones of its two halves
// added, so that a bit lies as few additions below the sum as it can.
auto OnesIn(ConstraintTerms& terms, TermId of) -> TermId {
  const std::uint32_t width = terms.WidthOf(of);
  if (width == 1) {
    return terms.ZeroExtend(of, kIntWidth);
  }
  const std::uint32_t half = width / 2;
  const TermId low = OnesIn(terms, terms.Slice(of, 0, half));
  const TermId high = OnesIn(terms, terms.Slice(of, half, width - half));
  return terms.Binary(BinaryOperator::kAdd, low, high);
}

// The position of the highest one of `of`, an `int`, and 0 where it has none.
auto HighestOneOf(ConstraintTerms& terms, TermId of) -> TermId {
  const std::uint32_t width = terms.WidthOf(of);
  if (width == 1) {
    return terms.Number(0, kIntWidth);
  }
  const std::uint32_t half = width / 2;
  const TermId low = terms.Slice(of, 0, half);
  const TermId high = terms.Slice(of, half, width - half);
  const TermId in_high = terms.Binary(
      BinaryOperator::kAdd, terms.Number(half, kIntWidth),
      HighestOneOf(terms, high));
  const TermId in_low = HighestOneOf(terms, low);
  return terms.Select(terms.AnyBit(high), in_high, in_low);
}

// The ceiling of the base 2 logarithm of `of` read as unsigned, an `int`, and 0
// for 0 (LRM 20.8.1): the position of its highest one, and one more where that
// is not its only one.
auto CeilingLog2Of(ConstraintTerms& terms, TermId of) -> TermId {
  const TermId only_one =
      terms.Equal(OnesIn(terms, of), terms.Number(1, kIntWidth));
  const TermId rounded_up = terms.Binary(
      BinaryOperator::kAdd, HighestOneOf(terms, of),
      terms.ZeroExtend(terms.Not(only_one), kIntWidth));
  return terms.Select(terms.AnyBit(of), rounded_up, terms.Number(0, kIntWidth));
}

}  // namespace

ConstraintProblem::ConstraintProblem(
    std::span<const Told> text, std::span<const std::uint64_t> inputs,
    const RandomizeWork& work)
    : work_(work) {
  stated_.reserve(text.size());
  for (const Told& told : text) {
    const std::uint32_t words = InputWordCountOf(told);
    const std::span<const std::uint64_t> own = inputs.first(words);
    inputs = inputs.subspan(words);
    std::visit(
        Overloaded{
            [&](const TellVariable& t) { State(t, own); },
            [&](const TellChosenBits& t) { State(t, own); },
            [&](const TellSizedArray& t) { State(t, own); },
            [&](const TellHeld& t) { State(t, own); },
            [&](const TellComputation&) {
              computations_.push_back({.place = at_, .reads = {}});
            },
            [&](const TellUniqueSet&) {
              unique_.push_back({.place = at_, .members = {}});
            },
            [&](const TellDistribution& t) {
              distributions_.push_back(
                  {.place = at_,
                   .subject = t.subject,
                   .is_signed = t.is_signed,
                   .items = {},
                   .default_weight = std::nullopt});
            },
            [&](const TellPrimaryBits& t) {
              StatePrimary(
                  BitsOfStorage{
                      .declared = t.declared,
                      .storage = t.storage,
                      .bits = t.bits});
            },
            [&](const TellPrimarySize& t) {
              StatePrimary(
                  SizeOfArray{.declared = t.declared, .array = t.array});
            },
            [&](const TellPrimaryElements& t) {
              StatePrimary(
                  ElementsOfArray{.declared = t.declared, .array = t.array});
            },
            [&](const TellPrimaryEveryPart& t) {
              StatePrimary(EveryPartOfVariable{.declared = t.declared});
            },
            [&](const TellPrimaryNoPart&) { StatePrimary(NoPart{}); },
            [](const TellStorage&) {},
            [&](const TellNoValue& t) { State(t); },
            [&](const TellUnary& t) { State(t); },
            [&](const TellBinary& t) { State(t); },
            [&](const TellEqual& t) { State(t); },
            [&](const TellSelect& t) { State(t); },
            [&](const TellResize& t) { State(t); },
            [&](const TellSlice& t) { State(t); },
            [&](const TellReverseBlocks& t) { State(t); },
            [&](const TellMembership& t) { State(t); },
            [&](const TellMembershipValue& t) { State(t); },
            [&](const TellMembershipHolds& t) { State(t); },
            [&](const TellSizeOf& t) { State(t); },
            [&](const TellHoldsPosition& t) { State(t); },
            [&](const TellPastStorage& t) { State(t); },
            [&](const TellUnconstrained& t) { State(t); },
            [&](const TellWaitsForSize& t) { State(t); },
            [&](const TellComputationReads& t) { State(t); },
            [&](const TellComputationUnknown& t) { State(t); },
            [&](const TellUnnamedPart& t) { State(t); },
            [&](const TellPrimaryPlacedBy& t) { State(t); },
            [&](const TellPrimaryMayBe& t) { State(t); },
            [&](const TellRequire& t) { State(t); },
            [&](const TellPrefer& t) { State(t); },
            [&](const TellDisableSoft& t) { State(t); },
            [&](const TellSolveBefore& t) { State(t); },
            [&](const TellDistributionItem& t) { State(t); },
            [&](const TellDistributionDefault& t) { State(t); },
            [&](const TellDistributionRequire& t) { State(t); },
            [&](const TellDistributionPrefer& t) { State(t); },
            [&](const TellUniqueMember& t) { State(t); },
            [&](const TellUniqueRequire& t) { State(t); },
            [&](const TellAsk& t) { State(t); }},
        told);
    // A place that made no value has one nobody reads, so a place is an index.
    stated_.resize(at_.at + 1);
    ++at_.at;
  }
}

void ConstraintProblem::Make(StatedTerm stated) {
  stated_.push_back(std::move(stated));
}

auto ConstraintProblem::Stated(Place place) const -> const StatedTerm& {
  if (place.at >= stated_.size()) {
    FailNeverTold();
  }
  return stated_[place.at];
}

auto ConstraintProblem::IsEvaluated(Place place) const -> bool {
  return !std::holds_alternative<EvaluationError>(Stated(place));
}

auto ConstraintProblem::NumberAt(Place place) const
    -> std::optional<std::uint64_t> {
  return std::visit(
      Overloaded{
          [&](const TermId& id) -> std::optional<std::uint64_t> {
            const auto words = terms_.ConstantOf(id);
            if (!words.has_value() || words->size() > 1) {
              return std::nullopt;
            }
            return words->front();
          },
          [](const HeldNumber& held) -> std::optional<std::uint64_t> {
            return held.number;
          },
          [](const EvaluationError&) -> std::optional<std::uint64_t> {
            return std::nullopt;
          }},
      Stated(place));
}

auto ConstraintProblem::Value(Place place) -> TermId {
  const TermId value = std::visit(
      Overloaded{
          [](const TermId& id) { return id; },
          [&](const HeldNumber& held) {
            return terms_.Constant(std::span(&held.number, 1), held.width);
          },
          [](const EvaluationError&) -> TermId { FailNoValue(); }},
      Stated(place));
  // Kept, so that a number read often is looked up among the terms once.
  stated_[place.at] = value;
  return value;
}

auto ConstraintProblem::Truth(Place place) -> TermId {
  return terms_.AnyBit(Value(place));
}

auto ConstraintProblem::HeldAs(Place place, bool truth) -> bool {
  if (const std::optional<std::uint64_t> number = NumberAt(place)) {
    return (*number != 0) == truth;
  }
  return IsEvaluated(place) && terms_.IsHeld(Truth(place), truth);
}

auto ConstraintProblem::ErrorAmong(std::initializer_list<Place> places) const
    -> std::optional<EvaluationError> {
  return ErrorAmong(std::span<const Place>(places.begin(), places.end()));
}

auto ConstraintProblem::ErrorAmong(std::span<const Place> places) const
    -> std::optional<EvaluationError> {
  for (const Place place : places) {
    if (const auto* error = std::get_if<EvaluationError>(&Stated(place))) {
      return *error;
    }
  }
  return std::nullopt;
}

auto ConstraintProblem::ErrorUnlessDecided(std::initializer_list<Place> places)
    -> std::optional<EvaluationError> {
  const std::optional<EvaluationError> error = ErrorAmong(places);
  if (!error.has_value()) {
    return std::nullopt;
  }
  for (const Place place : places) {
    const auto* value = std::get_if<TermId>(&Stated(place));
    if (value == nullptr) {
      continue;
    }
    // A size the text names is a random variable, whose value a guard is not
    // evaluated by (LRM 18.5.12).
    const std::vector<LeafId> named = terms_.LeavesNamed(std::span(value, 1));
    for (const LeafId leaf : terms_.LeavesRead(std::span(value, 1))) {
      const auto* part = std::get_if<PartOfVariable>(&meanings_[leaf.at]);
      if (part != nullptr && !std::ranges::contains(named, leaf)) {
        arrays_[variables_[part->variable].size_of.value()].awaited = true;
      }
    }
  }
  return error;
}

// One error is reported, the first the last statement meets, which is all the
// clause asks of a guard that evaluates to one (LRM 18.5.12). One an earlier
// statement meets is met at values a step has yet to choose, which are not the
// values the constraint reads (LRM 18.5.11).
void ConstraintProblem::Unstated(const EvaluationError& error) {
  if (!error_.has_value()) {
    error_ = StatementFails{.error = error, .constraint = at_};
  }
}

auto ConstraintProblem::AsAssumed(
    Place place, std::span<const Assumed> assuming) -> Place {
  const auto it = std::ranges::find_if(assuming, [&](const Assumed& known) {
    return Value(known.value) == Value(place);
  });
  return it == assuming.end() ? place : it->is;
}

auto ConstraintProblem::MakeLeaf(std::uint32_t width, LeafMeaning meaning)
    -> LeafId {
  const LeafId leaf = terms_.Leaf(width);
  meanings_.push_back(std::move(meaning));
  return leaf;
}

auto ConstraintProblem::AwaitedAt(LeafId leaf) const -> const AwaitedValue* {
  return std::get_if<AwaitedValue>(&meanings_[leaf.at]);
}

auto ConstraintProblem::RandomVariablesRead(Place place)
    -> std::unordered_set<std::size_t> {
  std::unordered_set<std::size_t> read;
  if (const auto* value = std::get_if<TermId>(&Stated(place))) {
    for (const LeafId leaf : terms_.LeavesRead(std::span(value, 1))) {
      if (const auto* part = std::get_if<PartOfVariable>(&meanings_[leaf.at])) {
        read.insert(part->variable);
      }
    }
  }
  return read;
}

auto ConstraintProblem::AwaitedBy(Place place)
    -> std::unordered_set<std::size_t> {
  std::unordered_set<std::size_t> awaited;
  if (const auto* value = std::get_if<TermId>(&Stated(place))) {
    for (const LeafId leaf : terms_.LeavesRead(std::span(value, 1))) {
      if (const AwaitedValue* unknown = AwaitedAt(leaf)) {
        awaited.insert(unknown->awaits.begin(), unknown->awaits.end());
      }
    }
  }
  return awaited;
}

auto ConstraintProblem::IsMember(TermId of, const value::Enumeration& members)
    -> TermId {
  const std::uint32_t width = terms_.WidthOf(of);
  if (width <= kWordBits) {
    std::vector<ValueRange> numbers;
    for (std::size_t at = 0; at < members.Count(); ++at) {
      const value::ConstIntegralView member = members.MemberAt(at);
      if (!value::HasUnknown(member)) {
        AddNumber(numbers, member.value.front());
      }
    }
    return terms_.IsAmong(of, ValueSet(std::move(numbers)));
  }
  TermId any = terms_.Bool(false);
  for (std::size_t at = 0; at < members.Count(); ++at) {
    const value::ConstIntegralView member = members.MemberAt(at);
    if (!value::HasUnknown(member)) {
      any = terms_.Or(
          any, terms_.Equal(of, terms_.Constant(member.value, width)));
    }
  }
  return any;
}

auto ConstraintProblem::Below(TermId a, TermId b, bool is_signed) -> TermId {
  return terms_.Binary(
      is_signed ? BinaryOperator::kLessSigned : BinaryOperator::kLess, a, b);
}

void ConstraintProblem::State(
    const TellVariable& told, std::span<const std::uint64_t> inputs) {
  const std::size_t index = variables_.size();
  Variable variable{
      .place = at_,
      .parts = {},
      .cyclic = told.cyclic,
      .members = std::nullopt,
      .size_of = std::nullopt};
  if (told.within.has_value()) {
    ToldAt(arrays_, told.within->place).elements.push_back(index);
  }
  if (!told.chosen) {
    if (inputs.size() == 1) {
      Make(HeldNumber{.number = inputs.front(), .width = told.width});
    } else {
      Make(terms_.Constant(inputs, told.width));
    }
    variables_.push_back(std::move(variable));
    return;
  }
  const LeafId leaf = MakeLeaf(told.width, PartOfVariable{.variable = index});
  variable.parts.push_back({.leaf = leaf, .first = 0, .width = told.width});
  const TermId value = terms_.TermOf(leaf);
  // A chosen variable of an enumerated type takes one of the values the
  // enumeration names, whatever else its type could hold (LRM 18.5).
  if (told.members.has_value()) {
    hard_.push_back(
        Hard{
            .asks = {.condition = IsMember(value, told.members->declared)},
            .from_program = false});
    if (told.cyclic) {
      variable.members = told.members->declared;
    }
  }
  variables_.push_back(std::move(variable));
  Make(value);
}

void ConstraintProblem::State(
    const TellChosenBits& told, std::span<const std::uint64_t> inputs) {
  const std::size_t v = VariableAt(told.variable.place).value();
  const TermId now = terms_.Constant(inputs, told.width);
  std::vector<ChosenPart> parts;
  std::vector<TermId> joined;
  std::uint32_t end = 0;
  const auto keep_until = [&](std::uint32_t first) {
    if (end < first) {
      joined.push_back(terms_.Slice(now, end, first - end));
    }
  };
  for (const BitRun& run : told.chosen) {
    const auto first = static_cast<std::uint32_t>(run.first);
    const auto width = static_cast<std::uint32_t>(run.width);
    keep_until(first);
    const LeafId leaf = MakeLeaf(width, PartOfVariable{.variable = v});
    parts.push_back({.leaf = leaf, .first = first, .width = width});
    joined.push_back(terms_.TermOf(leaf));
    end = first + width;
  }
  keep_until(told.width);
  const LeafId whole = variables_[v].parts.front().leaf;
  variables_[v].parts = std::move(parts);
  Substitute(LeafTerms{{whole, terms_.Join(joined)}});
}

void ConstraintProblem::State(
    const TellSizedArray& told, std::span<const std::uint64_t> inputs) {
  arrays_.push_back(
      RandomArray{
          .place = at_,
          .largest_size = told.largest_size,
          .count = inputs[0],
          .count_before = inputs[1],
          .within = told.within.has_value() ? ArrayAt(told.within->place)
                                            : std::nullopt,
          .position = told.position,
          .elements = {},
          .size = std::nullopt,
          .joins_later = told.joins_later});
}

void ConstraintProblem::State(
    const TellHeld& told, std::span<const std::uint64_t> inputs) {
  if (inputs.size() == 1) {
    Make(HeldNumber{.number = inputs.front(), .width = told.width});
  } else {
    Make(terms_.Constant(inputs, told.width));
  }
}

void ConstraintProblem::State(const TellNoValue& told) {
  Make(EvaluationError{.kind = told.kind, .at = told.at.at});
}

void ConstraintProblem::State(const TellUnary& told) {
  if (const auto error = ErrorAmong({told.a})) {
    Make(*error);
    return;
  }
  const TermId a = Value(told.a);
  switch (told.op) {
    case StatedUnary::kNegate:
      Make(terms_.Negate(a));
      return;
    case StatedUnary::kBitwiseNot:
      Make(terms_.Not(a));
      return;
    case StatedUnary::kReduceAnd:
      Make(terms_.Not(terms_.AnyBit(terms_.Not(a))));
      return;
    case StatedUnary::kReduceOr:
      Make(terms_.AnyBit(a));
      return;
    case StatedUnary::kReduceXor: {
      // The parity of a value is that of its two halves xored.
      TermId left = a;
      while (terms_.WidthOf(left) > 1) {
        const std::uint32_t width = terms_.WidthOf(left);
        const std::uint32_t half = (width + 1) / 2;
        left = terms_.Binary(
            BinaryOperator::kXor, terms_.Slice(left, 0, half),
            terms_.ZeroExtend(terms_.Slice(left, half, width - half), half));
      }
      Make(left);
      return;
    }
    case StatedUnary::kLogicalNot:
      Make(terms_.Not(terms_.AnyBit(a)));
      return;
    case StatedUnary::kCountOnes:
      Make(OnesIn(terms_, a));
      return;
    case StatedUnary::kCeilingLog2:
      Make(CeilingLog2Of(terms_, a));
      return;
  }
  throw InternalError("ConstraintProblem: unknown operation over one value");
}

// An operand that is false decides `&&`, and one that is true decides `||`,
// whatever the other would give, an evaluation error included; otherwise an
// operand with no value is what the operation gives (LRM 18.5.12, Figure
// 18-3).
auto ConstraintProblem::LogicalOperation(const TellBinary& told) -> StatedTerm {
  const bool deciding = told.op == BinaryOperator::kLogicalOr;
  if (HeldAs(told.a, deciding) || HeldAs(told.b, deciding)) {
    return terms_.Bool(deciding);
  }
  if (const auto error = ErrorUnlessDecided({told.a, told.b})) {
    return *error;
  }
  const TermId a = Truth(told.a);
  const TermId b = Truth(told.b);
  return deciding ? terms_.Or(a, b) : terms_.And(a, b);
}

void ConstraintProblem::State(const TellBinary& told) {
  switch (told.op) {
    case BinaryOperator::kLogicalAnd:
    case BinaryOperator::kLogicalOr:
      Make(LogicalOperation(told));
      return;
    case BinaryOperator::kAdd:
    case BinaryOperator::kSubtract:
    case BinaryOperator::kMultiply:
    case BinaryOperator::kDivide:
    case BinaryOperator::kDivideSigned:
    case BinaryOperator::kRemainder:
    case BinaryOperator::kRemainderSigned:
    case BinaryOperator::kAnd:
    case BinaryOperator::kOr:
    case BinaryOperator::kXor:
    case BinaryOperator::kShiftLeft:
    case BinaryOperator::kShiftRight:
    case BinaryOperator::kShiftRightSigned:
    case BinaryOperator::kEqual:
    case BinaryOperator::kLess:
    case BinaryOperator::kLessSigned:
    case BinaryOperator::kConcatenate:
      break;
  }
  if (const auto error = ErrorAmong({told.a, told.b})) {
    Make(*error);
    return;
  }
  Make(terms_.Binary(told.op, Value(told.a), Value(told.b)));
}

void ConstraintProblem::State(const TellEqual& told) {
  if (const auto error = ErrorAmong({told.a, told.b})) {
    Make(*error);
    return;
  }
  const Place a = AsAssumed(told.a, told.assuming);
  const Place b = AsAssumed(told.b, told.assuming);
  if (const auto error = ErrorAmong({a, b})) {
    Make(*error);
    return;
  }
  Make(terms_.Binary(BinaryOperator::kEqual, Value(a), Value(b)));
}

// A condition that is held decides which operand the select gives, as a
// guard's does (LRM 11.4.11, 18.5.12).
void ConstraintProblem::State(const TellSelect& told) {
  if (const auto error = ErrorAmong({told.condition})) {
    Make(*error);
  } else if (HeldAs(told.condition, true)) {
    Make(Stated(told.then_value));
  } else if (HeldAs(told.condition, false)) {
    Make(Stated(told.else_value));
  } else if (
      const auto undecided = ErrorUnlessDecided(
          {told.condition, told.then_value, told.else_value})) {
    Make(*undecided);
  } else {
    const TermId condition = Truth(told.condition);
    const TermId then_value = Value(told.then_value);
    Make(terms_.Select(condition, then_value, Value(told.else_value)));
  }
}

void ConstraintProblem::State(const TellResize& told) {
  if (const auto error = ErrorAmong({told.a})) {
    Make(*error);
    return;
  }
  const TermId of = Value(told.a);
  if (told.width <= terms_.WidthOf(of)) {
    Make(terms_.Slice(of, 0, told.width));
    return;
  }
  Make(
      told.sign_extend ? terms_.SignExtend(of, told.width)
                       : terms_.ZeroExtend(of, told.width));
}

void ConstraintProblem::State(const TellSlice& told) {
  if (const auto error = ErrorAmong({told.a, told.position})) {
    Make(*error);
    return;
  }
  const TermId of = Value(told.a);
  const TermId from = Value(told.position);
  const std::uint32_t bits = told.width;
  const auto position = terms_.ConstantOf(from);
  if (!position.has_value()) {
    // As many zeros below the value as a slice may start under it, less the
    // one bit it must reach, so every such position counts from zero up.
    const std::uint32_t below = bits - 1;
    const TermId padded =
        below == 0 ? of : terms_.Concatenate(of, terms_.Number(0, below));
    const TermId moved = terms_.Binary(
        BinaryOperator::kAdd, from, terms_.Number(below, terms_.WidthOf(from)));
    Make(terms_.Slice(
        terms_.Binary(BinaryOperator::kShiftRight, padded, moved), 0, bits));
    return;
  }
  const auto width = static_cast<std::int64_t>(bits);
  const auto end = static_cast<std::int64_t>(terms_.WidthOf(of));
  // Every position past either end reads the same nothing.
  const std::int64_t start = std::clamp<std::int64_t>(
      static_cast<std::int64_t>(position->front()), -width, end);
  const std::int64_t first = std::max<std::int64_t>(start, 0);
  const std::int64_t last = std::clamp<std::int64_t>(start + width, first, end);
  if (first == last) {
    Make(terms_.Number(0, bits));
    return;
  }
  std::vector<TermId> parts;
  const auto join_zeros = [&](std::int64_t count) {
    if (count > 0) {
      parts.push_back(terms_.Number(0, static_cast<std::uint32_t>(count)));
    }
  };
  join_zeros(first - start);
  parts.push_back(terms_.Slice(
      of, static_cast<std::uint32_t>(first),
      static_cast<std::uint32_t>(last - first)));
  join_zeros(start + width - last);
  Make(terms_.Join(parts));
}

// The block at bit 0 comes out most significant, so the last block cut is the
// first laid.
void ConstraintProblem::State(const TellReverseBlocks& told) {
  if (const auto error = ErrorAmong({told.a})) {
    Make(*error);
    return;
  }
  const TermId of = Value(told.a);
  const std::uint64_t width = terms_.WidthOf(of);
  const auto size = static_cast<std::uint64_t>(told.block);
  std::vector<TermId> parts;
  for (std::uint64_t start = 0; start < width; start += size) {
    parts.push_back(terms_.Slice(
        of, static_cast<std::uint32_t>(start),
        static_cast<std::uint32_t>(std::min(size, width - start))));
  }
  std::ranges::reverse(parts);
  Make(terms_.Join(parts));
}

void ConstraintProblem::State(const TellMembership& told) {
  const auto error = ErrorAmong({told.of});
  memberships_.push_back(
      StatedMembership{
          .place = at_,
          .of = error.has_value() ? told.of : AsAssumed(told.of, told.assuming),
          .numbers = {},
          .is_other = terms_.Bool(false),
          .error = error});
}

void ConstraintProblem::State(const TellMembershipValue& told) {
  StatedMembership& asked = ToldAt(memberships_, told.membership.place);
  if (asked.error.has_value()) {
    return;
  }
  asked.error = ErrorAmong({told.value, told.present});
  if (asked.error.has_value()) {
    return;
  }
  const Place one = AsAssumed(told.value, told.assuming);
  if (const std::optional<std::uint64_t> number = NumberAt(one);
      number.has_value() && HeldAs(told.present, true)) {
    AddNumber(asked.numbers, *number);
    return;
  }
  const TermId same = terms_.Equal(Value(asked.of), Value(one));
  asked.is_other =
      terms_.Or(asked.is_other, terms_.And(Truth(told.present), same));
}

void ConstraintProblem::State(const TellMembershipHolds& told) {
  const StatedMembership& asked = ToldAt(memberships_, told.membership);
  if (asked.error.has_value()) {
    Make(*asked.error);
    return;
  }
  const TermId of = Value(asked.of);
  if (terms_.WidthOf(of) > kWordBits) {
    Make(asked.is_other);
    return;
  }
  Make(terms_.Or(asked.is_other, terms_.IsAmong(of, ValueSet(asked.numbers))));
}

void ConstraintProblem::State(const TellSizeOf& told) {
  const std::size_t a = ArrayAt(told.array.place).value();
  RandomArray& array = arrays_[a];
  const LeafId leaf =
      MakeLeaf(kSizeWidth, PartOfVariable{.variable = variables_.size()});
  const TermId size = terms_.TermOf(leaf);
  // What every size meets: it is never negative (LRM 7.5.2), and a bounded
  // queue holds no more elements than its declaration allows (LRM 7.10.5).
  const TermId largest = terms_.Number(
      static_cast<std::uint64_t>(std::min(array.largest_size, kSizeEnd - 1)),
      kSizeWidth);
  hard_.push_back(
      Hard{
          .asks = {.condition = terms_.Not(Below(largest, size, false))},
          .from_program = false});
  array.size = variables_.size();
  variables_.push_back(
      Variable{
          .place = at_,
          .parts = {{.leaf = leaf, .first = 0, .width = kSizeWidth}},
          .cyclic = false,
          .members = std::nullopt,
          .size_of = a});
  Make(size);
}

auto ConstraintProblem::SizeOf(const RandomArray& array) -> TermId {
  return Value(variables_[array.size.value()].place);
}

// A size is never negative and below 2^31 (LRM 7.5.2), so a position outside
// that is held by no size.
auto ConstraintProblem::Holds(const RandomArray& array, std::int64_t position)
    -> TermId {
  if (position < 0 || position >= kSizeEnd) {
    return terms_.Bool(false);
  }
  return terms_.HoldsPosition(
      SizeOf(array), static_cast<std::uint32_t>(position));
}

void ConstraintProblem::State(const TellHoldsPosition& told) {
  Make(Holds(ToldAt(arrays_, told.array), told.position));
}

void ConstraintProblem::State(const TellPastStorage& told) {
  RandomArray& array = ToldAt(arrays_, told.array);
  array.read_past_storage = true;
  Make(Holds(array, static_cast<std::int64_t>(array.count)));
}

void ConstraintProblem::State(const TellUnconstrained& told) {
  if (const auto error = ErrorAmong({told.like})) {
    Make(*error);
    return;
  }
  Make(terms_.TermOf(
      MakeLeaf(terms_.WidthOf(Value(told.like)), UnconstrainedValue{})));
}

void ConstraintProblem::State(const TellWaitsForSize& told) {
  ToldAt(arrays_, told.array.place).awaited = true;
}

void ConstraintProblem::State(const TellComputationReads& told) {
  std::unordered_set<std::size_t>& reads =
      ToldAt(computations_, told.computation.place).reads;
  reads.merge(RandomVariablesRead(told.value));
  reads.merge(AwaitedBy(told.value));
}

void ConstraintProblem::State(const TellComputationUnknown& told) {
  Make(terms_.TermOf(MakeLeaf(
      told.width, AwaitedValue{
                      .awaits = ToldAt(computations_, told.computation).reads,
                      .unnamed = false})));
}

void ConstraintProblem::State(const TellUnnamedPart& told) {
  if (const auto error = ErrorAmong({told.why})) {
    Make(*error);
    return;
  }
  std::unordered_set<std::size_t> awaits = AwaitedBy(told.why);
  if (awaits.empty()) {
    throw InternalError(
        "ConstraintProblem: a name waits for a value that is known -- please "
        "report this as a bug");
  }
  Make(terms_.TermOf(MakeLeaf(
      told.width, AwaitedValue{.awaits = std::move(awaits), .unnamed = true})));
}

void ConstraintProblem::StatePrimary(Primary primary) {
  primaries_.push_back(
      StatedPrimary{.place = at_, .primary = std::move(primary)});
}

void ConstraintProblem::State(const TellPrimaryPlacedBy& told) {
  placing_.merge(RandomVariablesRead(told.position));
  // A position reading nothing but sizes is fixed once they are, which are
  // chosen before the elements they hold (LRM 18.4), so they wait to be
  // chosen and the description is stated again with them held.
  const TermId placed = Value(told.position);
  std::vector<std::size_t> sized;
  bool only_sizes = true;
  for (const LeafId leaf : terms_.LeavesRead(std::span(&placed, 1))) {
    const auto* part = std::get_if<PartOfVariable>(&meanings_[leaf.at]);
    if (part != nullptr && variables_[part->variable].size_of.has_value()) {
      sized.push_back(*variables_[part->variable].size_of);
    } else {
      only_sizes = false;
    }
  }
  if (only_sizes) {
    for (const std::size_t array : sized) {
      arrays_[array].awaited = true;
    }
  }
  StatePrimary(PartPlacedByCall{});
}

void ConstraintProblem::State(const TellPrimaryMayBe& told) {
  auto& declared =
      std::get<PartPlacedByCall>(ToldAt(primaries_, told.placed.place).primary)
          .declared;
  for (const Place variable : DeclaredOf(PrimaryAt(told.part))) {
    if (!std::ranges::contains(declared, variable)) {
      declared.push_back(variable);
    }
  }
}

void ConstraintProblem::State(const TellRequire& told) {
  if (const auto error = ErrorAmong({told.condition})) {
    Unstated(*error);
    return;
  }
  hard_.push_back(
      Hard{
          .asks =
              {.condition = terms_.ComparisonsGathered(Truth(told.condition))},
          .from_program = true});
}

void ConstraintProblem::State(const TellPrefer& told) {
  if (const auto error = ErrorAmong({told.condition})) {
    Unstated(*error);
    return;
  }
  soft_.push_back(
      Soft{
          .asks =
              {.condition = terms_.ComparisonsGathered(Truth(told.condition))},
          .named = PrimariesAt(told.named),
          .dropped = terms_.Bool(false)});
}

void ConstraintProblem::State(const TellDisableSoft& told) {
  if (Unplaced(told.target, "disable soft")) {
    return;
  }
  if (const auto error = ErrorAmong({told.guard})) {
    Unstated(*error);
    return;
  }
  const Primary& disabled = PrimaryAt(told.target);
  const TermId holds = Truth(told.guard);
  for (Soft& soft : soft_) {
    if (std::ranges::any_of(soft.named, [&](const Primary& named) {
          return Overlaps(named, disabled);
        })) {
      soft.dropped = terms_.Or(soft.dropped, holds);
    }
  }
}

void ConstraintProblem::State(const TellSolveBefore& told) {
  if (Unplaced(told.before, "solve ... before") ||
      Unplaced(told.after, "solve ... before")) {
    return;
  }
  order_.emplace_back(PrimaryAt(told.before), PrimaryAt(told.after));
}

void ConstraintProblem::State(const TellDistributionItem& told) {
  ToldAt(distributions_, told.distribution.place)
      .items.push_back(
          StatedItem{
              .low = told.low,
              .high = told.high,
              .weight = told.weight,
              .per_value = told.per_value});
}

void ConstraintProblem::State(const TellDistributionDefault& told) {
  ToldAt(distributions_, told.distribution.place).default_weight = told.weight;
}

auto ConstraintProblem::ConstraintOf(Place place, Place guard)
    -> std::optional<Constraint> {
  const std::size_t index = IndexToldAt(distributions_, place).value();
  const StatedDistribution& stated = distributions_[index];
  std::vector<Place> read{stated.subject, guard};
  for (const StatedItem& item : stated.items) {
    read.insert(read.end(), {item.low, item.high, item.weight});
  }
  if (stated.default_weight.has_value()) {
    read.push_back(*stated.default_weight);
  }
  if (const auto error = ErrorAmong(read)) {
    Unstated(*error);
    return std::nullopt;
  }
  const TermId subject = Value(stated.subject);
  Weighing weighing{
      .distribution = index,
      .subject = subject,
      .is_signed = stated.is_signed,
      .guard = Truth(guard),
      .items = {}};
  TermId named = terms_.Bool(false);
  for (const StatedItem& item : stated.items) {
    const TermId low = Value(item.low);
    const TermId high = Value(item.high);
    const TermId member = terms_.And(
        terms_.Not(Below(subject, low, stated.is_signed)),
        terms_.Not(Below(high, subject, stated.is_signed)));
    named = terms_.Or(named, member);
    weighing.items.push_back(
        {.member = member,
         .weight = Value(item.weight),
         .range = WeighedRange{
             .low = low, .high = high, .per_value = item.per_value}});
  }
  if (stated.default_weight.has_value()) {
    weighing.items.push_back(
        {.member = terms_.Not(named),
         .weight = Value(*stated.default_weight),
         .range = std::nullopt});
  }
  TermId allowed = terms_.Bool(false);
  for (const WeighedItem& item : weighing.items) {
    allowed =
        terms_.Or(allowed, terms_.And(item.member, terms_.AnyBit(item.weight)));
  }
  return Constraint{
      .condition = terms_.Or(terms_.Not(weighing.guard), allowed),
      .weighing = std::move(weighing)};
}

void ConstraintProblem::State(const TellDistributionRequire& told) {
  if (auto asks = ConstraintOf(told.distribution, told.guard)) {
    hard_.push_back(Hard{.asks = *std::move(asks), .from_program = true});
  }
}

void ConstraintProblem::State(const TellDistributionPrefer& told) {
  if (auto asks = ConstraintOf(told.distribution, told.guard)) {
    soft_.push_back(
        Soft{
            .asks = *std::move(asks),
            .named = PrimariesAt(told.named),
            .dropped = terms_.Bool(false)});
  }
}

void ConstraintProblem::State(const TellUniqueMember& told) {
  ToldAt(unique_, told.set.place)
      .members.push_back(
          UniqueMember{.value = told.value, .present = told.present});
}

// Two members differ where both are members (LRM 18.5.4).
void ConstraintProblem::State(const TellUniqueRequire& told) {
  const std::vector<UniqueMember>& members = ToldAt(unique_, told.set).members;
  std::vector<Place> read{told.guard};
  for (const UniqueMember& member : members) {
    read.push_back(member.value);
    read.push_back(member.present);
  }
  if (const auto error = ErrorAmong(read)) {
    Unstated(*error);
    return;
  }
  std::vector<TermId> differ;
  std::vector<TermId> present;
  for (const UniqueMember& member : members) {
    const TermId is_there = Truth(member.present);
    if (!terms_.IsHeld(is_there, false)) {
      differ.push_back(Value(member.value));
      present.push_back(is_there);
    }
  }
  // One that may not be there stands for a number of its own while it is not,
  // which no member has: above the numbers of all of them, by its place.
  if (std::ranges::any_of(present, [&](TermId is_there) {
        return !terms_.IsHeld(is_there, true);
      })) {
    const auto places = static_cast<std::uint32_t>(differ.size());
    const std::uint32_t width =
        std::max<std::uint32_t>(
            terms_.WidthOf(differ.front()), std::bit_width(places)) +
        1;
    for (std::uint32_t place = 0; place < places; ++place) {
      const TermId own = terms_.Concatenate(
          terms_.Bool(true),
          terms_.ZeroExtend(
              terms_.Number(place, std::bit_width(places)), width - 1));
      differ[place] = terms_.Select(
          present[place], terms_.ZeroExtend(differ[place], width), own);
    }
  }
  hard_.push_back(
      Hard{
          .asks =
              {.condition = terms_.Or(
                   terms_.Not(Truth(told.guard)), terms_.AllDifferent(differ))},
          .from_program = true});
}

// A guard with no value fails the call (LRM 18.5.12); every other question only
// tells the program's code how to go on.
void ConstraintProblem::State(const TellAsk& told) {
  if (told.question != Question::kAdmits) {
    return;
  }
  if (const auto error = ErrorAmong({told.of})) {
    Unstated(*error);
  }
}

auto ConstraintProblem::Answer(Question question, Place of) -> std::int64_t {
  switch (question) {
    case Question::kAdmits:
      return static_cast<std::int64_t>(IsEvaluated(of) && !HeldAs(of, false));
    case Question::kHeldTrue:
      return static_cast<std::int64_t>(HeldAs(of, true));
    case Question::kHeldFalse:
      return static_cast<std::int64_t>(HeldAs(of, false));
    case Question::kUnselectedByTrue:
      return static_cast<std::int64_t>(!IsEvaluated(of) || HeldAs(of, false));
    case Question::kUnselectedByFalse:
      return static_cast<std::int64_t>(!IsEvaluated(of) || HeldAs(of, true));
    case Question::kChooses:
      return static_cast<std::int64_t>(std::visit(
          Overloaded{
              [&](const TermId& id) {
                return !terms_.ConstantOf(id).has_value();
              },
              [](const HeldNumber&) { return false; },
              [](const EvaluationError&) { return true; }},
          Stated(of)));
    case Question::kKnown:
      return static_cast<std::int64_t>(
          IsEvaluated(of) && AwaitedBy(of).empty());
    case Question::kHeldValue: {
      const auto words = terms_.ConstantOf(Value(of));
      if (!words.has_value()) {
        throw InternalError(
            "ConstraintProblem: the value of a term the call chooses is asked "
            "for -- please report this as a bug");
      }
      return static_cast<std::int64_t>(words->front());
    }
    case Question::kComputationReady:
      return static_cast<std::int64_t>(ToldAt(computations_, of).reads.empty());
  }
  throw InternalError("ConstraintProblem: unknown question of a value");
}

auto ConstraintProblem::VariableAt(Place place) const
    -> std::optional<std::size_t> {
  return IndexToldAt(variables_, place);
}

auto ConstraintProblem::ArrayAt(Place place) const
    -> std::optional<std::size_t> {
  return IndexToldAt(arrays_, place);
}

auto ConstraintProblem::PrimaryAt(Place place) const -> const Primary& {
  const auto index = IndexToldAt(primaries_, place);
  if (!index.has_value()) {
    FailNeverTold();
  }
  return primaries_[*index].primary;
}

auto ConstraintProblem::PrimariesAt(std::span<const Place> places) const
    -> std::vector<Primary> {
  std::vector<Primary> out;
  out.reserve(places.size());
  for (const Place place : places) {
    out.push_back(PrimaryAt(place));
  }
  return out;
}

auto ConstraintProblem::DeclaredOf(const Primary& primary)
    -> std::vector<Place> {
  using Declared = std::vector<Place>;
  return std::visit(
      Overloaded{
          [](const BitsOfStorage& s) { return Declared{s.declared}; },
          [](const SizeOfArray& s) { return Declared{s.declared}; },
          [](const ElementsOfArray& s) { return Declared{s.declared}; },
          [](const EveryPartOfVariable& s) { return Declared{s.declared}; },
          [](const PartPlacedByCall& s) { return s.declared; },
          [](const NoPart&) { return Declared{}; }},
      primary);
}

auto ConstraintProblem::Unplaced(Place place, std::string_view construct)
    -> bool {
  const bool placed = std::visit(
      Overloaded{
          [](const BitsOfStorage&) { return false; },
          [](const SizeOfArray&) { return false; },
          [](const ElementsOfArray&) { return false; },
          [](const EveryPartOfVariable&) { return false; },
          // One no position gives a part, past handles that are null, names
          // none (LRM 8.4).
          [](const PartPlacedByCall& s) { return !s.declared.empty(); },
          [](const NoPart&) { return false; }},
      PrimaryAt(place));
  if (placed && !unplaced_.has_value()) {
    unplaced_ = construct;
  }
  return placed;
}

auto ConstraintProblem::Overlaps(const Primary& a, const Primary& b) const
    -> bool {
  const std::vector<Place> declared = DeclaredOf(b);
  if (std::ranges::none_of(DeclaredOf(a), [&](Place variable) {
        return std::ranges::contains(declared, variable);
      })) {
    return false;
  }
  return std::visit(
      Overloaded{
          [&](const BitsOfStorage& x) {
            return std::visit(
                Overloaded{
                    [&](const BitsOfStorage& y) {
                      return x.storage == y.storage &&
                             x.bits.first < y.bits.first + y.bits.width &&
                             y.bits.first < x.bits.first + x.bits.width;
                    },
                    [](const SizeOfArray&) { return false; },
                    [&](const ElementsOfArray& y) {
                      return HoldsElement(y.array, x.storage);
                    },
                    [](const EveryPartOfVariable&) { return true; },
                    [](const PartPlacedByCall&) { return true; },
                    [](const NoPart&) { return false; }},
                b);
          },
          [&](const SizeOfArray& x) {
            return std::visit(
                Overloaded{
                    [](const BitsOfStorage&) { return false; },
                    [&](const SizeOfArray& y) { return x.array == y.array; },
                    [&](const ElementsOfArray& y) {
                      return HoldsArray(y.array, x.array);
                    },
                    [](const EveryPartOfVariable&) { return true; },
                    [](const PartPlacedByCall&) { return true; },
                    [](const NoPart&) { return false; }},
                b);
          },
          [&](const ElementsOfArray& x) {
            return std::visit(
                Overloaded{
                    [&](const BitsOfStorage& y) {
                      return HoldsElement(x.array, y.storage);
                    },
                    [&](const SizeOfArray& y) {
                      return HoldsArray(x.array, y.array);
                    },
                    [&](const ElementsOfArray& y) {
                      return x.array == y.array ||
                             HoldsArray(x.array, y.array) ||
                             HoldsArray(y.array, x.array);
                    },
                    [](const EveryPartOfVariable&) { return true; },
                    [](const PartPlacedByCall&) { return true; },
                    [](const NoPart&) { return false; }},
                b);
          },
          [](const EveryPartOfVariable&) { return true; },
          [](const PartPlacedByCall&) { return true; },
          [](const NoPart&) { return false; }},
      a);
}

auto ConstraintProblem::HoldsElement(Place array, Place storage) const -> bool {
  const auto outer = ArrayAt(array);
  const auto element = VariableAt(storage);
  if (!outer.has_value() || !element.has_value()) {
    return false;
  }
  for (std::size_t a = 0; a < arrays_.size(); ++a) {
    if (std::ranges::contains(arrays_[a].elements, *element)) {
      return LiesWithin(a, *outer);
    }
  }
  return false;
}

auto ConstraintProblem::HoldsArray(Place outer, Place inner) const -> bool {
  const auto at_outer = ArrayAt(outer);
  const auto at_inner = ArrayAt(inner);
  return at_outer.has_value() && at_inner.has_value() &&
         *at_outer != *at_inner && LiesWithin(*at_inner, *at_outer);
}

auto ConstraintProblem::LiesWithin(std::size_t inner, std::size_t outer) const
    -> bool {
  for (std::optional<std::size_t> at = inner; at.has_value();
       at = arrays_[*at].within) {
    if (*at == outer) {
      return true;
    }
  }
  return false;
}

void ConstraintProblem::PartAtOrderings() {
  std::map<std::size_t, std::set<std::uint32_t>> ends;
  for (const auto& [before, after] : order_) {
    for (const Primary* primary : {&before, &after}) {
      const auto* bits = std::get_if<BitsOfStorage>(primary);
      if (bits == nullptr) {
        continue;
      }
      if (const auto v = VariableAt(bits->storage)) {
        std::set<std::uint32_t>& of = ends[*v];
        of.insert(static_cast<std::uint32_t>(bits->bits.first));
        of.insert(
            static_cast<std::uint32_t>(bits->bits.first + bits->bits.width));
      }
    }
  }
  LeafTerms by;
  for (const auto& [v, at] : ends) {
    std::vector<ChosenPart> parts;
    for (const ChosenPart& part : variables_[v].parts) {
      const std::uint32_t end = part.first + part.width;
      std::uint32_t first = part.first;
      std::vector<TermId> joined;
      for (auto it = at.upper_bound(first); it != at.end() && *it < end; ++it) {
        const LeafId leaf =
            MakeLeaf(*it - first, PartOfVariable{.variable = v});
        parts.push_back({.leaf = leaf, .first = first, .width = *it - first});
        joined.push_back(terms_.TermOf(leaf));
        first = *it;
      }
      if (joined.empty()) {
        parts.push_back(part);
        continue;
      }
      const LeafId leaf = MakeLeaf(end - first, PartOfVariable{.variable = v});
      parts.push_back({.leaf = leaf, .first = first, .width = end - first});
      joined.push_back(terms_.TermOf(leaf));
      by.emplace(part.leaf, terms_.Join(joined));
    }
    variables_[v].parts = std::move(parts);
  }
  if (!by.empty()) {
    Substitute(by);
  }
}

void ConstraintProblem::PinSizesTheAnswerDrops() {
  for (const RandomArray& array : arrays_) {
    if (!array.size.has_value()) {
      continue;
    }
    std::optional<TermId> held;
    // An array whose size the program chooses holds its elements by position,
    // and the array within it that `array` is or lies in is at one of them.
    std::int64_t position = array.position;
    for (std::optional<std::size_t> around = array.within; around.has_value();
         around = arrays_[*around].within) {
      const RandomArray& outer = arrays_[*around];
      if (outer.size.has_value()) {
        const TermId holds = Holds(outer, position);
        held = held.has_value() ? terms_.And(*held, holds) : holds;
      }
      position = outer.position;
    }
    if (!held.has_value()) {
      continue;
    }
    const TermId kept =
        terms_.Equal(SizeOf(array), terms_.Number(array.count, kSizeWidth));
    hard_.push_back(
        Hard{
            .asks = {.condition = terms_.Or(*held, kept)},
            .from_program = false});
  }
}

}  // namespace lyra::runtime
