#include "lyra/runtime/constraint_division.hpp"

#include <algorithm>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <unordered_map>
#include <variant>
#include <vector>

#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/randomize_work.hpp"
#include "lyra/runtime/term_facts.hpp"
#include "lyra/runtime/value_set.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::runtime {

namespace {

constexpr std::uint32_t kWordBits = 64;

// What a division answers, and how it reads its operands.
struct Division {
  bool is_remainder;
  bool is_signed;
};

auto DivisionOf(BinaryOperator op) -> std::optional<Division> {
  switch (op) {
    case BinaryOperator::kDivide:
      return Division{.is_remainder = false, .is_signed = false};
    case BinaryOperator::kDivideSigned:
      return Division{.is_remainder = false, .is_signed = true};
    case BinaryOperator::kRemainder:
      return Division{.is_remainder = true, .is_signed = false};
    case BinaryOperator::kRemainderSigned:
      return Division{.is_remainder = true, .is_signed = true};
    case BinaryOperator::kAdd:
    case BinaryOperator::kSubtract:
    case BinaryOperator::kMultiply:
    case BinaryOperator::kAnd:
    case BinaryOperator::kOr:
    case BinaryOperator::kXor:
    case BinaryOperator::kShiftLeft:
    case BinaryOperator::kShiftRight:
    case BinaryOperator::kShiftRightSigned:
    case BinaryOperator::kEqual:
    case BinaryOperator::kLess:
    case BinaryOperator::kLessSigned:
    case BinaryOperator::kLogicalAnd:
    case BinaryOperator::kLogicalOr:
    case BinaryOperator::kConcatenate:
      return std::nullopt;
  }
  return std::nullopt;
}

auto HasDivision(const TermList& list) -> bool {
  return std::ranges::any_of(list.terms, [](const WideTerm& wide) {
    const auto* of = std::get_if<BinaryTerm>(&wide.term);
    return of != nullptr && DivisionOf(of->op).has_value();
  });
}

// The numbers a value of at most a word may be, by its leaf, where a condition
// that reads no other says.
using KnownNumbers = std::unordered_map<LeafId, ValueSet, LeafId::Hash>;

// The highest place the only bit set in a number may stand at: 0 for zero, and
// none where more than one bit is set.
auto PlaceOfOnlyBit(std::span<const std::uint64_t> words)
    -> std::optional<std::uint32_t> {
  std::uint32_t place = 0;
  bool found = false;
  for (std::size_t i = 0; i < words.size(); ++i) {
    if (words[i] == 0) {
      continue;
    }
    if (found || !std::has_single_bit(words[i])) {
      return std::nullopt;
    }
    found = true;
    place = static_cast<std::uint32_t>(
        (i * kWordBits) + static_cast<std::size_t>(std::countr_zero(words[i])));
  }
  return place;
}

// The same over every number of a set.
auto PlaceOfOnlyBit(const ValueSet& numbers) -> std::optional<std::uint32_t> {
  // The longest run of numbers of at most one bit each is 0 to 2.
  constexpr std::uint64_t kLongestRun = 3;
  std::uint32_t highest = 0;
  for (const ValueRange& range : numbers.Ranges()) {
    if (range.high - range.low >= kLongestRun) {
      return std::nullopt;
    }
    for (std::uint64_t number = range.low;; ++number) {
      const auto place = PlaceOfOnlyBit(std::span(&number, 1));
      if (!place.has_value()) {
        return std::nullopt;
      }
      highest = std::max(highest, *place);
      if (number == range.high) {
        break;
      }
    }
  }
  return highest;
}

// For each term of a list, the highest place a bit of it may be set at where at
// most one ever is, and none where more may be.
class OnlyBits {
 public:
  OnlyBits(const TermList& list, const KnownNumbers& known)
      : list_(&list), known_(&known) {
    // A term comes after those it reads.
    places_.reserve(list.terms.size());
    for (const WideTerm& wide : list.terms) {
      std::optional<std::uint32_t> place =
          wide.width == 1 ? std::optional(std::uint32_t{0}) : PlaceIn(wide);
      if (place.has_value()) {
        place = std::min(*place, wide.width - 1);
      }
      places_.push_back(place);
    }
  }

  // Of a term that is one of the list.
  [[nodiscard]] auto PlaceOf(TermId id) const -> std::optional<std::uint32_t> {
    return places_[id.at];
  }

 private:
  using Place = std::optional<std::uint32_t>;

  // The place in `wide` as though it had room for any; past its width the bit
  // is lost, which leaves zero.
  [[nodiscard]] auto PlaceIn(const WideTerm& wide) const -> Place {
    return std::visit(
        Overloaded{
            [&](const ConstantTerm&) -> Place {
              return PlaceOfOnlyBit(*list_->ConstantOf(wide));
            },
            [&](const LeafTerm& of) -> Place {
              const auto numbers = known_->find(of.leaf);
              return numbers == known_->end() ? std::nullopt
                                              : PlaceOfOnlyBit(numbers->second);
            },
            [&](const UnaryTerm& of) -> Place {
              switch (of.op) {
                case UnaryOperator::kSignExtend: {
                  const Place place = PlaceOf(of.a);
                  const std::uint32_t sign = (*list_)[of.a].width - 1;
                  return place.has_value() && *place < sign ? place
                                                            : std::nullopt;
                }
                case UnaryOperator::kNegate:
                case UnaryOperator::kNot:
                case UnaryOperator::kAnyBit:
                  return std::nullopt;
              }
              return std::nullopt;
            },
            [&](const BinaryTerm& of) { return PlaceIn(of, wide.width); },
            [&](const SelectTerm& of) -> Place {
              const Place then_place = PlaceOf(of.then_term);
              const Place else_place = PlaceOf(of.else_term);
              return then_place.has_value() && else_place.has_value()
                         ? std::max(then_place, else_place)
                         : std::nullopt;
            },
            [&](const SliceTerm& of) -> Place {
              const Place place = PlaceOf(of.of);
              return place.has_value()
                         ? Place(*place - std::min(*place, of.first))
                         : std::nullopt;
            },
            [](const HoldsPositionTerm&) -> Place { return 0; },
            [](const AmongTerm&) -> Place { return 0; },
            [](const AllDifferentTerm&) -> Place { return 0; }},
        wide.term);
  }

  [[nodiscard]] auto PlaceIn(const BinaryTerm& of, std::uint32_t width) const
      -> Place {
    const Place a = PlaceOf(of.a);
    const Place b = PlaceOf(of.b);
    switch (of.op) {
      case BinaryOperator::kShiftLeft:
        return a.has_value() ? Place(*a + GreatestUpTo(of.b, width))
                             : std::nullopt;
      case BinaryOperator::kShiftRight:
        return a;
      case BinaryOperator::kShiftRightSigned:
        return a.has_value() && *a < width - 1 ? a : std::nullopt;
      case BinaryOperator::kMultiply:
        return a.has_value() && b.has_value() ? Place(*a + *b) : std::nullopt;
      case BinaryOperator::kAnd:
        if (a.has_value() && b.has_value()) {
          return std::min(a, b);
        }
        return a.has_value() ? a : b;
      case BinaryOperator::kConcatenate:
        if (IsZero(of.a)) {
          return b;
        }
        return IsZero(of.b) && a.has_value() ? Place(*a + (*list_)[of.b].width)
                                             : std::nullopt;
      case BinaryOperator::kAdd:
      case BinaryOperator::kSubtract:
      case BinaryOperator::kDivide:
      case BinaryOperator::kDivideSigned:
      case BinaryOperator::kRemainder:
      case BinaryOperator::kRemainderSigned:
      case BinaryOperator::kOr:
      case BinaryOperator::kXor:
      case BinaryOperator::kEqual:
      case BinaryOperator::kLess:
      case BinaryOperator::kLessSigned:
      case BinaryOperator::kLogicalAnd:
      case BinaryOperator::kLogicalOr:
        return std::nullopt;
    }
    return std::nullopt;
  }

  [[nodiscard]] auto IsZero(TermId id) const -> bool {
    const auto words = list_->ConstantOf(id);
    return words.has_value() &&
           std::ranges::all_of(
               *words, [](std::uint64_t word) { return word == 0; });
  }

  // The greatest number `amount` may be, or `most` where it may be more.
  [[nodiscard]] auto GreatestUpTo(TermId amount, std::uint32_t most) const
      -> std::uint32_t {
    // An amount written wider than it is chosen is no greater for it.
    const BinaryTerm* joined = nullptr;
    while ((joined = std::get_if<BinaryTerm>(&(*list_)[amount].term)) !=
               nullptr &&
           joined->op == BinaryOperator::kConcatenate && IsZero(joined->a)) {
      amount = joined->b;
    }
    const auto capped = [&](std::uint64_t number) {
      return static_cast<std::uint32_t>(std::min<std::uint64_t>(number, most));
    };
    if (const auto words = list_->ConstantOf(amount)) {
      const bool past_a_word = std::ranges::any_of(
          words->subspan(1), [](std::uint64_t word) { return word != 0; });
      return past_a_word ? most : capped(words->front());
    }
    if (const auto* leaf = std::get_if<LeafTerm>(&(*list_)[amount].term)) {
      const auto numbers = known_->find(leaf->leaf);
      if (numbers != known_->end() && !numbers->second.Empty()) {
        return capped(numbers->second.Greatest());
      }
    }
    const std::uint32_t width = (*list_)[amount].width;
    return width >= kWordBits ? most : capped(value::LowBits(width));
  }

  const TermList* list_;
  const KnownNumbers* known_;
  std::vector<Place> places_;
};

// The place of the only bit of `power`, or 0 where it has none, no bit standing
// above `highest`: a bit of the place is set where `power` has one at a place
// whose number has that bit.
auto Log2(ConstraintTerms& terms, TermId power, std::uint32_t highest)
    -> TermId {
  const std::uint32_t width = terms.WidthOf(power);
  std::vector<TermId> bits;
  const auto count =
      std::max(1U, static_cast<std::uint32_t>(std::bit_width(highest)));
  for (std::uint32_t bit = 0; bit < count; ++bit) {
    std::vector<std::uint64_t> places(value::WordCountForBits(width), 0);
    for (std::uint32_t place = 0; place <= highest; ++place) {
      if (((place >> bit) & 1U) != 0) {
        places[place / kWordBits] |= std::uint64_t{1} << (place % kWordBits);
      }
    }
    bits.push_back(terms.AnyBit(terms.Binary(
        BinaryOperator::kAnd, power, terms.Constant(places, width))));
  }
  return terms.Join(bits);
}

// `a` divided by `power`, which has at most one bit set and none above
// `highest`. A quotient truncates toward zero and a remainder takes the sign of
// the first operand (LRM 11.4.3), so signed operands are divided by their
// magnitudes; that of the least number is its own bits read as unsigned. A
// constraint reads two states (LRM 18.3), and what is divided by zero is zero
// there.
auto DividedByPower(
    ConstraintTerms& terms, const Division& division, TermId a, TermId power,
    std::uint32_t highest) -> TermId {
  const std::uint32_t width = terms.WidthOf(a);
  const auto is_negative = [&](TermId id) {
    return division.is_signed ? terms.Slice(id, width - 1, 1)
                              : terms.Bool(false);
  };
  const TermId a_negative = is_negative(a);
  const TermId magnitude = terms.Select(a_negative, terms.Negate(a), a);
  const TermId answer =
      division.is_remainder
          ? terms.Binary(
                BinaryOperator::kAnd, magnitude,
                terms.Binary(
                    BinaryOperator::kSubtract, power, terms.Number(1, width)))
          : terms.Binary(
                BinaryOperator::kShiftRight, magnitude,
                Log2(terms, power, highest));
  const TermId negative =
      division.is_remainder
          ? a_negative
          : terms.Not(terms.Equal(a_negative, is_negative(power)));
  return terms.Select(
      terms.AnyBit(power), terms.Select(negative, terms.Negate(answer), answer),
      terms.Number(0, width));
}

}  // namespace

auto DivisionsSimplified(
    const NumberedTerms& text, std::size_t conditions, RandomizeWork& work)
    -> NumberedTerms {
  if (!HasDivision(text.list)) {
    return text;
  }
  ConstraintTerms terms(text.list);
  TermFacts facts(terms);
  KnownNumbers known;
  std::vector<TermId> roots = text.roots;
  // What tells the numbers of a value stays as it is stated: restated by what
  // it tells, it would no longer tell it.
  std::vector<TermId*> restated;
  for (std::size_t i = 0; i < roots.size(); ++i) {
    const std::optional<LeafId> leaf =
        i < conditions ? facts.OnlyLeafOf(roots[i]) : std::nullopt;
    const std::uint32_t width =
        leaf.has_value() ? terms.WidthOf(terms.TermOf(*leaf)) : 0;
    if (leaf.has_value() && width <= kWordBits) {
      if (const auto& numbers = facts.NumbersWhere(roots[i])) {
        const auto [at, added] = known.try_emplace(*leaf, ValueSet::All(width));
        at->second = at->second & *numbers;
        continue;
      }
    }
    restated.push_back(&roots[i]);
  }

  const OnlyBits only_bits(text.list, known);
  std::vector<TermId> of_restated;
  of_restated.reserve(restated.size());
  for (const TermId* root : restated) {
    of_restated.push_back(*root);
  }
  const std::vector<TermId> made =
      terms.Rewritten(of_restated, [&](TermId was, TermId as_made) {
        const auto* stated = std::get_if<BinaryTerm>(&text.list[was].term);
        const auto division =
            stated == nullptr ? std::nullopt : DivisionOf(stated->op);
        const auto highest =
            division.has_value() ? only_bits.PlaceOf(stated->b) : std::nullopt;
        const auto* divided = std::get_if<BinaryTerm>(&terms[as_made]);
        if (!highest.has_value() || divided == nullptr) {
          return as_made;
        }
        const auto [op, a, power] = *divided;
        return DividedByPower(terms, *division, a, power, *highest);
      });
  for (std::size_t i = 0; i < restated.size(); ++i) {
    *restated[i] = made[i];
  }
  NumberedTerms simplified = terms.Numbered(roots);
  work.Spend(text.list.terms.size() + terms.Visited());
  return simplified;
}

}  // namespace lyra::runtime
