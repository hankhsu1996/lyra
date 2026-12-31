#include "lyra/runtime/linear_relation.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <map>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/constraint_component.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/integer_range.hpp"
#include "lyra/runtime/term_facts.hpp"
#include "lyra/runtime/value_set.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::runtime {

namespace {

constexpr std::uint32_t kWordBits = 64;
constexpr std::uint32_t kIntegerBits = 128;

// How large a number of a relation may be, as a power of two: past it the
// relation is not taken as linear, so that adding a few never passes what an
// integer holds.
constexpr std::uint32_t kFarthestBits = 120;

auto PowerOfTwo(std::uint32_t exponent) -> Integer {
  return Integer{1} << exponent;
}

auto Fits(Integer number) -> bool {
  return number > -PowerOfTwo(kFarthestBits) &&
         number < PowerOfTwo(kFarthestBits);
}

// Adds `times` times `number` to `sum`, answering whether it fits.
auto AddTimes(Integer& sum, Integer number, Integer times) -> bool {
  Integer product = 0;
  return !__builtin_mul_overflow(number, times, &product) && Fits(product) &&
         Fits(sum += product);
}

// How far apart the sums are that a term of `width` bits is one number for. No
// two sums that fit are as far apart as two numbers of more bits are, so those
// are taken for fewer.
auto ModulusOf(std::uint32_t width) -> Integer {
  return PowerOfTwo(std::min(width, kFarthestBits + 2));
}

// The least number of `width` bits, read as two's complement or as unsigned.
auto LeastOf(std::uint32_t width, bool is_signed) -> Integer {
  return is_signed ? -(ModulusOf(width) / 2) : 0;
}

// The integer the constant `words` of `width` bits is, where it fits.
auto IntegerOf(
    std::span<const std::uint64_t> words, std::uint32_t width, bool is_signed)
    -> std::optional<Integer> {
  const bool negative = is_signed && value::BitAt(words, width - 1);
  unsigned __int128 low = words[0];
  if (words.size() > 1) {
    low |= static_cast<unsigned __int128>(words[1]) << kWordBits;
  }
  if (negative && width < kIntegerBits) {
    low |= ~static_cast<unsigned __int128>(0) << width;
  }
  const auto number = static_cast<Integer>(low);
  bool fits = Fits(number) && (number < 0) == negative;
  for (std::size_t i = 2; i < words.size(); ++i) {
    const std::uint64_t bits =
        value::LowBits(std::min<std::uint64_t>(kWordBits, width - (i * 64)));
    fits = fits && words[i] == (negative ? bits : 0);
  }
  return fits ? std::optional(number) : std::nullopt;
}

// The integers the numbers of `domain`, each of `width` bits, are, read
// whichever way they lie closer together.
auto ClosestIntegersOf(const ValueSet& domain, std::uint32_t width)
    -> AsInteger {
  const auto spread = [](const AsInteger& read) {
    return read.integers.back().high - read.integers.front().low;
  };
  AsInteger as_unsigned = IntegersOf(domain, width, false);
  if (domain.Greatest() <= value::LowBits(width - 1)) {
    return as_unsigned;
  }
  AsInteger as_signed = IntegersOf(domain, width, true);
  return spread(as_signed) < spread(as_unsigned) ? as_signed : as_unsigned;
}

auto BoundsOfAdded(const std::variant<AsInteger, AsMembership>& adds)
    -> IntegerRange {
  return std::visit(
      Overloaded{
          [](const AsInteger& of) -> IntegerRange {
            return {
                .low = of.integers.front().low,
                .high = of.integers.back().high};
          },
          [](const AsMembership&) -> IntegerRange {
            return {.low = 0, .high = 1};
          }},
      adds);
}

// A sum of what some values add that is the number a term gives but for whole
// multiples of what the term's width holds.
struct Form {
  std::map<LeafId, Integer> coefficients;
  // How many times the one quotient of the relation counts, and the one
  // product.
  Integer quotient = 0;
  Integer product = 0;
  Integer constant = 0;

  auto operator==(const Form&) const -> bool = default;
};
// A sum of values, none of it a quotient, divided by a number above zero and
// rounded down.
struct Quotient {
  Form of;
  Integer by = 1;

  auto operator==(const Quotient&) const -> bool = default;
};
// A sum of one value times a sum of another, that of the lesser value first.
struct Product {
  Form a;
  Form b;

  auto operator==(const Product&) const -> bool = default;
};

// How many of so many conditions hold.
struct CountOfHolding {
  Form form;
  std::size_t conditions = 0;
};

// Reads the terms of one relation as forms.
class FormReader {
 public:
  FormReader(
      const ConstraintTerms& terms, TermFacts& facts,
      const Component& component)
      : terms_(&terms), facts_(&facts), component_(&component) {
  }

  // Whatever is added, negated or multiplied on the way down is one sum, read
  // from a list of the terms left to add and how many times each counts, so
  // that a sum costs the terms it adds however it nests.
  auto FormOf(TermId id) -> std::optional<Form> {
    Form sum;
    std::vector<Counted> open{{.term = id, .times = 1}};
    while (!open.empty()) {
      const Counted next = open.back();
      open.pop_back();
      if (!Fits(next.times) || !AddTo(sum, next, open)) {
        return std::nullopt;
      }
    }
    return sum;
  }

  // Adds `times` times `b` to `a`, answering whether every number fits.
  static auto Add(Form& a, const Form& b, Integer times) -> bool {
    bool fits = AddTimes(a.constant, b.constant, times) &&
                AddTimes(a.quotient, b.quotient, times) &&
                AddTimes(a.product, b.product, times);
    for (const auto& [leaf, coefficient] : b.coefficients) {
      fits = fits && AddLeaf(a, leaf, coefficient, times);
    }
    return fits;
  }

  // The least and the greatest the sum `form` is can be.
  [[nodiscard]] auto RangeOf(const Form& form) const
      -> std::optional<IntegerRange> {
    IntegerRange out{.low = form.constant, .high = form.constant};
    const auto add = [&](const IntegerRange& range, Integer times) {
      const bool falls = times < 0;
      return AddTimes(out.low, falls ? range.high : range.low, times) &&
             AddTimes(out.high, falls ? range.low : range.high, times);
    };
    for (const auto& [leaf, coefficient] : form.coefficients) {
      if (!add(BoundsOfAdded(adds_.at(leaf)), coefficient)) {
        return std::nullopt;
      }
    }
    if (form.quotient != 0) {
      const auto divided = RangeOf(quotient_->of);
      if (!divided.has_value() ||
          !add(
              {.low = FloorOf(divided->low, quotient_->by),
               .high = FloorOf(divided->high, quotient_->by)},
              form.quotient)) {
        return std::nullopt;
      }
    }
    if (form.product != 0) {
      const auto multiplied = RangeOf(*product_);
      if (!multiplied.has_value() || !add(*multiplied, form.product)) {
        return std::nullopt;
      }
    }
    return out;
  }

  // Has no quotient stand in `form`, a sum that has to be one of `sums`: that a
  // number divided and rounded down is at least so many is that the number is
  // at least as many times what it is divided by, so what is divided stands in
  // a sum of that many times the rest. False where the quotient counts more
  // than once, which leaves gaps between what is divided.
  auto ClearQuotient(Form& form, std::vector<IntegerRange>& sums) const
      -> bool {
    if (form.quotient == 0) {
      return true;
    }
    if (form.quotient != 1 && form.quotient != -1) {
      return false;
    }
    const auto& [of, by] = *quotient_;
    Form rest = std::exchange(form, of);
    const Integer times = rest.quotient;
    rest.quotient = 0;
    // The constant is the sum's, whole, before it is times anything.
    const Integer constant = std::exchange(rest.constant, 0);
    if (!Add(form, rest, times * by)) {
      return false;
    }
    for (IntegerRange& range : sums) {
      range = Times(
          {.low = range.low - constant, .high = range.high - constant}, times);
      Integer low = 0;
      Integer high = by - 1;
      if (!AddTimes(low, range.low, by) || !AddTimes(high, range.high, by)) {
        return false;
      }
      range = {.low = low, .high = high};
    }
    if (times < 0) {
      std::ranges::reverse(sums);
    }
    const auto range = RangeOf(form);
    if (!range.has_value()) {
      return false;
    }
    sums = Intersection(sums, {*range});
    return true;
  }

  // The term `id` as the very number it gives, read as two's complement or as
  // unsigned; none where some of its sum would wrap and some not.
  auto Exactly(TermId id, bool is_signed) -> std::optional<Form> {
    const std::uint32_t width = terms_->WidthOf(id);
    if (const auto* leaf = std::get_if<LeafTerm>(&(*terms_)[id])) {
      Form form{.coefficients = {{leaf->leaf, 1}}};
      return Reads(
                 leaf->leaf,
                 IntegersOf(component_->DomainOf(leaf->leaf), width, is_signed))
                 ? std::optional(std::move(form))
                 : std::nullopt;
    }
    auto form = FormOf(id);
    const auto range = form.has_value() ? RangeOf(*form) : std::nullopt;
    if (!range.has_value()) {
      return std::nullopt;
    }
    const Integer modulus = ModulusOf(width);
    const Integer least = LeastOf(width, is_signed);
    const Integer moved = CeilingOf(least - range->low, modulus) * modulus;
    if (range->high + moved >= least + modulus) {
      return std::nullopt;
    }
    form->constant += moved;
    return Fits(form->constant) ? std::move(form) : std::nullopt;
  }

  // The factors of the product some sum has.
  [[nodiscard]] auto FactorsRead() const
      -> std::pair<ProductRelation::Factor, ProductRelation::Factor> {
    const auto factor = [&](const Form& form) -> ProductRelation::Factor {
      const auto [leaf, coefficient] = *form.coefficients.begin();
      return {
          .leaf = leaf,
          .is_signed = std::get<AsInteger>(adds_.at(leaf)).is_signed,
          .coefficient = coefficient,
          .constant = form.constant};
    };
    return {factor(product_->a), factor(product_->b)};
  }

  // The addends of the one form left once everything is read.
  auto AddendsOf(const Form& form) && -> std::vector<Addend> {
    std::vector<Addend> out;
    out.reserve(form.coefficients.size());
    for (const auto& [leaf, coefficient] : form.coefficients) {
      out.push_back(
          {.leaf = leaf,
           .width = terms_->WidthOf(terms_->TermOf(leaf)),
           .coefficient = coefficient,
           .adds = std::move(adds_.at(leaf))});
    }
    return out;
  }

  // How many of the conditions `terms`, each on one value, hold, those on one
  // value being one that holds where all of them do or where any does. None
  // where one is on more than a value.
  auto CountHolding(std::span<const TermId> terms, bool where_all)
      -> std::optional<CountOfHolding> {
    std::map<LeafId, ValueSet> holding;
    for (const TermId term : terms) {
      const auto leaf = facts_->OnlyLeafOf(term);
      if (!leaf.has_value()) {
        return std::nullopt;
      }
      const auto& numbers = facts_->NumbersWhere(term);
      if (!numbers.has_value()) {
        return std::nullopt;
      }
      const auto [at, is_new] = holding.try_emplace(*leaf, *numbers);
      if (!is_new) {
        at->second = where_all ? at->second & *numbers : at->second | *numbers;
      }
    }
    CountOfHolding out{.form = {}, .conditions = holding.size()};
    for (const auto& [leaf, numbers] : holding) {
      if (!AddMembershipTo(out.form, leaf, numbers, 1)) {
        return std::nullopt;
      }
    }
    return out;
  }

 private:
  // A term of a sum, and how many times it counts.
  struct Counted {
    TermId term;
    Integer times;
  };

  // The least and the greatest `product` can be, which are where each of its
  // sums is one or the other.
  [[nodiscard]] auto RangeOf(const Product& product) const
      -> std::optional<IntegerRange> {
    const auto a = RangeOf(product.a);
    const auto b = RangeOf(product.b);
    if (!a.has_value() || !b.has_value()) {
      return std::nullopt;
    }
    std::array<Integer, 4> ends{};
    if (!AddTimes(ends[0], a->low, b->low) ||
        !AddTimes(ends[1], a->low, b->high) ||
        !AddTimes(ends[2], a->high, b->low) ||
        !AddTimes(ends[3], a->high, b->high)) {
      return std::nullopt;
    }
    const auto [low, high] = std::ranges::minmax(ends);
    return IntegerRange{.low = low, .high = high};
  }

  static auto AddLeaf(
      Form& sum, LeafId leaf, Integer coefficient, Integer times) -> bool {
    const auto at = sum.coefficients.try_emplace(leaf, 0).first;
    const bool fits = AddTimes(at->second, coefficient, times);
    if (at->second == 0) {
      sum.coefficients.erase(at);
    }
    return fits;
  }

  // Takes `leaf` as adding `adds`, answering whether that is what it adds
  // wherever the relation reads it.
  auto Reads(LeafId leaf, std::variant<AsInteger, AsMembership> adds) -> bool {
    const auto [at, is_new] = adds_.try_emplace(leaf, std::move(adds));
    return is_new || at->second == adds;
  }

  // Adds `next` to `sum`, or to `open` the terms it is a sum of; answers
  // whether it is a sum at all.
  auto AddTo(Form& sum, Counted next, std::vector<Counted>& open) -> bool {
    const auto [id, times] = next;
    const std::uint32_t width = terms_->WidthOf(id);
    return std::visit(
        Overloaded{
            [&](const ConstantTerm&) {
              const auto number =
                  IntegerOf(*terms_->ConstantOf(id), width, true);
              return number.has_value() &&
                     AddTimes(sum.constant, *number, times);
            },
            [&](const LeafTerm& of) {
              if (!adds_.contains(of.leaf)) {
                adds_.emplace(
                    of.leaf,
                    ClosestIntegersOf(component_->DomainOf(of.leaf), width));
              }
              return std::holds_alternative<AsInteger>(adds_.at(of.leaf)) &&
                     AddLeaf(sum, of.leaf, 1, times);
            },
            [&](const UnaryTerm& of) {
              return AddUnaryTo(sum, next, of, open);
            },
            [&](const BinaryTerm& of) {
              return AddBinaryTo(sum, next, of, open);
            },
            [&](const SelectTerm&) { return AddConditionTo(sum, next); },
            [&](const SliceTerm& of) {
              if (of.first != 0) {
                return width > 1 && of.first < kFarthestBits
                           ? AddQuotientTo(
                                 sum, of.of, PowerOfTwo(of.first), false, times)
                           : AddConditionTo(sum, next);
              }
              // The low bits of a sum are the sum but for multiples of what
              // they hold.
              open.push_back({.term = of.of, .times = times});
              return true;
            },
            [&](const HoldsPositionTerm&) { return AddConditionTo(sum, next); },
            [&](const AmongTerm&) { return AddConditionTo(sum, next); },
            [&](const AllDifferentTerm&) { return AddConditionTo(sum, next); }},
        (*terms_)[id]);
  }

  // The same of a term that is no sum: it may be a condition on one value,
  // which adds one where it holds.
  auto AddConditionTo(Form& sum, Counted next) -> bool {
    const auto [id, times] = next;
    const auto leaf =
        terms_->WidthOf(id) == 1 ? facts_->OnlyLeafOf(id) : std::nullopt;
    if (!leaf.has_value()) {
      return false;
    }
    const auto& holding = facts_->NumbersWhere(id);
    if (!holding.has_value()) {
      return false;
    }
    return AddMembershipTo(sum, *leaf, *holding, times);
  }

  // Adds one, `times` times, where `leaf` is one of `numbers`.
  auto AddMembershipTo(
      Form& sum, LeafId leaf, const ValueSet& numbers, Integer times) -> bool {
    const ValueSet& domain = component_->DomainOf(leaf);
    AsMembership adds{
        .ones = domain & numbers,
        .zeros =
            domain & numbers.Complement(terms_->WidthOf(terms_->TermOf(leaf)))};
    if (adds.ones.Empty()) {
      return true;
    }
    if (adds.zeros.Empty()) {
      return AddTimes(sum.constant, 1, times);
    }
    return Reads(leaf, std::move(adds)) && AddLeaf(sum, leaf, 1, times);
  }

  // Adds `of` divided by `by` and rounded down, read as two's complement or as
  // unsigned. A relation has one quotient, since only one can be cleared of
  // what it is divided by.
  auto AddQuotientTo(
      Form& sum, TermId of, Integer by, bool is_signed, Integer times) -> bool {
    auto divided = Exactly(of, is_signed);
    if (!divided.has_value() || divided->quotient != 0) {
      return false;
    }
    Quotient quotient{.of = *std::move(divided), .by = by};
    if (quotient_.has_value() && *quotient_ != quotient) {
      return false;
    }
    quotient_ = std::move(quotient);
    return AddTimes(sum.quotient, 1, times);
  }

  // Adds the product of `a` and `b`, each a sum of one value's number and a
  // constant, the values two. A relation has one product, as it has one
  // quotient. Either sum may be off by whole multiples of what the product's
  // width holds, which leaves the product off by such too.
  auto AddProductTo(Form& sum, TermId a, TermId b, Integer times) -> bool {
    const auto factor = [&](TermId id) {
      auto of = FormOf(id);
      return of.has_value() && of->coefficients.size() == 1 &&
                     of->quotient == 0 && of->product == 0 &&
                     std::holds_alternative<AsInteger>(
                         adds_.at(of->coefficients.begin()->first))
                 ? std::move(of)
                 : std::nullopt;
    };
    auto of_a = factor(a);
    auto of_b = of_a.has_value() ? factor(b) : std::nullopt;
    if (!of_b.has_value()) {
      return false;
    }
    const LeafId leaf_of_a = of_a->coefficients.begin()->first;
    const LeafId leaf_of_b = of_b->coefficients.begin()->first;
    if (leaf_of_a == leaf_of_b) {
      return false;
    }
    if (leaf_of_b < leaf_of_a) {
      std::swap(of_a, of_b);
    }
    Product product{.a = *std::move(of_a), .b = *std::move(of_b)};
    if (product_.has_value() && *product_ != product) {
      return false;
    }
    product_ = std::move(product);
    return AddTimes(sum.product, 1, times);
  }

  auto AddUnaryTo(
      Form& sum, Counted next, const UnaryTerm& of, std::vector<Counted>& open)
      -> bool {
    switch (of.op) {
      case UnaryOperator::kNegate:
        open.push_back({.term = of.a, .times = -next.times});
        return true;
      case UnaryOperator::kNot:
        // The complement of a number is one less than its negation.
        open.push_back({.term = of.a, .times = -next.times});
        return AddTimes(sum.constant, -1, next.times);
      case UnaryOperator::kAnyBit:
        return AddConditionTo(sum, next);
      case UnaryOperator::kSignExtend: {
        const auto a = Exactly(of.a, true);
        return a.has_value() && Add(sum, *a, next.times);
      }
    }
    return false;
  }

  auto AddBinaryTo(
      Form& sum, Counted next, const BinaryTerm& of, std::vector<Counted>& open)
      -> bool {
    const Integer times = next.times;
    // Has `number` to add as many times as `next` and `factor` together say.
    const auto open_times = [&](TermId number, Integer factor) {
      Integer both = 0;
      if (!AddTimes(both, times, factor)) {
        return false;
      }
      open.push_back({.term = number, .times = both});
      return true;
    };
    switch (of.op) {
      case BinaryOperator::kAdd:
        return open_times(of.a, 1) && open_times(of.b, 1);
      case BinaryOperator::kSubtract:
        return open_times(of.a, 1) && open_times(of.b, -1);
      case BinaryOperator::kMultiply: {
        for (const auto& [number, by] :
             {std::pair{of.a, of.b}, std::pair{of.b, of.a}}) {
          if (const auto words = terms_->ConstantOf(by)) {
            const auto factor = IntegerOf(*words, terms_->WidthOf(by), true);
            return factor.has_value() && open_times(number, *factor);
          }
        }
        return AddProductTo(sum, of.a, of.b, times);
      }
      case BinaryOperator::kShiftLeft: {
        const auto by = NumberOf(of.b);
        return by.has_value() && *by < Integer{kFarthestBits} &&
               open_times(of.a, PowerOfTwo(static_cast<std::uint32_t>(*by)));
      }
      case BinaryOperator::kConcatenate: {
        const std::uint32_t below = terms_->WidthOf(of.b);
        if (below >= kFarthestBits) {
          return false;
        }
        const auto low = Exactly(of.b, false);
        return low.has_value() && Add(sum, *low, times) &&
               open_times(of.a, PowerOfTwo(below));
      }
      case BinaryOperator::kShiftRight:
      case BinaryOperator::kShiftRightSigned: {
        const auto by = NumberOf(of.b);
        return by.has_value() && *by < Integer{kFarthestBits}
                   ? AddQuotientTo(
                         sum, of.a, PowerOfTwo(static_cast<std::uint32_t>(*by)),
                         of.op == BinaryOperator::kShiftRightSigned, times)
                   : AddConditionTo(sum, next);
      }
      case BinaryOperator::kDivide: {
        const auto by = NumberOf(of.b);
        return by.has_value() && *by > 0
                   ? AddQuotientTo(sum, of.a, *by, false, times)
                   : AddConditionTo(sum, next);
      }
      case BinaryOperator::kDivideSigned:
      case BinaryOperator::kRemainder:
      case BinaryOperator::kRemainderSigned:
      case BinaryOperator::kAnd:
      case BinaryOperator::kOr:
      case BinaryOperator::kXor:
      case BinaryOperator::kEqual:
      case BinaryOperator::kLess:
      case BinaryOperator::kLessSigned:
      case BinaryOperator::kLogicalAnd:
      case BinaryOperator::kLogicalOr:
        return AddConditionTo(sum, next);
    }
    return false;
  }

  // The number the constant `id` is, read as unsigned.
  [[nodiscard]] auto NumberOf(TermId id) const -> std::optional<Integer> {
    const auto words = terms_->ConstantOf(id);
    return words.has_value() ? IntegerOf(*words, terms_->WidthOf(id), false)
                             : std::nullopt;
  }

  const ConstraintTerms* terms_;
  TermFacts* facts_;
  const Component* component_;
  std::map<LeafId, std::variant<AsInteger, AsMembership>> adds_;
  std::optional<Quotient> quotient_;
  std::optional<Product> product_;
};

// A form and what the sum it is may be.
struct FormAmong {
  Form form;
  std::vector<IntegerRange> sums;
};

// The numbers a whole number of `modulus` away from one of `numbers`, which lie
// less than that apart, as far as they lie in `within`; none where they are too
// many ranges.
auto Repeated(
    std::span<const IntegerRange> numbers, Integer modulus,
    const IntegerRange& within) -> std::optional<std::vector<IntegerRange>> {
  std::vector<IntegerRange> out;
  for (const auto& [low, high] : numbers) {
    const Integer first = CeilingOf(within.low - high, modulus);
    const Integer last = FloorOf(within.high - low, modulus);
    if (last - first >= static_cast<Integer>(kMostRanges - out.size())) {
      return std::nullopt;
    }
    for (Integer i = first; i <= last; ++i) {
      out.push_back(
          {.low = std::max(low + (i * modulus), within.low),
           .high = std::min(high + (i * modulus), within.high)});
    }
  }
  return MergedRanges(std::move(out));
}

// What the sum of a comparison's or a membership's operands must be for it to
// hold.
class RelationReader {
 public:
  RelationReader(const ConstraintTerms& terms, FormReader& reader)
      : terms_(&terms), reader_(&reader) {
  }

  auto Read(TermId relation) -> std::optional<FormAmong> {
    const auto none = [] { return std::optional<FormAmong>{}; };
    return std::visit(
        Overloaded{
            [&](const ConstantTerm&) { return none(); },
            [&](const LeafTerm&) { return none(); },
            [&](const SelectTerm&) { return none(); },
            [&](const SliceTerm&) { return none(); },
            [&](const HoldsPositionTerm&) { return none(); },
            [&](const AllDifferentTerm&) { return none(); },
            [&](const UnaryTerm& of) { return ReadUnary(of); },
            [&](const BinaryTerm& of) { return ReadBinary(of); },
            [&](const AmongTerm& of) {
              std::vector<IntegerRange> numbers;
              const ValueSet among = terms_->NumbersOf(of);
              for (const auto& [low, high] : among.Ranges()) {
                numbers.push_back({.low = low, .high = high});
              }
              return Among(of.of, numbers);
            }},
        (*terms_)[relation]);
  }

 private:
  auto ReadUnary(const UnaryTerm& of) -> std::optional<FormAmong> {
    std::optional<FormAmong> out;
    if (of.op == UnaryOperator::kNot) {
      out = Read(of.a);
    } else if (of.op == UnaryOperator::kAnyBit) {
      constexpr IntegerRange kZero{.low = 0, .high = 0};
      out = Among(of.a, std::span(&kZero, 1));
    }
    if (out.has_value()) {
      out->sums = Without(out->sums, *reader_->RangeOf(out->form));
    }
    return out;
  }

  auto ReadBinary(const BinaryTerm& of) -> std::optional<FormAmong> {
    if (of.op == BinaryOperator::kEqual) {
      auto difference = reader_->FormOf(of.a);
      const auto b =
          difference.has_value() ? reader_->FormOf(of.b) : std::nullopt;
      if (!b.has_value() || !FormReader::Add(*difference, *b, -1)) {
        return std::nullopt;
      }
      constexpr IntegerRange kZero{.low = 0, .high = 0};
      return Among(
          *std::move(difference), terms_->WidthOf(of.a), std::span(&kZero, 1));
    }
    if (of.op == BinaryOperator::kLogicalAnd ||
        of.op == BinaryOperator::kLogicalOr) {
      return ReadJunction(of);
    }
    const bool is_signed = of.op == BinaryOperator::kLessSigned;
    if (!is_signed && of.op != BinaryOperator::kLess) {
      return std::nullopt;
    }
    const std::uint32_t width = terms_->WidthOf(of.a);
    const Integer least = LeastOf(width, is_signed);
    if (const auto words = terms_->ConstantOf(of.b)) {
      const auto number = IntegerOf(*words, width, is_signed);
      return number.has_value()
                 ? Among(of.a, Within({.low = least, .high = *number - 1}))
                 : std::nullopt;
    }
    if (const auto words = terms_->ConstantOf(of.a)) {
      const auto number = IntegerOf(*words, width, is_signed);
      return number.has_value()
                 ? Among(
                       of.b, Within(
                                 {.low = *number + 1,
                                  .high = least + ModulusOf(width) - 1}))
                 : std::nullopt;
    }
    auto difference = reader_->Exactly(of.a, is_signed);
    const auto b = difference.has_value() ? reader_->Exactly(of.b, is_signed)
                                          : std::nullopt;
    if (!b.has_value() || !FormReader::Add(*difference, *b, -1)) {
      return std::nullopt;
    }
    const auto range = reader_->RangeOf(*difference);
    if (!range.has_value()) {
      return std::nullopt;
    }
    return FormAmong{
        .form = *std::move(difference),
        .sums = Within(
            {.low = range->low, .high = std::min<Integer>(range->high, -1)})};
  }

  // Conditions on one value each, all of which have to hold or any of them, as
  // an implication asks: all of them being true, or one at least.
  auto ReadJunction(const BinaryTerm& of) -> std::optional<FormAmong> {
    const bool where_all = of.op == BinaryOperator::kLogicalAnd;
    std::vector<TermId> conditions;
    std::vector<TermId> open{of.a, of.b};
    while (!open.empty()) {
      const TermId next = open.back();
      open.pop_back();
      const auto* joined = std::get_if<BinaryTerm>(&(*terms_)[next]);
      if (joined != nullptr && joined->op == of.op) {
        open.push_back(joined->a);
        open.push_back(joined->b);
      } else {
        conditions.push_back(next);
      }
    }
    auto holding = reader_->CountHolding(conditions, where_all);
    if (!holding.has_value()) {
      return std::nullopt;
    }
    const auto range = reader_->RangeOf(holding->form);
    const auto all = static_cast<Integer>(holding->conditions);
    return FormAmong{
        .form = std::move(holding->form),
        .sums = Within(
            {.low = std::max(range->low, where_all ? all : 1),
             .high = range->high})};
  }

  // `range` where it holds a number.
  static auto Within(const IntegerRange& range) -> std::vector<IntegerRange> {
    return range.low <= range.high ? std::vector{range}
                                   : std::vector<IntegerRange>{};
  }

  // `of` being one of `numbers`.
  auto Among(TermId of, std::span<const IntegerRange> numbers)
      -> std::optional<FormAmong> {
    auto form = reader_->FormOf(of);
    return form.has_value()
               ? Among(*std::move(form), terms_->WidthOf(of), numbers)
               : std::nullopt;
  }
  // The term of `width` bits `form` was read from being one of `numbers`.
  auto Among(
      Form form, std::uint32_t width, std::span<const IntegerRange> numbers)
      -> std::optional<FormAmong> {
    const auto range = reader_->RangeOf(form);
    auto sums = range.has_value() ? Repeated(numbers, ModulusOf(width), *range)
                                  : std::nullopt;
    if (!sums.has_value()) {
      return std::nullopt;
    }
    return FormAmong{.form = std::move(form), .sums = *std::move(sums)};
  }

  const ConstraintTerms* terms_;
  FormReader* reader_;
};

}  // namespace

auto IntegersOf(const ValueSet& numbers, std::uint32_t width, bool is_signed)
    -> AsInteger {
  const Integer modulus = PowerOfTwo(width);
  const Integer half = modulus / 2;
  std::vector<IntegerRange> out;
  bool below_zero = false;
  for (const ValueRange& range : numbers.Ranges()) {
    const Integer low = range.low;
    const Integer high = range.high;
    if (!is_signed || high < half) {
      out.push_back({.low = low, .high = high});
      continue;
    }
    below_zero = true;
    if (low < half) {
      out.push_back({.low = low, .high = half - 1});
    }
    out.push_back(
        {.low = std::max(low, half) - modulus, .high = high - modulus});
  }
  return {.integers = MergedRanges(std::move(out)), .is_signed = below_zero};
}

auto NumbersOf(std::span<const IntegerRange> integers, std::uint32_t width)
    -> ValueSet {
  std::vector<ValueRange> numbers;
  numbers.reserve(integers.size());
  const std::uint64_t bits = value::LowBits(width);
  for (const IntegerRange& range : integers) {
    const std::uint64_t low = static_cast<std::uint64_t>(range.low) & bits;
    const std::uint64_t high = static_cast<std::uint64_t>(range.high) & bits;
    // From below zero up past it the numbers wrap, so each side is its own.
    if (range.low < 0 && range.high >= 0) {
      numbers.push_back({.low = low, .high = bits});
      numbers.push_back({.low = 0, .high = high});
    } else {
      numbers.push_back({.low = low, .high = high});
    }
  }
  return ValueSet(std::move(numbers));
}

auto Addend::Bounds() const -> IntegerRange {
  return Times(BoundsOfAdded(adds), coefficient);
}

auto Addend::NumberAdding(bool greatest) const -> std::uint64_t {
  const bool of_the_greatest = greatest == (coefficient > 0);
  return std::visit(
      Overloaded{
          [&](const AsInteger& of) {
            return static_cast<std::uint64_t>(
                       of_the_greatest ? of.integers.back().high
                                       : of.integers.front().low) &
                   value::LowBits(width);
          },
          [&](const AsMembership& of) {
            return (of_the_greatest ? of.ones : of.zeros).Least();
          }},
      adds);
}

auto LinearRelationOf(
    const ConstraintTerms& terms, TermFacts& facts, const Component& component,
    TermId relation) -> std::optional<LinearRelation> {
  FormReader reader(terms, facts, component);
  auto read = RelationReader(terms, reader).Read(relation);
  if (!read.has_value()) {
    return std::nullopt;
  }
  auto& [form, sums] = *read;
  if (!reader.ClearQuotient(form, sums) || form.product != 0) {
    return std::nullopt;
  }
  // The greatest number that divides how much each is times, by Euclid's
  // algorithm, below zero where the first is.
  Integer divisor = 0;
  for (const auto& [leaf, coefficient] : form.coefficients) {
    for (Integer rest = coefficient; rest != 0;) {
      rest = std::exchange(divisor, rest) % rest;
    }
  }
  if (divisor == 0) {
    divisor = 1;
  } else if ((divisor < 0) != (form.coefficients.begin()->second < 0)) {
    divisor = -divisor;
  }
  LinearRelation out{.addends = std::move(reader).AddendsOf(form), .sums = {}};
  for (Addend& addend : out.addends) {
    addend.coefficient /= divisor;
  }
  out.sums = QuotientsOf(sums, form.constant, divisor);
  return out;
}

auto ProductRelationOf(
    const ConstraintTerms& terms, TermFacts& facts, const Component& component,
    TermId relation) -> std::optional<ProductRelation> {
  FormReader reader(terms, facts, component);
  auto read = RelationReader(terms, reader).Read(relation);
  if (!read.has_value()) {
    return std::nullopt;
  }
  auto& [form, sums] = *read;
  if (!reader.ClearQuotient(form, sums) || form.product == 0 ||
      !form.coefficients.empty()) {
    return std::nullopt;
  }
  const auto [a, b] = reader.FactorsRead();
  return ProductRelation{
      .a = a,
      .b = b,
      .products = QuotientsOf(sums, form.constant, form.product)};
}

auto BoundsOf(const LinearRelation& relation) -> BoundsOfSum {
  // Each addend's own least and greatest, and the sum's.
  std::vector<IntegerRange> each;
  each.reserve(relation.addends.size());
  IntegerRange sum;
  for (const Addend& addend : relation.addends) {
    each.push_back(addend.Bounds());
    sum.low += each.back().low;
    sum.high += each.back().high;
  }
  BoundsOfSum out;
  if (relation.sums.empty()) {
    out.possible = false;
    return out;
  }
  if (relation.sums.front() == sum) {
    out.certain = true;
    return out;
  }
  const IntegerRange allowed{
      .low = relation.sums.front().low, .high = relation.sums.back().high};
  for (std::size_t i = 0; i < each.size(); ++i) {
    // What the others leave this one to be, times how much.
    const IntegerRange left{
        .low = allowed.low - (sum.high - each[i].high),
        .high = allowed.high - (sum.low - each[i].low)};
    if (left.low <= each[i].low && left.high >= each[i].high) {
      continue;
    }
    const Addend& addend = relation.addends[i];
    const IntegerRange may_add = DividedBy(left, addend.coefficient);
    ValueSet numbers = std::visit(
        Overloaded{
            [&](const AsInteger& of) {
              return NumbersOf(
                  Intersection(of.integers, {may_add}), addend.width);
            },
            [&](const AsMembership& of) {
              return may_add.low > 0 ? of.ones : of.zeros;
            }},
        addend.adds);
    if (may_add.low > may_add.high || numbers.Empty()) {
      out.possible = false;
      return out;
    }
    out.narrowed.emplace_back(addend.leaf, std::move(numbers));
  }
  return out;
}

auto WithoutValue(
    const LinearRelation& a, const LinearRelation& b, LeafId taken)
    -> std::optional<LinearRelation> {
  // The addends are in the order of the values, so those of one value are at
  // one place where the values are the same.
  const auto alike = [](const Addend& of_a, const Addend& of_b) {
    return of_a.leaf == of_b.leaf && of_a.adds == of_b.adds;
  };
  if (a.addends.size() != 2 || a.sums.empty() || b.sums.empty() ||
      !std::ranges::equal(a.addends, b.addends, alike)) {
    return std::nullopt;
  }
  const std::size_t goes = a.addends.front().leaf == taken ? 0 : 1;
  const Integer times_a = b.addends[goes].coefficient;
  const Integer times_b = -a.addends[goes].coefficient;
  Integer coefficient = 0;
  IntegerRange sum;
  const auto add = [&](const LinearRelation& of, Integer times) {
    const Integer low = of.sums.front().low;
    const Integer high = of.sums.back().high;
    return AddTimes(coefficient, of.addends[1 - goes].coefficient, times) &&
           AddTimes(sum.low, times > 0 ? low : high, times) &&
           AddTimes(sum.high, times > 0 ? high : low, times);
  };
  if (!add(a, times_a) || !add(b, times_b) || coefficient == 0) {
    return std::nullopt;
  }
  LinearRelation out{.addends = {a.addends[1 - goes]}, .sums = {}};
  Addend& left = out.addends.front();
  left.coefficient = 1;
  out.sums = Intersection({left.Bounds()}, {DividedBy(sum, coefficient)});
  return out;
}

}  // namespace lyra::runtime
