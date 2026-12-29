#include "lyra/runtime/linear_relation.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <cstdlib>
#include <map>
#include <optional>
#include <ranges>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/constraint_component.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/value_set.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::runtime {

namespace {

// Wide enough that adding, or multiplying two numbers below `kFarthest`, never
// passes it.
using Wide = __int128;

// How large a number of a relation may be: past it the relation is not taken as
// linear, so that its sums and the steps between them fit a word.
constexpr Wide kFarthest = Wide{1} << 60U;

constexpr std::uint32_t kWordBits = 64;

auto PowerOfTwo(std::uint32_t exponent) -> Wide {
  return Wide{1} << exponent;
}

// The number `value` of `width` bits read as two's complement.
auto SignedOf(std::uint64_t value, std::uint32_t width) -> Wide {
  const Wide number = value;
  return number < PowerOfTwo(width - 1) ? number : number - PowerOfTwo(width);
}

// The integers of `domain`, numbers of `width` bits, or none where some are too
// large.
auto IntegersOf(const ValueSet& domain, std::uint32_t width)
    -> std::optional<std::vector<IntegerRange>> {
  const std::uint64_t greatest_positive = value::LowBits(width - 1);
  const ValueSet positive =
      domain & ValueSet::Of({.low = 0, .high = greatest_positive});
  const ValueSet negative = domain & ValueSet::Of(
                                         {.low = greatest_positive + 1,
                                          .high = value::LowBits(width)});
  const bool read_signed =
      !positive.Empty() && !negative.Empty() &&
      Wide{positive.Greatest()} - SignedOf(negative.Least(), width) <
          Wide{domain.Greatest()} - Wide{domain.Least()};
  std::vector<IntegerRange> out;
  bool fits = true;
  const auto add = [&](const ValueSet& part, bool as_signed) {
    for (const ValueRange& range : part.Ranges()) {
      const Wide low = as_signed ? SignedOf(range.low, width) : Wide{range.low};
      const Wide high =
          as_signed ? SignedOf(range.high, width) : Wide{range.high};
      fits = fits && low > -kFarthest && high < kFarthest;
      if (fits) {
        out.push_back(
            {.low = static_cast<std::int64_t>(low),
             .high = static_cast<std::int64_t>(high)});
      }
    }
  };
  if (read_signed) {
    add(negative, true);
    add(positive, true);
  } else {
    add(domain, false);
  }
  return fits ? std::optional(std::move(out)) : std::nullopt;
}

struct WideRange {
  Wide low;
  Wide high;
};

// A sum of the integers of some values that is the number a term gives but for
// whole multiples of what the term's width holds.
struct Form {
  std::map<LeafId, Wide> coefficients;
  Wide constant = 0;
};

// Reads terms of one component as forms.
class FormReader {
 public:
  FormReader(const ConstraintTerms& terms, const Component& component)
      : terms_(&terms), component_(&component) {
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
      if (!Fits(next.times) || terms_->WidthOf(next.term) > kWordBits ||
          !AddTo(sum, next, open)) {
        return std::nullopt;
      }
    }
    return sum;
  }

  // Adds `times` times `b` to `a`, answering whether no number grew too large.
  static auto Add(Form& a, const Form& b, Wide times) -> bool {
    a.constant += b.constant * times;
    bool fits = Fits(a.constant);
    for (const auto& [leaf, coefficient] : b.coefficients) {
      fits = AddLeaf(a, leaf, coefficient * times) && fits;
    }
    return fits;
  }

  // The least and the greatest the sum `form` is can be.
  [[nodiscard]] auto RangeOf(const Form& form) const
      -> std::optional<WideRange> {
    WideRange out{.low = form.constant, .high = form.constant};
    for (const auto& [leaf, coefficient] : form.coefficients) {
      const std::vector<IntegerRange>& values = integers_.at(leaf);
      const Wide at_low = coefficient * values.front().low;
      const Wide at_high = coefficient * values.back().high;
      out.low += std::min(at_low, at_high);
      out.high += std::max(at_low, at_high);
      if (!Fits(out.low) || !Fits(out.high)) {
        return std::nullopt;
      }
    }
    return out;
  }

  // `form`, a term's of `width` bits, as the very number the term gives, read
  // so that the least is `least`; none where some of it would wrap and some
  // not.
  [[nodiscard]] auto Exactly(
      std::optional<Form> form, std::uint32_t width, Wide least) const
      -> std::optional<Form> {
    if (!form.has_value()) {
      return std::nullopt;
    }
    const auto range = RangeOf(*form);
    if (!range.has_value()) {
      return std::nullopt;
    }
    const Wide modulus = PowerOfTwo(width);
    const Wide moved = FirstMultipleFrom(least - range->low, modulus);
    if (range->high + moved >= least + modulus) {
      return std::nullopt;
    }
    form->constant += moved;
    return Fits(form->constant) ? std::move(form) : std::nullopt;
  }

  // The least multiple of `modulus` that is `from` or more.
  static auto FirstMultipleFrom(Wide from, Wide modulus) -> Wide {
    const Wide quotient = from / modulus;
    return (quotient * modulus < from ? quotient + 1 : quotient) * modulus;
  }

  static auto Fits(Wide number) -> bool {
    return number > -kFarthest && number < kFarthest;
  }

  [[nodiscard]] auto AddendsOf(const Form& form) const -> std::vector<Addend> {
    std::vector<Addend> out;
    out.reserve(form.coefficients.size());
    for (const auto& [leaf, coefficient] : form.coefficients) {
      out.push_back(
          {.leaf = leaf,
           .width = terms_->WidthOf(terms_->TermOf(leaf)),
           .coefficient = static_cast<std::int64_t>(coefficient),
           .values = integers_.at(leaf)});
    }
    return out;
  }

 private:
  // A term of a sum, and how many times it counts.
  struct Counted {
    TermId term;
    Wide times;
  };

  static auto AddLeaf(Form& sum, LeafId leaf, Wide times) -> bool {
    const auto at = sum.coefficients.try_emplace(leaf, 0).first;
    at->second += times;
    const bool fits = Fits(at->second);
    if (at->second == 0) {
      sum.coefficients.erase(at);
    }
    return fits;
  }

  // Adds `next` to `sum`, or to `open` the terms it is a sum of; answers
  // whether it is a sum at all.
  auto AddTo(Form& sum, Counted next, std::vector<Counted>& open) -> bool {
    const auto [id, times] = next;
    const std::uint32_t width = terms_->WidthOf(id);
    return std::visit(
        Overloaded{
            [&](const ConstantTerm&) {
              sum.constant +=
                  times * SignedOf(terms_->ConstantOf(id)->front(), width);
              return Fits(sum.constant);
            },
            [&](const LeafTerm& of) {
              return Read(of.leaf, width) && AddLeaf(sum, of.leaf, times);
            },
            [&](const UnaryTerm& of) {
              return AddUnaryTo(sum, of, times, open);
            },
            [&](const BinaryTerm& of) {
              return AddBinaryTo(sum, of, times, open);
            },
            [](const SelectTerm&) { return false; },
            [&](const SliceTerm& of) {
              // The low bits of a sum are the sum but for multiples of what
              // they hold.
              open.push_back({.term = of.of, .times = times});
              return of.first == 0;
            },
            [](const HoldsPositionTerm&) { return false; },
            [](const AmongTerm&) { return false; }},
        (*terms_)[id]);
  }

  // Whether the integers `leaf` may be are known, having looked them up.
  auto Read(LeafId leaf, std::uint32_t width) -> bool {
    if (integers_.contains(leaf)) {
      return true;
    }
    auto integers = IntegersOf(component_->DomainOf(leaf), width);
    if (!integers.has_value()) {
      return false;
    }
    integers_.emplace(leaf, *std::move(integers));
    return true;
  }

  auto AddUnaryTo(
      Form& sum, const UnaryTerm& of, Wide times, std::vector<Counted>& open)
      -> bool {
    const std::uint32_t width = terms_->WidthOf(of.a);
    switch (of.op) {
      case UnaryOperator::kNegate:
        open.push_back({.term = of.a, .times = -times});
        return true;
      case UnaryOperator::kNot:
        // The complement of a number is one less than its negation.
        sum.constant -= times;
        open.push_back({.term = of.a, .times = -times});
        return Fits(sum.constant);
      case UnaryOperator::kAnyBit:
        return false;
      case UnaryOperator::kSignExtend: {
        const auto a = Exactly(FormOf(of.a), width, -PowerOfTwo(width - 1));
        return a.has_value() && Add(sum, *a, times);
      }
    }
    return false;
  }

  auto AddBinaryTo(
      Form& sum, const BinaryTerm& of, Wide times, std::vector<Counted>& open)
      -> bool {
    switch (of.op) {
      case BinaryOperator::kAdd:
        open.push_back({.term = of.a, .times = times});
        open.push_back({.term = of.b, .times = times});
        return true;
      case BinaryOperator::kSubtract:
        open.push_back({.term = of.a, .times = times});
        open.push_back({.term = of.b, .times = -times});
        return true;
      case BinaryOperator::kMultiply: {
        for (const auto& [number, by] :
             {std::pair{of.a, of.b}, std::pair{of.b, of.a}}) {
          if (const auto words = terms_->ConstantOf(by)) {
            const Wide factor = SignedOf(words->front(), terms_->WidthOf(by));
            if (!Fits(factor)) {
              return false;
            }
            open.push_back({.term = number, .times = times * factor});
            return true;
          }
        }
        return false;
      }
      case BinaryOperator::kShiftLeft: {
        const auto words = terms_->ConstantOf(of.b);
        constexpr std::uint64_t kFarthestShift = 32;
        if (!words.has_value() || words->size() != 1 ||
            words->front() > kFarthestShift) {
          return false;
        }
        const auto by = static_cast<std::uint32_t>(words->front());
        open.push_back({.term = of.a, .times = times * PowerOfTwo(by)});
        return true;
      }
      case BinaryOperator::kConcatenate: {
        const std::uint32_t below = terms_->WidthOf(of.b);
        const auto low = Exactly(FormOf(of.b), below, 0);
        if (!low.has_value() || !Fits(PowerOfTwo(below)) ||
            !Add(sum, *low, times)) {
          return false;
        }
        open.push_back({.term = of.a, .times = times * PowerOfTwo(below)});
        return true;
      }
      case BinaryOperator::kDivide:
      case BinaryOperator::kDivideSigned:
      case BinaryOperator::kRemainder:
      case BinaryOperator::kRemainderSigned:
      case BinaryOperator::kAnd:
      case BinaryOperator::kOr:
      case BinaryOperator::kXor:
      case BinaryOperator::kShiftRight:
      case BinaryOperator::kShiftRightSigned:
      case BinaryOperator::kEqual:
      case BinaryOperator::kLess:
      case BinaryOperator::kLessSigned:
      case BinaryOperator::kLogicalAnd:
      case BinaryOperator::kLogicalOr:
        return false;
    }
    return false;
  }

  const ConstraintTerms* terms_;
  const Component* component_;
  std::map<LeafId, std::vector<IntegerRange>> integers_;
};

// The difference of the operands of the comparison `compared`, zero where they
// are equal or negative where the first is less, exactly.
auto DifferenceOf(
    FormReader& reader, const BinaryTerm& compared, std::uint32_t width)
    -> std::optional<Form> {
  auto difference = reader.FormOf(compared.a);
  auto b = difference.has_value() ? reader.FormOf(compared.b) : std::nullopt;
  if (!b.has_value()) {
    return std::nullopt;
  }
  const bool equality = compared.op == BinaryOperator::kEqual;
  if (!equality) {
    const Wide least = compared.op == BinaryOperator::kLessSigned
                           ? -PowerOfTwo(width - 1)
                           : Wide{0};
    difference = reader.Exactly(std::move(difference), width, least);
    b = reader.Exactly(std::move(b), width, least);
  }
  if (!difference.has_value() || !b.has_value() ||
      !FormReader::Add(*difference, *b, -1)) {
    return std::nullopt;
  }
  if (!equality) {
    return difference;
  }
  // Two numbers are equal where their difference is a multiple of what the
  // width holds, so where it can be one such multiple at most, that one is
  // taken as zero.
  const auto range = reader.RangeOf(*difference);
  if (!range.has_value()) {
    return std::nullopt;
  }
  const Wide modulus = PowerOfTwo(width);
  const Wide multiple = FormReader::FirstMultipleFrom(range->low, modulus);
  if (multiple > range->high) {
    return difference;
  }
  if (multiple + modulus <= range->high) {
    return std::nullopt;
  }
  difference->constant -= multiple;
  return FormReader::Fits(difference->constant) ? difference : std::nullopt;
}

// The part of `values` from `low` up to `high`, as numbers of `width` bits.
auto NumbersWithin(
    std::span<const IntegerRange> values, Wide low, Wide high,
    std::uint32_t width) -> ValueSet {
  std::vector<ValueRange> kept;
  const std::uint64_t bits = value::LowBits(width);
  for (const IntegerRange& range : values) {
    const Wide from = std::max<Wide>(range.low, low);
    const Wide to = std::min<Wide>(range.high, high);
    if (from <= to) {
      kept.push_back(
          {.low = static_cast<std::uint64_t>(from) & bits,
           .high = static_cast<std::uint64_t>(to) & bits});
    }
  }
  return ValueSet(std::move(kept));
}

// How many integers there are in a range.
auto CountOf(const IntegerRange& range) -> std::uint64_t {
  return static_cast<std::uint64_t>(range.high - range.low) + 1;
}

}  // namespace

auto LinearRelationOf(
    const ConstraintTerms& terms, const Component& component, TermId relation)
    -> std::optional<LinearRelation> {
  bool holds = true;
  TermId compared = relation;
  while (const auto* unary = std::get_if<UnaryTerm>(&terms[compared])) {
    if (unary->op != UnaryOperator::kNot) {
      return std::nullopt;
    }
    holds = !holds;
    compared = unary->a;
  }
  const auto* binary = std::get_if<BinaryTerm>(&terms[compared]);
  if (binary == nullptr || (binary->op != BinaryOperator::kEqual &&
                            binary->op != BinaryOperator::kLess &&
                            binary->op != BinaryOperator::kLessSigned)) {
    return std::nullopt;
  }
  const std::uint32_t width = terms.WidthOf(binary->a);
  if (width > kWordBits) {
    return std::nullopt;
  }
  FormReader reader(terms, component);
  const auto difference = DifferenceOf(reader, *binary, width);
  if (!difference.has_value() || !reader.RangeOf(*difference).has_value()) {
    return std::nullopt;
  }
  const bool equality = binary->op == BinaryOperator::kEqual;
  SumMustBe must_be = SumMustBe::kZero;
  if (equality) {
    must_be = holds ? SumMustBe::kZero : SumMustBe::kNotZero;
  } else {
    must_be = holds ? SumMustBe::kNegative : SumMustBe::kNotNegative;
  }
  return LinearRelation{
      .addends = reader.AddendsOf(*difference),
      .constant = static_cast<std::int64_t>(difference->constant),
      .must_be = must_be};
}

auto BoundsOf(const LinearRelation& relation) -> BoundsOfSum {
  // Each addend's own least and greatest, and the sum's.
  std::vector<WideRange> each;
  each.reserve(relation.addends.size());
  WideRange sum{.low = relation.constant, .high = relation.constant};
  for (const Addend& addend : relation.addends) {
    const Wide a = Wide{addend.coefficient} * addend.values.front().low;
    const Wide b = Wide{addend.coefficient} * addend.values.back().high;
    each.push_back({.low = std::min(a, b), .high = std::max(a, b)});
    sum.low += each.back().low;
    sum.high += each.back().high;
  }
  // The least and the greatest the relation lets the sum be.
  WideRange allowed{.low = sum.low, .high = sum.high};
  BoundsOfSum out;
  switch (relation.must_be) {
    case SumMustBe::kZero:
      allowed = {.low = 0, .high = 0};
      out.certain = sum.low == 0 && sum.high == 0;
      break;
    case SumMustBe::kNotZero:
      out.certain = sum.low > 0 || sum.high < 0;
      out.possible = sum.low != 0 || sum.high != 0;
      break;
    case SumMustBe::kNegative:
      allowed.high = -1;
      out.certain = sum.high < 0;
      break;
    case SumMustBe::kNotNegative:
      allowed.low = 0;
      out.certain = sum.low >= 0;
      break;
  }
  out.possible =
      out.possible && sum.low <= allowed.high && sum.high >= allowed.low;
  if (!out.possible || out.certain) {
    return out;
  }
  for (std::size_t i = 0; i < each.size(); ++i) {
    // What the others leave this one to be, times how much.
    const Wide low = allowed.low - (sum.high - each[i].high);
    const Wide high = allowed.high - (sum.low - each[i].low);
    if (low <= each[i].low && high >= each[i].high) {
      continue;
    }
    const Addend& addend = relation.addends[i];
    const Wide by = addend.coefficient;
    const auto up = [&](Wide number) {
      return FormReader::FirstMultipleFrom(number, by < 0 ? -by : by) / by;
    };
    const auto down = [&](Wide number) {
      return -(FormReader::FirstMultipleFrom(-number, by < 0 ? -by : by) / by);
    };
    ValueSet left =
        by > 0
            ? NumbersWithin(addend.values, up(low), down(high), addend.width)
            : NumbersWithin(addend.values, down(high), up(low), addend.width);
    if (left.Empty()) {
      out.possible = false;
      return out;
    }
    out.narrowed.emplace_back(addend.leaf, std::move(left));
  }
  return out;
}

auto PartialSums::StrideAt(std::size_t at) const -> std::int64_t {
  return at == 0 ? 1 : std::abs(steps_[at - 1].addend.coefficient);
}

auto PartialSums::Of(
    const LinearRelation& relation, const std::vector<bool>& asked,
    std::size_t most_words) -> std::optional<PartialSums> {
  PartialSums out;
  out.start_ = relation.constant;
  // Those asked for are added first, so that what the others can do is known
  // of each sum these come to.
  for (const bool first : {true, false}) {
    for (std::size_t i = 0; i < relation.addends.size(); ++i) {
      if (asked[i] == first) {
        out.steps_.push_back({.addend = relation.addends[i], .asked = first});
      }
    }
  }
  const std::size_t steps = out.steps_.size();
  // What each step can add at least and at most.
  const auto range_of = [&](std::size_t at) {
    const Addend& addend = out.steps_[at].addend;
    const std::int64_t a = addend.coefficient * addend.values.front().low;
    const std::int64_t b = addend.coefficient * addend.values.back().high;
    return IntegerRange{.low = std::min(a, b), .high = std::max(a, b)};
  };
  out.sums_.resize(steps + 1);
  IntegerRange reached{.low = out.start_, .high = out.start_};
  for (std::size_t at = 0; at <= steps; ++at) {
    out.sums_[at].first = reached.low;
    out.sums_[at].last = reached.high;
    if (at < steps) {
      const IntegerRange added = range_of(at);
      reached.low += added.low;
      reached.high += added.high;
    }
  }
  IntegerRange rest;
  Natural all{1};
  std::size_t words = 0;
  for (std::size_t at = steps + 1; at-- > 0;) {
    if (at < steps) {
      const IntegerRange added = range_of(at);
      rest.low += added.low;
      rest.high += added.high;
      if (out.steps_[at].asked) {
        Natural count;
        for (const IntegerRange& range : out.steps_[at].addend.values) {
          count = count + Natural{CountOf(range)};
        }
        all = all * count;
      }
    }
    Sums& sums = out.sums_[at];
    std::int64_t low = -rest.high;
    std::int64_t high = -rest.low;
    switch (relation.must_be) {
      case SumMustBe::kZero:
        break;
      case SumMustBe::kNotZero:
        sums.below_holds = true;
        sums.above_holds = true;
        break;
      case SumMustBe::kNegative:
        sums.below_holds = true;
        --high;
        break;
      case SumMustBe::kNotNegative:
        sums.above_holds = true;
        --high;
        break;
    }
    const std::int64_t past = sums.last + 1;
    sums.first = std::clamp(low, sums.first, past);
    sums.last = std::max(std::min(high, sums.last), sums.first - 1);
    sums.all = all;
    const auto count = static_cast<std::uint64_t>(sums.last - sums.first + 1);
    sums.words =
        ((all * Natural{count + 1}).BitLength() + kWordBits - 1) / kWordBits;
    if (count > most_words || words + (count * sums.words) > most_words) {
      return std::nullopt;
    }
    words += count * sums.words;
  }

  for (std::size_t at = steps + 1; at-- > 0;) {
    Sums& sums = out.sums_[at];
    const std::int64_t stride = out.StrideAt(at);
    std::vector<std::uint64_t> running;
    const auto count = static_cast<std::size_t>(sums.last - sums.first + 1);
    running.reserve(count * sums.words);
    for (std::int64_t sum = sums.first; sum <= sums.last; ++sum) {
      Natural ways;
      if (at == steps) {
        // The one sum still in question once nothing is left to add is zero.
        ways = Natural{relation.must_be == SumMustBe::kZero ? 1U : 0U};
      } else {
        const Step& step = out.steps_[at];
        for (const IntegerRange& values : step.addend.values) {
          ways = ways + out.WaysAdding(at, sum, values);
        }
        if (!step.asked && !ways.IsZero()) {
          ways = Natural{1};
        }
      }
      if (sum - sums.first >= stride) {
        const auto below = static_cast<std::size_t>(sum - sums.first - stride);
        ways = ways +
               Natural::FromWords(
                   std::span(running).subspan(below * sums.words, sums.words));
      }
      const std::span<const std::uint64_t> held = ways.Words();
      running.insert(running.end(), held.begin(), held.end());
      running.insert(running.end(), sums.words - held.size(), 0);
    }
    sums.running = std::move(running);
  }
  return out;
}

auto PartialSums::WaysOver(std::size_t at, IntegerRange sums) const -> Natural {
  const Sums& here = sums_[at];
  const std::int64_t stride = StrideAt(at);
  Natural ways;
  const auto outside = [&](std::int64_t low, std::int64_t high) {
    ways =
        ways + (here.all *
                Natural{static_cast<std::uint64_t>((high - low) / stride) + 1});
  };
  std::int64_t low = sums.low;
  if (low < here.first) {
    const std::int64_t steps_below = (here.first - low + stride - 1) / stride;
    const std::int64_t next = low + (steps_below * stride);
    if (here.below_holds) {
      outside(low, std::min(next - stride, sums.high));
    }
    low = next;
  }
  std::int64_t high = sums.high;
  if (high > here.last && low <= high) {
    // From the first of them past the last sum in question.
    const std::int64_t from =
        low > here.last ? low
                        : low + ((((here.last - low) / stride) + 1) * stride);
    if (here.above_holds) {
      outside(from, high);
    }
    high = from - stride;
  }
  if (low <= high) {
    const auto running = [&](std::int64_t sum) {
      return Natural::FromWords(
          std::span(here.running)
              .subspan(
                  static_cast<std::size_t>(sum - here.first) * here.words,
                  here.words));
    };
    Natural within = running(high);
    if (low - stride >= here.first) {
      within = within - running(low - stride);
    }
    ways = ways + within;
  }
  return ways;
}

auto PartialSums::WaysAdding(
    std::size_t at, std::int64_t sum, IntegerRange values) const -> Natural {
  const std::int64_t by = steps_[at].addend.coefficient;
  const std::int64_t a = sum + (by * values.low);
  const std::int64_t b = sum + (by * values.high);
  return WaysOver(at + 1, {.low = std::min(a, b), .high = std::max(a, b)});
}

void PartialSums::Draw(
    DrawRng& rng, std::vector<std::pair<LeafId, std::uint64_t>>& drawn) const {
  std::int64_t sum = start_;
  Natural rank = Natural::DrawBelow(rng, Count());
  for (std::size_t at = 0; at < steps_.size() && steps_[at].asked; ++at) {
    const Addend& addend = steps_[at].addend;
    // The rank falls among the completions of one value, in increasing order
    // of the values, and is then a rank among those.
    auto range = addend.values.begin();
    for (Natural ways = WaysAdding(at, sum, *range); !(rank < ways);
         ways = WaysAdding(at, sum, *range)) {
      rank = rank - ways;
      ++range;
    }
    const auto [low, high] = *range;
    const auto ways_up_to = [&](std::int64_t value) {
      return WaysAdding(at, sum, {.low = low, .high = value});
    };
    const auto candidates = std::views::iota(low, high);
    const std::int64_t value = *std::ranges::partition_point(
        candidates,
        [&](std::int64_t each) { return !(rank < ways_up_to(each)); });
    if (value > low) {
      rank = rank - ways_up_to(value - 1);
    }
    drawn.emplace_back(
        addend.leaf,
        static_cast<std::uint64_t>(value) & value::LowBits(addend.width));
    sum += addend.coefficient * value;
  }
}

auto PartialSums::HeldBytes() const -> std::size_t {
  std::size_t bytes = steps_.size() * sizeof(Step);
  for (const Step& step : steps_) {
    bytes += step.addend.values.size() * sizeof(IntegerRange);
  }
  for (const Sums& sums : sums_) {
    bytes += sizeof(Sums) + (sums.running.size() * sizeof(std::uint64_t));
  }
  return bytes;
}

}  // namespace lyra::runtime
