#include "lyra/runtime/relation_tree.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <iterator>
#include <limits>
#include <map>
#include <optional>
#include <ranges>
#include <set>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/constraint_component.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/distinct_values.hpp"
#include "lyra/runtime/integer_range.hpp"
#include "lyra/runtime/linear_relation.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/term_facts.hpp"
#include "lyra/runtime/value_set.hpp"
#include "lyra/runtime/ways_by_number.hpp"
#include "lyra/runtime/ways_to_differ.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::runtime {

namespace {

constexpr std::uint32_t kWordBits = 64;

auto Magnitude(Integer number) -> Integer {
  return number < 0 ? -number : number;
}

// Each of `ranges`, which are in increasing order, times `by`, in that order.
auto TimesEach(std::vector<IntegerRange> ranges, Integer by)
    -> std::vector<IntegerRange> {
  for (IntegerRange& range : ranges) {
    range = Times(range, by);
  }
  if (by < 0) {
    std::ranges::reverse(ranges);
  }
  return ranges;
}

// What the rest of a sum may be for some value, one of the integers `values`
// times `coefficient`, to make it one of `sums`; none where that is too many
// ranges.
auto SumsWithout(
    std::span<const IntegerRange> sums, std::span<const IntegerRange> values,
    Integer coefficient) -> std::optional<std::vector<IntegerRange>> {
  std::vector<IntegerRange> out;
  for (const IntegerRange& sum : sums) {
    // Each value more moves the sums on by as much as it is times, so sums that
    // reach as far leave none out between them.
    const bool reaches = sum.high - sum.low + 1 >= Magnitude(coefficient);
    for (const IntegerRange& value : values) {
      const Integer count = reaches ? 1 : value.high - value.low + 1;
      const Integer room = kMostRanges - out.size();
      if (count > room) {
        return std::nullopt;
      }
      for (Integer i = 0; i < count; ++i) {
        const IntegerRange added = Times(
            reaches ? value
                    : IntegerRange{.low = value.low + i, .high = value.low + i},
            coefficient);
        out.push_back(
            {.low = sum.low - added.high, .high = sum.high - added.low});
      }
    }
  }
  return MergedRanges(std::move(out));
}

// What a sum may come to whose parts are one of `sums` and one of `added`, each
// in increasing order; all from the least to the greatest where the ranges
// would be many more than either has.
auto SumsOfBoth(
    std::span<const IntegerRange> sums, std::span<const IntegerRange> added)
    -> std::vector<IntegerRange> {
  if (sums.size() * added.size() >
      std::max({kMostRanges, sums.size(), added.size()})) {
    return {
        {.low = sums.front().low + added.front().low,
         .high = sums.back().high + added.back().high}};
  }
  std::vector<IntegerRange> out;
  for (const IntegerRange& sum : sums) {
    for (const IntegerRange& more : added) {
      out.push_back({.low = sum.low + more.low, .high = sum.high + more.high});
    }
  }
  return MergedRanges(std::move(out));
}

// Numbers as so many of them `apart`, over each of `ranges` from its least to
// its greatest.
struct Progressions {
  Integer apart = 1;
  std::vector<IntegerRange> ranges;
};

// The numbers of `ranges`, which are in increasing order. Where those are alike
// and repeat, as the numbers do some bits of which are told, the numbers at one
// place in each are a progression, and those are fewer where a range is short.
// Where they lie further apart than there are of them, sums of them are few
// among many numbers and are better kept by the ranges.
auto ProgressionsOf(std::vector<IntegerRange> ranges) -> Progressions {
  const auto count = static_cast<Integer>(ranges.size());
  const Integer length = ranges.front().high - ranges.front().low + 1;
  const Integer apart = count > 1 ? ranges[1].low - ranges[0].low : 1;
  bool alike = length < count && apart <= count;
  // The last may be cut short, so its numbers are added one by one.
  for (std::size_t i = 1; alike && i + 1 < ranges.size(); ++i) {
    alike = ranges[i].low - ranges[i - 1].low == apart &&
            ranges[i].high - ranges[i].low + 1 == length;
  }
  if (!alike || ranges.back().high - ranges.back().low + 1 > length) {
    return {.apart = 1, .ranges = std::move(ranges)};
  }
  Progressions out{.apart = apart, .ranges = {}};
  for (Integer place = 0; place < length; ++place) {
    out.ranges.push_back(
        {.low = ranges.front().low + place,
         .high = ranges[ranges.size() - 2].low + place});
  }
  for (Integer last = ranges.back().low; last <= ranges.back().high; ++last) {
    out.ranges.push_back({.low = last, .high = last});
  }
  return out;
}

// The ranges `cuts` leave, each starting at one and ending before the next.
auto RangesBetween(std::vector<Integer> cuts) -> std::vector<IntegerRange> {
  std::ranges::sort(cuts);
  const auto repeated = std::ranges::unique(cuts);
  cuts.erase(repeated.begin(), repeated.end());
  std::vector<IntegerRange> out;
  for (std::size_t i = 0; i + 1 < cuts.size(); ++i) {
    out.push_back({.low = cuts[i], .high = cuts[i + 1] - 1});
  }
  return out;
}

using Window = WaysInWindows::Window;

// The integers of `range`, moved on by `slope` for each number more.
auto WindowOf(const IntegerRange& range, Integer slope) -> Window {
  return {
      .low = {.at_zero = range.low, .slope = slope},
      .high = {.at_zero = range.high, .slope = slope}};
}
auto WindowsOf(std::span<const IntegerRange> ranges) -> std::vector<Window> {
  std::vector<Window> out;
  out.reserve(ranges.size());
  for (const IntegerRange& range : ranges) {
    out.push_back(WindowOf(range, 0));
  }
  return out;
}

// The windows on what lies both in one of `a` and in one of `b`, for the number
// `at` and those beside it for which their edges lie in one order.
auto Intersection(
    std::span<const Window> a, std::span<const Window> b, Integer at)
    -> std::vector<Window> {
  std::vector<Window> out;
  auto of_a = a.begin();
  auto of_b = b.begin();
  while (of_a != a.end() && of_b != b.end()) {
    const bool ends_first = of_a->high.At(at) <= of_b->high.At(at);
    const Window both{
        .low = of_a->low.At(at) <= of_b->low.At(at) ? of_b->low : of_a->low,
        .high = ends_first ? of_a->high : of_b->high};
    if (both.low.At(at) <= both.high.At(at)) {
      out.push_back(both);
    }
    if (ends_first) {
      ++of_a;
    } else {
      ++of_b;
    }
  }
  return out;
}

}  // namespace

class RelationTree::Builder {
 public:
  Builder(
      const ConstraintTerms& terms, const Component& component,
      const std::vector<bool>& asked, CountingBudget& budget)
      : budget_(&budget) {
    values_.reserve(component.leaves.size());
    for (std::size_t i = 0; i < component.leaves.size(); ++i) {
      values_.push_back(
          {.leaf = component.leaves[i],
           .width = terms.WidthOf(terms.TermOf(component.leaves[i])),
           .asked = asked[i],
           .numbers = component.domains[i],
           .is_signed = std::nullopt,
           .integers = {},
           .ties = {},
           .differs = false});
    }
  }

  // The values of one sum, all asked for.
  Builder(
      std::span<const Summand> values, std::vector<IntegerRange> sums,
      CountingBudget& budget)
      : budget_(&budget) {
    values_.reserve(values.size());
    Relation sum{.addends = {}, .sums = std::move(sums)};
    for (const auto& [leaf, numbers, coefficient] : values) {
      const bool is_added = coefficient != 0;
      if (is_added) {
        sum.addends.push_back(
            {.value = values_.size(),
             .coefficient = coefficient,
             .among = std::nullopt});
      }
      values_.push_back(
          {.leaf = leaf,
           .width = kWordBits,
           .asked = true,
           .numbers = numbers,
           .is_signed = false,
           .integers = IntegersOf(numbers, kWordBits, false).integers,
           .ties = is_added ? std::vector<std::size_t>{0}
                            : std::vector<std::size_t>{},
           .differs = false});
    }
    ties_.emplace_back().relations.push_back(std::move(sum));
  }

  // Has the value at `place` be the one given, read as `is_signed` says.
  void Give(std::size_t place, bool is_signed) {
    given_ = place;
    values_[place].is_signed = is_signed;
  }

  // Takes in every relation of `component` and leaves only the values asked
  // for; false where that makes no tree.
  auto Begin(
      const ConstraintTerms& terms, TermFacts& facts,
      const Component& component) -> bool;

  // Takes in what every relation says, `differing` being what they say of
  // values that differ; false where they are not what a tree is made of.
  auto Read(
      const ConstraintTerms& terms, TermFacts& facts,
      const Component& component, const DifferingValues& differing) -> bool {
    TiesByValues of_values;
    // Whether every relation that adds the value at `place` or multiplies it
    // reads it so.
    const auto reads_as = [&](std::size_t place, bool is_signed) {
      std::optional<bool>& read_so = values_[place].is_signed;
      read_so = read_so.value_or(is_signed);
      return *read_so == is_signed;
    };
    for (std::size_t i = 0; i < component.relations.size(); ++i) {
      if (differing.only_differ[i]) {
        continue;
      }
      const TermId term = component.relations[i];
      auto linear = LinearRelationOf(terms, facts, component, term);
      if (!linear.has_value()) {
        auto read = ProductRelationOf(terms, facts, component, term);
        if (!read.has_value()) {
          return false;
        }
        const std::size_t a = component.PlaceOf(read->a.leaf);
        const std::size_t b = component.PlaceOf(read->b.leaf);
        if (!reads_as(a, read->a.is_signed) ||
            !reads_as(b, read->b.is_signed)) {
          return false;
        }
        of_values[{a, b}].products.push_back(
            {.factors =
                 {{{.value = a,
                    .coefficient = read->a.coefficient,
                    .among = std::nullopt},
                   {.value = b,
                    .coefficient = read->b.coefficient,
                    .among = std::nullopt}}},
             .constants = {read->a.constant, read->b.constant},
             .products = std::move(read->products)});
        continue;
      }
      Relation relation{.addends = {}, .sums = std::move(linear->sums)};
      std::vector<std::size_t> places;
      for (Addend& addend : linear->addends) {
        const std::size_t place = component.PlaceOf(addend.leaf);
        Term read{
            .value = place,
            .coefficient = addend.coefficient,
            .among = std::nullopt};
        if (auto* membership = std::get_if<AsMembership>(&addend.adds)) {
          read.among = std::move(membership->ones);
        } else if (!reads_as(
                       place, std::get<AsInteger>(addend.adds).is_signed)) {
          return false;
        }
        places.push_back(place);
        relation.addends.push_back(std::move(read));
      }
      AddTo(of_values[std::move(places)].relations, std::move(relation));
    }
    for (Value& value : values_) {
      value.integers = IntegersAs(value, value.numbers);
    }
    for (const std::vector<std::size_t>& set : differing.sets) {
      if (OrderStrictly(set, of_values)) {
        continue;
      }
      if (!differing_.empty()) {
        return false;
      }
      differing_ = set;
      for (const std::size_t place : set) {
        values_[place].differs = true;
      }
    }
    for (auto& [places, tie] : of_values) {
      if (places.size() == 2) {
        ties_.push_back(std::move(tie));
        continue;
      }
      for (Relation& relation : tie.relations) {
        ties_.emplace_back().relations.push_back(std::move(relation));
      }
    }
    for (std::size_t i = 0; i < ties_.size(); ++i) {
      for (const Term& term : ties_[i].Terms()) {
        values_[term.value].ties.push_back(i);
      }
    }
    return true;
  }

  // Leaves only the values asked for, whatever makes another one possible being
  // asked of those beside it; false where one stands between several ties, or
  // where what it leaves the others cannot be told or is too many ranges.
  auto LeaveAsked() -> bool {
    std::vector<std::size_t> open;
    const auto see = [&](std::size_t value) {
      const Value& of = values_[value];
      if (!of.asked && !of.differs && of.ties.size() == 1) {
        open.push_back(value);
      }
    };
    for (std::size_t i = 0; i < values_.size(); ++i) {
      see(i);
    }
    for (std::size_t i = 0; i < ties_.size(); ++i) {
      if (const auto restricted = Settle(i)) {
        see(*restricted);
      }
    }
    while (possible_ && !open.empty()) {
      const std::size_t place = open.back();
      open.pop_back();
      if (values_[place].ties.empty()) {
        continue;
      }
      const std::size_t at = values_[place].ties.front();
      std::optional<std::size_t> restricted;
      if (IsPair(ties_[at])) {
        restricted = ties_[at].OtherThan(place);
        if (!LeaveOut(at, place, *restricted)) {
          return false;
        }
      } else {
        Relation& relation = ties_[at].relations.front();
        const auto term =
            std::ranges::find(relation.addends, place, &Term::value);
        auto sums =
            SumsWithout(relation.sums, AddedOnceBy(*term), term->coefficient);
        if (!sums.has_value()) {
          return false;
        }
        relation.sums = *std::move(sums);
        relation.addends.erase(term);
        restricted = Settle(at);
      }
      values_[place].ties.clear();
      if (restricted.has_value()) {
        see(*restricted);
      }
    }
    return !possible_ || std::ranges::all_of(values_, [](const Value& value) {
      return value.asked || (value.ties.empty() && !value.differs);
    });
  }

  // The tree of what is left; none where it is no tree or costs too much.
  auto Build() && -> std::optional<RelationTree> {
    if (!possible_) {
      out_.count_ = Natural{};
      return std::move(out_);
    }
    for (std::size_t i = 0; i < values_.size(); ++i) {
      const Value& value = values_[i];
      if (value.asked && !value.differs && value.ties.empty() && i != given_) {
        out_.count_ = out_.count_ * value.numbers.Count();
        out_.free_.emplace_back(value.leaf, value.numbers);
      }
    }
    steps_of_.resize(values_.size());
    std::vector<bool> built(ties_.size(), false);
    if (given_.has_value() &&
        (!differing_.empty() || !AddGiven(*given_, built))) {
      return std::nullopt;
    }
    if (!differing_.empty() && !AddDiffering(built)) {
      return std::nullopt;
    }
    for (std::size_t i = 0; i < ties_.size(); ++i) {
      if (built[i] || ties_[i].Terms().empty()) {
        continue;
      }
      const auto tied = TiedTo(i, built);
      const auto layout = tied.has_value() ? BestLayoutOf(*tied) : std::nullopt;
      if (!layout.has_value() || !AddTies(*layout)) {
        return std::nullopt;
      }
      if (layout->root.has_value() && !AddRoot(*layout->root)) {
        return std::nullopt;
      }
    }
    return std::move(out_);
  }

 private:
  struct Value {
    LeafId leaf;
    std::uint32_t width = 0;
    bool asked = false;
    // What it may be.
    ValueSet numbers;
    // How the relations that add it read it, none where each only asks whether
    // it is one of some numbers.
    std::optional<bool> is_signed;
    // `numbers` as they are read.
    std::vector<IntegerRange> integers;
    // What ties it to others, by their places.
    std::vector<std::size_t> ties;
    // Whether it is one of those that must all differ.
    bool differs = false;
  };
  // A value of a sum, by its place, and what it is times: it adds its number,
  // or one where that is among some.
  struct Term {
    std::size_t value = 0;
    Integer coefficient = 0;
    std::optional<ValueSet> among;

    auto operator==(const Term&) const -> bool = default;
  };
  struct Relation {
    std::vector<Term> addends;
    std::vector<IntegerRange> sums;
  };
  // Two sums of a value and a constant each, and what their product may be.
  struct Product {
    std::array<Term, 2> factors;
    std::array<Integer, 2> constants{};
    std::vector<IntegerRange> products;
  };
  // What ties some values: one relation, or all those of the same two.
  struct Tie {
    std::vector<Relation> relations;
    // Only of two values.
    std::vector<Product> products;

    // The values, as the first of its relations reads them; none where it is
    // settled.
    [[nodiscard]] auto Terms() const -> std::span<const Term> {
      if (!relations.empty()) {
        return relations.front().addends;
      }
      return products.empty() ? std::span<const Term>{}
                              : std::span(products.front().factors);
    }
    // The other one of two values.
    [[nodiscard]] auto OtherThan(std::size_t value) const -> std::size_t {
      const std::span<const Term> terms = Terms();
      return terms.front().value == value ? terms.back().value
                                          : terms.front().value;
    }
  };
  // The ties by the places of the values each is of.
  using TiesByValues = std::map<std::vector<std::size_t>, Tie>;
  // A tie and the value it is reached by from the root, none where it is that.
  struct Placed {
    std::size_t tie = 0;
    std::optional<std::size_t> from;
  };
  // Ties as a tree from a root out, each after the one it is reached from.
  struct Layout {
    std::vector<Placed> placed;
    // The value that is the root, none where the first tie is.
    std::optional<std::size_t> root;
    // How many values that lead on take a table over a sum: all but one that
    // counts once in each sum, from whose own ways that sum is counted.
    std::size_t tables = 0;
  };
  // Where one of two tied values may lie while the other is one of `numbers`.
  struct WindowsOver {
    IntegerRange numbers;
    std::vector<Window> windows;
  };
  // The same as one relation of theirs has it, for the numbers `where`.
  struct Allowed {
    std::vector<IntegerRange> where;
    std::vector<Window> windows;
  };

  // A value that is drawn as part of a sum: what it adds, as windows on what is
  // left of the sum whose numbers lie `apart`, and how its number is read off
  // the one taken from them.
  struct Part {
    const Term* term = nullptr;
    Integer apart = 1;
    std::vector<Window> windows;
    std::variant<NumberItself, DifferenceOver, AnyOf, WaysOfSum> number;
    // Whether it has ways of its own.
    bool leads_on = false;

    // How far the most it adds lies from the least.
    [[nodiscard]] auto Reach() const -> Integer {
      return windows.back().high.at_zero - windows.front().low.at_zero;
    }
  };

  // Takes reading `words` from what may still be read; false where that is
  // less.
  [[nodiscard]] auto Spend(std::size_t words) const -> bool {
    if (words > budget_->read) {
      return false;
    }
    budget_->read -= words;
    return true;
  }

  // Those of what `value` may be that are not in `numbers`.
  static auto OthersOf(const Value& value, const ValueSet& numbers)
      -> ValueSet {
    return value.numbers & numbers.Complement(value.width);
  }
  // Some of its numbers as the relations read it.
  static auto IntegersAs(const Value& value, const ValueSet& numbers)
      -> std::vector<IntegerRange> {
    return IntegersOf(numbers, value.width, value.is_signed.value_or(false))
        .integers;
  }

  // What a value adds to a sum before that is times anything.
  [[nodiscard]] auto AddedOnceBy(const Term& term) const
      -> std::vector<IntegerRange> {
    const Value& value = values_[term.value];
    if (!term.among.has_value()) {
      return value.integers;
    }
    return {
        {.low = OthersOf(value, *term.among).Empty() ? 1 : 0,
         .high = (value.numbers & *term.among).Empty() ? 0 : 1}};
  }
  // What it adds, in increasing order.
  [[nodiscard]] auto AddedBy(const Term& term) const
      -> std::vector<IntegerRange> {
    return TimesEach(AddedOnceBy(term), term.coefficient);
  }
  // Whether something else ties it too, as whatever draws the one given does.
  [[nodiscard]] auto LeadsOn(const Term& term) const -> bool {
    const Value& value = values_[term.value];
    return value.ties.size() > 1 || value.differs || term.value == given_;
  }
  // Whether two values are tied by more than one sum tells: several of them, a
  // product, or one that asks of a value others go on from only whether it is
  // among some numbers.
  [[nodiscard]] auto IsPair(const Tie& tie) const -> bool {
    return tie.Terms().size() == 2 &&
           (tie.relations.size() > 1 || !tie.products.empty() ||
            std::ranges::any_of(tie.Terms(), [&](const Term& term) {
              return term.among.has_value() && LeadsOn(term);
            }));
  }

  // Adds `relation` to `relations`, one that adds the same being asked of its
  // sum as well.
  void AddTo(std::vector<Relation>& relations, Relation relation) {
    const auto same =
        std::ranges::find(relations, relation.addends, &Relation::addends);
    if (same == relations.end()) {
      possible_ = possible_ && !relation.sums.empty();
      relations.push_back(std::move(relation));
    } else {
      same->sums = Intersection(same->sums, relation.sums);
      possible_ = possible_ && !same->sums.empty();
    }
  }

  // Whether unlike integers of the values `set`, all of one width, are unlike
  // numbers.
  [[nodiscard]] auto ReadAlike(std::span<const std::size_t> set) const -> bool {
    std::vector<IntegerRange> bounds;
    for (const std::size_t place : set) {
      bounds.push_back(Bounds(values_[place].integers));
    }
    return AreReadAlike(bounds, values_[set.front()].width);
  }

  // Has the values `set` be more from each to the next where relations of two
  // in `of_values` put all of them in one line, each no less than the last:
  // there, to differ is to be more. False where there is no such line.
  auto OrderStrictly(std::span<const std::size_t> set, TiesByValues& of_values)
      -> bool {
    std::map<std::size_t, std::size_t> next;
    std::set<std::size_t> after_another;
    std::vector<Relation*> orders;
    for (auto& [places, tie] : of_values) {
      if (places.size() != 2 ||
          !std::ranges::all_of(places, [&](std::size_t place) {
            return std::ranges::binary_search(set, place);
          })) {
        continue;
      }
      const auto order =
          std::ranges::find_if(tie.relations, [&](const Relation& relation) {
            const Term& a = relation.addends.front();
            const Term& b = relation.addends.back();
            return !a.among.has_value() && !b.among.has_value() &&
                   a.coefficient == 1 && b.coefficient == -1 &&
                   !relation.sums.empty() &&
                   (relation.sums.back().high <= 0 ||
                    relation.sums.front().low >= 0);
          });
      if (order == tie.relations.end()) {
        return false;
      }
      const bool rises = order->sums.back().high <= 0;
      const std::size_t less = rises ? places.front() : places.back();
      const std::size_t more = rises ? places.back() : places.front();
      if (!next.emplace(less, more).second ||
          !after_another.insert(more).second) {
        return false;
      }
      orders.push_back(&*order);
    }
    if (orders.size() + 1 != set.size() || !ReadAlike(set)) {
      return false;
    }
    // One more value than orders, each having at most one before it: the line
    // is all of them where it goes on from the first through each.
    std::size_t at = *std::ranges::find_if(
        set, [&](std::size_t place) { return !after_another.contains(place); });
    for (std::size_t i = 0; i < orders.size(); ++i) {
      const auto on = next.find(at);
      if (on == next.end()) {
        return false;
      }
      at = on->second;
    }
    for (Relation* const order : orders) {
      const IntegerRange whole = Bounds(order->sums);
      order->sums = Intersection(
          order->sums, {{.low = whole.low, .high = -1},
                        {.low = 1, .high = std::max<Integer>(whole.high, 1)}});
      possible_ = possible_ && !order->sums.empty();
    }
    return true;
  }

  // Leaves the value at `place` only those of `numbers`.
  void KeepOnly(std::size_t place, const ValueSet& numbers) {
    Value& value = values_[place];
    value.numbers = value.numbers & numbers;
    value.integers = IntegersAs(value, value.numbers);
    possible_ = possible_ && !value.numbers.Empty();
  }

  // Asks what a relation of one value or none says of that value alone, and
  // answers which it was.
  auto Settle(std::size_t at) -> std::optional<std::size_t> {
    Tie& tie = ties_[at];
    if (tie.relations.empty() || tie.Terms().size() > 1) {
      return std::nullopt;
    }
    const auto [addends, sums] = std::move(tie.relations.front());
    tie.relations.clear();
    if (addends.empty()) {
      possible_ = possible_ && Holds(sums, 0);
      return std::nullopt;
    }
    const Term& term = addends.front();
    std::erase(values_[term.value].ties, at);
    KeepOnly(
        term.value,
        NumbersOf(NumbersAdding(term, sums), values_[term.value].width));
    return term.value;
  }

  // Asks of the value `other` that some number of `place` fits it, in the place
  // of the tie `at` of the two; false where that cannot be told.
  auto LeaveOut(std::size_t at, std::size_t place, std::size_t other) -> bool {
    const auto left =
        WindowsFrom(ties_[at], other, place, values_[place].integers);
    if (!left.has_value()) {
      return false;
    }
    std::vector<IntegerRange> possible;
    for (const WindowsOver& over : *left) {
      possible.push_back(over.numbers);
    }
    ties_[at] = {};
    std::erase(values_[other].ties, at);
    KeepOnly(
        other, NumbersOf(
                   Intersection(values_[other].integers, possible),
                   values_[other].width));
    return true;
  }

  // The numbers of the value of `term` with which it adds one of `sums`.
  [[nodiscard]] auto NumbersAdding(
      const Term& term, std::span<const IntegerRange> sums) const
      -> std::vector<IntegerRange> {
    const Value& value = values_[term.value];
    if (term.among.has_value()) {
      const ValueSet none;
      return IntegersAs(
          value,
          (Holds(sums, 0) ? OthersOf(value, *term.among) : none) |
              (Holds(sums, term.coefficient) ? value.numbers & *term.among
                                             : none));
    }
    return Intersection(value.integers, QuotientsOf(sums, 0, term.coefficient));
  }

  // The ties reached from `first` by the values they share, marked in
  // `reached`; none where one is reached two ways.
  auto TiedTo(std::size_t first, std::vector<bool>& reached) const
      -> std::optional<std::vector<std::size_t>> {
    std::vector<std::size_t> out{first};
    reached[first] = true;
    std::set<std::size_t> values;
    std::size_t reads = 0;
    for (std::size_t i = 0; i < out.size(); ++i) {
      for (const Term& term : ties_[out[i]].Terms()) {
        ++reads;
        values.insert(term.value);
        for (const std::size_t next : values_[term.value].ties) {
          if (!reached[next]) {
            reached[next] = true;
            out.push_back(next);
          }
        }
      }
    }
    // A graph in one part is a tree where it has one edge less than it has
    // nodes.
    return reads + 1 == values.size() + out.size()
               ? std::optional(std::move(out))
               : std::nullopt;
  }

  // Of every root the ties `tied` may be laid out from, the one that takes the
  // fewest tables; none where there is no such root.
  [[nodiscard]] auto BestLayoutOf(std::span<const std::size_t> tied) const
      -> std::optional<Layout> {
    // Of the values of a sum that lead on, one may be what it is reached from
    // and one what it is counted from, so no root takes fewer than these.
    std::size_t fewest = 0;
    for (const std::size_t tie : tied) {
      if (!IsPair(ties_[tie])) {
        const auto leading = std::ranges::count_if(
            ties_[tie].Terms(),
            [&](const Term& term) { return LeadsOn(term); });
        fewest +=
            static_cast<std::size_t>(std::max<std::ptrdiff_t>(leading - 2, 0));
      }
    }
    std::optional<Layout> best;
    // Takes what `start` leads to where it is better, and tells whether nothing
    // can be better still.
    const auto consider = [&](Layout start) {
      const std::size_t fewer_than =
          best.has_value() ? best->tables
                           : std::numeric_limits<std::size_t>::max();
      if (auto layout = LayoutFrom(std::move(start), fewer_than)) {
        best = std::move(layout);
      }
      return best.has_value() && best->tables == fewest;
    };
    for (const std::size_t tie : tied) {
      if (!IsPair(ties_[tie]) &&
          consider(
              {.placed = {{.tie = tie, .from = std::nullopt}},
               .root = std::nullopt})) {
        return best;
      }
    }
    std::set<std::size_t> seen;
    for (const std::size_t tie : tied) {
      for (const Term& term : ties_[tie].Terms()) {
        if (!seen.insert(term.value).second) {
          continue;
        }
        Layout start{.placed = {}, .root = term.value};
        AddTiesOf(term.value, std::nullopt, start.placed);
        if (consider(std::move(start))) {
          return best;
        }
      }
    }
    return best;
  }

  // Adds the ties `value` leads to but for `reached_by`.
  void AddTiesOf(
      std::size_t value, std::optional<std::size_t> reached_by,
      std::vector<Placed>& placed) const {
    for (const std::size_t tie : values_[value].ties) {
      if (tie != reached_by) {
        placed.push_back({.tie = tie, .from = value});
      }
    }
  }

  // `layout` with everything its ties lead on to; none where that takes as many
  // tables as `fewer_than`, one of them cannot be counted from where it is
  // reached, or the budget does not allow it.
  [[nodiscard]] auto LayoutFrom(Layout layout, std::size_t fewer_than) const
      -> std::optional<Layout> {
    for (std::size_t i = 0; i < layout.placed.size(); ++i) {
      const Placed placed = layout.placed[i];
      const Tie& tie = ties_[placed.tie];
      if (!Spend(tie.Terms().size())) {
        return std::nullopt;
      }
      if (IsPair(tie)) {
        const std::size_t other = tie.OtherThan(*placed.from);
        if (!CountsOnce(tie, *placed.from, other)) {
          return std::nullopt;
        }
        AddTiesOf(other, placed.tie, layout.placed);
        continue;
      }
      bool counted_from_one = false;
      for (const Term& term : tie.Terms()) {
        const bool is_from = term.value == placed.from;
        if (!is_from && !LeadsOn(term)) {
          continue;
        }
        if (term.among.has_value()) {
          return std::nullopt;
        }
        if (is_from) {
          continue;
        }
        if (!counted_from_one && Magnitude(term.coefficient) == 1) {
          counted_from_one = true;
        } else {
          ++layout.tables;
        }
        AddTiesOf(term.value, placed.tie, layout.placed);
      }
      if (layout.tables >= fewer_than) {
        return std::nullopt;
      }
    }
    return layout;
  }

  static auto TermOf(const Relation& relation, std::size_t value)
      -> const Term& {
    return *std::ranges::find(relation.addends, value, &Term::value);
  }
  // Whether where `to` may lie moves by whole numbers as `from` does: in each
  // relation that adds both, it counts once.
  static auto CountsOnce(const Tie& tie, std::size_t from, std::size_t to)
      -> bool {
    return std::ranges::all_of(tie.relations, [&](const Relation& relation) {
      const Term& other = TermOf(relation, to);
      return TermOf(relation, from).among.has_value() ||
             other.among.has_value() || Magnitude(other.coefficient) == 1;
    });
  }

  // What `relation` allows `to`, by the numbers of `from` that allow the same.
  // No number is in two of these, and one in none allows nothing.
  [[nodiscard]] auto AllowedBy(
      const Relation& relation, std::size_t from, std::size_t to) const
      -> std::vector<Allowed> {
    const Term& of = TermOf(relation, from);
    const Term& other = TermOf(relation, to);
    const Value& value = values_[from];
    const Value& of_other = values_[to];
    const IntegerRange whole = Bounds(value.integers);
    if (other.among.has_value()) {
      std::vector<IntegerRange> less = relation.sums;
      for (IntegerRange& sum : less) {
        sum = {
            .low = sum.low - other.coefficient,
            .high = sum.high - other.coefficient};
      }
      const auto as_other = NumbersAdding(of, relation.sums);
      const auto as_among = NumbersAdding(of, less);
      return {
          {.where = Intersection(as_other, as_among),
           .windows = WindowsOf(of_other.integers)},
          {.where = Intersection(as_other, Without(as_among, whole)),
           .windows = WindowsOf(
               IntegersAs(of_other, OthersOf(of_other, *other.among)))},
          {.where = Intersection(as_among, Without(as_other, whole)),
           .windows = WindowsOf(
               IntegersAs(of_other, of_other.numbers & *other.among))}};
    }
    if (of.among.has_value()) {
      const auto adding = [&](const ValueSet& numbers, Integer added) {
        return Allowed{
            .where = IntegersAs(value, numbers),
            .windows = WindowsOf(
                QuotientsOf(relation.sums, added, other.coefficient))};
      };
      return {
          adding(OthersOf(value, *of.among), 0),
          adding(value.numbers & *of.among, of.coefficient)};
    }
    Allowed moving{.where = {whole}, .windows = {}};
    const IntegerRange reach = Bounds(of_other.integers);
    const Integer slope = -of.coefficient * other.coefficient;
    const IntegerRange moved = Times(whole, slope);
    for (const IntegerRange& range :
         TimesEach(relation.sums, other.coefficient)) {
      if (range.high + moved.high >= reach.low &&
          range.low + moved.low <= reach.high) {
        moving.windows.push_back(WindowOf(range, slope));
      }
    }
    return {std::move(moving)};
  }
  // The same of a product; none where the budget does not allow it. What one
  // factor leaves the other is what the product may be divided by it and
  // rounded, which is the same over whole ranges of a factor: as many as the
  // quotients are, or as the numbers of the factor where those are fewer, so
  // no more than about twice the square root of what is divided.
  [[nodiscard]] auto AllowedBy(
      const Product& product, std::size_t from, std::size_t to) const
      -> std::optional<std::vector<Allowed>> {
    const std::size_t of = product.factors.front().value == from ? 0 : 1;
    const auto factor_at = [&](std::size_t at) -> MovingNumber {
      return {
          .at_zero = product.constants.at(at),
          .slope = product.factors.at(at).coefficient};
    };
    const MovingNumber factor = factor_at(of);
    const MovingNumber other = factor_at(1 - of);
    const IntegerRange whole = Bounds(values_[from].integers);
    const IntegerRange reach = Bounds(values_[to].integers);
    const auto largest = [](const MovingNumber& number,
                            const IntegerRange& over) {
      return std::max(
          Magnitude(number.At(over.low)), Magnitude(number.At(over.high)));
    };
    const Integer largest_factor = largest(factor, whole);
    const Integer largest_other = largest(other, reach);

    std::vector<Integer> cuts{whole.low, whole.high + 1};
    for (const IntegerRange& range : product.products) {
      // Rounded up is one more than one less divided and rounded down, and
      // below zero it is the other way around.
      for (const Integer divided :
           {range.low > 0 ? range.low - 1 : -range.low,
            range.high < 0 ? -range.high - 1 : range.high}) {
        // Quotients past what the other factor can be allow it the same: any
        // number it is or none, as a factor of zero does.
        Integer size = (divided / (largest_other + 1)) + 1;
        while (size <= largest_factor) {
          if (!Spend(1)) {
            return std::nullopt;
          }
          // Where the factor starts or ceases to be `size` or more away from
          // zero, above it or below.
          for (const Integer end : {size, 1 - size}) {
            const Integer at = factor.Crossing(end);
            if (whole.low < at && at <= whole.high) {
              cuts.push_back(at);
            }
          }
          if (size > divided) {
            break;
          }
          size = (divided / (divided / size)) + 1;
        }
      }
    }
    std::vector<Allowed> out;
    for (const IntegerRange& numbers : RangesBetween(std::move(cuts))) {
      if (!Spend(1 + product.products.size())) {
        return std::nullopt;
      }
      const Integer by = factor.At(numbers.low);
      std::vector<IntegerRange> allowed;
      if (by != 0) {
        allowed = QuotientsOf(
            QuotientsOf(product.products, 0, by), other.at_zero, other.slope);
      } else if (Holds(product.products, 0)) {
        allowed = {reach};
      }
      out.push_back({.where = {numbers}, .windows = WindowsOf(allowed)});
    }
    return out;
  }

  // Where `to` may lie among `integers` for each number of `from`, by ranges of
  // those numbers over which the same windows say it, those that leave it
  // nothing left out; none where `to` counts more than once or the budget does
  // not allow it. A range ends where a relation starts to say another thing of
  // `from`, or where an edge of what one allows passes one of another's.
  [[nodiscard]] auto WindowsFrom(
      const Tie& tie, std::size_t from, std::size_t to,
      std::span<const IntegerRange> integers) const
      -> std::optional<std::vector<WindowsOver>> {
    if (!CountsOnce(tie, from, to)) {
      return std::nullopt;
    }
    const IntegerRange whole = Bounds(values_[from].integers);
    std::vector<std::vector<Allowed>> each{
        {{.where = {whole}, .windows = WindowsOf(integers)}}};
    for (const Relation& relation : tie.relations) {
      each.push_back(AllowedBy(relation, from, to));
    }
    for (const Product& product : tie.products) {
      auto allowed = AllowedBy(product, from, to);
      if (!allowed.has_value()) {
        return std::nullopt;
      }
      each.push_back(*std::move(allowed));
    }

    std::vector<Integer> cuts{whole.low, whole.high + 1};
    const auto cut = [&](Integer at) {
      if (whole.low < at && at <= whole.high) {
        cuts.push_back(at);
      }
    };
    // Where it starts or ceases to hold that `a` is no more than `b`.
    const auto cut_between = [&](const MovingNumber& a, const MovingNumber& b) {
      const MovingNumber more{
          .at_zero = b.at_zero - a.at_zero, .slope = b.slope - a.slope};
      cut(more.Crossing(0));
    };
    // All that one thing allows moves alike.
    const auto slope_of = [](const Allowed& allowed) {
      return allowed.windows.empty() ? 0 : allowed.windows.front().low.slope;
    };
    for (std::size_t i = 0; i < each.size(); ++i) {
      for (const Allowed& allowed : each[i]) {
        for (const auto& [low, high] : allowed.where) {
          cut(low);
          cut(high + 1);
        }
        for (const Allowed& other :
             each | std::views::drop(i + 1) | std::views::join) {
          // Edges that move alike never pass each other.
          if (slope_of(allowed) == slope_of(other)) {
            continue;
          }
          if (!Spend(allowed.windows.size() * other.windows.size())) {
            return std::nullopt;
          }
          for (const Window& a : allowed.windows) {
            for (const Window& b : other.windows) {
              cut_between(a.low, b.low);
              cut_between(a.high, b.high);
              cut_between(a.low, b.high);
              cut_between(b.low, a.high);
            }
          }
        }
      }
    }

    // What each allows, by the greatest number of each range that allows it.
    struct AllowedOver {
      Integer low = 0;
      const std::vector<Window>* windows = nullptr;
    };
    std::vector<std::map<Integer, AllowedOver>> by_number;
    for (const std::vector<Allowed>& by_one : each | std::views::drop(1)) {
      auto& ranges = by_number.emplace_back();
      for (const Allowed& allowed : by_one) {
        for (const auto& [low, high] : allowed.where) {
          ranges.emplace(
              high, AllowedOver{.low = low, .windows = &allowed.windows});
        }
      }
    }
    std::vector<WindowsOver> out;
    for (const IntegerRange& numbers : RangesBetween(std::move(cuts))) {
      std::vector<Window> windows = each.front().front().windows;
      for (const auto& ranges : by_number) {
        if (!Spend(1 + windows.size())) {
          return std::nullopt;
        }
        const auto allowed = ranges.lower_bound(numbers.low);
        windows =
            allowed == ranges.end() || allowed->second.low > numbers.low
                ? std::vector<Window>{}
                : Intersection(windows, *allowed->second.windows, numbers.low);
      }
      if (windows.empty()) {
        continue;
      }
      if (!out.empty() && out.back().numbers.high + 1 == numbers.low &&
          out.back().windows == windows) {
        out.back().numbers.high = numbers.high;
        continue;
      }
      out.push_back({.numbers = numbers, .windows = std::move(windows)});
    }
    return out;
  }

  // Those of `numbers` for which every one of the steps `next` has ways, by
  // what each has there.
  [[nodiscard]] auto ProductsOf(
      const std::vector<IntegerRange>& numbers,
      std::span<const std::size_t> next) const
      -> std::vector<WaysByNumber::Product> {
    const IntegerRange whole = Bounds(numbers);
    std::vector<Integer> cuts{whole.low, whole.high + 1};
    for (const std::size_t step : next) {
      for (const WaysOver& over : out_.steps_[step].ways) {
        for (const Integer at : {over.numbers.low, over.numbers.high + 1}) {
          if (whole.low < at && at <= whole.high) {
            cuts.push_back(at);
          }
        }
      }
    }
    std::vector<WaysByNumber::Product> products;
    for (const IntegerRange& range : RangesBetween(std::move(cuts))) {
      WaysByNumber::Product product{
          .numbers = Intersection(numbers, {range}), .factors = {}};
      for (const std::size_t step : next) {
        product.factors.push_back(out_.steps_[step].WaysAt(range.low));
      }
      if (!product.numbers.empty() &&
          !std::ranges::contains(product.factors, nullptr)) {
        products.push_back(std::move(product));
      }
    }
    return products;
  }
  // What has at each of `numbers` the product of what the steps `next` have
  // there; none where the budget does not allow it.
  auto AddFunction(
      const std::vector<IntegerRange>& numbers,
      std::span<const std::size_t> next, Integer stride)
      -> const WaysByNumber* {
    return Keep(WaysByNumber::Of(ProductsOf(numbers, next), stride, *budget_));
  }
  auto Keep(std::optional<WaysByNumber> function) -> const WaysByNumber* {
    if (!function.has_value()) {
      return nullptr;
    }
    out_.functions_.push_back(*std::move(function));
    return &out_.functions_.back();
  }
  auto AddStep(Step step) -> std::size_t {
    out_.steps_.push_back(std::move(step));
    return out_.steps_.size() - 1;
  }
  // Adds the step that draws the number of the value at `place` itself, as
  // `windows` have it of the number that decides it; false where the budget
  // does not allow it.
  auto AddStepOf(std::size_t place, std::span<WindowsOver> windows)
      -> std::optional<std::size_t> {
    const Value& value = values_[place];
    const WaysByNumber* const of =
        AddFunction(value.integers, steps_of_[place], 1);
    if (of == nullptr) {
      return std::nullopt;
    }
    Step step{
        .ways = {},
        .leaf = value.leaf,
        .width = value.width,
        .number = NumberItself{},
        .next = steps_of_[place],
        .of_value = {}};
    for (WindowsOver& over : windows) {
      step.ways.push_back(
          {.numbers = over.numbers,
           .ways = {.of = of, .windows = std::move(over.windows)}});
    }
    return AddStep(std::move(step));
  }

  // Adds the steps that draw what the ties of `layout` lead to, from the far
  // ends in; false where the budget does not allow it.
  auto AddTies(const Layout& layout) -> bool {
    return std::ranges::all_of(
        layout.placed | std::views::reverse, [&](const Placed& placed) {
          return IsPair(ties_[placed.tie]) ? AddPair(placed) : AddSum(placed);
        });
  }

  // Adds the steps the value at `place` leads to, which something else draws,
  // their ties marked in `built`; false where those are marked already, they
  // make no tree, or the budget does not allow it.
  auto AddPast(std::size_t place, std::vector<bool>& built) -> bool {
    const Value& value = values_[place];
    if (value.ties.empty()) {
      return true;
    }
    if (built[value.ties.front()] ||
        !TiedTo(value.ties.front(), built).has_value()) {
      return false;
    }
    Layout start{.placed = {}, .root = place};
    AddTiesOf(place, std::nullopt, start.placed);
    const auto layout =
        LayoutFrom(std::move(start), std::numeric_limits<std::size_t>::max());
    return layout.has_value() && AddTies(*layout);
  }

  // Adds the value given with the steps it leads to, their ties marked in
  // `built`; false where they make no tree or the budget does not allow it.
  auto AddGiven(std::size_t place, std::vector<bool>& built) -> bool {
    if (!AddPast(place, built)) {
      return false;
    }
    for (const WaysByNumber::Product& product :
         ProductsOf(values_[place].integers, steps_of_[place])) {
      std::ranges::copy(
          product.numbers, std::back_inserter(out_.given_.numbers));
    }
    out_.given_.next = steps_of_[place];
    return true;
  }

  // Adds the values that must all differ, each with the steps it leads to,
  // whose ties are marked in `built`; false where two of them lead to each
  // other, or the budget does not allow it.
  auto AddDiffering(std::vector<bool>& built) -> bool {
    std::vector<WaysToDiffer::NumbersByWays> each;
    std::vector<Differing::Value> values;
    for (const std::size_t place : differing_) {
      const Value& value = values_[place];
      if (!AddPast(place, built)) {
        return false;
      }
      auto numbers = NumbersByWaysOf(place);
      if (!numbers.has_value()) {
        return false;
      }
      each.push_back(*std::move(numbers));
      values.push_back(
          {.leaf = value.leaf,
           .width = value.width,
           .is_signed = value.is_signed.value_or(false),
           .next = steps_of_[place]});
    }
    auto ways = WaysToDiffer::Of(each, *budget_);
    if (!ways.has_value()) {
      return false;
    }
    out_.count_ = out_.count_ * ways->Count();
    out_.differing_ =
        Differing{.ways = *std::move(ways), .values = std::move(values)};
    return true;
  }

  // The numbers of the value at `place` by the ways all it leads to has for
  // each; none where the budget does not allow it. Where what it leads to has
  // the same windows for a range of them, one of the range is asked about.
  [[nodiscard]] auto NumbersByWaysOf(std::size_t place) const
      -> std::optional<WaysToDiffer::NumbersByWays> {
    const Value& value = values_[place];
    std::map<Natural, std::vector<IntegerRange>> by_ways;
    for (const WaysByNumber::Product& product :
         ProductsOf(value.integers, steps_of_[place])) {
      std::size_t words = 1;
      bool alike = true;
      for (const WaysInWindows* const factor : product.factors) {
        words += 1 + factor->Most().Words().size();
        alike = alike &&
                std::ranges::all_of(factor->windows, [](const Window& window) {
                  return window.low.slope == 0 && window.high.slope == 0;
                });
      }
      for (const IntegerRange& range : product.numbers) {
        const Integer count = alike ? 1 : range.high - range.low + 1;
        const Integer allowed = budget_->read / words;
        if (count > allowed ||
            !Spend(static_cast<std::size_t>(count) * words)) {
          return std::nullopt;
        }
        std::vector<Natural> ways(static_cast<std::size_t>(count), Natural{1});
        for (const WaysInWindows* const factor : product.factors) {
          const auto of_factor = factor->AtEach(
              {.low = range.low, .high = range.low + count - 1}, budget_->read);
          if (!of_factor.has_value()) {
            return std::nullopt;
          }
          std::ranges::transform(
              ways, *of_factor, ways.begin(), std::multiplies{});
        }
        for (Integer i = 0; i < count; ++i) {
          const Natural& of_number = ways[static_cast<std::size_t>(i)];
          if (!of_number.IsZero()) {
            by_ways[of_number].push_back(
                alike ? range
                      : IntegerRange{
                            .low = range.low + i, .high = range.low + i});
          }
        }
      }
    }
    WaysToDiffer::NumbersByWays out;
    for (const auto& [ways, integers] : by_ways) {
      out.emplace(ways, NumbersOf(integers, value.width));
    }
    return out;
  }

  // Adds the step that draws the value every other is reached from.
  auto AddRoot(std::size_t place) -> bool {
    std::array windows{WindowsOver{
        .numbers = {},
        .windows = {WindowOf(Bounds(values_[place].integers), 0)}}};
    const auto step = AddStepOf(place, windows);
    if (step.has_value()) {
      BeginTreeAt(*step);
    }
    return step.has_value();
  }

  // Makes `step`, which is whole, the first of a tree.
  void BeginTreeAt(std::size_t step) {
    const WaysInWindows* const at_zero = out_.steps_[step].WaysAt(0);
    Natural ways = at_zero == nullptr ? Natural{} : at_zero->At(0);
    out_.count_ = out_.count_ * ways;
    out_.roots_.push_back({.step = step, .ways = std::move(ways)});
  }

  // Adds the step that draws one of two values, the other one deciding it.
  auto AddPair(const Placed& placed) -> bool {
    const Tie& tie = ties_[placed.tie];
    const std::size_t to = tie.OtherThan(*placed.from);
    auto windows = WindowsFrom(
        tie, *placed.from, to, std::array{Bounds(values_[to].integers)});
    const auto step =
        windows.has_value() ? AddStepOf(to, *windows) : std::nullopt;
    if (step.has_value()) {
      steps_of_[*placed.from].push_back(*step);
    }
    return step.has_value();
  }

  // Adds the steps that draw the values of a relation but for the one it is
  // reached by, the last of them first, each step's ways being by what the
  // values drawn before it come to.
  auto AddSum(const Placed& placed) -> bool {
    const Relation& relation = ties_[placed.tie].relations.front();
    std::vector<Part> each;
    const Term* from = nullptr;
    const Term* counted_from = nullptr;
    for (const Term& term : relation.addends) {
      if (term.value == placed.from) {
        from = &term;
      } else if (
          counted_from == nullptr && LeadsOn(term) &&
          Magnitude(term.coefficient) == 1) {
        counted_from = &term;
      } else {
        each.push_back(PartOf(term));
      }
    }
    // A sum is a polynomial of what is left of it over fewer numbers the
    // further apart the numbers it is of lie, so the furthest apart come first.
    std::ranges::stable_sort(each, std::ranges::greater{}, &Part::apart);
    // One whose numbers lie side by side and reach as far as all else together
    // comes before them: it makes up whatever the others come to, as an address
    // does what a row and a place in it come to, so that is one way each.
    const std::vector<IntegerRange> at_first =
        from == nullptr ? std::vector<IntegerRange>(1) : AddedBy(*from);
    Integer reach = at_first.back().high - at_first.front().low;
    for (const Part& part : each) {
      reach += part.Reach();
    }
    const auto widest = std::ranges::find_if(each, [&](const Part& part) {
      return part.apart == 1 && part.windows.size() == 1 && !part.leads_on &&
             part.Reach() >= reach - part.Reach();
    });
    if (widest != each.end()) {
      std::rotate(each.begin(), widest, std::next(widest));
    }
    // Those with ways of their own are drawn before the others, since each
    // takes a table over what those drawn before it come to.
    std::ranges::stable_partition(
        each, [](const Part& part) { return !part.leads_on; });
    // What each may add with all those before it here, which are drawn after
    // it.
    std::vector<IntegerRange> to_add{
        counted_from == nullptr ? IntegerRange{}
                                : Bounds(AddedBy(*counted_from))};
    for (const Part& part : each) {
      const IntegerRange more = Bounds(AddedBy(*part.term));
      to_add.push_back(
          {.low = to_add.back().low + more.low,
           .high = to_add.back().high + more.high});
    }
    // What each may come to with those after it here and the value the relation
    // is reached by, and at the end what that value alone may, as far as what
    // is left to add still makes it one of the sums.
    const IntegerRange sums = Bounds(relation.sums);
    std::vector<std::vector<IntegerRange>> come_to(each.size() + 1);
    for (std::size_t i = come_to.size(); i-- > 0;) {
      come_to[i] = i == each.size()
                       ? at_first
                       : SumsOfBoth(come_to[i + 1], AddedBy(*each[i].term));
      auto fits = Intersection(
          come_to[i], {{.low = sums.low - to_add[i].high,
                        .high = sums.high - to_add[i].low}});
      // Where none does, that is what is counted.
      if (!fits.empty()) {
        come_to[i] = std::move(fits);
      }
    }
    std::vector<std::size_t> last;
    if (counted_from != nullptr) {
      std::array windows{
          WindowsOver{.numbers = Bounds(come_to.front()), .windows = {}}};
      for (const IntegerRange& sum :
           TimesEach(relation.sums, counted_from->coefficient)) {
        windows.front().windows.push_back(
            WindowOf(sum, -counted_from->coefficient));
      }
      const auto step = AddStepOf(counted_from->value, windows);
      if (!step.has_value()) {
        return false;
      }
      last = {*step};
    }
    // What the step added last has, where that is a table.
    const WaysByNumber* table = nullptr;
    for (std::size_t i = 0; i < each.size(); ++i) {
      Part& part = each[i];
      const IntegerRange decided_by = Bounds(come_to[i + 1]);
      const Value& value = values_[part.term->value];
      const WaysByNumber* of =
          table != nullptr ? table
                           : AddFunction(
                                 last.empty() ? relation.sums : come_to[i],
                                 last, part.apart);
      if (of == nullptr) {
        return false;
      }
      Step step{
          .ways = {},
          .leaf = value.leaf,
          .width = value.width,
          .number = std::move(part.number),
          .next = std::move(last),
          .of_value = {}};
      if (part.leads_on) {
        step.of_value = steps_of_[part.term->value];
        const WaysByNumber* const own =
            AddFunction(value.integers, step.of_value, 1);
        if (own == nullptr) {
          return false;
        }
        const WaysOfSum sum{
            .each = own, .rest = of, .times = part.term->coefficient};
        table = Keep(WaysByNumber::Of(sum, decided_by, *budget_));
        if (table == nullptr) {
          return false;
        }
        of = table;
        step.number = sum;
        part.windows = {WindowOf({}, 1)};
      }
      step.ways.push_back(
          {.numbers = decided_by,
           .ways = {.of = of, .windows = std::move(part.windows)}});
      last = {AddStep(std::move(step))};
    }
    // The step drawn first is decided by the value the relation is reached by
    // and not by what that adds.
    WaysOver& first = out_.steps_.back().ways.front();
    first.numbers = from == nullptr ? IntegerRange{}
                                    : Bounds(values_[from->value].integers);
    const Integer slope = from == nullptr ? 0 : from->coefficient;
    for (Window& window : first.ways.windows) {
      window.low.slope *= slope;
      window.high.slope *= slope;
    }
    if (from == nullptr) {
      BeginTreeAt(last.front());
    } else {
      steps_of_[from->value].push_back(last.front());
    }
    return true;
  }

  [[nodiscard]] auto PartOf(const Term& term) const -> Part {
    const Value& value = values_[term.value];
    Part part{
        .term = &term,
        .apart = 1,
        .windows = {},
        .number = DifferenceOver{.coefficient = term.coefficient},
        .leads_on = LeadsOn(term)};
    if (part.leads_on) {
      part.windows = {
          WindowOf(Times(Bounds(value.integers), term.coefficient), 1)};
      return part;
    }
    if (!term.among.has_value()) {
      auto [apart, ranges] = ProgressionsOf(value.integers);
      part.apart = apart * Magnitude(term.coefficient);
      for (const IntegerRange& range :
           TimesEach(std::move(ranges), term.coefficient)) {
        part.windows.push_back(WindowOf(range, 1));
      }
      return part;
    }
    std::vector<ValueSet> numbers;
    const auto add = [&](ValueSet some, Integer adds) {
      // Another relation may have left it only numbers of the other kind.
      if (some.Empty()) {
        return;
      }
      Window window = WindowOf({.low = adds, .high = adds}, 1);
      window.times = some.Count();
      part.windows.push_back(std::move(window));
      numbers.push_back(std::move(some));
    };
    add(OthersOf(value, *term.among), 0);
    add(value.numbers & *term.among, term.coefficient);
    if (term.coefficient < 0) {
      std::ranges::reverse(part.windows);
      std::ranges::reverse(numbers);
    }
    part.number = AnyOf{.numbers = std::move(numbers)};
    return part;
  }

  // False once some relation is known that no values make hold.
  bool possible_ = true;
  std::vector<Value> values_;
  std::vector<Tie> ties_;
  // The places of the values that must all differ and lie in no line.
  std::vector<std::size_t> differing_;
  // The place of the value given, where there is one.
  std::optional<std::size_t> given_;
  CountingBudget* budget_;
  // By value, the first step of each tie reached by it.
  std::vector<std::vector<std::size_t>> steps_of_;
  RelationTree out_;
};

auto RelationTree::Step::WaysAt(Integer number) const -> const WaysInWindows* {
  const auto after = std::ranges::upper_bound(
      ways, number, {}, [](const WaysOver& over) { return over.numbers.low; });
  if (after == ways.begin() || std::prev(after)->numbers.high < number) {
    return nullptr;
  }
  return &std::prev(after)->ways;
}

auto RelationTree::Builder::Begin(
    const ConstraintTerms& terms, TermFacts& facts, const Component& component)
    -> bool {
  const DifferingValues differing = DifferingValuesOf(facts, component);
  // Values several relations tie are a tree only where each relation of other
  // values than those before ties one part to the rest, which their names tell
  // before what the relations say is read.
  std::set<std::vector<LeafId>> read_together;
  std::size_t ties = 0;
  for (std::size_t i = 0; i < component.relations.size(); ++i) {
    if (differing.only_differ[i]) {
      continue;
    }
    const std::vector<LeafId>& leaves =
        facts.ShapeOf(component.relations[i]).leaves;
    if (read_together.insert(leaves).second) {
      ties += leaves.size() - 1;
    }
    if (ties >= component.leaves.size()) {
      return false;
    }
  }
  return Read(terms, facts, component, differing) && LeaveAsked();
}

auto RelationTree::Of(
    const ConstraintTerms& terms, TermFacts& facts, const Component& component,
    const std::vector<bool>& asked, CountingBudget& budget)
    -> std::optional<RelationTree> {
  Builder builder(terms, component, asked, budget);
  if (!builder.Begin(terms, facts, component)) {
    return std::nullopt;
  }
  return std::move(builder).Build();
}

auto RelationTree::PastValue(
    const ConstraintTerms& terms, TermFacts& facts, const Component& component,
    std::size_t given, bool is_signed, CountingBudget& budget)
    -> std::optional<RelationTree> {
  Builder builder(
      terms, component, std::vector<bool>(component.leaves.size(), true),
      budget);
  builder.Give(given, is_signed);
  if (!builder.Begin(terms, facts, component)) {
    return std::nullopt;
  }
  return std::move(builder).Build();
}

auto RelationTree::OfSum(
    std::span<const Summand> values, std::vector<IntegerRange> sums,
    CountingBudget& budget) -> std::optional<RelationTree> {
  Builder builder(values, std::move(sums), budget);
  if (!builder.LeaveAsked()) {
    return std::nullopt;
  }
  return std::move(builder).Build();
}

auto RelationTree::WaysPast(Integer number) const -> Natural {
  Natural ways = count_;
  for (const std::size_t step : given_.next) {
    const WaysInWindows* const at = steps_[step].WaysAt(number);
    ways = ways * (at == nullptr ? Natural{} : at->At(number));
  }
  return ways;
}

auto RelationTree::MostWaysPast(IntegerRange range) const -> Natural {
  Natural ways = count_;
  for (const std::size_t step : given_.next) {
    Natural most;
    const std::vector<WaysOver>& of_step = steps_[step].ways;
    for (auto over = std::ranges::lower_bound(
             of_step, range.low, {},
             [](const WaysOver& of) { return of.numbers.high; });
         over != of_step.end() && over->numbers.low <= range.high; ++over) {
      most = std::max(
          most, over->ways.MostOver(
                    {.low = std::max(range.low, over->numbers.low),
                     .high = std::min(range.high, over->numbers.high)}));
    }
    ways = ways * most;
  }
  return ways;
}

auto RelationTree::Draw(
    DrawRng& rng, std::vector<std::pair<LeafId, std::uint64_t>>& drawn) const
    -> std::size_t {
  return DrawWith({}, rng, drawn);
}

auto RelationTree::DrawPast(
    Integer number, DrawRng& rng,
    std::vector<std::pair<LeafId, std::uint64_t>>& drawn) const -> std::size_t {
  std::vector<Decided> open;
  for (const std::size_t next : given_.next) {
    open.emplace_back(next, number);
  }
  return DrawWith(std::move(open), rng, drawn);
}

auto RelationTree::DrawWith(
    std::vector<Decided> open, DrawRng& rng,
    std::vector<std::pair<LeafId, std::uint64_t>>& drawn) const -> std::size_t {
  std::size_t words = 0;
  for (const auto& [leaf, numbers] : free_) {
    drawn.emplace_back(leaf, numbers.Draw(rng));
  }
  const auto take = [&](const Step& step, Integer by, const WaysInWindows& from,
                        const Natural& ways) {
    const auto taken = from.Draw(by, ways, rng);
    Integer leads_to = taken.number;
    const std::uint64_t number = std::visit(
        Overloaded{
            [&](const NumberItself&) {
              return static_cast<std::uint64_t>(taken.number);
            },
            [&](const DifferenceOver& of) {
              const Integer moved = from.windows[taken.window].low.slope * by;
              return static_cast<std::uint64_t>(
                  (taken.number - moved) / of.coefficient);
            },
            [&](const AnyOf& of) { return of.numbers[taken.window].Draw(rng); },
            [&](const WaysOfSum& of) {
              const Integer own = of.Draw(taken.number, ways, rng, words);
              for (const std::size_t next : step.of_value) {
                open.emplace_back(next, own);
              }
              leads_to += of.times * own;
              return static_cast<std::uint64_t>(own);
            }},
        step.number);
    drawn.emplace_back(step.leaf, number & value::LowBits(step.width));
    for (const std::size_t next : step.next) {
      open.emplace_back(next, leads_to);
    }
  };
  for (const Root& root : roots_) {
    const Step& step = steps_[root.step];
    take(step, 0, *step.WaysAt(0), root.ways);
  }
  if (differing_.has_value()) {
    const std::vector<std::uint64_t> numbers =
        differing_->ways.Draw(rng, words);
    for (std::size_t i = 0; i < numbers.size(); ++i) {
      const Differing::Value& value = differing_->values[i];
      drawn.emplace_back(value.leaf, numbers[i]);
      const Integer integer =
          IntegersOf(ValueSet::Of(numbers[i]), value.width, value.is_signed)
              .integers.front()
              .low;
      for (const std::size_t next : value.next) {
        open.emplace_back(next, integer);
      }
    }
  }
  while (!open.empty()) {
    const auto [at, by] = open.back();
    open.pop_back();
    const Step& step = steps_[at];
    const WaysInWindows& from = *step.WaysAt(by);
    take(step, by, from, from.At(by));
  }
  return words;
}

auto RelationTree::HeldBytes() const -> std::size_t {
  std::size_t bytes = count_.HeldBytes() +
                      (given_.numbers.size() * sizeof(IntegerRange)) +
                      (given_.next.size() * sizeof(std::size_t));
  for (const Root& root : roots_) {
    bytes += sizeof(Root) + root.ways.HeldBytes();
  }
  for (const WaysByNumber& function : functions_) {
    bytes += sizeof(WaysByNumber) + function.HeldBytes();
  }
  for (const Step& step : steps_) {
    bytes += sizeof(Step) +
             ((step.next.size() + step.of_value.size()) * sizeof(std::size_t));
    for (const WaysOver& over : step.ways) {
      bytes += sizeof(WaysOver) + (over.ways.windows.size() * sizeof(Window));
    }
    if (const auto* sets = std::get_if<AnyOf>(&step.number)) {
      for (const ValueSet& numbers : sets->numbers) {
        bytes += sizeof(ValueSet) + numbers.HeldBytes();
      }
    }
  }
  if (differing_.has_value()) {
    bytes += differing_->ways.HeldBytes();
    for (const Differing::Value& value : differing_->values) {
      bytes += sizeof(value) + (value.next.size() * sizeof(std::size_t));
    }
  }
  for (const auto& [leaf, numbers] : free_) {
    bytes += sizeof(leaf) + sizeof(numbers) + numbers.HeldBytes();
  }
  return bytes;
}

}  // namespace lyra::runtime
