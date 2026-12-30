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
#include "lyra/runtime/integer_range.hpp"
#include "lyra/runtime/linear_relation.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/term_facts.hpp"
#include "lyra/runtime/value_set.hpp"
#include "lyra/runtime/ways_by_number.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::runtime {

namespace {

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

// From the least of `ranges`, which are in increasing order, to the greatest.
auto Bounds(std::span<const IntegerRange> ranges) -> IntegerRange {
  return {.low = ranges.front().low, .high = ranges.back().high};
}

// Whether `number` is in one of `ranges`, which are in increasing order.
auto Holds(std::span<const IntegerRange> ranges, Integer number) -> bool {
  const auto range =
      std::ranges::lower_bound(ranges, number, {}, &IntegerRange::high);
  return range != ranges.end() && range->low <= number;
}

// The integers that times `by` are one of `sums` less `added`.
auto QuotientsOf(std::span<const IntegerRange> sums, Integer added, Integer by)
    -> std::vector<IntegerRange> {
  std::vector<IntegerRange> out;
  for (const IntegerRange& sum : sums) {
    const IntegerRange divided =
        DividedBy({.low = sum.low - added, .high = sum.high - added}, by);
    if (divided.low <= divided.high) {
      out.push_back(divided);
    }
  }
  return MergedRanges(std::move(out));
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
           .ties = {}});
    }
  }

  // Takes in what every relation says; false where they are not what a tree is
  // made of.
  auto Read(
      const ConstraintTerms& terms, TermFacts& facts,
      const Component& component) -> bool {
    std::map<std::vector<std::size_t>, std::vector<Relation>> of_values;
    for (const TermId term : component.relations) {
      auto linear = LinearRelationOf(terms, facts, component, term);
      if (!linear.has_value()) {
        return false;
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
        } else {
          const bool is_signed = std::get<AsInteger>(addend.adds).is_signed;
          std::optional<bool>& read_so = values_[place].is_signed;
          if (read_so.value_or(is_signed) != is_signed) {
            return false;
          }
          read_so = is_signed;
        }
        places.push_back(place);
        relation.addends.push_back(std::move(read));
      }
      AddTo(of_values[std::move(places)], std::move(relation));
    }
    for (Value& value : values_) {
      value.integers = IntegersAs(value, value.numbers);
    }
    for (auto& [places, relations] : of_values) {
      if (places.size() == 2) {
        ties_.push_back({.relations = std::move(relations)});
        continue;
      }
      for (Relation& relation : relations) {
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
      if (!values_[value].asked && values_[value].ties.size() == 1) {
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
      return value.asked || value.ties.empty();
    });
  }

  // The tree of what is left; none where it is no tree or costs too much.
  auto Build() && -> std::optional<RelationTree> {
    if (!possible_) {
      out_.count_ = Natural{};
      return std::move(out_);
    }
    for (const Value& value : values_) {
      if (value.asked && value.ties.empty()) {
        out_.count_ = out_.count_ * value.numbers.Count();
        out_.free_.emplace_back(value.leaf, value.numbers);
      }
    }
    steps_of_.resize(values_.size());
    std::vector<bool> built(ties_.size(), false);
    for (std::size_t i = 0; i < ties_.size(); ++i) {
      if (built[i] || ties_[i].Terms().empty()) {
        continue;
      }
      const auto tied = TiedTo(i, built);
      const auto layout = tied.has_value() ? BestLayoutOf(*tied) : std::nullopt;
      if (!layout.has_value()) {
        return std::nullopt;
      }
      for (const Placed& placed : layout->placed | std::views::reverse) {
        if (!(IsPair(ties_[placed.tie]) ? AddPair(placed) : AddSum(placed))) {
          return std::nullopt;
        }
      }
      if (layout->root.has_value() && !AddRoot(*layout->root)) {
        return std::nullopt;
      }
      const WaysInWindows* const ways =
          out_.steps_[out_.roots_.back()].WaysAt(0);
      out_.count_ = out_.count_ * (ways == nullptr ? Natural{} : ways->At(0));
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
  // What ties some values: one relation, or all those of the same two.
  struct Tie {
    std::vector<Relation> relations;

    // The values, as its first relation adds them; none where it is settled.
    [[nodiscard]] auto Terms() const -> std::span<const Term> {
      return relations.empty() ? std::span<const Term>{}
                               : std::span(relations.front().addends);
    }
    // The other one of two values.
    [[nodiscard]] auto OtherThan(std::size_t value) const -> std::size_t {
      const std::span<const Term> terms = Terms();
      return terms.front().value == value ? terms.back().value
                                          : terms.front().value;
    }
  };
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
  // Whether something else ties it too.
  [[nodiscard]] auto LeadsOn(const Term& term) const -> bool {
    return values_[term.value].ties.size() > 1;
  }
  // Whether two values are tied by more than the sum of one relation tells:
  // several of them, or one that asks of a value others go on from only whether
  // it is among some numbers.
  [[nodiscard]] auto IsPair(const Tie& tie) const -> bool {
    return tie.Terms().size() == 2 &&
           (tie.relations.size() > 1 ||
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
    ties_[at].relations.clear();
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

    std::vector<WindowsOver> out;
    for (const IntegerRange& numbers : RangesBetween(std::move(cuts))) {
      std::vector<Window> windows = each.front().front().windows;
      for (const std::vector<Allowed>& by_one : each | std::views::drop(1)) {
        if (!Spend(1 + windows.size())) {
          return std::nullopt;
        }
        const auto allowed = std::ranges::find_if(
            by_one,
            [&](const Allowed& one) { return Holds(one.where, numbers.low); });
        windows = allowed == by_one.end()
                      ? std::vector<Window>{}
                      : Intersection(windows, allowed->windows, numbers.low);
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

  // What has at each of `numbers` the product of what the steps `next` have
  // there; none where the budget does not allow it.
  auto AddFunction(
      const std::vector<IntegerRange>& numbers,
      std::span<const std::size_t> next, Integer stride)
      -> const WaysByNumber* {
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
    return Keep(WaysByNumber::Of(products, stride, *budget_));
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

  // Adds the step that draws the value every other is reached from.
  auto AddRoot(std::size_t place) -> bool {
    std::array windows{WindowsOver{
        .numbers = {},
        .windows = {WindowOf(Bounds(values_[place].integers), 0)}}};
    const auto step = AddStepOf(place, windows);
    if (step.has_value()) {
      out_.roots_.push_back(*step);
    }
    return step.has_value();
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
    (from == nullptr ? out_.roots_ : steps_of_[from->value])
        .push_back(last.front());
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

auto RelationTree::Of(
    const ConstraintTerms& terms, TermFacts& facts, const Component& component,
    const std::vector<bool>& asked, CountingBudget& budget)
    -> std::optional<RelationTree> {
  // Values several relations tie are a tree only where each relation of other
  // values than those before ties one part to the rest, which their names tell
  // before what the relations say is read.
  std::set<std::vector<LeafId>> read_together;
  std::size_t ties = 0;
  for (const TermId relation : component.relations) {
    const std::vector<LeafId>& leaves = facts.ShapeOf(relation).leaves;
    if (read_together.insert(leaves).second) {
      ties += leaves.size() - 1;
    }
    if (ties >= component.leaves.size()) {
      return std::nullopt;
    }
  }
  Builder builder(terms, component, asked, budget);
  if (!builder.Read(terms, facts, component) || !builder.LeaveAsked()) {
    return std::nullopt;
  }
  return std::move(builder).Build();
}

auto RelationTree::Draw(
    DrawRng& rng, std::vector<std::pair<LeafId, std::uint64_t>>& drawn) const
    -> std::size_t {
  std::size_t words = 0;
  for (const auto& [leaf, numbers] : free_) {
    drawn.emplace_back(leaf, numbers.Draw(rng));
  }
  // The steps still to take and the number that decides each.
  std::vector<std::pair<std::size_t, Integer>> open;
  for (const std::size_t root : roots_) {
    open.emplace_back(root, 0);
  }
  while (!open.empty()) {
    const auto [at, by] = open.back();
    open.pop_back();
    const Step& step = steps_[at];
    const WaysInWindows& ways = *step.WaysAt(by);
    const auto taken = ways.Draw(by, rng);
    Integer leads_to = taken.number;
    const std::uint64_t number = std::visit(
        Overloaded{
            [&](const NumberItself&) {
              return static_cast<std::uint64_t>(taken.number);
            },
            [&](const DifferenceOver& of) {
              const Integer moved = ways.windows[taken.window].low.slope * by;
              return static_cast<std::uint64_t>(
                  (taken.number - moved) / of.coefficient);
            },
            [&](const AnyOf& of) { return of.numbers[taken.window].Draw(rng); },
            [&](const WaysOfSum& of) {
              const Integer own =
                  of.Draw(taken.number, ways.At(by), rng, words);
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
  }
  return words;
}

auto RelationTree::HeldBytes() const -> std::size_t {
  std::size_t bytes = count_.HeldBytes() + (roots_.size() * sizeof(roots_[0]));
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
  for (const auto& [leaf, numbers] : free_) {
    bytes += sizeof(leaf) + sizeof(numbers) + numbers.HeldBytes();
  }
  return bytes;
}

}  // namespace lyra::runtime
