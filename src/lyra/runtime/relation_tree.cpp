#include "lyra/runtime/relation_tree.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <iterator>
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

}  // namespace

class RelationTree::Builder {
 public:
  Builder(const Component& component, const std::vector<bool>& asked) {
    values_.reserve(component.leaves.size());
    for (std::size_t i = 0; i < component.leaves.size(); ++i) {
      values_.push_back(
          {.leaf = component.leaves[i],
           .width = 0,
           .asked = asked[i],
           .numbers = component.domains[i],
           .adds = {},
           .relations = {}});
    }
  }

  // Takes in what every relation says; false where they are not what a tree is
  // made of.
  auto Read(
      const ConstraintTerms& terms, TermFacts& facts,
      const Component& component) -> bool {
    for (const TermId relation : component.relations) {
      const auto linear = LinearRelationOf(terms, facts, component, relation);
      if (!linear.has_value()) {
        return false;
      }
      Relation read{.addends = {}, .sums = linear->sums};
      for (const Addend& addend : linear->addends) {
        const std::size_t place = component.PlaceOf(addend.leaf);
        Value& value = values_[place];
        if (value.adds.has_value() && *value.adds != addend.adds) {
          return false;
        }
        value.width = addend.width;
        value.adds = addend.adds;
        read.addends.push_back(
            {.value = place, .coefficient = addend.coefficient});
      }
      relations_.push_back(std::move(read));
    }
    JoinRelationsOfOneSum();
    for (std::size_t i = 0; i < relations_.size(); ++i) {
      for (const Term& term : relations_[i].addends) {
        values_[term.value].relations.push_back(i);
      }
    }
    // Whether a value is one of some numbers says too little of which it is for
    // another relation to go on from.
    return std::ranges::none_of(values_, [](const Value& value) {
      return value.relations.size() > 1 &&
             std::holds_alternative<AsMembership>(*value.adds);
    });
  }

  // Leaves only the values asked for, whatever makes another one possible being
  // asked of those beside it; false where one stands between several relations.
  auto LeaveAsked() -> bool {
    std::vector<std::size_t> open;
    const auto see = [&](std::size_t value) {
      if (!values_[value].asked && values_[value].relations.size() == 1) {
        open.push_back(value);
      }
    };
    for (std::size_t i = 0; i < values_.size(); ++i) {
      see(i);
    }
    for (std::size_t i = 0; i < relations_.size(); ++i) {
      if (const auto restricted = SettleRelation(i)) {
        see(*restricted);
      }
    }
    while (!open.empty()) {
      Value& value = values_[open.back()];
      const std::size_t place = open.back();
      open.pop_back();
      if (value.relations.empty()) {
        continue;
      }
      const std::size_t at = value.relations.front();
      Relation& relation = relations_[at];
      const auto term =
          std::ranges::find(relation.addends, place, &Term::value);
      auto sums =
          SumsWithout(relation.sums, IntegersOf(value), term->coefficient);
      if (!sums.has_value()) {
        return false;
      }
      relation.sums = *std::move(sums);
      relation.addends.erase(term);
      value.relations.clear();
      if (const auto restricted = SettleRelation(at)) {
        see(*restricted);
      }
    }
    return std::ranges::all_of(values_, [](const Value& value) {
      return value.asked || value.relations.empty();
    });
  }

  // The tree of what is left; none where it is no tree or costs too much.
  auto Build(CountingBudget& budget) && -> std::optional<RelationTree> {
    budget_ = &budget;
    if (!possible_) {
      out_.count_ = Natural{};
      return std::move(out_);
    }
    for (const Value& value : values_) {
      if (value.asked && value.relations.empty()) {
        out_.count_ = out_.count_ * value.numbers.Count();
        out_.free_.emplace_back(value.leaf, value.numbers);
      }
    }
    steps_of_.resize(values_.size());
    std::vector<bool> built(relations_.size(), false);
    for (std::size_t i = 0; i < relations_.size(); ++i) {
      if (built[i] || relations_[i].addends.empty()) {
        continue;
      }
      const auto tied = RelationsTiedTo(i, built);
      if (!tied.has_value()) {
        return std::nullopt;
      }
      std::optional<std::vector<Placed>> placed;
      for (const std::size_t root : *tied) {
        placed = PlacedFrom(root);
        if (placed.has_value()) {
          break;
        }
      }
      if (!placed.has_value()) {
        return std::nullopt;
      }
      for (const Placed& relation : *placed | std::views::reverse) {
        if (!AddSteps(relation)) {
          return std::nullopt;
        }
      }
      out_.count_ = out_.count_ * out_.steps_[out_.roots_.back()].ways.At(0);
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
    // What of it the relations that read it add; none where none does.
    std::optional<std::variant<AsInteger, AsMembership>> adds;
    std::vector<std::size_t> relations;
  };
  // A value of a sum, by its place, and what it is times.
  struct Term {
    std::size_t value = 0;
    Integer coefficient = 0;

    auto operator<=>(const Term&) const = default;
  };
  struct Relation {
    std::vector<Term> addends;
    std::vector<IntegerRange> sums;
  };
  // A relation and the value it is reached by from the root, none for the root.
  struct Placed {
    std::size_t relation = 0;
    std::optional<Term> from;
  };

  // A value that is drawn as part of a sum: what it adds, as windows on what is
  // left of the sum whose numbers lie `apart`, and how its number is read off
  // the one taken from them.
  struct Part {
    Term term;
    Integer apart = 1;
    std::vector<WaysInWindows::Window> windows;
    std::variant<NumberItself, DifferenceOver, AnyOf> number;

    // How far the most it adds lies from the least.
    [[nodiscard]] auto Reach() const -> Integer {
      return windows.back().range.high - windows.front().range.low;
    }
  };

  // The integers a value adds, each times nothing yet.
  static auto IntegersOf(const Value& value) -> std::vector<IntegerRange> {
    return std::visit(
        Overloaded{
            [](const AsInteger& of) { return of.integers; },
            [](const AsMembership&) {
              return std::vector<IntegerRange>{{.low = 0, .high = 1}};
            }},
        *value.adds);
  }
  // What it adds to a sum, and the numbers between two that are next to each
  // other before they are times anything, in increasing order.
  [[nodiscard]] auto AddedBy(const Term& term) const
      -> std::vector<IntegerRange> {
    return TimesEach(IntegersOf(values_[term.value]), term.coefficient);
  }
  // Whether another relation reads it too.
  [[nodiscard]] auto LeadsOn(const Term& term) const -> bool {
    return values_[term.value].relations.size() > 1;
  }

  // Has every sum be what all the relations of it allow.
  void JoinRelationsOfOneSum() {
    std::map<std::vector<Term>, std::vector<IntegerRange>> sums_of;
    for (Relation& relation : relations_) {
      const auto [at, is_new] =
          sums_of.try_emplace(std::move(relation.addends), relation.sums);
      if (!is_new) {
        at->second = Intersection(at->second, relation.sums);
      }
    }
    relations_.clear();
    for (auto& [addends, sums] : sums_of) {
      possible_ = possible_ && !sums.empty();
      relations_.push_back({.addends = addends, .sums = std::move(sums)});
    }
  }

  // Asks what a relation of one value or none says of that value alone, and
  // answers which it was.
  auto SettleRelation(std::size_t at) -> std::optional<std::size_t> {
    Relation& relation = relations_[at];
    if (relation.addends.empty()) {
      constexpr IntegerRange kZero{.low = 0, .high = 0};
      possible_ = possible_ && !Intersection(relation.sums, {kZero}).empty();
      return std::nullopt;
    }
    if (relation.addends.size() > 1) {
      return std::nullopt;
    }
    const auto [place, coefficient] = relation.addends.front();
    relation.addends.clear();
    Value& value = values_[place];
    std::erase(value.relations, at);
    std::vector<IntegerRange> allowed;
    for (const IntegerRange& sum : relation.sums) {
      const IntegerRange divided = DividedBy(sum, coefficient);
      if (divided.low <= divided.high) {
        allowed.push_back(divided);
      }
    }
    allowed = Intersection(MergedRanges(std::move(allowed)), IntegersOf(value));
    std::visit(
        Overloaded{
            [&](AsInteger& of) {
              of.integers = allowed;
              value.numbers = NumbersOf(allowed, value.width);
            },
            [&](const AsMembership& of) {
              value.numbers = ValueSet{};
              for (const auto& [low, high] : allowed) {
                value.numbers = value.numbers |
                                (low == 0 ? of.zeros : ValueSet{}) |
                                (high == 1 ? of.ones : ValueSet{});
              }
            }},
        *value.adds);
    possible_ = possible_ && !value.numbers.Empty();
    return place;
  }

  // The relations reached from `first` by the values they share, marked in
  // `reached`; none where one is reached two ways.
  auto RelationsTiedTo(std::size_t first, std::vector<bool>& reached) const
      -> std::optional<std::vector<std::size_t>> {
    std::vector<std::size_t> out{first};
    reached[first] = true;
    std::set<std::size_t> values;
    std::size_t reads = 0;
    for (std::size_t i = 0; i < out.size(); ++i) {
      for (const Term& term : relations_[out[i]].addends) {
        ++reads;
        values.insert(term.value);
        for (const std::size_t next : values_[term.value].relations) {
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

  // The relations tied to `root` as a tree from it out, each after the one it
  // is reached from; none where one of them leads on by more than one value, or
  // by one a sum leaves only some of the numbers beside each other of.
  [[nodiscard]] auto PlacedFrom(std::size_t root) const
      -> std::optional<std::vector<Placed>> {
    std::vector<Placed> out{{.relation = root, .from = std::nullopt}};
    for (std::size_t i = 0; i < out.size(); ++i) {
      const Placed placed = out[i];
      bool leads_on = false;
      for (const Term& term : relations_[placed.relation].addends) {
        if (term == placed.from || !LeadsOn(term)) {
          continue;
        }
        if (leads_on || Magnitude(term.coefficient) != 1) {
          return std::nullopt;
        }
        leads_on = true;
        for (const std::size_t next : values_[term.value].relations) {
          if (next != placed.relation) {
            const auto from = std::ranges::find(
                relations_[next].addends, term.value, &Term::value);
            out.push_back({.relation = next, .from = *from});
          }
        }
      }
    }
    return out;
  }

  // What has at each of `numbers` the product of what the steps `next` have
  // there; none where the budget does not allow it.
  auto AddFunction(
      std::span<const IntegerRange> numbers, std::span<const std::size_t> next,
      Integer stride) -> const WaysByNumber* {
    std::vector<WaysInWindows> factors;
    factors.reserve(next.size());
    for (const std::size_t step : next) {
      factors.push_back(out_.steps_[step].ways);
    }
    auto function = WaysByNumber::Of(numbers, factors, stride, *budget_);
    if (!function.has_value()) {
      return nullptr;
    }
    out_.functions_.push_back(*std::move(function));
    return &out_.functions_.back();
  }

  // Adds the steps that draw the values of a relation but for the one it is
  // reached by, the last of them first, each step's ways being by what the
  // values drawn before it come to.
  auto AddSteps(const Placed& placed) -> bool {
    const Relation& relation = relations_[placed.relation];
    std::vector<Part> each;
    std::optional<Term> leading_on;
    for (const Term& term : relation.addends) {
      if (term == placed.from) {
        continue;
      }
      if (LeadsOn(term)) {
        leading_on = term;
        continue;
      }
      each.push_back(PartOf(term));
    }
    // A sum is a polynomial of what is left of it over fewer numbers the
    // further apart the numbers it is of lie, so the furthest apart come first.
    std::ranges::stable_sort(each, std::ranges::greater{}, &Part::apart);
    // One whose numbers lie side by side and reach as far as all else together
    // comes before them: it makes up whatever the others come to, as an address
    // does what a row and a place in it come to, so that is one way each.
    Integer reach = 0;
    if (placed.from.has_value()) {
      const auto from = AddedBy(*placed.from);
      reach = from.back().high - from.front().low;
    }
    for (const Part& part : each) {
      reach += part.Reach();
    }
    const auto widest = std::ranges::find_if(each, [&](const Part& part) {
      return part.apart == 1 && part.windows.size() == 1 &&
             part.Reach() >= reach - part.Reach();
    });
    if (widest != each.end()) {
      std::rotate(each.begin(), widest, std::next(widest));
    }
    // What each and those after it here, which are drawn before it, may come to
    // together with the value the relation is reached by.
    std::vector<std::vector<IntegerRange>> come_to(each.size());
    std::vector<IntegerRange> before = placed.from.has_value()
                                           ? AddedBy(*placed.from)
                                           : std::vector<IntegerRange>(1);
    for (std::size_t i = each.size(); i-- > 0;) {
      come_to[i] = SumsOfBoth(before, AddedBy(each[i].term));
      before = come_to[i];
    }
    std::vector<std::size_t> last;
    if (leading_on.has_value()) {
      const std::size_t place = leading_on->value;
      const Value& value = values_[place];
      const WaysByNumber* const of =
          AddFunction(IntegersOf(value), steps_of_[place], 1);
      if (of == nullptr) {
        return false;
      }
      Step step{
          .ways = {.of = of, .windows = {}, .scale = -leading_on->coefficient},
          .leaf = value.leaf,
          .width = value.width,
          .number = NumberItself{},
          .next = steps_of_[place]};
      for (const IntegerRange& sum :
           TimesEach(relation.sums, leading_on->coefficient)) {
        step.ways.windows.push_back({.range = sum});
      }
      last = {out_.steps_.size()};
      out_.steps_.push_back(std::move(step));
    }
    for (std::size_t i = 0; i < each.size(); ++i) {
      Part& part = each[i];
      const WaysByNumber* const of = AddFunction(
          last.empty() ? relation.sums : come_to[i], last, part.apart);
      if (of == nullptr) {
        return false;
      }
      const Value& value = values_[part.term.value];
      Step step{
          .ways = {.of = of, .windows = std::move(part.windows), .scale = 1},
          .leaf = value.leaf,
          .width = value.width,
          .number = std::move(part.number),
          .next = std::move(last)};
      last = {out_.steps_.size()};
      out_.steps_.push_back(std::move(step));
    }
    out_.steps_.back().ways.scale *=
        placed.from.has_value() ? placed.from->coefficient : 0;
    (placed.from.has_value() ? steps_of_[placed.from->value] : out_.roots_)
        .push_back(last.front());
    return true;
  }

  [[nodiscard]] auto PartOf(const Term& term) const -> Part {
    return std::visit(
        Overloaded{
            [&](const AsInteger& adds) {
              auto [apart, ranges] = ProgressionsOf(adds.integers);
              Part part{
                  .term = term,
                  .apart = apart * Magnitude(term.coefficient),
                  .windows = {},
                  .number = DifferenceOver{.coefficient = term.coefficient}};
              for (const IntegerRange& range :
                   TimesEach(std::move(ranges), term.coefficient)) {
                part.windows.push_back({.range = range});
              }
              return part;
            },
            [&](const AsMembership& adds) {
              Part part{
                  .term = term,
                  .apart = 1,
                  .windows =
                      {{.range = {}, .times = adds.zeros.Count()},
                       {.range =
                            {.low = term.coefficient, .high = term.coefficient},
                        .times = adds.ones.Count()}},
                  .number = {}};
              std::vector<ValueSet> numbers{adds.zeros, adds.ones};
              if (term.coefficient < 0) {
                std::ranges::reverse(part.windows);
                std::ranges::reverse(numbers);
              }
              part.number = AnyOf{.numbers = std::move(numbers)};
              return part;
            }},
        *values_[term.value].adds);
  }

  // False once some relation is known that no values make hold.
  bool possible_ = true;
  std::vector<Value> values_;
  std::vector<Relation> relations_;
  CountingBudget* budget_ = nullptr;
  // By value, the first step of each relation reached by it.
  std::vector<std::vector<std::size_t>> steps_of_;
  RelationTree out_;
};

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
  Builder builder(component, asked);
  if (!builder.Read(terms, facts, component) || !builder.LeaveAsked()) {
    return std::nullopt;
  }
  return std::move(builder).Build(budget);
}

void RelationTree::Draw(
    DrawRng& rng, std::vector<std::pair<LeafId, std::uint64_t>>& drawn) const {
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
    const auto taken = step.ways.Draw(by, rng);
    const std::uint64_t number = std::visit(
        Overloaded{
            [&](const NumberItself&) {
              return static_cast<std::uint64_t>(taken.number);
            },
            [&](const DifferenceOver& of) {
              return static_cast<std::uint64_t>(
                  (taken.number - (step.ways.scale * by)) / of.coefficient);
            },
            [&](const AnyOf& of) {
              return of.numbers[taken.window].Draw(rng);
            }},
        step.number);
    drawn.emplace_back(step.leaf, number & value::LowBits(step.width));
    for (const std::size_t next : step.next) {
      open.emplace_back(next, taken.number);
    }
  }
}

auto RelationTree::HeldBytes() const -> std::size_t {
  std::size_t bytes = count_.HeldBytes() + (roots_.size() * sizeof(roots_[0]));
  for (const WaysByNumber& function : functions_) {
    bytes += sizeof(WaysByNumber) + function.HeldBytes();
  }
  for (const Step& step : steps_) {
    bytes += sizeof(Step) + (step.next.size() * sizeof(std::size_t)) +
             (step.ways.windows.size() * sizeof(WaysInWindows::Window));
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
