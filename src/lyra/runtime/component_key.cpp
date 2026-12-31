#include "lyra/runtime/component_key.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <limits>
#include <map>
#include <optional>
#include <ranges>
#include <span>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/constraint_component.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/equivalence_classes.hpp"
#include "lyra/runtime/term_facts.hpp"
#include "lyra/runtime/value_set.hpp"

namespace lyra::runtime {

namespace {

using Words = std::vector<std::uint64_t>;

// A sort of a component, as its key is worked out.
struct SortedValues {
  Sort sort;
  std::vector<LeafId> members;
  std::vector<const ValueSet*> domains;
  // The conditions on one of its values that tell its numbers apart otherwise
  // than by naming one.
  std::vector<TermId> conditions;
  std::vector<const ValueSet*> holding;
  std::vector<std::uint64_t> named;

  // Which values may be `number`, and which conditions it makes true.
  [[nodiscard]] auto DescriptionOf(std::uint64_t number) const -> Words {
    Words out;
    for (std::size_t i = 0; i < members.size(); ++i) {
      if (domains[i]->Contains(number)) {
        out.push_back(members[i].at);
      }
    }
    out.push_back(std::numeric_limits<std::uint64_t>::max());
    for (std::size_t i = 0; i < conditions.size(); ++i) {
      if (holding[i]->Contains(number)) {
        out.push_back(conditions[i].at);
      }
    }
    return out;
  }

  // Whether some value may be a number so described.
  static auto IsPossible(const Words& description) -> bool {
    return description.front() != std::numeric_limits<std::uint64_t>::max();
  }

  // The numbers no relation names, by their descriptions.
  [[nodiscard]] auto UnnamedNumbers() const -> std::map<Words, ValueSet> {
    constexpr std::uint64_t kGreatest =
        std::numeric_limits<std::uint64_t>::max();
    // The least number of each run no description changes within.
    std::vector<std::uint64_t> starts;
    const auto cut_around = [&](const ValueRange& range) {
      starts.push_back(range.low);
      if (range.high != kGreatest) {
        starts.push_back(range.high + 1);
      }
    };
    for (const std::vector<const ValueSet*>* sets : {&domains, &holding}) {
      for (const ValueSet* const set : *sets) {
        std::ranges::for_each(set->Ranges(), cut_around);
      }
    }
    for (const std::uint64_t number : named) {
      cut_around({.low = number, .high = number});
    }
    std::ranges::sort(starts);
    const auto repeated = std::ranges::unique(starts);
    starts.erase(repeated.begin(), repeated.end());
    std::map<Words, std::vector<ValueRange>> ranges;
    for (std::size_t i = 0; i < starts.size(); ++i) {
      if (std::ranges::binary_search(named, starts[i])) {
        continue;
      }
      Words description = DescriptionOf(starts[i]);
      if (IsPossible(description)) {
        ranges[std::move(description)].push_back(
            {.low = starts[i],
             .high = i + 1 < starts.size() ? starts[i + 1] - 1 : kGreatest});
      }
    }
    std::map<Words, ValueSet> out;
    for (auto& [description, of] : ranges) {
      out.emplace(description, ValueSet(std::move(of)));
    }
    return out;
  }
};

// The sorts of `component`, by their least values, and each value's, by its
// place.
struct Sorting {
  std::vector<SortedValues> sorts;
  std::vector<std::optional<std::size_t>> sort_at;
};

auto SortingOf(TermFacts& facts, const Component& component) -> Sorting {
  const auto count = static_cast<std::uint32_t>(component.leaves.size());
  const auto place_of = [&](LeafId leaf) {
    return static_cast<std::uint32_t>(component.PlaceOf(leaf));
  };
  EquivalenceClasses compared(count);
  std::vector<std::uint32_t> read_otherwise;
  for (const TermId relation : component.relations) {
    const RelationShape& shape = facts.ShapeOf(relation);
    for (const ComparedPair& pair : shape.pairs) {
      compared.Join(place_of(pair.a), place_of(pair.b));
    }
    for (const std::vector<LeafId>& leaves : shape.all_different) {
      for (const LeafId leaf : leaves) {
        compared.Join(place_of(leaves.front()), place_of(leaf));
      }
    }
    for (const LeafId leaf : shape.read_otherwise) {
      read_otherwise.push_back(place_of(leaf));
    }
  }
  std::vector<bool> is_sort(count, true);
  for (const std::uint32_t place : read_otherwise) {
    is_sort[compared.LeaderOf(place)] = false;
  }
  Sorting out;
  out.sort_at.resize(count);
  for (std::uint32_t place = 0; place < count; ++place) {
    const std::uint32_t leader = compared.LeaderOf(place);
    if (!is_sort[leader]) {
      continue;
    }
    if (leader == place) {
      out.sort_at[place] = out.sorts.size();
      out.sorts.push_back({});
      out.sorts.back().sort = Sort{component.leaves[place]};
    } else {
      out.sort_at[place] = out.sort_at[leader];
    }
    SortedValues& sort = out.sorts[*out.sort_at[place]];
    sort.members.push_back(component.leaves[place]);
    sort.domains.push_back(&component.domains[place]);
  }
  for (const TermId relation : component.relations) {
    const RelationShape& shape = facts.ShapeOf(relation);
    for (const ConditionOnOne& on_one : shape.kept_whole) {
      if (const auto at = out.sort_at[place_of(on_one.leaf)]) {
        out.sorts[*at].conditions.push_back(on_one.condition);
      }
    }
    for (const NamedNumber& named : shape.numbers) {
      if (const auto at = out.sort_at[place_of(named.leaf)]) {
        out.sorts[*at].named.push_back(named.number);
      }
    }
  }
  for (SortedValues& sort : out.sorts) {
    std::ranges::sort(sort.conditions, {}, &TermId::at);
    const auto same_conditions = std::ranges::unique(sort.conditions);
    sort.conditions.erase(same_conditions.begin(), same_conditions.end());
    for (const TermId condition : sort.conditions) {
      sort.holding.push_back(&*facts.NumbersWhere(condition));
    }
    std::ranges::sort(sort.named);
    const auto same_numbers = std::ranges::unique(sort.named);
    sort.named.erase(same_numbers.begin(), same_numbers.end());
  }
  return out;
}

// A relation as its form and, in turn, what stands in each place it names a
// number: one of a sort, by its place among all of them, or any other as
// itself.
struct NamingRelation {
  std::uint32_t form = 0;
  std::vector<std::pair<bool, std::uint64_t>> numbers;
};

// The named numbers some relations name together, and those relations.
struct NamedTogether {
  std::vector<std::uint32_t> numbers;
  std::vector<const NamingRelation*> relations;
  Words text;
};

// Every named number of `sorts`, one sort after another, and where each sort's
// start among them.
struct AllNamed {
  std::vector<NumbersInOrder::Named> numbers;
  std::vector<Words> descriptions;
  std::vector<std::size_t> start_of_sort;

  explicit AllNamed(std::span<const SortedValues> sorts) {
    for (const SortedValues& sort : sorts) {
      start_of_sort.push_back(numbers.size());
      for (const std::uint64_t number : sort.named) {
        numbers.push_back({.sort = sort.sort, .number = number});
        descriptions.push_back(sort.DescriptionOf(number));
      }
    }
  }
};

void AppendCounted(Words& words, const Words& part) {
  words.push_back(part.size());
  words.insert(words.end(), part.begin(), part.end());
}

// Orders the numbers of `together` by where each stands and not by what it is,
// so far as that tells them apart, and writes all of it with each number as its
// place among them.
void WriteText(NamedTogether& together, const AllNamed& all) {
  std::map<std::uint32_t, Words> stands;
  for (const std::uint32_t number : together.numbers) {
    Words& text = stands[number];
    text.push_back(all.numbers[number].sort.least.at);
    AppendCounted(text, all.descriptions[number]);
  }
  if (together.numbers.size() > 1) {
    std::map<std::uint32_t, std::vector<std::uint64_t>> places;
    for (const NamingRelation* const relation : together.relations) {
      for (std::size_t i = 0; i < relation->numbers.size(); ++i) {
        const auto& [of_sort, number] = relation->numbers[i];
        if (of_sort) {
          places[static_cast<std::uint32_t>(number)].push_back(
              (std::uint64_t{relation->form} << 32U) | i);
        }
      }
    }
    for (auto& [number, of] : places) {
      std::ranges::sort(of);
      AppendCounted(stands[number], of);
    }
    std::ranges::stable_sort(
        together.numbers, {}, [&](std::uint32_t number) -> const Words& {
          return stands.at(number);
        });
  }
  std::map<std::uint32_t, std::uint64_t> place_of;
  for (const std::uint32_t number : together.numbers) {
    place_of.emplace(number, place_of.size());
    AppendCounted(together.text, stands[number]);
  }
  std::vector<Words> relations;
  relations.reserve(together.relations.size());
  for (const NamingRelation* const relation : together.relations) {
    Words& text = relations.emplace_back();
    text.push_back(relation->form);
    for (const auto& [of_sort, number] : relation->numbers) {
      text.push_back(of_sort ? 1 : 0);
      text.push_back(
          of_sort ? place_of.at(static_cast<std::uint32_t>(number)) : number);
    }
  }
  std::ranges::sort(relations);
  for (const Words& text : relations) {
    AppendCounted(together.text, text);
  }
}

}  // namespace

auto NumbersInOrder::Renamed(
    Sort sort, std::uint64_t number, const NumbersInOrder& to) const
    -> std::uint64_t {
  for (std::size_t i = 0; i < named.size(); ++i) {
    if (named[i].sort == sort && named[i].number == number) {
      return to.named[i].number;
    }
  }
  for (std::size_t i = 0; i < alike.size(); ++i) {
    if (alike[i].sort == sort && alike[i].numbers.Contains(number)) {
      return to.alike[i].numbers.At(alike[i].numbers.PlaceOf(number));
    }
  }
  throw InternalError(
      "NumbersInOrder: a number no value of its sort may be -- please report "
      "this as a bug");
}

auto NumbersInOrder::HeldBytes() const -> std::size_t {
  std::size_t bytes = named.size() * sizeof(Named);
  for (const Alike& of : alike) {
    bytes += sizeof(Alike) + of.numbers.HeldBytes();
  }
  return bytes;
}

auto KeyOf(
    TermFacts& facts, const Component& component,
    const std::vector<bool>& asked) -> ComponentKey {
  const Sorting sorting = SortingOf(facts, component);
  ComponentKey key;
  key.sort_of.reserve(component.leaves.size());
  key.words.push_back(component.leaves.size());
  for (std::size_t place = 0; place < component.leaves.size(); ++place) {
    const auto at = sorting.sort_at[place];
    key.sort_of.push_back(at.transform(
        [&](std::size_t sort) { return sorting.sorts[sort].sort; }));
    key.words.push_back(component.leaves[place].at);
    key.words.push_back((asked[place] ? 2U : 0U) | (at.has_value() ? 1U : 0U));
    if (at.has_value()) {
      key.words.push_back(sorting.sorts[*at].sort.least.at);
      continue;
    }
    const auto ranges = component.domains[place].Ranges();
    key.words.push_back(ranges.size());
    for (const ValueRange& range : ranges) {
      key.words.push_back(range.low);
      key.words.push_back(range.high);
    }
  }
  for (const SortedValues& sort : sorting.sorts) {
    std::map<Words, ValueSet> unnamed = sort.UnnamedNumbers();
    key.words.push_back(unnamed.size());
    for (auto& [description, numbers] : unnamed) {
      AppendCounted(key.words, description);
      key.words.push_back(numbers.PlaceOf(numbers.Greatest()));
      key.numbers.alike.push_back(
          {.sort = sort.sort, .numbers = std::move(numbers)});
    }
  }

  const AllNamed all(sorting.sorts);
  EquivalenceClasses together(static_cast<std::uint32_t>(all.numbers.size()));
  std::vector<NamingRelation> relations;
  relations.reserve(component.relations.size());
  for (const TermId relation : component.relations) {
    const RelationShape& shape = facts.ShapeOf(relation);
    NamingRelation& naming = relations.emplace_back();
    naming.form = shape.form;
    std::optional<std::uint32_t> first;
    for (const NamedNumber& named : shape.numbers) {
      const auto at = sorting.sort_at[component.PlaceOf(named.leaf)];
      if (!at.has_value()) {
        naming.numbers.emplace_back(false, named.number);
        continue;
      }
      const std::vector<std::uint64_t>& of_sort = sorting.sorts[*at].named;
      const auto number = static_cast<std::uint32_t>(
          all.start_of_sort[*at] +
          static_cast<std::size_t>(
              std::ranges::lower_bound(of_sort, named.number) -
              of_sort.begin()));
      naming.numbers.emplace_back(true, number);
      if (!first.has_value()) {
        first = number;
      }
      together.Join(*first, number);
    }
  }
  std::map<std::uint32_t, NamedTogether> by_leader;
  for (std::uint32_t number = 0; number < all.numbers.size(); ++number) {
    by_leader[together.LeaderOf(number)].numbers.push_back(number);
  }
  std::vector<Words> naming_none;
  for (const NamingRelation& relation : relations) {
    const auto named = std::ranges::find(
        relation.numbers, true, &std::pair<bool, std::uint64_t>::first);
    if (named != relation.numbers.end()) {
      by_leader.at(together.LeaderOf(static_cast<std::uint32_t>(named->second)))
          .relations.push_back(&relation);
      continue;
    }
    Words& text = naming_none.emplace_back();
    text.push_back(relation.form);
    for (const auto& [of_sort, number] : relation.numbers) {
      text.push_back(number);
    }
  }
  std::ranges::sort(naming_none);
  key.words.push_back(naming_none.size());
  for (const Words& text : naming_none) {
    AppendCounted(key.words, text);
  }

  std::vector<NamedTogether> in_order;
  in_order.reserve(by_leader.size());
  for (NamedTogether& each : by_leader | std::views::values) {
    WriteText(each, all);
    in_order.push_back(std::move(each));
  }
  std::ranges::stable_sort(in_order, {}, &NamedTogether::text);
  for (std::size_t i = 0; i < in_order.size(); ++i) {
    const NamedTogether& each = in_order[i];
    if (i > 0 && in_order[i - 1].text == each.text) {
      ++key.runs.back().count;
    } else {
      key.runs.push_back(
          {.first = key.numbers.named.size(),
           .length = each.numbers.size(),
           .count = 1});
    }
    AppendCounted(key.words, each.text);
    for (const std::uint32_t number : each.numbers) {
      key.numbers.named.push_back(all.numbers[number]);
    }
  }
  return key;
}

}  // namespace lyra::runtime
