#include "lyra/runtime/ways_to_differ.hpp"

#include <algorithm>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <map>
#include <optional>
#include <set>
#include <span>
#include <utility>
#include <vector>

#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/value_set.hpp"
#include "lyra/runtime/ways_by_number.hpp"

namespace lyra::runtime {

namespace {

constexpr std::uint32_t kWordBits = 64;

// `a` times `b`, or `most` where that is no less.
auto TimesUpTo(std::size_t a, std::size_t b, std::size_t most) -> std::size_t {
  return b != 0 && a >= most / b ? most : a * b;
}

}  // namespace

auto WaysToDiffer::Of(
    std::span<const NumbersByWays> values, CountingBudget& budget)
    -> std::optional<WaysToDiffer> {
  WaysToDiffer out;
  out.SortValues(values);
  out.SortNumbers(values);
  if (!out.LayOutWithin(values, budget)) {
    return std::nullopt;
  }
  out.CountLeft();
  return out;
}

void WaysToDiffer::SortValues(std::span<const NumbersByWays> values) {
  std::map<NumbersByWays, std::size_t> kinds;
  for (const NumbersByWays& value : values) {
    const auto [kind, is_new] = kinds.try_emplace(value, values_of_.size());
    if (is_new) {
      values_of_.push_back(0);
    }
    ++values_of_[kind->second];
    kind_of_.push_back(kind->second);
  }
}

void WaysToDiffer::SortNumbers(std::span<const NumbersByWays> values) {
  // By what the numbers of a range have for each kind of value.
  std::map<std::vector<Natural>, std::vector<ValueRange>> alike;
  struct OfKind {
    ValueRange range;
    const Natural* ways = nullptr;
  };
  std::vector<std::vector<OfKind>> of_kinds(values_of_.size());
  std::vector<std::uint64_t> starts;
  for (std::size_t i = 0; i < values.size(); ++i) {
    std::vector<OfKind>& of = of_kinds[kind_of_[i]];
    if (!of.empty()) {
      continue;
    }
    for (const auto& [ways, numbers] : values[i]) {
      for (const ValueRange& range : numbers.Ranges()) {
        of.push_back({.range = range, .ways = &ways});
        starts.push_back(range.low);
        // Past the greatest number of a word nothing starts.
        if (range.high + 1 != 0) {
          starts.push_back(range.high + 1);
        }
      }
    }
    std::ranges::sort(of, {}, [](const OfKind& one) { return one.range.low; });
  }
  std::ranges::sort(starts);
  const auto repeated = std::ranges::unique(starts);
  starts.erase(repeated.begin(), repeated.end());
  // Which range of each kind the numbers from a start on lie in or below.
  std::vector<std::size_t> at(of_kinds.size(), 0);
  for (std::size_t i = 0; i < starts.size(); ++i) {
    std::vector<Natural> ways(of_kinds.size());
    std::uint64_t last = 0;
    for (std::size_t kind = 0; kind < of_kinds.size(); ++kind) {
      const std::vector<OfKind>& of = of_kinds[kind];
      while (at[kind] < of.size() && of[at[kind]].range.high < starts[i]) {
        ++at[kind];
      }
      if (at[kind] < of.size() && of[at[kind]].range.low <= starts[i]) {
        ways[kind] = *of[at[kind]].ways;
        last =
            i + 1 < starts.size() ? starts[i + 1] - 1 : of[at[kind]].range.high;
      }
    }
    if (std::ranges::any_of(
            ways, [](const Natural& of) { return !of.IsZero(); })) {
      alike[std::move(ways)].push_back({.low = starts[i], .high = last});
    }
  }
  for (auto& [ways, ranges] : alike) {
    ValueSet numbers{std::move(ranges)};
    const std::uint64_t most = values.size();
    const std::uint64_t count = std::min(numbers.CountUpTo(most), most);
    numbers_.push_back(
        {.numbers = std::move(numbers),
         .most = static_cast<std::size_t>(count),
         .ways = ways});
  }
  std::ranges::stable_sort(numbers_, {}, &AlikeNumbers::most);
}

auto WaysToDiffer::LayOutWithin(
    std::span<const NumbersByWays> values, CountingBudget& budget) -> bool {
  std::uint32_t bits = 0;
  for (const NumbersByWays& value : values) {
    Natural ways;
    for (const auto& [of_each, numbers] : value) {
      ways = ways + (of_each * numbers.Count());
    }
    bits += ways.BitLength();
  }
  words_ = 1 + (bits / kWordBits);
  for (const std::size_t count : values_of_) {
    step_of_.push_back(states_);
    states_ = TimesUpTo(states_, count + 1, budget.read);
  }
  // The last of them are taken by all the values left, which chooses nothing.
  for (std::size_t place = 0; place + 1 < numbers_.size(); ++place) {
    most_chosen_ = std::max(most_chosen_, numbers_[place].most);
  }
  const std::size_t kept = WordsKept(budget.kept);
  if (kept >= budget.kept) {
    return false;
  }
  std::size_t read = 0;
  for (std::size_t place = 0; place < numbers_.size(); ++place) {
    // At the first of them every value lacks a number.
    const std::size_t states = place == 0 ? 1 : states_;
    // How many of each kind may take one, and in how many ways where there are
    // fewer numbers than kinds: none, or one of some kind, and so on.
    std::size_t of_each = 1;
    std::size_t of_all = 1;
    for (const std::size_t count : values_of_) {
      of_each = TimesUpTo(
          of_each, std::min(count, numbers_[place].most) + 1, budget.read);
    }
    for (std::size_t i = 0; i < numbers_[place].most && of_all < of_each; ++i) {
      of_all = TimesUpTo(of_all, values_of_.size() + 1, budget.read);
    }
    // All the values left take one of the last.
    const std::size_t takings =
        place + 1 == numbers_.size() ? 1 : std::min(of_each, of_all);
    // To give so many values another number each is worked out one value at a
    // time, on average over half of the words.
    read += TimesUpTo(
                TimesUpTo(states, takings, budget.read), words_, budget.read) +
            TimesUpTo(numbers_[place].most, words_ / 2, budget.read);
    if (read >= budget.read) {
      return false;
    }
  }
  budget.kept -= kept;
  budget.read -= read;
  return true;
}

auto WaysToDiffer::WordsKept(std::size_t most) const -> std::size_t {
  const std::size_t values = kind_of_.size();
  const std::size_t choices =
      TimesUpTo(values + 1, std::min(values / 2, most_chosen_) + 1, most);
  const std::size_t words_of_a_choice =
      1 + (std::min(values, most_chosen_ * std::bit_width(values)) / kWordBits);
  // At the first of the numbers every value lacks one, and past the last none.
  // In between a count is as long as the values that lack one are many, which
  // over all states is half of them.
  const std::size_t counts = TimesUpTo(states_, numbers_.size() + 1, most);
  const std::size_t between =
      TimesUpTo(states_, std::max<std::size_t>(numbers_.size(), 1) - 1, most);
  return TimesUpTo(choices, words_of_a_choice, most) + counts +
         TimesUpTo(between, words_ / 2, most) + words_;
}

auto WaysToDiffer::TakingsOf(const AlikeNumbers& of) const -> Takings {
  Takings out;
  for (std::size_t kind = 0; kind < values_of_.size(); ++kind) {
    std::vector<Natural>& ways = out.ways.emplace_back();
    ways.emplace_back(1);
    // A kind that has no way of taking one takes none.
    const std::size_t most =
        of.ways[kind].IsZero() ? 0 : std::min(values_of_[kind], of.most);
    for (std::size_t i = 0; i < most; ++i) {
      ways.push_back(ways.back() * of.ways[kind]);
    }
  }
  out.numbers.emplace_back(1);
  Natural left = of.numbers.Count();
  for (std::size_t i = 0; i < of.most; ++i) {
    out.numbers.push_back(out.numbers.back() * left);
    left = left - Natural{1};
  }
  return out;
}

template <class Visit>
void WaysToDiffer::ForEachTaking(
    std::size_t place, const Takings& takings,
    std::span<const std::size_t> missing, const Visit& visit) const {
  std::vector<std::size_t> taken(missing.size(), 0);
  std::size_t lacking = 0;
  for (const std::size_t count : missing) {
    lacking += count;
  }
  // Those after the last take none, so all the values left take one of these.
  const std::size_t fewest = place + 1 == numbers_.size() ? lacking : 0;
  // Those of kind `kind` and after it, `in_all` having taken one before them,
  // `lacking_after` being how many of these lack one.
  const std::function<bool(
      std::size_t, std::size_t, std::size_t, std::size_t, const Natural&)>
      take = [&](std::size_t kind, std::size_t in_all,
                 std::size_t lacking_after, std::size_t off,
                 const Natural& ways) {
        if (kind == missing.size()) {
          return visit(
              std::span<const std::size_t>(taken), off,
              ways * takings.numbers[in_all]);
        }
        const std::size_t after = lacking_after - missing[kind];
        const std::size_t most = std::min(
            {missing[kind], takings.ways[kind].size() - 1,
             numbers_[place].most - in_all});
        const std::size_t least =
            fewest > in_all + after ? fewest - in_all - after : 0;
        for (std::size_t i = least; i <= most; ++i) {
          taken[kind] = i;
          if (!take(
                  kind + 1, in_all + i, after, off + (i * step_of_[kind]),
                  ways * Choices(missing[kind], i) * takings.ways[kind][i])) {
            return false;
          }
        }
        return true;
      };
  take(0, 0, lacking, 0, Natural{1});
}

auto WaysToDiffer::Choices(std::size_t of, std::size_t some) const
    -> const Natural& {
  return choices_[of][std::min(some, of - some)];
}

void WaysToDiffer::CountLeft() {
  const std::size_t most = std::ranges::max(values_of_);
  choices_.resize(most + 1);
  for (std::size_t of = 0; of <= most; ++of) {
    std::vector<Natural>& row = choices_[of];
    row.emplace_back(1);
    for (std::size_t i = 1; i <= std::min(of / 2, most_chosen_); ++i) {
      row.push_back(Choices(of - 1, i - 1) + Choices(of - 1, i));
    }
  }

  left_.resize(numbers_.size() + 1);
  left_.back().resize(states_);
  left_.back().front() = Natural{1};
  // How many values the numbers from a place on can be given to, and before it.
  std::size_t from_here = 0;
  std::size_t before = 0;
  for (const AlikeNumbers& of : numbers_) {
    before += of.most;
  }
  for (std::size_t place = numbers_.size(); place-- > 0;) {
    from_here += numbers_[place].most;
    before -= numbers_[place].most;
    left_[place].resize(states_);
    const Takings takings = TakingsOf(numbers_[place]);
    std::vector<std::size_t> missing(values_of_.size(), 0);
    std::size_t lacking = 0;
    for (std::size_t state = 0; state < states_; ++state) {
      // A state so many lack a number in that those from here on do not do, or
      // so few that those before cannot have done, is never come to.
      if (lacking <= from_here && kind_of_.size() - lacking <= before) {
        Natural& ways = left_[place][state];
        ForEachTaking(
            place, takings, missing,
            [&](std::span<const std::size_t>, std::size_t off,
                const Natural& taking) {
              const Natural& after = left_[place + 1][state - off];
              if (!after.IsZero()) {
                ways = ways + (taking * after);
              }
              return true;
            });
      }
      for (std::size_t kind = 0; kind < missing.size(); ++kind) {
        if (missing[kind] < values_of_[kind]) {
          ++missing[kind];
          ++lacking;
          break;
        }
        lacking -= missing[kind];
        missing[kind] = 0;
      }
    }
  }
}

auto WaysToDiffer::Draw(DrawRng& rng, std::size_t& words) const
    -> std::vector<std::uint64_t> {
  // The values of each kind that lack a number, in an order each as likely as
  // any other, so that those that take one next are any of them.
  std::vector<std::vector<std::size_t>> lacking(values_of_.size());
  for (std::size_t value = 0; value < kind_of_.size(); ++value) {
    std::vector<std::size_t>& of = lacking[kind_of_[value]];
    of.push_back(value);
    std::swap(of.back(), of[DrawBelow(rng, of.size())]);
  }
  std::vector<std::uint64_t> out(kind_of_.size(), 0);
  std::vector<std::size_t> missing = values_of_;
  std::size_t state = states_ - 1;
  for (std::size_t place = 0; state != 0; ++place) {
    // All the values left take one of the last.
    std::vector<std::size_t> taken = missing;
    std::size_t off = state;
    if (place + 1 < numbers_.size()) {
      Natural rank = Natural::DrawBelow(rng, left_[place][state]);
      ForEachTaking(
          place, TakingsOf(numbers_[place]), missing,
          [&](std::span<const std::size_t> by_kind, std::size_t takes,
              const Natural& taking) {
            const Natural ways = taking * left_[place + 1][state - takes];
            words += 1 + ways.Words().size();
            if (rank < ways) {
              taken.assign(by_kind.begin(), by_kind.end());
              off = takes;
              return false;
            }
            rank = rank - ways;
            return true;
          });
    }
    state -= off;
    // Each of them another number, drawn again where one before has it.
    std::set<std::uint64_t> used;
    for (std::size_t kind = 0; kind < taken.size(); ++kind) {
      missing[kind] -= taken[kind];
      for (std::size_t i = 0; i < taken[kind]; ++i) {
        std::uint64_t number = numbers_[place].numbers.Draw(rng);
        while (!used.insert(number).second) {
          number = numbers_[place].numbers.Draw(rng);
        }
        out[lacking[kind].back()] = number;
        lacking[kind].pop_back();
      }
    }
  }
  return out;
}

auto WaysToDiffer::HeldBytes() const -> std::size_t {
  std::size_t bytes = (values_of_.size() + kind_of_.size() + step_of_.size()) *
                      sizeof(std::size_t);
  const auto add = [&](const std::vector<Natural>& counts) {
    bytes += sizeof(std::vector<Natural>);
    for (const Natural& count : counts) {
      bytes += count.HeldBytes();
    }
  };
  for (const AlikeNumbers& of : numbers_) {
    bytes += sizeof(of) + of.numbers.HeldBytes();
    add(of.ways);
  }
  std::ranges::for_each(choices_, add);
  std::ranges::for_each(left_, add);
  return bytes;
}

}  // namespace lyra::runtime
