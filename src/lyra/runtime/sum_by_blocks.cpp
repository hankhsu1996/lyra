#include "lyra/runtime/sum_by_blocks.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <utility>
#include <vector>

#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/integer_range.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/relation_tree.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/value_set.hpp"
#include "lyra/runtime/ways_by_number.hpp"

namespace lyra::runtime {

namespace {

auto NumberBelow(DrawRng& rng, Integer bound) -> Integer {
  Integer number = 0;
  std::uint32_t shift = 0;
  const Natural drawn = Natural::DrawBelow(rng, NaturalOf(bound));
  for (const std::uint64_t word : drawn.Words()) {
    number += Integer{word} << shift;
    shift += 64;
  }
  return number;
}

}  // namespace

class SumByBlocks::Builder {
 public:
  Builder(
      std::span<const Summand> summands, const std::vector<IntegerRange>& sums,
      CountingBudget& budget)
      : budget_(&budget) {
    // What the sum is where every distance is zero, and the most they add.
    Integer least = 0;
    Integer most = 0;
    for (const auto& [last, times] : summands) {
      const IntegerRange added = Times({.low = 0, .high = last}, times);
      least += added.low;
      most += added.high - added.low;
      distances_.push_back(
          {.most = last,
           .times = times < 0 ? -times : times,
           .down_from = times < 0 ? std::optional(last) : std::nullopt,
           .size = 1});
    }
    sums_ =
        Intersection(QuotientsOf(sums, least, 1), {{.low = 0, .high = most}});
    if (sums_.empty()) {
      return;
    }
    // Seen from the end it lies nearer to, the sum is less.
    if (const auto [low, high] = Bounds(sums_); most - low < high) {
      sums_ = QuotientsOf(sums_, most, -1);
      for (Distance& distance : distances_) {
        distance.down_from = distance.down_from.has_value()
                                 ? std::nullopt
                                 : std::optional(distance.most);
      }
    }
    for (Distance& distance : distances_) {
      if (distance.times != 0) {
        distance.most =
            std::min(distance.most, sums_.back().high / distance.times);
      }
    }
  }

  auto Build() && -> std::optional<SumByBlocks> {
    constexpr Integer kFewestUnits = 64;
    if (sums_.empty()) {
      return std::nullopt;
    }
    // Smaller units miss the sum by less and take longer to count, which is
    // worth as much as the draws to come lose by missing it.
    std::optional<SumByBlocks> best;
    const Integer most = sums_.back().high;
    std::size_t worth = budget_->read;
    for (Integer units = kFewestUnits;; units *= 2) {
      const Integer unit = std::max<Integer>(most / units, 1);
      const std::size_t before = budget_->read;
      auto next = CountedBy(unit, worth);
      if (!next.has_value()) {
        break;
      }
      const std::size_t taken = before - budget_->read;
      const std::size_t held = next->HeldBytes() / sizeof(std::uint64_t);
      if (!best.has_value() || next->Count() < best->Count()) {
        best = std::move(next);
      }
      if (unit == 1 || best->Count().IsZero()) {
        break;
      }
      const TrialDraws trial = TryDraws(*best);
      if (trial.kept == trial.made) {
        break;
      }
      worth = LostByRounding(*best, trial);
      // Counted number by number none is missed, which is worth more still
      // where what else is asked of the values loses draws too. That takes and
      // keeps about as many times more as a unit has numbers, or where the
      // factors are alike no more than blocks do, which one try tells.
      const bool is_in_reach =
          Integer{taken} <= Integer{budget_->read} / unit &&
          Integer{held} <= Integer{budget_->kept} / unit;
      if (is_in_reach || units == kFewestUnits) {
        if (auto exact = CountedBy(1, is_in_reach ? budget_->read : taken)) {
          best = std::move(exact);
          break;
        }
      }
      // Half the unit takes about twice as long.
      if (taken * 2 > worth) {
        break;
      }
    }
    return best.has_value() && best->Count().IsZero() ? std::nullopt
                                                      : std::move(best);
  }

 private:
  // A few draws, how many of them are solutions, and how many are lists that
  // rounding let in.
  struct TrialDraws {
    std::size_t made = 16;
    std::size_t kept = 0;
    std::size_t let_in_by_rounding = 0;
  };

  auto TryDraws(const SumByBlocks& of) -> TrialDraws {
    DrawRng rng{RandomSeed{1}};
    TrialDraws trial;
    for (std::size_t i = 0; i < trial.made; ++i) {
      const OneDraw draw = of.DrawOnce(rng);
      trial.kept += draw.numbers.has_value() ? 1U : 0U;
      trial.let_in_by_rounding += draw.is_let_in_by_rounding ? 1U : 0U;
      budget_->read -= std::min(budget_->read, draw.words);
    }
    return trial;
  }

  // About how many words the draws of the solutions to come will take for lists
  // of `of` that rounding let in, as `trial` tells, and all that may still be
  // read where it holds no others.
  [[nodiscard]] auto LostByRounding(
      const SumByBlocks& of, const TrialDraws& trial) const -> std::size_t {
    // What drawing one value and checking it takes.
    constexpr std::size_t kWordsToAValue = 32;
    const std::size_t others = trial.made - trial.let_in_by_rounding;
    if (others == 0) {
      return budget_->read;
    }
    const double lost_to_one = static_cast<double>(trial.let_in_by_rounding) /
                               (static_cast<double>(others) * KeptOfOthers(of));
    return static_cast<std::size_t>(std::min(
        lost_to_one *
            static_cast<double>(
                kSolutionsToCome * kWordsToAValue * distances_.size()),
        static_cast<double>(budget_->read)));
  }

  // How many of the lists that rounding did not let in are solutions: all of
  // them, or where a number is left out, as often as one of its choices adds
  // what the others leave.
  [[nodiscard]] auto KeptOfOthers(const SumByBlocks& of) const -> double {
    if (!of.left_out_.has_value()) {
      return 1;
    }
    const auto& [place, choices] = *of.left_out_;
    Integer wanted = 0;
    for (const auto& [low, high] : sums_) {
      wanted += high - low + 1;
    }
    return static_cast<double>(wanted) /
           static_cast<double>(distances_[place].times * choices);
  }

  // Blocks of one distance, the whole units each adds, and the most that is
  // left of what a number adds past those.
  struct Blocks {
    Integer size = 1;
    Integer count = 1;
    Integer adds = 0;
    Integer rest = 0;
  };

  // Blocks of a few units each that lose little of them to rounding, and reach
  // little past the most `distance` may be.
  static auto BlocksOf(const Distance& distance, Integer unit) -> Blocks {
    constexpr Integer kMostUnits = 16;
    const Integer numbers = distance.most + 1;
    const auto of_size = [&](Integer size) -> Blocks {
      const Integer count = CeilingOf(numbers, size);
      const Integer adds = size * distance.times / unit;
      return {
          .size = size,
          .count = count,
          .adds = adds,
          .rest = (distance.times * (size - 1)) +
                  (((distance.times * size) - (adds * unit)) * (count - 1))};
    };
    const auto lost_by = [&](const Blocks& blocks) -> double {
      const double past = static_cast<double>(blocks.size * blocks.count) /
                          static_cast<double>(numbers);
      return blocks.count == 1
                 ? past
                 : past * static_cast<double>(blocks.size * distance.times) /
                       static_cast<double>(blocks.adds * unit);
    };
    Blocks best = of_size(numbers);
    // Blocks of more units make a sum of them longer to count, so they are to
    // lose noticeably less.
    constexpr double kNoticeably = 0.99;
    std::optional<double> least;
    for (Integer units = 1; units <= kMostUnits && distance.times != 0;
         ++units) {
      const Integer size = CeilingOf(units * unit, distance.times);
      if (size >= numbers) {
        break;
      }
      for (const Integer each : {size, CeilingOf(numbers, numbers / size)}) {
        const Blocks blocks = of_size(each);
        const double lost = lost_by(blocks);
        if (!least.has_value() || lost < *least * kNoticeably) {
          least = lost;
          best = blocks;
        }
      }
    }
    return best;
  }

  // The number to leave out where the sum may be so few that places in blocks,
  // which add up to `rest` past them, mostly miss it: the one that is most
  // often what the others leave.
  [[nodiscard]] auto LeftOutBeside(Integer rest) const
      -> std::optional<LeftOut> {
    const auto [low, high] = Bounds(sums_);
    if (high - low >= rest) {
      return std::nullopt;
    }
    std::optional<std::size_t> place;
    Integer most_often = 0;
    for (std::size_t i = 0; i < distances_.size(); ++i) {
      const Distance& distance = distances_[i];
      if (distance.times == 0) {
        continue;
      }
      const Integer often = std::min(rest / distance.times, distance.most + 1);
      if (!place.has_value() || often > most_often) {
        place = i;
        most_often = often;
      }
    }
    if (!place.has_value()) {
      return std::nullopt;
    }
    Integer choices = 0;
    for (const IntegerRange& range : sums_) {
      choices += ((range.high - range.low) / distances_[*place].times) + 1;
    }
    return LeftOut{.place = *place, .choices = choices};
  }

  // The lists there are with units of `unit`, counted by reading no more than
  // `most_read` words of the budget.
  auto CountedBy(Integer unit, std::size_t most_read)
      -> std::optional<SumByBlocks> {
    std::vector<Distance> distances = distances_;
    std::vector<Blocks> blocks;
    Integer rest = 0;
    for (Distance& distance : distances) {
      blocks.push_back(BlocksOf(distance, unit));
      distance.size = blocks.back().size;
      rest += blocks.back().rest;
    }
    const std::optional<LeftOut> left_out = LeftOutBeside(rest);
    Integer most_left = 0;
    if (left_out.has_value()) {
      const Distance& distance = distances[left_out->place];
      rest -= blocks[left_out->place].rest;
      most_left = distance.times * distance.most;
    }
    std::vector<RelationTree::Summand> summands;
    for (std::size_t i = 0; i < blocks.size(); ++i) {
      if (left_out.has_value() && left_out->place == i) {
        continue;
      }
      summands.push_back(
          {.leaf = {.at = static_cast<std::uint32_t>(i)},
           .numbers = ValueSet::Of(
               {.low = 0,
                .high = static_cast<std::uint64_t>(blocks[i].count - 1)}),
           .coefficient = blocks[i].adds});
    }
    std::vector<IntegerRange> units;
    for (const auto& [low, high] : sums_) {
      const IntegerRange range{
          .low = std::max<Integer>(CeilingOf(low - most_left - rest, unit), 0),
          .high = high / unit};
      if (range.low <= range.high) {
        units.push_back(range);
      }
    }
    // No whole units lie among the sums, so nothing makes one of them.
    if (units.empty()) {
      return std::nullopt;
    }
    CountingBudget budget{
        .kept = budget_->kept, .read = std::min(budget_->read, most_read)};
    const std::size_t to_read = budget.read;
    auto tree =
        RelationTree::OfSum(summands, MergedRanges(std::move(units)), budget);
    budget_->read -= to_read - budget.read;
    if (!tree.has_value()) {
      return std::nullopt;
    }
    return SumByBlocks(
        std::move(distances), sums_, left_out, *std::move(tree), unit == 1);
  }

  CountingBudget* budget_;
  std::vector<Distance> distances_;
  std::vector<IntegerRange> sums_;
};

SumByBlocks::SumByBlocks(
    std::vector<Distance> distances, std::vector<IntegerRange> sums,
    std::optional<LeftOut> left_out, RelationTree blocks, bool is_exact)
    : distances_(std::move(distances)),
      sums_(std::move(sums)),
      left_out_(left_out),
      blocks_(std::move(blocks)),
      is_exact_(is_exact),
      count_(blocks_.Count()) {
  for (std::size_t i = 0; i < distances_.size(); ++i) {
    count_ = count_ * NaturalOf(
                          left_out_.has_value() && left_out_->place == i
                              ? left_out_->choices
                              : distances_[i].size);
  }
}

auto SumByBlocks::Of(
    std::span<const Summand> summands, const std::vector<IntegerRange>& sums,
    CountingBudget& budget) -> std::optional<SumByBlocks> {
  return Builder(summands, sums, budget).Build();
}

auto SumByBlocks::DistanceLeft(const LeftOut& of, Integer added, Integer choice)
    const -> std::optional<Integer> {
  const Distance& distance = distances_[of.place];
  for (const auto& [low, high] : sums_) {
    const Integer choices = ((high - low) / distance.times) + 1;
    if (choice >= choices) {
      choice -= choices;
      continue;
    }
    const Integer left = CeilingOf(low - added, distance.times) + choice;
    if (left < 0 || left > distance.most ||
        added + (distance.times * left) > high) {
      return std::nullopt;
    }
    return left;
  }
  return std::nullopt;
}

auto SumByBlocks::DrawOnce(DrawRng& rng) const -> OneDraw {
  std::vector<std::pair<LeafId, std::uint64_t>> blocks;
  blocks.reserve(distances_.size());
  const std::size_t words = distances_.size() + blocks_.Draw(rng, blocks);
  const auto let_in_by_rounding = [words] -> OneDraw {
    return {
        .numbers = std::nullopt, .words = words, .is_let_in_by_rounding = true};
  };
  std::vector<Integer> numbers(distances_.size(), 0);
  Integer added = 0;
  for (const auto& [leaf, block] : blocks) {
    const Distance& of = distances_[leaf.at];
    Integer& number = numbers[leaf.at];
    number = of.size * block;
    if (of.size != 1) {
      number += NumberBelow(rng, of.size);
    }
    if (number > of.most) {
      return let_in_by_rounding();
    }
    added += of.times * number;
  }
  if (left_out_.has_value()) {
    const Distance& last = distances_[left_out_->place];
    const auto [low, high] = Bounds(sums_);
    if (added > high || added + (last.times * last.most) < low) {
      return let_in_by_rounding();
    }
    const auto left =
        DistanceLeft(*left_out_, added, NumberBelow(rng, left_out_->choices));
    if (!left.has_value()) {
      return {.numbers = std::nullopt, .words = words};
    }
    numbers[left_out_->place] = *left;
  } else if (!Holds(sums_, added)) {
    return let_in_by_rounding();
  }
  for (std::size_t i = 0; i < numbers.size(); ++i) {
    if (const auto from = distances_[i].down_from) {
      numbers[i] = *from - numbers[i];
    }
  }
  return {.numbers = std::move(numbers), .words = words};
}

auto SumByBlocks::HeldBytes() const -> std::size_t {
  return blocks_.HeldBytes() + count_.HeldBytes() +
         (distances_.size() * sizeof(Distance)) +
         (sums_.size() * sizeof(IntegerRange));
}

}  // namespace lyra::runtime
