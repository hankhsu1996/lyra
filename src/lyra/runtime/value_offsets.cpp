#include "lyra/runtime/value_offsets.hpp"

#include <algorithm>
#include <cstdint>
#include <cstdlib>
#include <optional>
#include <ranges>
#include <span>
#include <utility>
#include <vector>

#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/linear_relation.hpp"
#include "lyra/runtime/value_set.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::runtime {

namespace {

// The integers of `values` that are, `plus` added, among `others`.
auto WithinAt(
    std::span<const IntegerRange> values, std::span<const IntegerRange> others,
    std::int64_t plus) -> std::vector<IntegerRange> {
  std::vector<IntegerRange> out;
  auto value = values.begin();
  auto other = others.begin();
  while (value != values.end() && other != others.end()) {
    const std::int64_t low = std::max(value->low, other->low - plus);
    const std::int64_t high = std::min(value->high, other->high - plus);
    if (low <= high) {
      out.push_back({.low = low, .high = high});
    }
    if (value->high < other->high - plus) {
      ++value;
    } else {
      ++other;
    }
  }
  return out;
}

}  // namespace

auto ValueOffsets::IsOffset(const LinearRelation& equality) -> bool {
  return equality.must_be == SumMustBe::kZero && equality.addends.size() == 2 &&
         std::abs(equality.addends.front().coefficient) == 1 &&
         equality.addends.front().coefficient +
                 equality.addends.back().coefficient ==
             0;
}

auto ValueOffsets::MemberOf(const Addend& addend, bool asked) -> LeafId {
  members_.try_emplace(
      addend.leaf,
      Member{.width = addend.width, .asked = asked, .values = addend.values});
  return addend.leaf;
}

auto ValueOffsets::DistanceOf(LeafId leaf) -> Distance {
  std::vector<Distance*> way;
  Distance distance{.from = leaf, .plus = 0};
  for (auto at = told_.find(leaf); at != told_.end();
       at = told_.find(distance.from)) {
    way.push_back(&at->second);
    distance.from = at->second.from;
  }
  for (Distance* const step : way | std::views::reverse) {
    distance.plus += step->plus;
    *step = distance;
  }
  return distance;
}

auto ValueOffsets::Join(LeafId a, LeafId b, std::int64_t plus) -> Joined {
  const Distance of_a = DistanceOf(a);
  const Distance of_b = DistanceOf(b);
  // What the one `a` is told by is, past the one `b` is told by.
  const std::int64_t apart = of_b.plus + plus - of_a.plus;
  if (of_a.from == of_b.from) {
    return apart == 0 ? Joined::kJoined : Joined::kCannotHold;
  }
  Member& first = members_.at(of_a.from);
  Member& second = members_.at(of_b.from);
  const auto can_be_told_by = [](const Member& told, const Member& by) {
    return told.width <= by.width && (!told.asked || by.asked);
  };
  const bool tell_first = !can_be_told_by(second, first);
  if (tell_first && !can_be_told_by(first, second)) {
    return Joined::kStands;
  }
  const Member& told = tell_first ? first : second;
  Member& by = tell_first ? second : first;
  const std::int64_t past = tell_first ? apart : -apart;
  by.values = WithinAt(by.values, told.values, past);
  if (by.values.empty()) {
    return Joined::kCannotHold;
  }
  told_.emplace(
      tell_first ? of_a.from : of_b.from,
      Distance{.from = tell_first ? of_b.from : of_a.from, .plus = past});
  return Joined::kJoined;
}

auto ValueOffsets::Told() -> std::vector<ValueAtOffset> {
  std::vector<ValueAtOffset> out;
  out.reserve(told_.size());
  for (const auto& [leaf, member] : members_) {
    const auto [from, plus] = DistanceOf(leaf);
    if (from == leaf) {
      continue;
    }
    out.push_back(
        {.leaf = leaf,
         .from = from,
         .plus =
             static_cast<std::uint64_t>(plus) & value::LowBits(member.width)});
  }
  std::ranges::stable_sort(out, {}, &ValueAtOffset::from);
  return out;
}

auto ValueOffsets::NumbersOf(LeafId leaf) const -> std::optional<ValueSet> {
  const auto member = members_.find(leaf);
  if (member == members_.end()) {
    return std::nullopt;
  }
  const std::uint64_t bits = value::LowBits(member->second.width);
  std::vector<ValueRange> numbers;
  for (const auto [low, high] : member->second.values) {
    // A range from below zero up past it wraps, so each side is its own.
    if (low < 0 && high >= 0) {
      numbers.push_back(
          {.low = static_cast<std::uint64_t>(low) & bits, .high = bits});
      numbers.push_back(
          {.low = 0, .high = static_cast<std::uint64_t>(high) & bits});
      continue;
    }
    numbers.push_back(
        {.low = static_cast<std::uint64_t>(low) & bits,
         .high = static_cast<std::uint64_t>(high) & bits});
  }
  return ValueSet(std::move(numbers));
}

}  // namespace lyra::runtime
