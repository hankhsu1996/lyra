#include "lyra/runtime/value_offsets.hpp"

#include <algorithm>
#include <cstdint>
#include <optional>
#include <ranges>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/integer_range.hpp"
#include "lyra/runtime/linear_relation.hpp"
#include "lyra/runtime/value_set.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::runtime {

auto ValueOffsets::IsOffset(const LinearRelation& equality) -> bool {
  const auto& [addends, sums] = equality;
  return sums.size() == 1 && sums.front().low == sums.front().high &&
         addends.size() == 2 && addends.front().coefficient == 1 &&
         addends.back().coefficient == -1 &&
         std::ranges::all_of(addends, [](const Addend& addend) {
           return std::holds_alternative<AsInteger>(addend.adds);
         });
}

auto ValueOffsets::AddMember(const Addend& addend, bool asked) -> bool {
  const auto& values = std::get<AsInteger>(addend.adds);
  const auto member =
      members_
          .try_emplace(
              addend.leaf,
              Member{.width = addend.width, .asked = asked, .values = values})
          .first;
  return member->second.values.is_signed == values.is_signed;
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

auto ValueOffsets::Join(LeafId a, LeafId b, Integer plus) -> Joined {
  const Distance of_a = DistanceOf(a);
  const Distance of_b = DistanceOf(b);
  // What the one `a` is told by is, past the one `b` is told by.
  const Integer apart = of_b.plus + plus - of_a.plus;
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
  const Integer past = tell_first ? apart : -apart;
  std::vector<IntegerRange> telling = told.values.integers;
  for (auto& [low, high] : telling) {
    low -= past;
    high -= past;
  }
  by.values.integers = Intersection(by.values.integers, telling);
  if (by.values.integers.empty()) {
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
  return runtime::NumbersOf(
      member->second.values.integers, member->second.width);
}

}  // namespace lyra::runtime
