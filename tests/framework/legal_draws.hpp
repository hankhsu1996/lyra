#pragma once

#include <cstdint>
#include <map>
#include <optional>
#include <string_view>
#include <vector>

#include "tests/framework/random_class.hpp"

namespace lyra::test {

// One assignment of everything a class draws, and which of the class's
// conditions hold there, a bit for each.
struct Assignment {
  std::uint32_t values = 0;
  std::uint32_t holds = 0;
};

// How what a class drew differs from what its constraints ask for. The first
// four are settled by the standard outright: a call fails only where nothing
// meets every hard constraint (LRM 18.6.1), and what it draws meets those and
// every soft constraint that can still be kept (LRM 18.5.13). The last is how
// often each answer comes up (LRM 18.5.3, 18.5.9).
enum class Disagreement : std::uint8_t {
  kDrewWithoutAnswer,
  kFailedWithAnswer,
  kBrokeHardConstraint,
  kDroppedSoftConstraint,
  kWrongShares,
};

auto NameOf(Disagreement disagreement) -> std::string_view;

// How often each answer of the class is due, by its assignment. `every` is
// every assignment there is. A set of variables an ordering puts first is
// drawn first, uniformly among the values the rest can complete (LRM 18.5.9);
// a distribution picks one of its items by weight in the set that settles its
// subject (LRM 18.5.3), after whether it is asked for and its weights are
// settled, each as likely as a draw of the set makes it.
auto SharesOf(const RandomClass& drawn, const std::vector<Assignment>& every)
    -> std::map<std::uint32_t, double>;

// Holds what the calls of a class drew, a failed call as nothing, against what
// its constraints ask for. Where the standard has part of an answer chosen
// ahead of the rest -- a cyclic variable (LRM 18.4.2), an array's size (LRM
// 18.5.7.1), a function's argument (LRM 18.5.11) -- that choice may leave the
// rest without an answer and may weigh the answers, so such a class is held to
// drawing only answers, and to not failing at every call.
auto DisagreementOf(
    const RandomClass& drawn, const std::vector<Assignment>& every,
    const std::vector<std::optional<std::uint32_t>>& calls)
    -> std::optional<Disagreement>;

}  // namespace lyra::test
