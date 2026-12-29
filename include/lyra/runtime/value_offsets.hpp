#pragma once

#include <cstdint>
#include <map>
#include <optional>
#include <vector>

#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/integer_range.hpp"
#include "lyra/runtime/linear_relation.hpp"
#include "lyra/runtime/value_set.hpp"

namespace lyra::runtime {

// A value that is another one plus a number, wrapping as its own width does,
// which is no wider than the other's.
struct ValueAtOffset {
  LeafId leaf;
  LeafId from;
  std::uint64_t plus = 0;
};

// Values sorted into classes, each value of a class the same distance from the
// one the class is told by wherever the equalities joining them hold
// (union-find over differences, as SMT solvers eliminate a variable an equality
// defines).
class ValueOffsets {
 public:
  enum class Joined : std::uint8_t {
    // The equality says no more than that the two are of one class.
    kJoined,
    // No values make it hold beside those joined before.
    kCannotHold,
    // Neither value can be told by the other, so the equality still stands.
    kStands,
  };

  // Joins the two addends of `equality`, which are a number apart, `asked`
  // telling which of the values are asked for: one that is asked for is never
  // told by one that is not, which would leave the count to the latter.
  template <class IsAsked>
  auto Join(const LinearRelation& equality, const IsAsked& asked) -> Joined {
    const Addend& first = equality.addends.front();
    const Addend& second = equality.addends.back();
    const bool alike = AddMember(first, asked(first.leaf)) &&
                       AddMember(second, asked(second.leaf));
    return alike ? Join(first.leaf, second.leaf, equality.sums.front().low)
                 : Joined::kStands;
  }

  [[nodiscard]] auto Empty() const -> bool {
    return told_.empty();
  }
  // Each value told by another, which itself is told by none, those told by one
  // value beside each other.
  [[nodiscard]] auto Told() -> std::vector<ValueAtOffset>;
  // What `leaf`, which others are told by, may be for each of them to be a
  // number it may be; none where nothing is told by it.
  [[nodiscard]] auto NumbersOf(LeafId leaf) const -> std::optional<ValueSet>;

  // Whether `equality` is one between two values at a distance.
  [[nodiscard]] static auto IsOffset(const LinearRelation& equality) -> bool;

 private:
  struct Member {
    std::uint32_t width = 0;
    bool asked = false;
    // What it may be, for each value told by it to be what that may be.
    AsInteger values;
  };
  struct Distance {
    LeafId from;
    Integer plus = 0;
  };

  // Takes in the value of `addend`, answering whether it is read here as it was
  // wherever else, since a distance is one between integers.
  auto AddMember(const Addend& addend, bool asked) -> bool;
  // Joins `a` and `b`, where `a` is `b` plus `plus`.
  auto Join(LeafId a, LeafId b, Integer plus) -> Joined;
  // The value `leaf` is told by, itself where it is told by none. The way there
  // is shortened, so that a long chain is walked once.
  auto DistanceOf(LeafId leaf) -> Distance;

  std::map<LeafId, Member> members_;
  std::map<LeafId, Distance> told_;
};

}  // namespace lyra::runtime
