#pragma once

#include <set>

#include "lyra/hir/assertion.hpp"
#include "lyra/hir/operands.hpp"

namespace lyra::hir {

// The clock whose ticks a sequence can begin at, where `in_force` is the clock
// flowing into it (LRM 16.16.1): a sequence has one, that of what it begins
// with, since the clock changes only at a delay between two of its parts (LRM
// 16.13.1).
[[nodiscard]] auto LeadingClock(
    const PropertyTrees& trees, SequenceExprId id, AssertionClockId in_force)
    -> AssertionClockId;

// The semantic leading clocks of a property, where `in_force` is the clock
// flowing into it (LRM 16.16.1): what it begins with decides, so an operator
// that moves through time or selects by a condition begins at the clock in
// force, whatever its operands' are, and a connective at each of its
// operands'. The property of an assertion has one.
[[nodiscard]] auto LeadingClocks(
    const PropertyTrees& trees, PropertyExprId id, AssertionClockId in_force)
    -> std::set<AssertionClockId>;

// The clocks at whose ticks some part of a sequence or a property reads or
// counts, where `in_force` is the clock flowing into it. A clock every part of
// it is written past is none of them.
[[nodiscard]] auto ClocksRead(
    const PropertyTrees& trees, SequenceExprId id, AssertionClockId in_force)
    -> std::set<AssertionClockId>;
[[nodiscard]] auto ClocksRead(
    const PropertyTrees& trees, PropertyExprId id, AssertionClockId in_force)
    -> std::set<AssertionClockId>;

// Whether a clocking event is written anywhere in a sequence or a property,
// the declarations its instances enter included.
[[nodiscard]] auto NamesClock(const PropertyTrees& trees, SequenceExprId id)
    -> bool;
[[nodiscard]] auto NamesClock(const PropertyTrees& trees, PropertyExprId id)
    -> bool;

}  // namespace lyra::hir
