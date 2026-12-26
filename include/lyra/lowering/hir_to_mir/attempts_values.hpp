#pragma once

#include <cstdint>
#include <map>
#include <optional>
#include <set>
#include <utility>

#include "lyra/lowering/hir_to_mir/attempts_layout.hpp"

namespace lyra::lowering::hir_to_mir {

// Counts of ticks: `first`, and each `step` more up to `last`, or on without
// end where there is none. `step` is zero where there is one alone.
struct TickSpan {
  std::uint64_t first = 0;
  std::optional<std::uint64_t> last = 0;
  std::uint64_t step = 0;

  auto operator==(const TickSpan&) const -> bool = default;
};

// How many times what `wait` counts has come as it is over.
[[nodiscard]] auto SpanOf(const Wait& wait) -> TickSpan;

// How many ticks after the one it begins at a match of `sequence` can end.
// Absent where it has none.
[[nodiscard]] auto SpanOf(const AttemptsLayout& layout, LaidSequenceId sequence)
    -> std::optional<TickSpan>;

// Resolves which value each use in `layout` reads, the one standing or the one
// from before the tick, and which settings come before all others.
//
// An evaluation keeps one value for a local variable, though the threads of it
// can each have their own (LRM 16.10). That is enough where no thread still
// reads a value once another has set the next, which the ticks the text puts
// between them say. Answers the settings that come while the value before is
// still read, with none of which the layout stands as it is.
[[nodiscard]] auto ResolveUses(AttemptsLayout& layout) -> std::set<ValueDefId>;

// Finds the waits each value of `layout` is still read after. Two evaluations
// that stand alike go on alike where they have the same values there. Answers
// those read from where the evaluations of each table begin.
auto ComputeLiveness(AttemptsLayout& layout)
    -> std::map<std::pair<LaidTableId, LaidPlaceId>, std::set<KeptValueId>>;

}  // namespace lyra::lowering::hir_to_mir
