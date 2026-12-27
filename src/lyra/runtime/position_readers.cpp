#include "lyra/runtime/position_readers.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <ranges>
#include <span>

#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/reaction.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/support/event_edge.hpp"

namespace lyra::runtime {

void PositionReaders::Add(
    PositionRun run, support::EventEdge edge, Reaction& reader) {
  const auto at = static_cast<std::uint32_t>(readers_.size());
  readers_.push_back(&reader);
  if (run.count == 1) {
    const std::int64_t first = FirstMarkedWith(run.first);
    if (single_positions_.empty() || single_positions_.back().first != first ||
        single_positions_.back().edge != edge) {
      single_positions_.push_back({.first = first, .edge = edge});
      single_positions_.back().starts.fill(at);
    }
    SinglePositions& positions = single_positions_.back();
    const std::size_t mark = MarkIndexOf(run.first);
    positions.read |= PositionMarks{1} << mark;
    // The rows of the marks above this one start past what it holds so far.
    std::ranges::fill(std::span(positions.starts).subspan(mark + 1), at + 1);
    return;
  }
  if (run_rows_.empty() || run_rows_.back().run != run ||
      run_rows_.back().edge != edge) {
    run_rows_.push_back({.run = run, .edge = edge, .begin = at, .end = at});
  }
  run_rows_.back().end = at + 1;
}

void PositionReaders::AddPiece(
    std::int64_t begin, std::span<const PositionRun> covering) {
  pieces_.push_back(
      {.begin = begin,
       .covering = static_cast<std::uint32_t>(covering_.size())});
  for (const PositionRun run : covering) {
    const auto of_run =
        std::ranges::equal_range(run_rows_, run, {}, &RunRow::run);
    for (auto row = of_run.begin(); row != of_run.end(); ++row) {
      covering_.push_back(
          static_cast<std::uint32_t>(std::distance(run_rows_.begin(), row)));
    }
  }
}

void PositionReaders::ShrinkToFit() {
  single_positions_.shrink_to_fit();
  pieces_.shrink_to_fit();
  covering_.shrink_to_fit();
  run_rows_.shrink_to_fit();
  readers_.shrink_to_fit();
}

}  // namespace lyra::runtime
