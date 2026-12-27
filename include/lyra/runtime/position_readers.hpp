#pragma once

#include <algorithm>
#include <array>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <optional>
#include <span>
#include <vector>

#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/support/event_edge.hpp"

namespace lyra::runtime {

class Reaction;

// The first position of a piece that a change moved, among pieces visited in
// order, and the one found so in the piece visited before it, if any.
struct MovedPosition {
  std::int64_t at = 0;
  std::optional<std::int64_t> before;

  // Whether `run`, which covers the piece, covers none visited before it, so
  // that each run a change moved is told once.
  [[nodiscard]] constexpr auto IsFirstWithin(PositionRun run) const -> bool {
    return !before.has_value() || *before < run.first;
  }
};

// Visits each piece holding a position `change` moved, where the positions from
// `from` to `end` are cut into pieces: `visit` is handed the first such
// position of the piece, and answers where the piece ends.
template <class Visit>
void ForEachMovedPiece(
    const Change& change, std::int64_t from, std::int64_t end, Visit visit) {
  std::optional<std::int64_t> last_moved;
  while (from < end) {
    const std::int64_t first = FirstMarkedWith(from);
    PositionMarks asked = ~PositionMarks{0} << MarkIndexOf(from);
    if (end - first < kPositionsMarked) {
      asked &= (PositionMarks{1} << (end - first)) - 1U;
    }
    const PositionMarks moved =
        change.EventsIn(first, asked, support::EventEdge::kAnyChange);
    if (moved == 0U) {
      from = first + kPositionsMarked;
      continue;
    }
    const std::int64_t at = first + std::countr_zero(moved);
    from = visit(MovedPosition{.at = at, .before = last_moved});
    last_moved = at;
  }
}

// The reactions that read runs of one part's positions, laid out for a change
// to walk: from the positions it moved to a row of the reactions reading them,
// with no wait of theirs visited on the way. It is made from the waits enrolled
// there and answers for them until one joins or is withdrawn, as the edges of a
// graph are laid out in one array once they are known.
//
// Runs of one position are found by the marks a change answers with, one set of
// marks for each group of positions marked together and each kind of edge.
// Longer runs are found by the piece holding a moved position, the positions
// being cut into pieces wherever a run begins or ends.
class PositionReaders {
 public:
  using ReactionRow = std::span<Reaction* const>;

  // Adds `reader`, waiting for `edge` of `run`. Those of one run and one edge
  // come one after another: first the runs of one position, those of positions
  // marked together coming edge by edge and then by position, and then the
  // longer ones, by the run.
  void Add(PositionRun run, support::EventEdge edge, Reaction& reader);
  // Adds, once every reader is, the piece from `begin` to where the next one
  // begins, the longer runs over it being `covering`. They come by where they
  // begin, and nothing covers the last.
  void AddPiece(std::int64_t begin, std::span<const PositionRun> covering);
  // Holds no more memory than what was added takes, once everything is.
  void ShrinkToFit();

  // Has `tell` tell each row of reactions whose run `change` may be an event
  // for, once.
  template <class Tell>
  void ForEachMoved(const Change& change, Tell tell) const {
    if (!single_positions_.empty()) {
      ForEachMovedPosition(change, tell);
    }
    // A run of no position, one a select past the value reads, has a row and
    // lies in no piece.
    if (!covering_.empty()) {
      ForEachMovedRun(change, tell);
    }
  }

 private:
  // The positions marked together from `first` on that a reaction waiting for
  // `edge` reads alone. The reactions reading the one at each mark lie in
  // `readers_` from where its row starts to where the next mark's does, so a
  // position none reads has an empty row and finding a row counts nothing.
  struct SinglePositions {
    std::int64_t first = 0;
    PositionMarks read = 0;
    support::EventEdge edge = support::EventEdge::kAnyChange;
    std::array<std::uint32_t, kPositionsMarked + 1> starts{};
  };
  // The reactions waiting for one edge of one longer run, as `readers_` holds
  // them.
  struct RunRow {
    PositionRun run;
    support::EventEdge edge = support::EventEdge::kAnyChange;
    std::uint32_t begin = 0;
    std::uint32_t end = 0;
  };
  // Where a piece begins, and where the rows of the runs over it do in
  // `covering_`.
  struct Piece {
    std::int64_t begin;
    std::uint32_t covering;
  };

  [[nodiscard]] auto ReadersFrom(std::uint32_t begin, std::uint32_t end) const
      -> ReactionRow {
    return std::span(readers_).subspan(begin, end - begin);
  }

  template <class Tell>
  void ForEachMovedPosition(const Change& change, Tell& tell) const {
    const PositionRun reached = change.Reached();
    const std::int64_t end = EndOf(reached);
    for (auto positions = std::ranges::lower_bound(
             single_positions_, FirstMarkedWith(reached.first), {},
             &SinglePositions::first);
         positions != single_positions_.end() && positions->first < end;
         ++positions) {
      for (PositionMarks events = change.EventsIn(
               positions->first, positions->read, positions->edge);
           events != 0U; events &= events - 1U) {
        const auto row =
            std::span(positions->starts)
                .subspan(static_cast<std::size_t>(std::countr_zero(events)), 2);
        tell(ReadersFrom(row.front(), row.back()));
      }
    }
  }

  template <class Tell>
  void ForEachMovedRun(const Change& change, Tell& tell) const {
    const PositionRun reached = change.Reached();
    const std::span<const RunRow> rows(run_rows_);
    ForEachMovedPiece(
        change, std::max(pieces_.front().begin, reached.first),
        std::min(pieces_.back().begin, EndOf(reached)),
        [&](MovedPosition moved) {
          const auto past =
              std::ranges::upper_bound(pieces_, moved.at, {}, &Piece::begin);
          const std::uint32_t covering = std::prev(past)->covering;
          for (const std::uint32_t number : std::span(covering_).subspan(
                   covering, past->covering - covering)) {
            const RunRow& row = rows[number];
            if (moved.IsFirstWithin(row.run) &&
                (!support::IsAnEdge(row.edge) ||
                 change.IsAnEventAt(row.run.first, row.edge))) {
              tell(ReadersFrom(row.begin, row.end));
            }
          }
          return past->begin;
        });
  }

  std::vector<SinglePositions> single_positions_;
  std::vector<Piece> pieces_;
  // The rows of the runs over each piece, one piece after another.
  std::vector<std::uint32_t> covering_;
  std::vector<RunRow> run_rows_;
  std::vector<Reaction*> readers_;
};

}  // namespace lyra::runtime
