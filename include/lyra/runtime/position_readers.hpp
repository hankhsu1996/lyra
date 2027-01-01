#pragma once

#include <algorithm>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <limits>
#include <span>
#include <vector>

#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/support/event_edge.hpp"

namespace lyra::runtime {

class Reaction;
struct WaitMembership;

// The reactions that read runs of one part's positions, laid out for a change
// to walk: from the positions it moved to the reactions reading them, with no
// wait of theirs visited on the way. It is made from the waits enrolled there
// and answers for them until one joins or is withdrawn, as the edges of a graph
// are laid out in one array once they are known.
//
// A change answers for the positions of one word together, so the layout is by
// the word. A position read alone is found by its bit among those of its word
// read so, and a longer run by the positions of the word it covers.
// Neighbouring words that the same runs cover whole are laid out once, so what
// is held follows the runs read and never how many positions they cover.
class PositionReaders {
 public:
  // A reaction waiting for `edge` of `run` by `wait`.
  struct Reader {
    PositionRun run;
    support::EventEdge edge = support::EventEdge::kAnyChange;
    WaitMembership* wait = nullptr;
  };

  explicit PositionReaders(std::vector<Reader> readers);

  // What a run being counted keeps of a layout is kept by where it lies.
  PositionReaders(const PositionReaders&) = delete;
  auto operator=(const PositionReaders&) -> PositionReaders& = delete;
  PositionReaders(PositionReaders&&) = delete;
  auto operator=(PositionReaders&&) -> PositionReaders& = delete;
  ~PositionReaders() = default;

  // The wait of the reader at `at` in the layout, which only a run being
  // counted knows.
  [[nodiscard]] auto WaitOf(std::uint32_t at) const -> const WaitMembership&;

  // Has `reach` reach each reaction `change` may be an event for, with where
  // the reader it is lies in the layout. One that reads several positions the
  // change moved may be reached for each.
  template <class Reach>
  void ForEachReached(const Change& change, Reach reach) const {
    const PositionRun reached = change.Reached();
    const std::int64_t first = WordOf(reached.first);
    const std::int64_t end = WordPast(reached);
    // Nearly every value read so lies in one word, so the first one laid out is
    // where the change begins unless it ends before.
    auto words = words_.begin();
    if (words != words_.end() && words->end <= first) {
      words = std::ranges::upper_bound(words_, first, {}, &ReadWords::end);
    }
    std::int64_t last_moved = std::numeric_limits<std::int64_t>::min();
    for (; words != words_.end() && words->first < end; ++words) {
      const std::int64_t past = std::min(end, words->end);
      for (std::int64_t word = std::max(first, words->first); word < past;
           ++word) {
        const PositionMarks events =
            change.EventsIn(word * kPositionsMarked, words->read, words->edge);
        if (events == 0U) {
          continue;
        }
        ReachSingle(*words, events, reach);
        if (words->runs != words->runs_end) {
          ReachRuns(*words, events, last_moved, reach);
          last_moved = (word * kPositionsMarked) + std::bit_width(events) - 1;
        }
        // Several words laid out once are each covered whole by every run over
        // them, so the first one moved has told all there is to tell.
        break;
      }
    }
  }

 private:
  // The words from `first` to `end`, in each of which the same positions are
  // read, by waits for `edge`.
  struct ReadWords {
    std::int64_t first = 0;
    std::int64_t end = 0;
    // The positions of each that any of those waits reads, and those that one
    // reads alone, which only a word laid out by itself has.
    PositionMarks read = 0;
    PositionMarks single = 0;
    // Where in `starts_` the rows of the positions read alone begin, one for
    // each in order and then the end of the last.
    std::uint32_t starts = 0;
    // The longer runs over the words, as `runs_` holds them.
    std::uint32_t runs = 0;
    std::uint32_t runs_end = 0;
    support::EventEdge edge = support::EventEdge::kAnyChange;
  };
  // A longer run over some words: which positions of each it covers, where the
  // run itself begins, and its reactions as `reactions_` holds them.
  struct ReadRun {
    PositionMarks covered = 0;
    std::int64_t first = 0;
    std::uint32_t begin = 0;
    std::uint32_t end = 0;
  };

  [[nodiscard]] static constexpr auto WordOf(std::int64_t position)
      -> std::int64_t {
    return FirstMarkedWith(position) / kPositionsMarked;
  }
  // The word past the last one holding a position of `run`.
  [[nodiscard]] static auto WordPast(PositionRun run) -> std::int64_t {
    return WordOf(EndOf(run) - 1) + 1;
  }

  template <class Reach>
  void ReachFrom(std::uint32_t begin, std::uint32_t end, Reach& reach) const {
    std::uint32_t at = begin;
    for (Reaction* const reaction :
         std::span(reactions_).subspan(begin, end - begin)) {
      reach(*reaction, at);
      ++at;
    }
  }

  template <class Reach>
  void ReachSingle(
      const ReadWords& words, PositionMarks events, Reach& reach) const {
    for (PositionMarks moved = events & words.single; moved != 0U;
         moved &= moved - 1U) {
      const PositionMarks below = ~moved & (moved - 1U);
      const std::size_t row =
          words.starts +
          static_cast<std::size_t>(std::popcount(words.single & below));
      ReachFrom(starts_[row], starts_[row + 1], reach);
    }
  }

  // `last_moved` is the last position read that the change moved in an earlier
  // word a longer run lies over. A run holding it has been told.
  template <class Reach>
  void ReachRuns(
      const ReadWords& words, PositionMarks events, std::int64_t last_moved,
      Reach& reach) const {
    for (const ReadRun& run :
         std::span(runs_).subspan(words.runs, words.runs_end - words.runs)) {
      if ((run.covered & events) != 0U && last_moved < run.first) {
        ReachFrom(run.begin, run.end, reach);
      }
    }
  }

  // By the words, two of them holding either the same word or none in common.
  // Those of one word come by the edge, any change first.
  std::vector<ReadWords> words_;
  std::vector<std::uint32_t> starts_;
  std::vector<ReadRun> runs_;
  std::vector<Reaction*> reactions_;
};

}  // namespace lyra::runtime
