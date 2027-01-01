#include "lyra/runtime/position_readers.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <ranges>
#include <tuple>
#include <utility>
#include <vector>

#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/run_work.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/event_edge.hpp"

namespace lyra::runtime {

namespace {

auto IsOfOnePosition(const PositionReaders::Reader& reader) -> bool {
  return reader.run.count == 1;
}

auto ReadTheSameRun(
    const PositionReaders::Reader& one, const PositionReaders::Reader& other)
    -> bool {
  return one.run == other.run;
}

// A longer run, and where the reactions reading it lie among all of them.
struct RowOfRun {
  PositionRun run;
  std::uint32_t begin;
  std::uint32_t end;
};

}  // namespace

// The words are cut on both sides of each one a run begins or ends inside, and
// between two where it begins or ends there. Every word from one cut to the
// next then has the same runs over it, each covering the same positions of it.
PositionReaders::PositionReaders(std::vector<Reader> readers) {
  // A run of no position, one a select past the value reads, never changes.
  std::erase_if(
      readers, [](const Reader& reader) { return reader.run.count <= 0; });
  for (Reader& reader : readers) {
    // An edge of a run is one of its least significant bit (LRM 9.4.2).
    if (support::IsAnEdge(reader.edge)) {
      reader.run.count = 1;
    }
  }
  const auto longer =
      std::ranges::stable_partition(readers, IsOfOnePosition).begin();
  std::ranges::stable_sort(
      readers.begin(), longer, {}, [](const Reader& reader) {
        return std::tuple(
            WordOf(reader.run.first), reader.edge, reader.run.first);
      });
  std::ranges::stable_sort(longer, readers.end(), {}, &Reader::run);

  reactions_.reserve(readers.size());
  std::ranges::transform(
      readers, std::back_inserter(reactions_), [](const Reader& reader) {
        return reader.wait->observer.GetIf<Reaction>();
      });
  if constexpr (kKeepsStatistics) {
    auto& waits = TheKeptWork().waits_laid_out[this];
    waits.clear();
    std::ranges::transform(readers, std::back_inserter(waits), &Reader::wait);
  }
  const auto number_of = [&](auto reader) {
    return static_cast<std::uint32_t>(std::distance(readers.begin(), reader));
  };

  std::vector<RowOfRun> rows;
  for (const auto of_one_run : std::ranges::subrange(longer, readers.end()) |
                                   std::views::chunk_by(ReadTheSameRun)) {
    rows.push_back(
        {.run = of_one_run.front().run,
         .begin = number_of(of_one_run.begin()),
         .end = number_of(of_one_run.end())});
  }

  // Each run is asked for its cuts once, and each word for those around what is
  // read alone there, so they never take room by how many read them.
  std::vector<std::int64_t> cuts;
  const auto cut_around = [&](std::int64_t word) {
    cuts.push_back(word);
    cuts.push_back(word + 1);
  };
  for (const auto of_one_word :
       std::ranges::subrange(readers.begin(), longer) |
           std::views::chunk_by([](const Reader& one, const Reader& next) {
             return WordOf(one.run.first) == WordOf(next.run.first);
           })) {
    cut_around(WordOf(of_one_word.front().run.first));
  }
  for (const RowOfRun& row : rows) {
    for (const std::int64_t end : {row.run.first, EndOf(row.run)}) {
      if (MarkIndexOf(end) != 0) {
        cut_around(WordOf(end));
      } else {
        cuts.push_back(WordOf(end));
      }
    }
  }
  std::ranges::sort(cuts);
  cuts.erase(std::ranges::unique(cuts).begin(), cuts.end());

  // Each longer run with every cut that words it lies over begin at, by the
  // cut.
  std::vector<std::pair<std::int64_t, RowOfRun>> over;
  for (const RowOfRun& row : rows) {
    for (auto cut = std::ranges::lower_bound(cuts, WordOf(row.run.first));
         *cut < WordPast(row.run); ++cut) {
      over.emplace_back(*cut, row);
    }
  }
  std::ranges::stable_sort(
      over, {}, [](const auto& each) { return each.first; });

  auto run_over = over.begin();
  auto single = readers.begin();
  for (std::size_t cut = 0; cut + 1 < cuts.size(); ++cut) {
    const std::int64_t word = cuts[cut];
    ReadWords for_any_change{.first = word, .end = cuts[cut + 1]};
    for_any_change.runs = static_cast<std::uint32_t>(runs_.size());
    for (; run_over != over.end() && run_over->first == word; ++run_over) {
      const RowOfRun& row = run_over->second;
      const PositionMarks covered = MarksOf(row.run, word * kPositionsMarked);
      for_any_change.read |= covered;
      runs_.push_back(
          {.covered = covered,
           .first = row.run.first,
           .begin = row.begin,
           .end = row.end});
    }
    for_any_change.runs_end = static_cast<std::uint32_t>(runs_.size());

    const auto add_single = [&](ReadWords& words) {
      words.starts = static_cast<std::uint32_t>(starts_.size());
      for (; single != longer && WordOf(single->run.first) == word &&
             single->edge == words.edge;
           ++single) {
        const PositionMarks mark = PositionMarks{1}
                                   << MarkIndexOf(single->run.first);
        if ((words.single & mark) == 0U) {
          starts_.push_back(number_of(single));
        }
        words.single |= mark;
      }
      if (words.single != 0U) {
        starts_.push_back(number_of(single));
      }
      words.read |= words.single;
    };
    add_single(for_any_change);
    if (for_any_change.read != 0U) {
      words_.push_back(for_any_change);
    }
    while (single != longer && WordOf(single->run.first) == word) {
      ReadWords for_edge{
          .first = word, .end = cuts[cut + 1], .edge = single->edge};
      add_single(for_edge);
      words_.push_back(for_edge);
    }
  }
  words_.shrink_to_fit();
  starts_.shrink_to_fit();
  runs_.shrink_to_fit();
}

auto PositionReaders::WaitOf(std::uint32_t at) const -> const WaitMembership& {
  return *TheKeptWork().waits_laid_out.at(this).at(at);
}

}  // namespace lyra::runtime
