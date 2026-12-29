#include "lyra/lowering/hir_to_mir/kept_regions.hpp"

#include <algorithm>
#include <cstdint>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/lowering/hir_to_mir/attempts_layout.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

using Regions = std::vector<KeptRegion>;

auto One(std::uint32_t at) -> KeptRun {
  return KeptRun{.first = at, .end = at + 1};
}

// The run from the first of `runs` to the last, no two of which may meet.
auto Around(std::vector<KeptRun> runs) -> KeptRun {
  std::erase_if(runs, [](const KeptRun& run) { return run.first == run.end; });
  if (runs.empty()) return {};
  std::ranges::sort(runs, {}, &KeptRun::first);
  const auto meet = [](const KeptRun& before, const KeptRun& after) {
    return after.first < before.end;
  };
  if (std::ranges::adjacent_find(runs, meet) != runs.end()) {
    throw InternalError(
        "FindRegions: a part of a property keeps something among what a part "
        "beside it does");
  }
  return KeptRun{.first = runs.front().first, .end = runs.back().end};
}

auto Around(std::span<const KeptRegion> parts) -> KeptRegion {
  const auto of = [&](KeptRun KeptRegion::* kind) {
    std::vector<KeptRun> runs;
    runs.reserve(parts.size());
    for (const KeptRegion& part : parts) runs.push_back(part.*kind);
    return Around(std::move(runs));
  };
  return KeptRegion{
      .words = of(&KeptRegion::words),
      .queues = of(&KeptRegion::queues),
      .inner = of(&KeptRegion::inner)};
}

auto OfWord(KeptWordId word) -> KeptRegion {
  return KeptRegion{.words = One(word.value), .queues = {}, .inner = {}};
}

void AddWord(Regions& parts, std::optional<KeptWordId> word) {
  if (word.has_value()) parts.push_back(OfWord(*word));
}

auto OfQueue(WaitQueueId queue) -> KeptRegion {
  return KeptRegion{.words = {}, .queues = One(queue.value), .inner = {}};
}

void AddWait(Regions& parts, const std::optional<Wait>& wait) {
  if (!wait.has_value()) return;
  std::visit(
      Overloaded{
          [&](const WaitForNext& next) { AddWord(parts, next.word); },
          [&](const WaitFromNext& next) { AddWord(parts, next.word); },
          [&](const WaitFrom& from) {
            parts.push_back(OfQueue(from.queue));
            AddWord(parts, from.released);
          },
          [&](const WaitWindow& window) {
            parts.push_back(OfQueue(window.queue));
          }},
      *wait);
}

// Finds the regions of the parts in the order they were laid out, in which one
// comes after all it is made of.
class RegionFinder {
 public:
  explicit RegionFinder(AttemptsLayout& layout)
      : layout_(&layout), at_in_around_(layout.tables.size()) {
    for (const LaidTable& table : layout.tables) {
      for (std::uint32_t at = 0; at < table.inner.size(); ++at) {
        at_in_around_[table.inner[at].value] = at;
      }
    }
  }

  void Find() {
    for (const LaidSequenceId id : layout_->sequences.Ids()) {
      layout_->sequence_regions.push_back(
          Around(PartsOf(layout_->sequences.Get(id))));
    }
    for (const LaidPropertyId id : layout_->properties.Ids()) {
      layout_->property_regions.push_back(
          Around(PartsOf(layout_->properties.Get(id))));
    }
  }

 private:
  // What the evaluations of `table` are known by in the table around it.
  void AddTable(Regions& parts, LaidTableId table) const {
    AddWord(parts, layout_->tables[table.value].waiting);
    parts.push_back(
        KeptRegion{
            .words = {},
            .queues = {},
            .inner = One(at_in_around_[table.value])});
  }

  [[nodiscard]] auto PartsOf(const LaidSequence& sequence) const -> Regions {
    Regions parts;
    const auto part = [&](LaidSequenceId id) {
      parts.push_back(layout_->RegionOf(id));
    };
    const auto ways = [&](std::span<const Way> taken) {
      for (const Way& way : taken) AddWait(parts, way.wait);
    };
    std::visit(
        Overloaded{
            [](const MatchesWhere&) {},
            [&](const Concatenates& concatenates) {
              if (concatenates.head.has_value()) part(*concatenates.head);
              ways(concatenates.to_tail);
              if (concatenates.tail.has_value()) part(*concatenates.tail);
              ways(concatenates.to_end);
            },
            [&](const MatchesThroughout& throughout) {
              part(throughout.sequence);
              AddWord(parts, throughout.waiting);
            },
            [&](const MatchesAtCount& at_count) {
              AddWait(parts, at_count.counted);
              AddWord(parts, at_count.between);
            },
            [&](const MatchesEither& either) {
              part(either.lhs);
              part(either.rhs);
            },
            [&](const MatchesTogether& together) {
              part(together.lhs);
              part(together.rhs);
              AddWord(parts, together.waiting);
            },
            [&](const MatchesBoth& both) {
              part(both.lhs.sequence);
              part(both.rhs.sequence);
              AddWord(parts, both.lhs.matched);
              AddWord(parts, both.rhs.matched);
              AddWord(parts, both.waiting);
            },
            [&](const MatchesFirst& first) { part(first.sequence); },
            [&](const MatchesRepeatedly& repeats) {
              part(repeats.body);
              AddWord(parts, repeats.again);
            },
            [&](const MatchesEvaluated& evaluated) {
              AddTable(parts, layout_->TableOf(evaluated.begins));
            },
            [&](const MatchesRunning& running) { part(running.sequence); }},
        sequence);
    return parts;
  }

  [[nodiscard]] auto PartsOf(const LaidProperty& property) const -> Regions {
    Regions parts;
    for (const LaidPropertyId operand : OperandsOf(property)) {
      parts.push_back(layout_->RegionOf(operand));
    }
    std::visit(
        Overloaded{
            [&](const SequenceMatches& matches) {
              parts.push_back(RegionOf(*layout_, matches.matches));
            },
            [&](const Implies& implies) {
              parts.push_back(RegionOf(*layout_, implies.antecedent));
            },
            [&](const AtNextStep& next) { AddWord(parts, next.due); },
            [](const Negates&) {}, [](const BothHold&) {},
            [](const EitherHolds&) {},
            [&](const BothAgree& agree) { AddWord(parts, agree.held); },
            [](const Selects&) {},
            [&](const Until& until) { AddWord(parts, until.again); },
            [&](const Aborts& aborts) {
              AddWord(parts, aborts.aborted);
              AddWord(parts, aborts.waiting);
            },
            [](const Begins&) {},
            [&](const Evaluated& evaluated) {
              AddTable(parts, evaluated.table);
            },
            // One that is kept stands for whoever asked for it, not as part of
            // what is still to be answered.
            [](const EndsMatch&) {},
            [&](const PairsMatches& pairs) {
              AddTable(parts, pairs.lhs.table);
              AddTable(parts, pairs.rhs.table);
              AddWord(parts, pairs.waiting);
            },
            [&](const TakesFirst& first) {
              AddTable(parts, first.of.table);
              AddWord(parts, first.waiting);
            }},
        property);
    return parts;
  }

  AttemptsLayout* layout_;
  // Where each table stands among those inside the one around it.
  std::vector<std::uint32_t> at_in_around_;
};

}  // namespace

void FindRegions(AttemptsLayout& layout) {
  RegionFinder(layout).Find();
}

auto RegionOf(const AttemptsLayout& layout, const ClockedSequence& clocked)
    -> KeptRegion {
  Regions parts{layout.RegionOf(clocked.sequence)};
  AddWord(parts, clocked.before);
  return Around(parts);
}

}  // namespace lyra::lowering::hir_to_mir
