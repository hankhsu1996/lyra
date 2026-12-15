#pragma once

#include <array>
#include <cstdint>
#include <optional>
#include <span>
#include <string>
#include <unordered_set>

#include "lyra/support/region.hpp"

namespace lyra::runtime {

class Schedulable;

// What the passes of one region did over the whole run.
struct RegionWork {
  std::uint64_t passes = 0;
  // What it took off its queue and ran: activations resumed and reactions
  // evaluated.
  std::uint64_t executions_run = 0;
  // Runs of one that had already run in the same execution of a region (LRM
  // 4.5's execute_region): one begins with a pass of a region other than the
  // one last executed, or with a move of another region's events into it, and
  // the region's own passes after that continue it. The runs an order of the
  // region's work could have saved.
  std::uint64_t executions_run_again = 0;
  // Reactions taken off its queue and set aside under their rank, to run once
  // the queue is empty (`ReactionOrder`).
  std::uint64_t executions_set_aside = 0;
  std::uint64_t deferred_effects_run = 0;
  std::uint64_t timers_fired = 0;
};

// How many times the run did each kind of its own work, counted where the
// work is done, as a compiler counts its own. Only the build of the runtime
// shipped for counting counts anything: a count is work on every event, which a
// run nobody asked to count would otherwise pay for.
struct RunWork {
  std::uint64_t time_slots = 0;
  std::array<RegionWork, support::kRegionCount> regions{};
  std::uint64_t executions_run_at_the_occurrence = 0;
  // Each occurrence told to the waits it reaches: a write of a place, an event
  // triggered, an object expiring, the net change an interval left.
  std::uint64_t changes_told = 0;
  std::uint64_t memberships_reached = 0;
  std::uint64_t executions_woken = 0;
  // How many reactions the order last ranked, and how many waits and lists of
  // waits all its rankings visited together.
  std::uint64_t reactions_ranked = 0;
  std::uint64_t ranking_visits = 0;
  // How many names' contributions the resolutions of physical nets folded,
  // summed over every resolution, which is what resolving costs.
  std::uint64_t net_names_folded = 0;
};

// What a counting run keeps: its counts, and the region whose execution is
// under way with what has run in it. The process holds one, as a compiler
// holds its statistics, because what ends has to leave it and reaches no run
// to do so.
struct KeptWork {
  RunWork counts;
  std::optional<support::Region> executing;
  std::unordered_set<const Schedulable*> ran_in_execution;

  // A time slot begins, and with it the slot's first execution of a region,
  // since none spans two slots.
  void SlotBegins();
  // A pass of `region` begins within an execution of `executed`, which
  // begins anew unless the last pass was within one of it too and this pass is
  // of `executed` itself.
  void PassBegins(support::Region region, support::Region executed);
  // `scheduled` runs in the pass under way, answering whether it already ran
  // in this execution of the region.
  auto RunsAgain(const Schedulable& scheduled) -> bool;
  [[nodiscard]] auto WorkOf(support::Region region) -> RegionWork&;
};

[[nodiscard]] auto TheKeptWork() -> KeptWork&;

// The file the run's options ask its statistics to be written to, the last of
// them where several do.
[[nodiscard]] auto RunStatisticsFile(std::span<const std::string> plusargs)
    -> std::optional<std::string>;

// The statistics as a run writes them: its work, each kind by name, read as the
// compiler's own statistics are read.
[[nodiscard]] auto RunStatisticsText(const RunWork& work) -> std::string;

}  // namespace lyra::runtime
