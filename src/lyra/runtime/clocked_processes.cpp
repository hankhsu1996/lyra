#include "lyra/runtime/clocked_processes.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <functional>
#include <iterator>
#include <optional>
#include <ranges>
#include <span>
#include <tuple>
#include <utility>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/base/function_ref.hpp"
#include "lyra/runtime/access_report.hpp"
#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/deferred_effects.hpp"
#include "lyra/runtime/effect_storage.hpp"
#include "lyra/runtime/interval_accumulator.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/observable.hpp"
#include "lyra/runtime/observation.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/reaction.hpp"
#include "lyra/runtime/region.hpp"
#include "lyra/runtime/run_work.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/event_edge.hpp"
#include "lyra/support/region.hpp"

namespace lyra::runtime {

namespace {

// A clocked process runs while it stands: the run is counted, and what it takes
// is charged to the process and not to whoever has it run.
class CountedRun {
 public:
  explicit CountedRun(const ClockedProcess& process)
      : counted_(*process.reaction) {
    if constexpr (kKeepsStatistics) {
      KeptWork& kept = TheKeptWork();
      ++kept.counts.clocked_processes_run;
      kept.CountWoken(*process.reaction);
      process.reaction->CountWokenThrough(*process.clock_wait);
    }
  }

 private:
  ProcedureRunUnderWay<kKeepsStatistics> counted_;
};

// Has the updates made while this stands kept in `held`. They are made in
// `region`, which holds no other for as long, and is given back those it held
// as this ends.
class HoldingUpdates {
 public:
  HoldingUpdates(
      DeferredEffects& region, DeferredEffects& held, EffectStorage& storage)
      : region_(&region), held_(&held), aside_(storage) {
    aside_.Append(region);
  }
  HoldingUpdates(const HoldingUpdates&) = delete;
  auto operator=(const HoldingUpdates&) -> HoldingUpdates& = delete;
  HoldingUpdates(HoldingUpdates&&) = delete;
  auto operator=(HoldingUpdates&&) -> HoldingUpdates& = delete;
  ~HoldingUpdates() {
    held_->Append(*region_);
    region_->Append(aside_);
  }

 private:
  DeferredEffects* region_;
  DeferredEffects* held_;
  DeferredEffects aside_;
};

// A part the process at `process` schedules an update of, as the run of
// positions it is: one step leads to a run of one, and the last step to the
// run's first position. The whole place is no step.
struct ScheduledPart {
  const Observable* place = nullptr;
  std::vector<std::int64_t> begin;
  // One past the last position the last step may be.
  std::int64_t end = 0;
  std::size_t process = 0;

  ScheduledPart(const AccessReport::PartOfPlace& at, std::size_t scheduled_by)
      : place(at.place), process(scheduled_by) {
    const std::span<const std::uint32_t> steps = at.part.path.Steps();
    begin.assign(steps.begin(), steps.end());
    if (at.part.run.has_value()) {
      begin.push_back(at.part.run->first);
      end = EndOf(*at.part.run);
    } else if (!begin.empty()) {
      end = begin.back() + 1;
    }
  }

  // Whether `other`, which begins no earlier, begins within this part.
  [[nodiscard]] auto Reaches(const ScheduledPart& other) const -> bool {
    if (place != other.place) {
      return false;
    }
    if (begin.empty()) {
      return true;
    }
    const std::size_t last = begin.size() - 1;
    return other.begin.size() > last && other.begin[last] < end &&
           std::equal(begin.begin(), begin.end() - 1, other.begin.begin());
  }
};

// Marks in `shares` each process that schedules an update of a part another
// one also does. Taken by where they begin, two parts meet exactly where the
// earlier one reaches the later, and one that does not reach a part reaches
// nothing after it. So each part is held against the latest that reaches it.
// Any other that reaches it reaches that one too and was held against it, or
// against one between them, so a second process among them is marked already.
void MarkThoseSharingATarget(
    std::vector<ScheduledPart>& scheduled, std::vector<bool>& shares) {
  std::ranges::sort(
      scheduled, [](const ScheduledPart& a, const ScheduledPart& b) {
        if (a.place != b.place) {
          return std::less<>{}(a.place, b.place);
        }
        return a.begin < b.begin;
      });
  std::vector<const ScheduledPart*> before;
  for (const ScheduledPart& each : scheduled) {
    while (!before.empty() && !before.back()->Reaches(each)) {
      before.pop_back();
    }
    if (!before.empty() && before.back()->process != each.process) {
      shares[before.back()->process] = true;
      shares[each.process] = true;
    }
    before.push_back(&each);
  }
}

}  // namespace

void ClockedProcess::RunLate() {
  waits_with->RunLate(AsRuntime(CurrentRuntime()), *this);
}

// Those told leave the list first, so a place acted on over and over tells
// each once.
void UsedPlace::TellUsers() {
  while (PlaceUsers* const users = to_be_told_) {
    to_be_told_ = users->next_to_be_told;
    users->to_be_told = false;
    users->uses.ForEach([](PlaceUse& use) { use.process->BeforeActedOn(); });
  }
}

void UsedPlace::ForEachUser(base::FunctionRef<void(ClockedProcess&)> visit) {
  for (PlaceUsers& users : users_) {
    users.uses.ForEach([&](PlaceUse& use) { visit(*use.process); });
  }
}

ClockedEdge::ClockedEdge(
    Observable& place, const VariablePart& part, support::EventEdge edge,
    EffectStorage& storage, UsedPlaces& used_places)
    : Schedulable(SchedulableKind::kClockedEdge),
      place_(&place),
      part_(part),
      edge_(edge),
      storage_(&storage),
      used_places_(&used_places) {
}
ClockedEdge::~ClockedEdge() = default;

void ClockedEdge::Reached(RuntimeEffects& effects) {
  if (!Linked()) {
    effects.PlaceWoken(*this, WakePlacement::kActiveRegion, kActiveRegionSet);
  }
}

// The marker is left once a process is found idle, since an edge that runs
// every process owes nothing. What a process run here schedules may so come
// before the marker or after it, and no answer shows which: each part has one
// process scheduling it.
auto ClockedEdge::RunQueued(RuntimeEffects& effects) -> bool {
  std::optional<std::uint64_t> marker;
  const auto this_edge = [&] {
    if (!marker.has_value()) {
      marker = LeaveMarker(effects);
    }
    return *marker;
  };
  if (!idle_.Empty()) {
    this_edge();
  }
  Runtime& runtime = AsRuntime(effects);
  Reaction* evaluating = nullptr;
  next_to_look_at_ = not_idle_.Front();
  // Nothing asks how much the slot has run until this turn is over, so its
  // processes are counted together.
  std::uint64_t ran_uncounted = 0;
  auto run_each = [&] {
    while (ClockedProcess* const process = next_to_look_at_) {
      next_to_look_at_ = not_idle_.Next(*process);
      if (!process->acted_on) {
        process->GoIdle(this_edge());
        process->Unlink();
        idle_.PushBack(*process);
        continue;
      }
      Reaction& reaction = *process->reaction;
      // One a wait of its own woke runs when its turn comes.
      if (!reaction.IsBlocked()) {
        continue;
      }
      const bool watches = process->WatchesFromThisRun();
      {
        const CountedRun counted(*process);
        ++ran_uncounted;
        runtime.RunExecution<kKeepsStatistics>(reaction, evaluating);
      }
      // An error ends the process and leaves this turn, so one that comes here
      // stands; and as it only schedules updates, every place it read holds
      // still what the run read.
      if (watches) {
        for (const PlaceUse& use : process->uses) {
          use.users->place->TellBeforeActedOn(*use.users);
        }
      }
    }
  };
  const base::FunctionRef<void()> run(run_each);
  while (true) {
    const std::expected<void, Unwound> ran = CatchUnwind(run);
    runtime.CountProcesses(std::exchange(ran_uncounted, 0));
    if (ran.has_value()) {
      return false;
    }
    if (evaluating == nullptr) {
      ResumeUnwind(ran.error());
    }
    runtime.LandEvaluation(evaluating, ran.error());
    // What it raised may have asked the run to end, and no process runs once
    // one has.
    if (!runtime.TimeMovesOn()) {
      return false;
    }
  }
}

auto ClockedEdge::LeaveMarker(RuntimeEffects& effects) -> std::uint64_t {
  held_.emplace_back(*storage_);
  effects.EffectsAt(effects.Now(), kActiveRegionSet.nba).Emplace([this] {
    ReachMarker(AsRuntime(CurrentRuntime()));
  });
  return first_held_ + held_.size() - 1;
}

// The marker is gone from here on, so what is acted on as the updates land runs
// nothing late for this edge.
void ClockedEdge::ReachMarker(Runtime& runtime) {
  runtime.RunNext(held_.front());
  held_.pop_front();
  ++first_held_;
}

void ClockedEdge::Join(
    ClockedProcess& process, std::span<Observable* const> places) {
  if (!membership_.Linked()) {
    Trigger clock;
    clock.observable = place_;
    clock.part = part_;
    clock.observation = Observation::OnReaching();
    clock.edge = edge_;
    EnrolOnPlace(membership_, Observer(this), WritesTold::kEach, clock);
  }
  process.waits_with = this;
  process.acted_on = true;
  process.idle = false;
  not_idle_.PushBack(process);
  process.uses = std::vector<PlaceUse>(places.size());
  for (auto&& [use, place] : std::views::zip(process.uses, places)) {
    PlaceUsers*& users = users_of_[place];
    if (users == nullptr) {
      users =
          &used_places_->try_emplace(place, *place).first->second.AddUsers();
    }
    use.process = &process;
    use.users = users;
    users->uses.PushBack(use);
  }
  SetRank(std::max(Rank(), process.reaction->Rank()));
}

void ClockedEdge::Leave(ClockedProcess& process) noexcept {
  if (next_to_look_at_ == &process) {
    next_to_look_at_ = not_idle_.Next(process);
  }
  process.Unlink();
  process.uses.clear();
  process.waits_with = nullptr;
  if (not_idle_.Empty() && idle_.Empty()) {
    membership_.Unlink();
  }
}

void ClockedEdge::RunLate(Runtime& runtime, ClockedProcess& process) {
  process.idle = false;
  process.Unlink();
  not_idle_.PushBack(process);
  Reaction& reaction = *process.reaction;
  const std::uint64_t end = first_held_ + held_.size();
  for (std::uint64_t edge = std::max(process.idle_since, first_held_);
       edge != end; ++edge) {
    const HoldingUpdates holding(
        runtime.EffectsHeldNow(kActiveRegionSet.nba), held_[edge - first_held_],
        *storage_);
    const CountedRun counted(process);
    runtime.CountProcesses(1);
    reaction.RunQueued(runtime);
    if (reaction.HasEnded()) {
      return;
    }
  }
}

void ClockedEdge::ForEachProcess(
    base::FunctionRef<void(ClockedProcess&)> visit) {
  not_idle_.ForEach(visit);
  idle_.ForEach(visit);
}

void ClockedEdge::ForEachToRun(base::FunctionRef<void(ClockedProcess&)> visit) {
  not_idle_.ForEach([&](ClockedProcess& process) {
    if (process.acted_on) {
      visit(process);
    }
  });
}

ClockedProcesses::Watch::Watch(
    WaitMembership& membership, Observable* place, const VariablePart& part)
    : membership_(&membership), place_(place), part_(part) {
  if (const ErasedReference* const through =
          membership.deciding_and_through.Through()) {
    part_.path = part.path.StripPrefix(through->path);
  }
}

auto ClockedProcesses::Watch::Place() const -> Observable* {
  const ErasedReference* const through =
      membership_->deciding_and_through.Through();
  return through != nullptr ? through->ReportsTo() : place_;
}

auto ClockedProcesses::Watch::Part() const -> VariablePart {
  const ErasedReference* const through =
      membership_->deciding_and_through.Through();
  return through != nullptr
             ? VariablePart{.path = through->path.Join(part_.path), .run = part_.run}
             : part_;
}

void ClockedProcesses::Consider(
    Reaction& reaction, std::span<const Trigger> triggers,
    std::span<WaitMembership> watched) {
  const abi::AccessSummary* const summary = reaction.Summary();
  if (!enabled_ || summary == nullptr ||
      (!summary->only_accesses_storage && summary->trampoline == nullptr)) {
    return;
  }
  Candidate& candidate =
      candidates_.emplace_back(Candidate{.reaction = &reaction, .watches = {}});
  for (auto&& [trigger, membership] : std::views::zip(triggers, watched)) {
    candidate.watches.emplace_back(
        membership, trigger.observable, trigger.part);
  }
}

void ClockedProcesses::SettleThose(Runtime& runtime) {
  if (!candidates_.empty()) {
    Choose(runtime);
    candidates_.clear();
    candidates_.shrink_to_fit();
  }
  for (const auto& [reaction, clock] : std::exchange(returning_, {})) {
    const auto at = processes_.find(reaction);
    if (at == processes_.end()) {
      continue;
    }
    ClockedProcess& process = at->second;
    const std::optional<AccessReport::BodyUses> uses =
        AccessReport::UsesOf(reaction->Summary(), reaction->Object());
    if (!uses.has_value() || clock.Place() == nullptr ||
        std::ranges::binary_search(uses->places, clock.Place())) {
      processes_.erase(at);
      continue;
    }
    // It shares no target it did not when it was chosen: a name comes to mean
    // another object only where a continuous assignment drives the variable,
    // which no procedure may write (LRM 10.3.2).
    WaitTogether(runtime, process, clock, uses->places);
  }
}

void ClockedProcesses::Choose(Runtime& runtime) {
  struct Eligible {
    Reaction* reaction;
    const Watch* clock;
    std::vector<Observable*> places;
  };
  std::vector<Eligible> eligible;
  std::vector<ScheduledPart> scheduled;
  for (const Candidate& candidate : candidates_) {
    Reaction& reaction = *candidate.reaction;
    if (!reaction.IsBlocked() || reaction.ProcessIfMade() != nullptr ||
        reaction.RegionWokenIn() != support::Region::kActive) {
      continue;
    }
    std::optional<AccessReport::BodyUses> uses =
        AccessReport::UsesOf(reaction.Summary(), reaction.Object());
    if (!uses.has_value()) {
      continue;
    }
    // A wait on what the body uses stays the process's own.
    auto not_used =
        candidate.watches | std::views::filter([&](const Watch& at) {
          return !std::ranges::binary_search(uses->places, at.Place());
        });
    if (std::ranges::distance(not_used) != 1) {
      continue;
    }
    // An edge wakes all of a clock's processes at once, which is no different
    // only where being reached is all that wakes each.
    const Watch& clock = not_used.front();
    if (clock.Place() == nullptr || !clock.Membership().IsQueuedByReaching()) {
      continue;
    }
    for (const AccessReport::PartOfPlace& part : uses->scheduled) {
      scheduled.emplace_back(part, eligible.size());
    }
    eligible.push_back(
        {.reaction = &reaction,
         .clock = &clock,
         .places = std::move(uses->places)});
  }
  std::vector<bool> shares(eligible.size(), false);
  MarkThoseSharingATarget(scheduled, shares);
  for (std::size_t each = 0; each < eligible.size(); ++each) {
    if (shares[each]) {
      continue;
    }
    const auto& [reaction, clock, places] = eligible[each];
    ClockedProcess& process = processes_[reaction];
    process.reaction = reaction;
    process.clock_wait = &clock->Membership();
    WaitTogether(runtime, process, *clock, places);
  }
}

void ClockedProcesses::WaitTogether(
    Runtime& runtime, ClockedProcess& process, const Watch& clock,
    std::span<Observable* const> places) {
  ClockedEdge& edge =
      EdgeOf(runtime, *clock.Place(), clock.Part(), process.clock_wait->edge);
  clock.Place()->Withdraw(clock.Part(), *process.clock_wait);
  edge.Join(process, places);
}

// An edge whose turn has not come would have run it, so its own wait answers
// for that edge.
void ClockedProcesses::WaitAlone(Runtime& runtime, ClockedProcess& process) {
  ClockedEdge& edge = *process.waits_with;
  Reaction& reaction = *process.reaction;
  if (process.idle) {
    edge.RunLate(runtime, process);
    if (reaction.HasEnded()) {
      return;
    }
  }
  edge.Leave(process);
  edge.Place().Enrol(edge.Part(), *process.clock_wait);
  if (edge.Linked()) {
    reaction.Reached(runtime, *process.clock_wait);
  }
}

auto ClockedProcesses::EdgeAt::operator<(const EdgeAt& other) const -> bool {
  if (place != other.place) {
    return std::less<>{}(place, other.place);
  }
  const ByStep before;
  if (before(part.path, other.part.path)) return true;
  if (before(other.part.path, part.path)) return false;
  return std::tie(part.run, edge) < std::tie(other.part.run, other.edge);
}

auto ClockedProcesses::EdgeOf(
    Runtime& runtime, Observable& place, const VariablePart& part,
    support::EventEdge edge) -> ClockedEdge& {
  return edges_
      .try_emplace(
          EdgeAt{.place = &place, .part = part, .edge = edge}, place, part,
          edge, runtime.StorageForEffects(), used_places_)
      .first->second;
}

void ClockedProcesses::TakeRanks() {
  for (auto& [at, edge] : edges_) {
    std::uint32_t rank = 0;
    auto take = [&](const ClockedProcess& process) {
      rank = std::max(rank, process.reaction->Rank());
    };
    edge.ForEachProcess(base::FunctionRef<void(ClockedProcess&)>(take));
    edge.SetRank(rank);
  }
}

void ClockedProcesses::Release(Runtime& runtime, const Reaction& reaction) {
  const auto at = processes_.find(&reaction);
  if (at == processes_.end()) {
    return;
  }
  if (at->second.waits_with != nullptr) {
    WaitAlone(runtime, at->second);
  }
  processes_.erase(&reaction);
}

void ClockedProcesses::Forget(const Reaction& reaction) noexcept {
  const auto at = processes_.find(&reaction);
  if (at == processes_.end()) {
    return;
  }
  if (ClockedEdge* const edge = at->second.waits_with; edge != nullptr) {
    edge->Leave(at->second);
  }
  processes_.erase(at);
}

void ClockedProcesses::ReleaseUsersOf(Runtime& runtime, Observable& place) {
  if (processes_.empty()) {
    return;
  }
  std::vector<const Reaction*> using_it;
  auto note = [&](const ClockedProcess& process) {
    using_it.push_back(process.reaction);
  };
  if (const auto used = used_places_.find(&place); used != used_places_.end()) {
    used->second.ForEachUser(base::FunctionRef<void(ClockedProcess&)>(note));
  }
  // The whole place comes before every part of it.
  const EdgeAt first{
      .place = &place, .part = {}, .edge = support::EventEdge::kAnyChange};
  for (auto at = edges_.lower_bound(first);
       at != edges_.end() && at->first.place == &place; ++at) {
    at->second.ForEachProcess(base::FunctionRef<void(ClockedProcess&)>(note));
  }

  for (const Reaction* const reaction : using_it) {
    const auto at = processes_.find(reaction);
    if (at == processes_.end() || at->second.waits_with == nullptr) {
      continue;
    }
    const ClockedEdge& edge = *at->second.waits_with;
    returning_.push_back(
        {.reaction = reaction,
         .clock = {*at->second.clock_wait, &edge.Place(), edge.Part()}});
    WaitAlone(runtime, at->second);
  }
}

}  // namespace lyra::runtime
