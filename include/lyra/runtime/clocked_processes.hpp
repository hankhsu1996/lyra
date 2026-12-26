#pragma once

#include <algorithm>
#include <cstdint>
#include <deque>
#include <forward_list>
#include <map>
#include <span>
#include <unordered_map>
#include <utility>
#include <vector>

#include "lyra/base/function_ref.hpp"
#include "lyra/runtime/deferred_effects.hpp"
#include "lyra/runtime/effect_storage.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/observable.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/event_edge.hpp"

namespace lyra::runtime {

class ClockedEdge;
class Reaction;
class Runtime;
class RuntimeEffects;
class UsedPlace;
struct ClockedProcess;
struct PlaceUsers;
struct Trigger;

// One place one clocked process uses, among those using it for as long as the
// process waits with its clock.
struct PlaceUse : IntrusiveListNode<PlaceUse> {
  ClockedProcess* process = nullptr;
  PlaceUsers* users = nullptr;
};

// The processes waiting for one edge that use one place. The place tells them
// together, since an act on it has the edge run every one of them: once until
// one of them has run again, so telling them grows only with running them.
struct PlaceUsers {
  explicit PlaceUsers(UsedPlace& used) : place(&used) {
  }

  UsedPlace* place;
  // Whether the place tells them before it is next acted on, and those it tells
  // after them.
  bool to_be_told = false;
  PlaceUsers* next_to_be_told = nullptr;
  IntrusiveHList<PlaceUse> uses;
};

// A place clocked processes use, and which of them it is to tell. The place
// itself knows of this only while there are any to tell, so a write of a place
// whose users are told already costs what it does of a place with none.
class UsedPlace {
 public:
  explicit UsedPlace(Observable& place) : place_(&place) {
  }
  UsedPlace(const UsedPlace&) = delete;
  auto operator=(const UsedPlace&) -> UsedPlace& = delete;
  UsedPlace(UsedPlace&&) = delete;
  auto operator=(UsedPlace&&) -> UsedPlace& = delete;
  ~UsedPlace() = default;

  // Users of the place, none yet, kept for as long as this is.
  [[nodiscard]] auto AddUsers() -> PlaceUsers& {
    return users_.emplace_front(*this);
  }
  // Has `users` told before the place is next acted on, once.
  void TellBeforeActedOn(PlaceUsers& users) {
    if (users.to_be_told) {
      return;
    }
    users.to_be_told = true;
    users.next_to_be_told = std::exchange(to_be_told_, &users);
    place_->TellBeforeActedOn(*this);
  }
  // Tells each that is to be told.
  void TellUsers();
  // Visits every process using the place, to be told or not.
  void ForEachUser(base::FunctionRef<void(ClockedProcess&)> visit);

  // The record the place is put in while it has any to tell is held here while
  // it has none, so that telling over and over makes one. None is held before
  // the first is given.
  void HoldAside(Observable::RecordAside record) {
    aside_ = std::move(record);
  }
  [[nodiscard]] auto TakeAside() -> Observable::RecordAside {
    return std::move(aside_);
  }

 private:
  Observable::RecordAside aside_;
  Observable* place_;
  std::forward_list<PlaceUsers> users_;
  PlaceUsers* to_be_told_ = nullptr;
};
using UsedPlaces = std::unordered_map<Observable*, UsedPlace>;

// A static process that only reads storage and schedules nonblocking updates
// each time its clock ticks, so running it again with nothing it uses acted on
// schedules again what it scheduled last (LRM 10.4.2). It is run at an edge
// only where something it uses was acted on since its last run began, and is
// idle otherwise: an edge that finds it idle does nothing for it.
//
// What it uses is all its text reads and all it writes, whichever of them a run
// came to: an update it would schedule again leaves its target as it is only
// while nothing else has acted on the target. So how a register's text says
// that it holds makes no difference to when it runs.
//
// Being told of an act costs more than a small run does, and is of no use to a
// process that every edge runs. So one that edge after edge finds acted on is
// run at the next few with nothing told, as many as the stretch so far has
// earned, and then told again: it runs at most about twice as often as it has
// to, and a steady one is told once in eight runs.
struct ClockedProcess : IntrusiveListNode<ClockedProcess> {
  // Something is about to act on a place it uses, which still holds what it
  // held. Where it was idle, it runs now for each edge since then whose updates
  // have not begun to land, which each found it doing again what it did last:
  // it schedules what it would have at the edge, since this is the first act on
  // anything it uses, and it lands with that edge's updates.
  void BeforeActedOn() {
    acted_on = true;
    if (idle) {
      RunLate();
    }
  }
  void RunLate();

  // It is about to run. Answers whether it is to be told of what is acted on
  // from here on; where it is not, the next edge runs it whatever happens.
  [[nodiscard]] auto WatchesFromThisRun() -> bool {
    if (runs_untold > 0) {
      --runs_untold;
      return false;
    }
    runs_untold = next_runs_untold;
    next_runs_untold = std::min((2 * next_runs_untold) + 1, kMostRunsUntold);
    acted_on = false;
    return true;
  }
  // An edge found nothing it uses acted on.
  void GoIdle(std::uint64_t edge) {
    idle = true;
    idle_since = edge;
    runs_untold = 0;
    next_runs_untold = 0;
  }

  static constexpr std::uint32_t kMostRunsUntold = 7;

  Reaction* reaction = nullptr;
  // Its wait on the clock, enrolled on the clock itself only while it does not
  // wait with others.
  WaitMembership* clock_wait = nullptr;
  // The edge it waits for with others, none while it waits by itself.
  ClockedEdge* waits_with = nullptr;
  // Each place it uses.
  std::vector<PlaceUse> uses;
  bool acted_on = true;
  bool idle = false;
  // The first edge that found it idle, by the number its edge gave it.
  std::uint64_t idle_since = 0;
  // How many runs with nothing told follow the one it is told from, where the
  // edge after that one finds it acted on, and how many follow the next such.
  std::uint32_t runs_untold = 0;
  std::uint32_t next_runs_untold = 0;
};

// One edge of one clock, and the processes that wait for it together. The edge
// queues this once, and its turn runs the processes not idle, so an edge costs
// what changed in what its processes use, and not how many there are.
//
// The updates of a process that ran late have to land where they would have had
// it run at the edge, ahead of everything a later act scheduled, so a turn that
// finds a process idle leaves a marker among the nonblocking updates, and they
// land where it is (LRM 4.4.2.4, 10.4.2).
class ClockedEdge final : public Schedulable {
 public:
  ClockedEdge(
      Observable& place, const VariablePart& part, support::EventEdge edge,
      EffectStorage& storage, UsedPlaces& used_places);
  ClockedEdge(const ClockedEdge&) = delete;
  auto operator=(const ClockedEdge&) -> ClockedEdge& = delete;
  ClockedEdge(ClockedEdge&&) = delete;
  auto operator=(ClockedEdge&&) -> ClockedEdge& = delete;
  ~ClockedEdge();

  // The clock, and the part of it the edge is of.
  [[nodiscard]] auto Place() const -> Observable& {
    return *place_;
  }
  [[nodiscard]] auto Part() const -> const VariablePart& {
    return part_;
  }

  // The edge happened: its turn is queued, once however many come before it.
  void Reached(RuntimeEffects& effects);
  // Its turn. Each process runs as a landing of its own, so what one raises
  // leaves the others running, and this is never left.
  auto RunQueued(RuntimeEffects& effects) -> bool;

  // `process`, waiting nowhere, waits with the others from the next edge on,
  // which runs it. It uses `places`.
  void Join(ClockedProcess& process, std::span<Observable* const> places);
  // `process` waits with the others no more, whatever it owes having run.
  void Leave(ClockedProcess& process) noexcept;

  // Runs `process`, idle until now, for each edge that found it idle whose
  // updates have not begun to land, and has the next edge run it.
  void RunLate(Runtime& runtime, ClockedProcess& process);

  void ForEachProcess(base::FunctionRef<void(ClockedProcess&)> visit);
  // Visits those its turn, were it now, would run.
  void ForEachToRun(base::FunctionRef<void(ClockedProcess&)> visit);

 private:
  // Leaves a marker for the edge its turn has come for, behind every
  // nonblocking update scheduled so far, and answers the edge's number.
  auto LeaveMarker(RuntimeEffects& effects) -> std::uint64_t;
  // The updates have come to the earliest marker, so those held for its edge
  // land now.
  void ReachMarker(Runtime& runtime);

  Observable* place_;
  VariablePart part_;
  support::EventEdge edge_;
  EffectStorage* storage_;
  WaitMembership membership_;
  UsedPlaces* used_places_;
  // Those of its processes using each place, held with the others using it.
  std::unordered_map<Observable*, PlaceUsers*> users_of_;
  // Which of those not idle the turn going on looks at next, none where it has
  // looked at the last.
  ClockedProcess* next_to_look_at_ = nullptr;
  IntrusiveList<ClockedProcess> not_idle_;
  IntrusiveList<ClockedProcess> idle_;
  // The updates held for each edge whose marker has not been reached, the
  // earliest first, and the number of that edge.
  std::deque<DeferredEffects> held_;
  std::uint64_t first_held_ = 0;
};

// The run's clocked processes and the edges they wait for together.
//
// Which processes are clocked is settled as time first advances, once every
// process waits where it always will: one whose body states that it only reads
// storage and schedules updates, and that waits for one edge of a clock it does
// not use. It may wait on places it does use as well, as on an asynchronous
// reset: those waits stay its own, and wake it as they wake any process, each
// being an act on something it uses. Every other process waits by itself, as
// does each of two that schedule updates of one part, which would otherwise
// land now in one order and now in the other (LRM 4.7).
class ClockedProcesses {
 public:
  explicit ClockedProcesses(bool enabled) : enabled_(enabled) {
  }
  ClockedProcesses(const ClockedProcesses&) = delete;
  auto operator=(const ClockedProcesses&) -> ClockedProcesses& = delete;
  ClockedProcesses(ClockedProcesses&&) = delete;
  auto operator=(ClockedProcesses&&) -> ClockedProcesses& = delete;
  ~ClockedProcesses() = default;

  // `reaction` waits from here on at an event control on `triggers`, each
  // enrolled as the one of `watched` beside it.
  void Consider(
      Reaction& reaction, std::span<const Trigger> triggers,
      std::span<WaitMembership> watched);

  // Time is about to pass, with every process stopped: settles which processes
  // are clocked the first time, and later has each that had to wait by itself
  // for a while wait with the others again.
  void Settle(Runtime& runtime) {
    if (!candidates_.empty() || !returning_.empty()) {
      SettleThose(runtime);
    }
  }

  // Has each edge take its turn no earlier than the order of the reactions has
  // any of its processes take one.
  void TakeRanks();

  // `reaction`, whose execution something else is about to hold, waits by
  // itself from here on.
  void Release(Runtime& runtime, const Reaction& reaction);
  // `reaction` ended, and runs no more.
  void Forget(const Reaction& reaction) noexcept;
  // Some of the names of `place` are about to name another, so every process
  // using it, or waiting for an edge of it, waits by itself until time passes.
  void ReleaseUsersOf(Runtime& runtime, Observable& place);

 private:
  // One wait of a process and what it is on, held so that it says so still once
  // the member it is reached through names something else.
  class Watch {
   public:
    // `membership` waits on `part` of `place`.
    Watch(
        WaitMembership& membership, Observable* place,
        const VariablePart& part);

    [[nodiscard]] auto Membership() const -> WaitMembership& {
      return *membership_;
    }
    // The place it is on now, none where it is on none, and the part of it.
    [[nodiscard]] auto Place() const -> Observable*;
    [[nodiscard]] auto Part() const -> VariablePart;

   private:
    WaitMembership* membership_;
    Observable* place_;
    // Within what the member names, where it is reached through one.
    VariablePart part_;
  };
  struct Candidate {
    Reaction* reaction = nullptr;
    std::vector<Watch> watches;
  };
  // A process waiting by itself until time passes, and its wait on its clock.
  struct Returning {
    const Reaction* reaction = nullptr;
    Watch clock;
  };

  // Settles the candidates and those returning, where there are any.
  void SettleThose(Runtime& runtime);
  void Choose(Runtime& runtime);
  // Has `process`, which uses `places`, wait with the others for the edge
  // `clock` is on.
  void WaitTogether(
      Runtime& runtime, ClockedProcess& process, const Watch& clock,
      std::span<Observable* const> places);
  // Has `process` wait by itself, as it did before.
  static void WaitAlone(Runtime& runtime, ClockedProcess& process);
  auto EdgeOf(
      Runtime& runtime, Observable& place, const VariablePart& part,
      support::EventEdge edge) -> ClockedEdge&;

  // An edge of a part of a place, ordered with every other of that place.
  struct EdgeAt {
    Observable* place = nullptr;
    VariablePart part;
    support::EventEdge edge = support::EventEdge::kAnyChange;

    auto operator<(const EdgeAt& other) const -> bool;
  };

  bool enabled_;
  std::vector<Candidate> candidates_;
  UsedPlaces used_places_;
  std::map<EdgeAt, ClockedEdge> edges_;
  std::unordered_map<const Reaction*, ClockedProcess> processes_;
  std::vector<Returning> returning_;
};

}  // namespace lyra::runtime
