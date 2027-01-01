#pragma once

#include <memory>
#include <span>
#include <vector>

#include "lyra/runtime/access_report.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/trigger.hpp"

namespace lyra::abi {
struct AccessSummary;
}  // namespace lyra::abi

namespace lyra::runtime {

class Reaction;
class ReactionTable;
class RuntimeProcess;

// The order a pass of a region run until it is empty takes the reactions woken
// in it in, beyond the order they were placed in. The standard leaves that
// order open (LRM 4.7), and a reaction that runs before another woken reaction
// computes one of its inputs reads the old value and runs again once the new
// one lands. So a reaction one change can reach along two ways that arrive at
// different times in a pass, or along a way through a loop, runs after every
// reaction writing what it reads, unless they wake each other. Any other runs
// once a change however it is ordered, and pays nothing for the order.
//
// What each process writes is a hint its definition states, which the ranking
// reads afresh against the process's object each time it ranks, so the run
// keeps none of it, and counts until the process ends. A writer is a reaction,
// the update of what an object's carried drives give, which writes each place
// whole, or a static process run as a coroutine, but only a reaction is ranked.
// An update runs before whatever the change queuing it woke, so what it writes
// arrives with that change. A coroutine stops where its body says, which no
// order moves, and waits wherever it has reached, which no ranking between two
// slots sees, so its writes are taken to arrive at the start of a pass. From
// those writes the reactions a write wakes are found through the waits the
// write reaches -- for a net, under every name of the physical nets the write
// lands in, whichever of them the writer and the reader each named, since the
// ports joining them are settled only once the design has been built (LRM
// 23.3.3.7, 10.11) -- so the graph runs from the reactions' writes through
// waits to readers across the whole run, and a coroutine's writes only mark
// what they reach in it as reached at the start. A run whose reactions write
// nothing as they run, every write of theirs landing in the NBA region, builds
// no graph.
// Each node takes the one time at which what reaches it arrives, or that there
// are several, and a ranked reaction takes the height of its strongly connected
// component over the condensation of that graph. The graph lasts only while
// the reactions are ranked: the run keeps nothing of it but each rank. A
// reaction no rank orders stays where it was placed, and runs before every
// ranked one.
//
// The queue a reaction is placed in reads its rank, and is what keeps the
// order: this only says what each rank is, between two time slots, when no
// ranked reaction waits in a queue.
//
// The order is no meaning of any construct: a missing edge costs a run more,
// and an extra one a rank that need not be, never a value. So a run that turns
// it off ranks nothing, and takes each execution in the order it was queued
// (`RunOptimization::kOrderWakeups`).
//
// The same writes and waits say, once a time slot is given up, which of the
// processes kept going there wake which, and through what storage, as a
// compiler reporting a cycle names each step of it from the links it already
// holds. That is found then, with ranking off as well.
class ReactionOrder {
 public:
  // One process waking another, or itself, by a write: the procedure woken,
  // the one writing, and the storage the write lands in.
  struct Wake {
    ProcedureId woken;
    ProcedureId writer;
    WrittenStorage storage;

    auto operator==(const Wake&) const -> bool = default;
  };

  explicit ReactionOrder(bool enabled);

  // `process`, a static process run as a coroutine and the procedure
  // `procedure` names, writes what `summary` states read on `object`, which is
  // all it and the threads it starts write. It is released as it ends like any
  // other, so the order holds it weakly, and its procedure is kept beside it,
  // since a thread it started can go on writing after it has ended.
  void AddCoroutine(
      ProcedureId procedure, std::weak_ptr<RuntimeProcess> process,
      const abi::AccessSummary* summary, void* object);

  // Each wake among `procedures`, once each, the writers taken in the order of
  // `procedures` and each one's writes in the order its definition states
  // them. A wake is what the text states, so a write on a branch the slot did
  // not take is one too, and a write of a thread a procedure started is that
  // procedure's, whether or not its static process has ended. A process is
  // woken here by what a write reaches while it waits there: a reaction
  // always, an activation where it is parked, which one woken and not yet run
  // is not. A write stated by nothing wakes no one here: a nonblocking one,
  // which lands once a pass is over and so orders nothing in one; one through a
  // class handle, a virtual interface or foreign code, whose storage is known
  // only as it runs (LRM 11.5.3); and one by a process the source does not
  // declare, which no definition states.
  [[nodiscard]] auto WakesAmong(
      ReactionTable& reactions, std::span<const ProcedureId> procedures) const
      -> std::vector<Wake>;

  // Which of `reactions` wait where a write of their own lands, under whatever
  // name of the storage either is, so that the write reaches the wait as it is
  // made. A wait that only an update such a write queues reaches is not among
  // them. Each write stated is walked once, and so is each list of waits for
  // each whole it stands in, however many writes reach it.
  [[nodiscard]] static auto WaitingWhereTheyWrite(
      std::span<Reaction* const> reactions) -> std::vector<Reaction*>;

  // What the reactions watch or which of them run changed: a reaction's wait is
  // built, so the writes stated may reach waits they did not, or a reaction
  // ended, so it writes nothing more. A coroutine that ends writes nothing more
  // either, which the next ranking reads off it. A driven name coming to be
  // kept in other storage changes neither: what waits on it is reached by the
  // same writes, at the same place in the pass.
  void MarkStale() noexcept {
    stale_ = true;
  }

  // Whether a coroutine that writes was added, or the order was marked stale,
  // since the reactions were last ranked.
  [[nodiscard]] auto IsStale() const noexcept -> bool {
    return stale_;
  }

  // Ranks `reactions` afresh by the writes of the writers that have not ended.
  // Asked where the order is stale, between two time slots, with no ranked
  // reaction in a queue and each waiting on every place it watches: ranking
  // walks every write stated and the waits it reaches, each whole once however
  // many writes reach it, and the reactions build their waits across the passes
  // of time zero, so each slot runs under the order the slots before it left,
  // and time zero under none. A wait watching what an evaluation reaches (LRM
  // 9.4.2) enrols afresh each pass, so it is ranked by what it watched when the
  // reactions last were: a write it misses costs a run more.
  void Rank(ReactionTable& reactions);

 private:
  // What a writer's writes are read off: the summary its definition states,
  // read on its object.
  struct StatedWrites {
    const abi::AccessSummary* summary = nullptr;
    void* object = nullptr;
  };

  // A static process run as a coroutine that writes, the procedure it is, and
  // what its writes are read off.
  struct CoroutineWriter {
    ProcedureId procedure;
    std::weak_ptr<RuntimeProcess> process;
    StatedWrites writes;
  };

  bool orders_ = true;
  std::vector<CoroutineWriter> coroutines_;
  // What one writer writes, read into it afresh for each writer as the
  // reactions are ranked.
  AccessReport writes_ = AccessReport::ForWrites();
  bool stale_ = false;
  // The reactions holding a rank, each given none again before ranking afresh.
  std::vector<Reaction*> ranked_;
};

}  // namespace lyra::runtime
