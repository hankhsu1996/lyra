#pragma once

#include <algorithm>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <deque>
#include <limits>
#include <memory>
#include <vector>

#include "lyra/runtime/access_report.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/schedulable.hpp"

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
// the update of a drive the run carries, which writes its target whole, or a
// static process run as a coroutine, but only the first two are ranked: a
// coroutine stops where its body says, which no order moves, and waits
// wherever it has reached, which no ranking between two slots sees, so its
// writes are taken to arrive at the start of a pass. From those writes the
// reactions a write wakes are found through the waits the write reaches -- for
// a net, under every name of the physical nets the write lands in, whichever
// of them the writer and the reader each named, since the ports joining them
// are settled only once the design has been built (LRM 23.3.3.7, 10.11) -- so
// the graph runs from the reactions' writes through waits to readers across
// the whole run, and a coroutine's writes only mark what they reach in it as
// reached at the start. A run whose reactions write nothing as they run, every
// write of theirs landing in the NBA region, builds no graph.
// Each node takes the earliest and the latest arrival of what reaches it, and
// a ranked reaction takes the height of its strongly connected component over
// the condensation of that graph. A reaction no rank orders stays where it was
// placed, and runs before every ranked one.
//
// The engine sets a ranked reaction aside under its rank as it takes it off
// its queue, and takes the one set aside under the lowest rank only once the
// queue is empty. Taking is the one point every execution passes: one enters
// a queue through a wake, through a wait placing its own reaction again,
// through a pass handing on what it met twice, or within a whole list as a
// region's events are moved (LRM 4.5). Each rank holds a list, and which
// ranks hold one is kept as bits, a word per 64 ranks, as a priority run
// queue keeps it. A reaction leaves its list as it leaves any queue, so a
// list's bit is cleared once the take finds the list empty.
//
// The order is no meaning of any construct: a missing edge costs a run more,
// and an extra one a rank that need not be, never a value. So a run that turns
// it off ranks nothing, and takes each execution in the order it was queued
// (`RunOptimization::kOrderWakeups`).
class ReactionOrder {
 public:
  explicit ReactionOrder(bool enabled);

  // `process`, a static process run as a coroutine, writes as it runs what
  // `summary` states read on `object`, which is all it writes. It is released
  // as it ends like any other, so the order holds it weakly.
  void AddCoroutine(
      std::weak_ptr<RuntimeProcess> process, const abi::AccessSummary* summary,
      void* object);

  // What the reactions watch, or which of them run, changed: a reaction's wait
  // is built, so the writes stated may reach places they did not, or a
  // reaction ended, so it writes nothing more. A coroutine that ends writes
  // nothing more either, which the next ranking reads off it.
  void MarkStale() noexcept {
    stale_ = true;
  }

  // Ranks `reactions` afresh if a coroutine that writes was added, or the
  // order was marked stale, since they last were, by the writes of the writers
  // that have not ended. Asked between two time slots, with nothing set aside:
  // ranking afresh walks every write stated and the waits it reaches, each
  // whole once however many writes reach it, and the reactions build their
  // waits across the passes of time zero, so each slot runs under the order
  // the slots before it left, and time zero under none. A wait watching what
  // an evaluation reaches (LRM 9.4.2) enrols afresh each pass, so it is ranked
  // by what it watched when the reactions last were: a write it misses costs a
  // run more.
  void RankIfStale(ReactionTable& reactions) {
    if (stale_) [[unlikely]] {
      RankAfresh(reactions);
    }
  }

  // Sets `execution`, taken off its queue, aside under its rank.
  void SetAside(Schedulable& execution) noexcept {
    const std::uint32_t rank = execution.Rank();
    by_rank_[rank].PushBack(execution);
    const std::size_t word = rank / kRanksPerWord;
    nonempty_ranks_[word] |= std::uint64_t{1} << (rank % kRanksPerWord);
    lowest_word_ = std::min(lowest_word_, word);
  }

  // The reaction set aside under the lowest rank, taken off its list; none
  // where nothing is set aside.
  [[nodiscard]] auto TakeLowest() noexcept -> Schedulable* {
    while (lowest_word_ != kNothingSetAside) {
      if (lowest_word_ == nonempty_ranks_.size()) {
        lowest_word_ = kNothingSetAside;
        break;
      }
      std::uint64_t& word = nonempty_ranks_[lowest_word_];
      if (word == 0) {
        ++lowest_word_;
        continue;
      }
      IntrusiveList<Schedulable>& list =
          by_rank_[(lowest_word_ * kRanksPerWord) + std::countr_zero(word)];
      Schedulable* const taken = list.PopFront();
      if (list.Empty()) {
        word &= word - 1;
      }
      if (taken != nullptr) {
        return taken;
      }
    }
    return nullptr;
  }

  // Whether a reaction is set aside, which the pass setting it aside still
  // holds of its slot.
  [[nodiscard]] auto HoldsSetAside() const noexcept -> bool;

  // Puts every reaction set aside at the back of `queue`, lowest rank first,
  // where a pass is left before it has run them.
  void PutBack(IntrusiveList<Schedulable>& queue) noexcept;

 private:
  static constexpr std::size_t kRanksPerWord = 64;
  // The first word that may hold a rank something is set aside under, where
  // nothing is: every pass ends by asking for the lowest, which this makes one
  // compare.
  static constexpr std::size_t kNothingSetAside =
      std::numeric_limits<std::size_t>::max();

  void RankAfresh(ReactionTable& reactions);

  // A static process run as a coroutine that writes, and what its writes are
  // read off as the reactions are ranked.
  struct CoroutineWriter {
    std::weak_ptr<RuntimeProcess> process;
    const abi::AccessSummary* summary;
    void* object;
  };

  bool orders_ = true;
  std::vector<CoroutineWriter> coroutines_;
  // What one writer writes, read into it afresh for each writer as the
  // reactions are ranked.
  AccessReport writes_ = AccessReport::ForWrites();
  bool stale_ = false;
  // The executions holding a rank, each given none again before ranking
  // afresh.
  std::vector<Schedulable*> ranked_;
  // The reactions set aside under each rank, the first unused: an unranked
  // reaction holds rank zero.
  std::deque<IntrusiveList<Schedulable>> by_rank_;
  // Which ranks hold a list that may not be empty, and the first word that may
  // hold one.
  std::vector<std::uint64_t> nonempty_ranks_;
  std::size_t lowest_word_ = kNothingSetAside;
};

}  // namespace lyra::runtime
