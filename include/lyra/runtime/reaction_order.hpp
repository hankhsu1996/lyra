#pragma once

#include <algorithm>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <deque>
#include <memory>
#include <span>
#include <variant>
#include <vector>

#include "lyra/runtime/access_report.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/schedulable.hpp"

namespace lyra::runtime {

class Reaction;
class RuntimeProcess;

// The order a pass of a region run until it is empty takes the reactions woken
// in it in, beyond the order they were placed in. The standard leaves that
// order open (LRM 4.7), and a reaction that runs before another woken reaction
// computes one of its inputs reads the old value and runs again once the new
// one lands. So a reaction that one pass can wake more than once -- two
// processes writing what it reads, one and anything else, or one a loop runs
// again -- runs after every reaction writing what it reads, unless they wake
// each other.
//
// What each process writes is a hint its definition states, which the run
// takes as the process is registered, and counts until the process ends. A
// writer is a reaction or a process run as a coroutine, but only a reaction is
// ranked: a coroutine stops where its body says, which no order moves. From
// those writes the reaction a write wakes is found through the memberships the
// write reaches -- for a net, under every name of the physical nets the write
// lands in, whichever of them the writer and the reader each named, since the
// ports joining them are settled only once the design has been built (LRM
// 23.3.3.7, 10.11) -- so the edges are writer to reader across the whole run,
// and each reaction ranked takes the height of its strongly connected component
// over the condensation of that graph. A reaction no rank orders stays where it
// was placed, and runs before every ranked one.
//
// The engine sets a ranked reaction aside under its rank as it takes it off
// its queue, and takes the one set aside under the lowest rank only once the
// queue is empty: every wake places a reaction as it would with no order, and
// nothing but the take changes. Each rank holds a list, and which ranks hold
// one is kept as bits, a word per 64 ranks, as a priority run queue keeps it.
// A reaction leaves its list as it leaves any queue, so a list's bit is
// cleared once the take finds the list empty.
//
// The order is no meaning of any construct: a missing edge costs a run more,
// and an extra one a rank that need not be, never a value. So a run that turns
// it off keeps no write, ranks nothing, and takes each execution in the order
// it was queued (`RunOptimization::kOrderWakeups`).
class ReactionOrder {
 public:
  // What writes a process: a reaction, which the run keeps for the whole run
  // and asks whether it has ended, or a process run as a coroutine, which is
  // released as it ends like any other, so the order holds it weakly.
  using Writer = std::variant<Reaction*, std::weak_ptr<RuntimeProcess>>;

  explicit ReactionOrder(bool enabled);

  // Whether it orders anything, and so has a use for what a process writes.
  [[nodiscard]] auto KeepsWrites() const noexcept -> bool {
    return keeps_writes_;
  }

  // `writer` writes each of `written` as it runs, which is all it writes.
  void AddWrites(
      Writer writer, std::span<const AccessReport::PartOfStorage> written);

  // What the reactions watch, or which of them run, changed: a reaction's wait
  // is built, so the writes reported may reach places they did not, or a
  // reaction ended, so it writes nothing more. A coroutine that ends writes
  // nothing more either, which the next ranking reads off it.
  void MarkStale() noexcept {
    stale_ = true;
  }

  // Ranks the reactions afresh if a write was added, or the order was marked
  // stale, since they last were, by the writes of the writers that have not
  // ended. Asked between two time slots, with nothing set aside: ranking
  // afresh costs the whole design, and the reactions build their waits across
  // the passes of time zero, so each slot runs under the order the slots
  // before it left, and time zero under none. A wait watching what an
  // evaluation reaches (LRM 9.4.2) enrols afresh each pass, so it is ranked by
  // what it watched when the reactions last were: a write it misses costs a
  // run more.
  void RankIfStale() {
    if (stale_) [[unlikely]] {
      RankAfresh();
    }
  }

  // Sets `reaction`, taken off its queue, aside under its rank, `rank`.
  void SetAside(Schedulable& reaction, std::uint32_t rank) noexcept {
    by_rank_[rank].PushBack(reaction);
    const std::size_t word = rank / kRanksPerWord;
    nonempty_ranks_[word] |= std::uint64_t{1} << (rank % kRanksPerWord);
    lowest_word_ = std::min(lowest_word_, word);
  }

  // The reaction set aside under the lowest rank, taken off its list; none
  // where nothing is set aside.
  [[nodiscard]] auto TakeLowest() noexcept -> Schedulable* {
    while (lowest_word_ < nonempty_ranks_.size()) {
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

  // Puts every reaction set aside at the back of `queue`, lowest rank first,
  // where a pass is left before it has run them.
  void PutBack(IntrusiveList<Schedulable>& queue) noexcept;

 private:
  static constexpr std::size_t kRanksPerWord = 64;

  void RankAfresh();

  // A writer, and how many of the writes after those of the writers before it
  // are its.
  struct WriterWrites {
    Writer writer;
    std::size_t count;
  };

  bool keeps_writes_ = true;
  std::vector<WriterWrites> writers_;
  std::vector<AccessReport::PartOfStorage> writes_;
  bool stale_ = false;
  // The reactions holding a rank, each given none again before ranking afresh.
  std::vector<Reaction*> ranked_reactions_;
  // The reactions set aside under each rank, the first unused: an unranked
  // reaction holds rank zero.
  std::deque<IntrusiveList<Schedulable>> by_rank_;
  // Which ranks hold a list that may not be empty, and the first word that may
  // hold one; past the last word where none does.
  std::vector<std::uint64_t> nonempty_ranks_;
  std::size_t lowest_word_ = 0;
};

}  // namespace lyra::runtime
