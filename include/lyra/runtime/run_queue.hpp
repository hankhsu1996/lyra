#pragma once

#include <algorithm>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <limits>
#include <vector>

#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/schedulable.hpp"

namespace lyra::runtime {

// The executions waiting to run in one region, and the order they are taken in:
// those of rank zero as they were placed, and once none of them is left, those
// of the lowest rank held, as they were placed. The rank is read as an
// execution is placed, and does not change while it waits here.
//
// Each rank holds a list, and which ranks hold one is kept as bits, a word per
// 64 ranks, as a priority run queue keeps it. An execution leaves by unlinking
// itself, which tells this nothing, so a list's bit may stand for a list left
// empty until a take finds it so. A queue nothing ranked is placed in holds no
// list but the first.
class RunQueue {
 public:
  [[nodiscard]] auto Empty() const noexcept -> bool {
    return unranked_.Empty() &&
           (lowest_word_ == kNothingRanked || HoldsNothingRanked());
  }

  // Places `execution`, in no queue, behind every other of its rank.
  void PushBack(Schedulable& execution) noexcept {
    if (execution.Rank() == 0) [[likely]] {
      unranked_.PushBack(execution);
    } else {
      PushBackRanked(execution);
    }
  }

  // Places `execution`, of rank zero and in no queue, right after `at`, one of
  // rank zero waiting here, or ahead of every other where `at` is null.
  void InsertAfter(Schedulable* at, Schedulable& execution) noexcept {
    unranked_.InsertAfter(at, execution);
  }

  // Places executions one after another as `PushBack` does each, writing the
  // queue whole only once this ends, so nothing may take from it or leave it
  // meanwhile.
  class BackInserter {
   public:
    explicit BackInserter(RunQueue& queue) noexcept
        : queue_(&queue), unranked_(queue.unranked_) {
    }

    void Push(Schedulable& execution) noexcept {
      if (execution.Rank() == 0) [[likely]] {
        unranked_.Push(execution);
      } else {
        queue_->PushBackRanked(execution);
      }
    }

   private:
    RunQueue* queue_;
    IntrusiveList<Schedulable>::BackInserter unranked_;
  };

  // Moves every execution of `other` here, each behind those of its rank, in
  // the order `other` held them, leaving `other` empty.
  void Append(RunQueue& other) noexcept {
    unranked_.Append(other.unranked_);
    if (other.lowest_word_ != kNothingRanked) [[unlikely]] {
      AppendRanked(other);
    }
  }

  // The execution to run next, taken off; none where none waits.
  [[nodiscard]] auto PopFront() noexcept -> Schedulable* {
    Schedulable* const taken = unranked_.PopFront();
    return taken != nullptr ? taken : PopLowestRanked();
  }

 private:
  static constexpr std::size_t kRanksPerWord = 64;
  // The first word that may hold a rank something waits under, where nothing
  // ranked waits: every pass ends by asking for the lowest, which this makes
  // one compare.
  static constexpr std::size_t kNothingRanked =
      std::numeric_limits<std::size_t>::max();

  void PushBackRanked(Schedulable& execution) noexcept {
    const std::uint32_t rank = execution.Rank();
    if (rank >= by_rank_.size()) [[unlikely]] {
      HoldRank(rank);
    }
    IntrusiveList<Schedulable>& list = by_rank_[rank];
    // A list that holds something is marked already.
    if (list.Empty()) {
      MarkHeld(rank);
    }
    list.PushBack(execution);
  }

  void MarkHeld(std::size_t rank) noexcept {
    const std::size_t word = rank / kRanksPerWord;
    held_ranks_[word] |= std::uint64_t{1} << (rank % kRanksPerWord);
    lowest_word_ = std::min(lowest_word_, word);
  }

  [[nodiscard]] auto PopLowestRanked() noexcept -> Schedulable* {
    while (lowest_word_ != kNothingRanked) {
      if (lowest_word_ == held_ranks_.size()) {
        lowest_word_ = kNothingRanked;
        break;
      }
      std::uint64_t& word = held_ranks_[lowest_word_];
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

  // Whether every list whose bit is set was left empty.
  [[nodiscard]] auto HoldsNothingRanked() const noexcept -> bool;

  void AppendRanked(RunQueue& other) noexcept;

  // Makes room for a list for each rank through `rank`, and for as many again
  // as there were, so that placing under ever higher ranks costs a constant
  // amount for each.
  void HoldRank(std::uint32_t rank) noexcept;

  IntrusiveList<Schedulable> unranked_;
  // The list of each rank, the first unused, as many as the highest rank
  // placed here called for.
  std::vector<IntrusiveList<Schedulable>> by_rank_;
  // Which ranks hold a list that may not be empty, and the first word that may
  // hold one.
  std::vector<std::uint64_t> held_ranks_;
  std::size_t lowest_word_ = kNothingRanked;
};

}  // namespace lyra::runtime
