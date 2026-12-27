#include "lyra/runtime/run_queue.hpp"

#include <algorithm>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <utility>
#include <vector>

#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/schedulable.hpp"

namespace lyra::runtime {

auto RunQueue::HoldsNothingRanked() const noexcept -> bool {
  for (std::size_t word = lowest_word_; word < held_ranks_.size(); ++word) {
    for (std::uint64_t ranks = held_ranks_[word]; ranks != 0;
         ranks &= ranks - 1) {
      if (!by_rank_[(word * kRanksPerWord) + std::countr_zero(ranks)].Empty()) {
        return false;
      }
    }
  }
  return true;
}

void RunQueue::AppendRanked(RunQueue& other) noexcept {
  for (std::size_t word = other.lowest_word_; word < other.held_ranks_.size();
       ++word) {
    for (std::uint64_t ranks = std::exchange(other.held_ranks_[word], 0);
         ranks != 0; ranks &= ranks - 1) {
      const std::size_t rank = (word * kRanksPerWord) + std::countr_zero(ranks);
      IntrusiveList<Schedulable>& moved = other.by_rank_[rank];
      if (moved.Empty()) {
        continue;
      }
      if (rank >= by_rank_.size()) {
        HoldRank(static_cast<std::uint32_t>(rank));
      }
      by_rank_[rank].Append(moved);
      MarkHeld(rank);
    }
  }
  other.lowest_word_ = kNothingRanked;
}

void RunQueue::HoldRank(std::uint32_t rank) noexcept {
  const std::size_t ranks =
      std::max<std::size_t>(std::size_t{rank} + 1, by_rank_.size() * 2);
  // A list cannot move, since what it holds names its address, so each is
  // relinked onto the one that takes its place.
  std::vector<IntrusiveList<Schedulable>> wider(ranks);
  for (std::size_t held = 0; held < by_rank_.size(); ++held) {
    wider[held].Append(by_rank_[held]);
  }
  by_rank_ = std::move(wider);
  held_ranks_.resize(((ranks - 1) / kRanksPerWord) + 1, 0);
}

}  // namespace lyra::runtime
