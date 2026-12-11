#include "lyra/runtime/reaction_group.hpp"

#include <bit>
#include <cstddef>
#include <cstdint>
#include <optional>

#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/run_work.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/time_slot.hpp"

namespace lyra::runtime {

namespace {

constexpr std::uint32_t kWordBits = 64;

}  // namespace

PendingPositions::PendingPositions(std::uint32_t positions)
    : words_((positions + kWordBits - 1) / kWordBits, 0) {
}

void PendingPositions::Mark(std::uint32_t position) noexcept {
  std::uint64_t& word = words_[position / kWordBits];
  const std::uint64_t bit = std::uint64_t{1} << (position % kWordBits);
  if ((word & bit) == 0) {
    word |= bit;
    ++marked_;
  }
}

void PendingPositions::Clear(std::uint32_t position) noexcept {
  std::uint64_t& word = words_[position / kWordBits];
  const std::uint64_t bit = std::uint64_t{1} << (position % kWordBits);
  if ((word & bit) != 0) {
    word &= ~bit;
    --marked_;
  }
}

auto PendingPositions::TakeFrom(std::uint32_t from) noexcept
    -> std::optional<std::uint32_t> {
  if (marked_ == 0) {
    return std::nullopt;
  }
  std::uint64_t at_or_after = ~std::uint64_t{0} << (from % kWordBits);
  for (std::size_t index = from / kWordBits; index < words_.size(); ++index) {
    std::uint64_t& word = words_[index];
    const std::uint64_t ahead = word & at_or_after;
    at_or_after = ~std::uint64_t{0};
    if (ahead == 0) {
      continue;
    }
    const auto in_word = static_cast<std::uint32_t>(std::countr_zero(ahead));
    word &= ~(std::uint64_t{1} << in_word);
    --marked_;
    return (static_cast<std::uint32_t>(index) * kWordBits) + in_word;
  }
  return std::nullopt;
}

ReactionGroup::ReactionGroup(std::uint32_t positions, RegionQueue& woken_into)
    : members_(positions, nullptr),
      pending_(positions),
      woken_into_(&woken_into) {
}

void ReactionGroup::Join(Schedulable& member, std::uint32_t position) {
  if (position >= members_.size() || members_[position] != nullptr) {
    throw InternalError(
        "ReactionGroup::Join: a reaction takes a place its group does not "
        "have, or one another took -- please report this as a bug");
  }
  members_[position] = &member;
}

void ReactionGroup::Mark(std::uint32_t position) noexcept {
  if (MarkUnplaced(position)) {
    woken_into_->Place(*this);
  }
}

void ReactionGroup::Mark(
    std::uint32_t position,
    IntrusiveList<QueueEntry>::BackInserter& woken) noexcept {
  if (MarkUnplaced(position)) {
    woken.Push(place_);
  }
}

auto ReactionGroup::MarkUnplaced(std::uint32_t position) noexcept -> bool {
  pending_.Mark(position);
  if (placed_) {
    if constexpr (kKeepsStatistics) {
      ++TheKeptWork().counts.reactions_marked_in_a_placed_group;
    }
    return false;
  }
  placed_ = true;
  return true;
}

auto ReactionGroup::TakeNext() noexcept -> Schedulable* {
  const std::optional<std::uint32_t> found = pending_.TakeFrom(next_);
  if (!found.has_value()) {
    return nullptr;
  }
  next_ = *found + 1;
  return members_[*found];
}

void ReactionGroup::EndPass() noexcept {
  next_ = 0;
  if (!pending_.Any()) {
    placed_ = false;
    return;
  }
  if constexpr (kKeepsStatistics) {
    ++TheKeptWork().counts.groups_placed_again;
  }
  woken_into_->Place(*this);
}

}  // namespace lyra::runtime
