#pragma once

#include <cstdint>
#include <optional>
#include <vector>

#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/schedulable.hpp"

namespace lyra::runtime {

class RegionQueue;

// Which places of a group are marked, a bit each, as a scheduler keeps which of
// its priority levels hold work: marking or clearing one costs one word, and
// finding the first marked one from some place costs the words from there to
// it.
class PendingPositions {
 public:
  explicit PendingPositions(std::uint32_t positions);

  void Mark(std::uint32_t position) noexcept;
  void Clear(std::uint32_t position) noexcept;
  // The first marked place at `from` or after it, which this clears; none
  // where every one from there is clear.
  auto TakeFrom(std::uint32_t from) noexcept -> std::optional<std::uint32_t>;
  [[nodiscard]] auto Any() const noexcept -> bool {
    return marked_ != 0;
  }

 private:
  std::vector<std::uint64_t> words_;
  std::uint32_t marked_ = 0;
};

// The reactions one instance creates that its unit orders against each other,
// and which of them are runnable: the first of them woken places the group in
// the queue they are woken into, behind what that queue holds, a change that
// wakes more of them only marks them, and a pass of the group runs them in
// their order, so one that writes what another reads runs first. A reaction
// woken while a pass runs is run in that pass where its place is still ahead,
// and otherwise the group is queued again once the pass ends.
//
// Its place is an entry of the queue it sits in, in at most one; it is in none
// while its pass runs.
class ReactionGroup {
 public:
  ReactionGroup(std::uint32_t positions, RegionQueue& woken_into);
  ReactionGroup(const ReactionGroup&) = delete;
  auto operator=(const ReactionGroup&) -> ReactionGroup& = delete;
  ReactionGroup(ReactionGroup&&) = delete;
  auto operator=(ReactionGroup&&) -> ReactionGroup& = delete;
  ~ReactionGroup() = default;

  // `member` takes `position` among the reactions of the group.
  void Join(Schedulable& member, std::uint32_t position);

  // The reaction at `position`, in no queue, is runnable: its place is marked,
  // and the group is queued where it is neither queued nor running.
  void Mark(std::uint32_t position) noexcept;
  // The same, for a mark made while `woken` places executions in the group's
  // queue one after another, through which the group is queued then.
  void Mark(
      std::uint32_t position,
      IntrusiveList<QueueEntry>::BackInserter& woken) noexcept;
  // The reaction at `position` is no longer runnable.
  void Clear(std::uint32_t position) noexcept {
    pending_.Clear(position);
  }

  // The runnable reaction at the first marked place the pass under way has not
  // passed, which is no longer marked; none once the pass has passed every
  // one. A pass begins at the first place.
  auto TakeNext() noexcept -> Schedulable*;
  // The pass ends, and where a reaction it passed was woken again meanwhile,
  // the group is queued again.
  void EndPass() noexcept;

 private:
  friend class RegionQueue;

  // Marks the place at `position`, answering whether the group is to be
  // queued now, as it then is.
  auto MarkUnplaced(std::uint32_t position) noexcept -> bool;

  QueueEntry place_{this};
  std::vector<Schedulable*> members_;
  PendingPositions pending_;
  RegionQueue* woken_into_;
  // The place a pass of the group looks from for the next runnable reaction.
  std::uint32_t next_ = 0;
  // Whether the group is queued or running, either of which runs a place
  // marked now.
  bool placed_ = false;
};

}  // namespace lyra::runtime
