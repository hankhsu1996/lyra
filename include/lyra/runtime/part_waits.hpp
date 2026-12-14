#pragma once

#include <array>
#include <utility>

#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/event_edge.hpp"

namespace lyra::runtime {

// The waits enrolled at one part of a place, kept apart by what each waits
// for -- any change of the part, or a posedge, a negedge or either edge of its
// least significant bit (LRM 9.4.2) -- as a signal keeps an event for each. A
// change visits the waits for an edge only where that bit made it, and visits
// the ones it does in the order they were enrolled, whatever each waits for.
class PartWaits {
 public:
  [[nodiscard]] auto Empty() const noexcept -> bool {
    return any_change_.Empty() && posedge_.Empty() && negedge_.Empty() &&
           both_edges_.Empty();
  }

  [[nodiscard]] auto WaitsForAnEdge() const noexcept -> bool {
    return !posedge_.Empty() || !negedge_.Empty() || !both_edges_.Empty();
  }

  // The waits for any change of what each reads.
  [[nodiscard]] auto ForAnyChange() noexcept -> IntrusiveList<WaitMembership>& {
    return any_change_;
  }

  // Keeps `membership`, enrolled after every wait kept here, with the waits
  // for what it waits for.
  void PushBack(WaitMembership& membership) noexcept {
    For(membership.edge).PushBack(membership);
  }

  // Visits each wait for any change, and each wait for an edge `visits`
  // answers true of, in the order the waits were enrolled; `visits` is asked
  // only of an edge some wait here waits for. `fn` may unlink the wait it is
  // handed, but no other.
  template <class Visits, class Fn>
  void ForEach(Visits visits, Fn fn) {
    const auto visited =
        [&](support::EventEdge edge) -> IntrusiveList<WaitMembership>* {
      IntrusiveList<WaitMembership>& waits = For(edge);
      return !waits.Empty() && visits(edge) ? &waits : nullptr;
    };
    IntrusiveList<WaitMembership>::ForEachInOrder(
        std::array{
            &any_change_, visited(support::EventEdge::kPosedge),
            visited(support::EventEdge::kNegedge),
            visited(support::EventEdge::kBothEdges)},
        [](const WaitMembership& membership) { return membership.enrolled_as; },
        fn);
  }

  // Visits each list holding a wait, whatever the waits in it wait for.
  template <class Fn>
  void ForEachList(Fn fn) {
    for (IntrusiveList<WaitMembership>* const waits :
         std::array{&any_change_, &posedge_, &negedge_, &both_edges_}) {
      if (!waits->Empty()) {
        fn(*waits);
      }
    }
  }

 private:
  [[nodiscard]] auto For(support::EventEdge edge) noexcept
      -> IntrusiveList<WaitMembership>& {
    switch (edge) {
      case support::EventEdge::kAnyChange:
        return any_change_;
      case support::EventEdge::kPosedge:
        return posedge_;
      case support::EventEdge::kNegedge:
        return negedge_;
      case support::EventEdge::kBothEdges:
        return both_edges_;
    }
    std::unreachable();
  }

  IntrusiveList<WaitMembership> any_change_;
  IntrusiveList<WaitMembership> posedge_;
  IntrusiveList<WaitMembership> negedge_;
  IntrusiveList<WaitMembership> both_edges_;
};

}  // namespace lyra::runtime
