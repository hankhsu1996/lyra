#pragma once

#include <array>
#include <utility>

#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/event_edge.hpp"

namespace lyra::runtime {

// What each wait on a part may wait for: any change of the part, or a posedge,
// a negedge or either edge of its least significant bit (LRM 9.4.2).
inline constexpr std::array kEveryEdge{
    support::EventEdge::kAnyChange, support::EventEdge::kPosedge,
    support::EventEdge::kNegedge, support::EventEdge::kBothEdges};

// The one of `by_edge` for `edge`, as constant as `by_edge` is.
template <class ByEdgeOf>
[[nodiscard]] auto ForEdge(ByEdgeOf& by_edge, support::EventEdge edge) noexcept
    -> auto& {
  switch (edge) {
    case support::EventEdge::kAnyChange:
      return by_edge.any_change;
    case support::EventEdge::kPosedge:
      return by_edge.posedge;
    case support::EventEdge::kNegedge:
      return by_edge.negedge;
    case support::EventEdge::kBothEdges:
      return by_edge.both_edges;
  }
  std::unreachable();
}

// One `T` for each of those, which a part keeps apart as a signal keeps an
// event for each, so a change visits the waits for an edge only where that bit
// made it.
template <class T>
struct ByEdge {
  T any_change{};
  T posedge{};
  T negedge{};
  T both_edges{};

  [[nodiscard]] auto For(support::EventEdge edge) noexcept -> T& {
    return ForEdge(*this, edge);
  }
  [[nodiscard]] auto For(support::EventEdge edge) const noexcept -> const T& {
    return ForEdge(*this, edge);
  }
};

// The waits enrolled at one part of a place, each kind in a list of its own
// where any wait of that kind is kept. A change visits the ones it does in the
// order they were enrolled, whatever each waits for. It names the lists and
// holds none, since where they are kept depends on the part: together for a
// part a node stands for, and by kind for a single position, whose waits are
// nearly always of one kind.
class PartWaits {
 public:
  // Each list, none where no list of its kind is kept.
  explicit PartWaits(const ByEdge<IntrusiveHList<WaitMembership>*>& lists)
      : lists_(lists) {
  }

  [[nodiscard]] auto Empty() const noexcept -> bool {
    bool empty = true;
    ForEachList([&](const IntrusiveHList<WaitMembership>&) { empty = false; });
    return empty;
  }

  // Visits each wait for any change, and each wait for an edge `visits`
  // answers true of, in the order the waits were enrolled; `visits` is asked
  // only of an edge some wait here waits for. `fn` may unlink the wait it is
  // handed, but no other.
  template <class Visits, class Fn>
  void ForEach(Visits visits, Fn fn) const {
    const auto visited =
        [&](support::EventEdge edge) -> IntrusiveHList<WaitMembership>* {
      IntrusiveHList<WaitMembership>* const waits = lists_.For(edge);
      return waits != nullptr && !waits->Empty() && visits(edge) ? waits
                                                                 : nullptr;
    };
    IntrusiveHList<WaitMembership>::ForEachInOrder(
        std::array{
            lists_.any_change, visited(support::EventEdge::kPosedge),
            visited(support::EventEdge::kNegedge),
            visited(support::EventEdge::kBothEdges)},
        [](const WaitMembership& membership) { return membership.enrolled_as; },
        fn);
  }

  // Visits each list holding a wait, whatever the waits in it wait for.
  template <class Fn>
  void ForEachList(Fn fn) const {
    for (const support::EventEdge edge : kEveryEdge) {
      IntrusiveHList<WaitMembership>* const waits = lists_.For(edge);
      if (waits != nullptr && !waits->Empty()) {
        fn(*waits);
      }
    }
  }

 private:
  ByEdge<IntrusiveHList<WaitMembership>*> lists_;
};

// The waits on a part kept together, one list for each kind.
class EdgeLists {
 public:
  [[nodiscard]] auto Empty() const noexcept -> bool {
    return lists_.any_change.Empty() && !WaitsForAnEdge();
  }

  [[nodiscard]] auto WaitsForAnEdge() const noexcept -> bool {
    return !lists_.posedge.Empty() || !lists_.negedge.Empty() ||
           !lists_.both_edges.Empty();
  }

  [[nodiscard]] auto For(support::EventEdge edge) noexcept
      -> IntrusiveHList<WaitMembership>& {
    return lists_.For(edge);
  }

  [[nodiscard]] auto Waits() noexcept -> PartWaits {
    return PartWaits(
        {.any_change = &lists_.any_change,
         .posedge = &lists_.posedge,
         .negedge = &lists_.negedge,
         .both_edges = &lists_.both_edges});
  }

 private:
  ByEdge<IntrusiveHList<WaitMembership>> lists_;
};

}  // namespace lyra::runtime
