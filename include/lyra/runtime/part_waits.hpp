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

  // Visits each list holding a wait, whatever the waits in it wait for.
  template <class Fn>
  void ForEachList(Fn fn) {
    for (const support::EventEdge edge : kEveryEdge) {
      if (IntrusiveHList<WaitMembership>& waits = lists_.For(edge);
          !waits.Empty()) {
        fn(waits);
      }
    }
  }

 private:
  ByEdge<IntrusiveHList<WaitMembership>> lists_;
};

}  // namespace lyra::runtime
