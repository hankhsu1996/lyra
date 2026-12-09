#pragma once

#include <cstdint>
#include <utility>

namespace lyra::support {

// LRM 9.4.2 edge specifier on `@(...)`: what an event control was written
// with, which decides whether a change in the expression's value is the event
// that control waits for. `kAnyChange` is what an event control carrying no
// edge keyword waits for -- a change anywhere in the value, rather than a
// direction its least significant bit took.
enum class EventEdge : std::uint8_t {
  kAnyChange,
  kPosedge,
  kNegedge,
  kBothEdges,
};

// Whether `edge` is a direction the least significant bit takes, which only
// that bit's value before and after decides (LRM 9.4.2), rather than any
// change of the whole value.
[[nodiscard]] constexpr auto IsAnEdge(EventEdge edge) -> bool {
  switch (edge) {
    case EventEdge::kAnyChange:
      return false;
    case EventEdge::kPosedge:
    case EventEdge::kNegedge:
    case EventEdge::kBothEdges:
      return true;
  }
  std::unreachable();
}

}  // namespace lyra::support
