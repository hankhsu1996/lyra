#pragma once

#include <compare>
#include <cstdint>

#include "lyra/base/pool_id.hpp"

namespace lyra::source {

// One declaration of a lowering whose pieces of source are numbered apart from
// every other's. Numbering each apart is what keeps a change to one of them
// from renumbering the pieces of another, as rustc numbers the nodes of each
// item from its own counter. Owners are numbered in the order a lowering meets
// them.
struct OwnerId {
  std::uint32_t value = base::kUnassignedId;

  auto operator<=>(const OwnerId&) const -> std::strong_ordering = default;
};

// A piece of source within its owner, numbered in the order the lowering meets
// it, as rustc's `ItemLocalId` numbers a node within its item.
struct LocalSpanId {
  std::uint32_t value = base::kUnassignedId;

  auto operator<=>(const LocalSpanId&) const -> std::strong_ordering = default;
};

// A piece of source as every form past the front end names it, by its owner
// and its number there, as rustc's `HirId` names a node. What it means never
// depends on where its text lies, so moving the text moves nothing that holds
// one; where it lies is kept beside the lowering, and asked only to show it to
// a person, to say where a design's own report was called, to say which line
// the code of a program built for a debugger stands at, or to tell whether two
// lowerings lie alike.
//
// The default value is no piece of source at all, and it is what a node made
// from no text holds, as clang's location and rustc's span each keep one value
// for no location; a reader meets it by standing where the work around
// it stands.
struct SpanId {
  OwnerId owner;
  LocalSpanId local_id;

  [[nodiscard]] auto IsValid() const -> bool {
    return local_id.value != base::kUnassignedId;
  }

  auto operator<=>(const SpanId&) const -> std::strong_ordering = default;
};

}  // namespace lyra::source
