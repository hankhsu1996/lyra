#pragma once

#include <compare>
#include <cstddef>
#include <cstdint>
#include <functional>

#include "lyra/base/pool_id.hpp"

namespace lyra::base {

// One entry of a pool or a list, named by its position there. `Tag` makes each
// kind of id a type of its own, so an id of one kind cannot be passed where
// another kind is meant, though every kind is the same number underneath.
//
// A tag may state `kStableWithinBody`: the number names the same thing in every
// build in which the body holding it reads the same, because it counts within
// that body, within a record another unit published whose order is part of
// what that unit states, or within a table the compiler itself fixes. A reader
// that must give the same answer across builds may then read such an id by its
// number; any other id it has to read by what the id names. A tag stating
// nothing grants nothing, so a kind is never read by its number unless its
// declaration says it may be.
template <typename Tag>
struct Id {
  std::uint32_t value = kUnassignedId;

  auto operator<=>(const Id&) const -> std::strong_ordering = default;
};

template <typename T>
inline constexpr bool kIsId = false;
template <typename Tag>
inline constexpr bool kIsId<Id<Tag>> = true;

template <typename Tag>
concept StableWithinBody = requires { requires Tag::kStableWithinBody; };

}  // namespace lyra::base

// An id is a value, so it keys a hashed container directly rather than being
// unwrapped to its number at the use site.
template <typename Tag>
struct std::hash<lyra::base::Id<Tag>> {
  auto operator()(lyra::base::Id<Tag> id) const noexcept -> std::size_t {
    return std::hash<std::uint32_t>{}(id.value);
  }
};
