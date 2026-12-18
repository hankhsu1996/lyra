#pragma once

#include <cstddef>
#include <cstdint>
#include <format>
#include <utility>

#include "lyra/base/id_range.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/segmented_vector.hpp"

namespace lyra::base {

// A flat, append-only pool of `T` indexed by a typed id `Id`. `Id` is a struct
// carrying a single `std::uint32_t value` (its position in the pool). One id is
// minted per append, in insertion order, and is the only durable handle: it
// stays valid for the life of the arena, lookup is by id alone, and one element
// references another by id, never by pointer.
//
// An id is defined the instant it is minted, so `Get` never faces an absent
// value. That totality is why this is the default pool; `base::Registry` is the
// counterpart that gives it up to make an identity referable before its value
// exists, and is reached for only when that is needed.
//
// A node is built before it is appended and is never edited in place. This
// value immutability is load-bearing: an appended node's value is final, so
// other nodes reference it by id and a later shard caches it without
// coordination.
//
// An appended node also never moves, so a reference `Get` returns stays good
// while the arena grows: a lowering reads what it built while it goes on
// building, and that read is sound however the expression around it is
// evaluated. The reference is a way to read a node and never a way to name
// one; what holds on to a node, and every node naming another, holds its id.
template <typename T, typename Id>
class Arena {
 public:
  [[nodiscard]] auto Get(Id id) const -> const T& {
    // A typed id that overruns the pool was minted for a different arena or
    // carried past its arena's lifetime, which is a compiler bug.
    if (id.value >= items_.size()) {
      throw InternalError(
          std::format(
              "Arena::Get: id {} is out of range; the arena holds {} elements",
              id.value, items_.size()));
    }
    return items_[id.value];
  }

  auto Add(T value) -> Id {
    const Id id{static_cast<std::uint32_t>(items_.size())};
    items_.push_back(std::move(value));
    return id;
  }

  [[nodiscard]] auto size() const -> std::size_t {
    return items_.size();
  }

  // The identities this arena has handed out, for a consumer that walks what it
  // holds. Reading them from here is what keeps a walk from rebuilding an id
  // out of its own loop counter.
  [[nodiscard]] auto Ids() const -> IdRange<Id> {
    return IdRange<Id>{static_cast<std::uint32_t>(items_.size())};
  }

  [[nodiscard]] auto empty() const -> bool {
    return items_.empty();
  }

  [[nodiscard]] auto begin() const {
    return items_.begin();
  }

  [[nodiscard]] auto end() const {
    return items_.end();
  }

  // Two pools are equal when they hold the same values in the same order, which
  // is also what makes their ids mean the same thing -- an id is a position, so
  // equal contents in equal order is the whole of what an id can agree about.
  // Derived rather than written, so a `T` that gains a field is compared on it
  // without anyone remembering to.
  auto operator==(const Arena&) const -> bool = default;

  // A structural walk reads what equality compares, the values in order.
  static constexpr std::size_t kFieldCount = 1;

 private:
  friend struct FieldAccess;

  SegmentedVector<T> items_;
};

}  // namespace lyra::base
