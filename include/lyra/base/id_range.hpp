#pragma once

#include <cstddef>
#include <cstdint>

#include "lyra/base/work_counter.hpp"

namespace lyra::base {

// The identities a pool has handed out, in order.
//
// A consumer that walks a pool needs the pool's ids, not positions in it. The
// difference matters because an id is conferred: the pool minted it, so the
// pool is what can hand it back. Rebuilding one from a loop counter reaches the
// same number by asserting how the pool numbers what it holds -- an assertion
// about someone else's decision, and one that has to be spelled with a cast
// because the counter's type is not the id's.
//
// Walking this instead means the raw index never exists, so there is nothing to
// convert and nothing to assert.
//
// A pool that grows while it is walked -- reading one entry can add more -- is
// walked by taking its ids, then the ids it has handed out `After` those, until
// it handed out none: every entry is visited once, however many rounds it takes
// for the pool to stop growing.
template <typename Id>
class IdRange {
 public:
  explicit IdRange(std::uint32_t count) : first_(0), end_(count) {
  }

  // The identities of `now`, the same pool's taken again, handed out after
  // these.
  [[nodiscard]] auto After(const IdRange& now) const -> IdRange {
    return IdRange{end_, now.end_};
  }

  [[nodiscard]] auto empty() const -> bool {
    return first_ == end_;
  }

  class Iterator {
   public:
    using difference_type = std::ptrdiff_t;
    using value_type = Id;

    Iterator() = default;

    explicit Iterator(std::uint32_t index) : index_(index) {
    }

    auto operator*() const -> Id {
      return Id{index_};
    }

    auto operator++() -> Iterator& {
      kEntriesWalked.Add(1);
      ++index_;
      return *this;
    }

    auto operator++(int) -> Iterator {
      Iterator before = *this;
      ++*this;
      return before;
    }

    auto operator==(const Iterator& other) const -> bool {
      return index_ == other.index_;
    }

   private:
    std::uint32_t index_ = 0;
  };

  [[nodiscard]] auto begin() const -> Iterator {
    return Iterator{first_};
  }

  [[nodiscard]] auto end() const -> Iterator {
    return Iterator{end_};
  }

 private:
  IdRange(std::uint32_t first, std::uint32_t end) : first_(first), end_(end) {
  }

  std::uint32_t first_;
  std::uint32_t end_;
};

}  // namespace lyra::base
