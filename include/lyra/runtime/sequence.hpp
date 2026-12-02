#pragma once

#include <cstddef>
#include <cstdint>
#include <span>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"

namespace lyra::runtime {

// What a declaration standing for several objects covers along one dimension
// (LRM 23.3.2) -- a handle per object, or the sequence of the dimension inside
// it -- in the order its coordinates count them, as Rust's `Vec<T>` holds what
// it is over. A member holding one receives it complete, so it is read by
// position and never written once composed.
template <typename T>
class Sequence {
 public:
  // The sequence of nothing, which C++ asks of a member declared before its
  // owner's constructor stores the one it composed.
  Sequence() = default;

  // Over the elements an element list holds, in order.
  explicit Sequence(std::span<const T> elements)
      : elements_(elements.begin(), elements.end()) {
  }

  // The sequence of nothing, where one being composed starts.
  [[nodiscard]] static auto Empty() -> Sequence {
    return Sequence();
  }

  // Appends `element` to this sequence while it is being composed, as
  // `std::vector::push_back` does.
  void Push(T element) {
    elements_.push_back(std::move(element));
  }

  // The element at `position`, which a select names, as `std::vector::at`
  // answers it. The front end settles every select of such a declaration
  // against its range, so a position past it is a fault of the compiler.
  [[nodiscard]] auto At(std::int64_t position) const -> const T& {
    const auto at = static_cast<std::size_t>(position);
    if (position < 0 || at >= elements_.size()) {
      throw InternalError(
          "runtime: a select names no object the declaration built -- please "
          "report this as a bug");
    }
    return elements_[at];
  }

 private:
  std::vector<T> elements_;
};

}  // namespace lyra::runtime
