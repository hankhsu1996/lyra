#pragma once

#include <variant>

#include "lyra/hir/expr_id.hpp"

namespace lyra::hir {

// The two endpoints of a constant range-select `[left:right]`, in source syntax
// order. Which one names the slice's lowest position follows from what is
// selected from, never from the numeric magnitudes: the right one for a packed
// value, whose right bound is its least significant end however it was
// declared, and the left one for an unpacked array.
struct RangeConstantBounds {
  ExprId left_bound;
  ExprId right_bound;

  auto operator==(const RangeConstantBounds&) const -> bool = default;
};

struct RangeIndexedUpBounds {
  ExprId base_index;
  ExprId width;

  auto operator==(const RangeIndexedUpBounds&) const -> bool = default;
};

struct RangeIndexedDownBounds {
  ExprId base_index;
  ExprId width;

  auto operator==(const RangeIndexedDownBounds&) const -> bool = default;
};

using RangeBounds = std::variant<
    RangeConstantBounds, RangeIndexedUpBounds, RangeIndexedDownBounds>;

}  // namespace lyra::hir
