#pragma once

#include <variant>

#include "lyra/hir/expr_id.hpp"

namespace lyra::hir {

// The delays a continuous assignment or a gate instance is written with, as
// many as the source gave (LRM 10.3.3, 28.16). One is used for every change.
struct SingleDelay {
  ExprId amount;

  auto operator==(const SingleDelay&) const -> bool = default;
};

// A change to 1 takes the rise delay and to 0 the fall delay; to z or x the
// lesser of the two.
struct RiseFallDelay {
  ExprId rise;
  ExprId fall;

  auto operator==(const RiseFallDelay&) const -> bool = default;
};

// A change to 1, 0 or z takes the rise, fall or turn-off delay; to x the least
// of the three.
struct RiseFallTurnOffDelay {
  ExprId rise;
  ExprId fall;
  ExprId turn_off;

  auto operator==(const RiseFallTurnOffDelay&) const -> bool = default;
};

// LRM A.2.2.3 `delay3`, which `delay2` is the first two of.
using Delay3 = std::variant<SingleDelay, RiseFallDelay, RiseFallTurnOffDelay>;

}  // namespace lyra::hir
