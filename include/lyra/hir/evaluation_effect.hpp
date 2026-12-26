#pragma once

#include <cstdint>

#include "lyra/hir/expr.hpp"

namespace lyra::hir {

// What evaluating one expression does beside giving its value, its operands
// set aside: each of those is an expression with an effect of its own.
enum class EvaluationEffect : std::uint8_t {
  // It only reads: values, variables of the body's own, and storage named with
  // no object in between.
  kNone,
  // It assigns an operand, when its timing says.
  kWrites,
  // It calls what its callee names.
  kCalls,
  // It reaches storage through an object, which is whatever a handle holds as
  // it is evaluated and may be none (LRM 8.4, 25.9), or it does what is none of
  // the above: it makes an object or an array, or draws a random value.
  kOther,
};

[[nodiscard]] auto EffectOf(const ExprData& data) -> EvaluationEffect;

}  // namespace lyra::hir
