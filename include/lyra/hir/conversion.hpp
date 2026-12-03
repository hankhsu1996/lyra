#pragma once

#include <cstdint>

namespace lyra::hir {

enum class ConversionKind : std::uint8_t {
  kImplicit,
  kPropagated,
  kStreamingConcat,
  kExplicit,
  kBitstreamCast,
  // `const'(e)` (LRM 6.24.1): e's value, whose sampled value is its current
  // value (LRM 16.5.1), and which a procedural concurrent assertion saves where
  // it is reached (LRM 16.14.6.1).
  kConstCast,
  // The operand read as a condition (LRM 12.4) and taken as a value: a `bit`
  // that is 1 where the operand is true and 0 where it is false, x or z. The
  // language spells no such conversion; it is the check a compiler inserts
  // where a value is taken as a truth value, as clang's `CK_IntegralToBoolean`
  // checks an integer against zero.
  kCondition,
};

}  // namespace lyra::hir
