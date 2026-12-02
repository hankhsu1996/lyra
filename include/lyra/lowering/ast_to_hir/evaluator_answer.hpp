#pragma once

#include <cstdint>

namespace lyra::lowering::ast_to_hir {

// What an evaluator answers of its expression: the value, or whether it holds
// as a condition (LRM 12.4), which is all a clocking event's `iff` qualifier is
// asked (LRM 9.4.2.3), so the answer does not take the expression's type.
enum class EvaluatorAnswer : std::uint8_t { kValue, kCondition };

}  // namespace lyra::lowering::ast_to_hir
