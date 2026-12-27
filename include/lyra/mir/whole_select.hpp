#pragma once

#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::mir {

struct Block;
struct CompilationUnit;

// A select names the whole of the value it is taken on where it starts at the
// first position and reaches as many as the value has, so it is the value
// itself wherever a choice depends on which part is named (LRM 11.5.1). Both
// are read off the program as it is compiled: a select whose start each object
// computes is a part.

// Whether the position `id` names is the first, which every select's numbering
// starts from: the constant 0, with no unknown bit, as LLVM's `m_Zero()`
// matches an operand.
[[nodiscard]] auto IsFirstPosition(
    const CompilationUnit& unit, const Block& block, ExprId id) -> bool;

// Whether bits read at type `part` from the first bit of a value of type
// `whole` are every bit of it, held the same way: as many, of the same kind.
[[nodiscard]] auto BitsSpanTheWhole(
    const CompilationUnit& unit, TypeId part, TypeId whole) -> bool;

}  // namespace lyra::mir
