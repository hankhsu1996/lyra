#pragma once

#include <cstdint>
#include <optional>

#include "lyra/hir/position_map.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

// How many positions a slice of a value that numbers its parts covers, which
// the select's own result type states: its bits, or its elements.
[[nodiscard]] auto SliceCount(
    const mir::CompilationUnit& unit, mir::TypeId result_type) -> std::uint64_t;

// The position `index` names under `map`, moved by `shift` positions, as the
// program computes it. The index is brought to the position type and moved
// there, where no shift a declaration can ask for wraps it. A constant index
// yields a constant position, which the unit states rather than the program
// computing it.
[[nodiscard]] auto WrapIndexAsPosition(
    const mir::CompilationUnit& unit, mir::Builder block,
    const hir::PositionMap& map, mir::ExprId index, std::int64_t shift)
    -> mir::ExprId;

// The position a zero-based ordinal names, in the position type: an index a
// method takes (LRM 6.16.2, 7.10.2), a bound of a queue's slice (LRM 7.10.1).
// An ordinal too wide to name a position, or holding x or z, names none.
[[nodiscard]] auto BuildOrdinalPosition(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId ordinal)
    -> mir::ExprId;

// The far end of `count` parts in a row that start at position `start` and
// grows toward higher positions (`up`) or lower ones: `start + count - 1` or
// `start - count + 1`, in the position type. What a zero-based container's
// indexed slice spans (LRM 7.10.1), where the count is a constant the source
// wrote rather than a width a result type states.
[[nodiscard]] auto BuildSpanEnd(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId start,
    mir::ExprId count, bool up) -> mir::ExprId;

// The position `offset` positions past `base`, in the position type: where a
// part of a part starts, counted in the numbering of the value both lie in.
[[nodiscard]] auto BuildPositionSum(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId base,
    mir::ExprId offset) -> mir::ExprId;

// A position the lowering computed itself -- a packed member's place in its
// aggregate, the tag above them -- as a constant of the position type.
[[nodiscard]] auto BuildConstantPosition(
    const mir::CompilationUnit& unit, mir::Builder block, std::int64_t position)
    -> mir::ExprId;

// The type the least significant bit of a value of `value_type` is read at:
// one bit, unsigned, in the states the value itself has, so an x or a z in
// that bit is read as itself. Absent for a value that is not integral, which
// has no least significant bit.
[[nodiscard]] auto LeastSignificantBitType(
    const mir::CompilationUnit& unit, mir::TypeId value_type)
    -> std::optional<mir::TypeId>;

// The least significant bit of an integral value, which is the whole of what
// an edge and `$rose` / `$fell` read of one (LRM 9.4.2, 16.9.3): the one bit
// at the value's own position zero, whatever range it was declared with.
[[nodiscard]] auto BuildLeastSignificantBit(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId value,
    mir::TypeId bit_type) -> mir::ExprId;

}  // namespace lyra::lowering::hir_to_mir
