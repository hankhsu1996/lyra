#pragma once

#include <cstdint>
#include <optional>

#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/published_target.hpp"
#include "lyra/hir/range_bounds.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

// How a select's receiver numbers what the select reaches, read off its static
// type. An index of the range that type states (LRM 7.4.5, 11.5.1) becomes
// the value's own numbering from zero, and this is the whole of that step. A
// packed value counts bits from its least significant end, and an index into
// its outermost dimension moves one element's width of bits per step; an
// unpacked array counts elements from its left bound (LRM 7.6); an array sized
// while the program runs, and a string, are declared zero-based, so an index
// into one is already its position.
struct PositionMap {
  // The declared index that stands at position zero.
  std::int64_t origin;
  // Whether positions grow as indices fall, as they do toward the right bound
  // of an ascending packed range and toward the right of a descending unpacked
  // one.
  bool reversed;
  // How many positions one index step covers.
  std::int64_t step;
  // Whether position zero is at the declaration's right bound -- a packed
  // value's least significant end -- rather than its left. A constant range
  // runs in the declaration's own direction (the front end holds it to that),
  // so this is also which of its two bounds names the slice's lowest position.
  bool from_right;
};

[[nodiscard]] auto PositionMapOf(
    const UnitLowerer& unit_lowerer, hir::TypeId receiver) -> PositionMap;

// How many positions a slice of a value that numbers its parts covers, which
// the select's own result type states: its bits, or its elements.
[[nodiscard]] auto SliceCount(
    const mir::CompilationUnit& unit, mir::TypeId result_type) -> std::uint64_t;

// Where a slice of `count` positions starts: the index its lowest position is
// named by, and how far below that index's own position the slice starts.
//
// For a constant range the index is the bound the declaration's direction puts
// at the slice's lowest position -- the right bound of a packed value, whose
// numbering starts at its least significant bit, and the left bound of an
// unpacked one, whose numbering starts at its left (the front end has already
// held the range to the declaration's direction). An indexed select counts `w`
// from its base; where positions grow opposite to the way the select counts,
// the slice starts `w - 1` steps below the base.
//
// A coordinate is what the source wrote: an expression where a body wrote the
// select, a number where a signature carries it. Each lowering that turns a
// select into arithmetic applies this in its own arithmetic, as clang's
// constant evaluator and its code generation each apply one record layout.
template <typename Coordinate>
struct SliceStart {
  Coordinate index;
  std::int64_t shift = 0;
};

template <typename Coordinate>
auto ConstantRangeStart(
    const PositionMap& map, Coordinate left, Coordinate right)
    -> SliceStart<Coordinate> {
  return {.index = map.from_right ? right : left, .shift = 0};
}

template <typename Coordinate>
auto IndexedRangeStart(
    const PositionMap& map, std::uint64_t count, Coordinate base, bool up)
    -> SliceStart<Coordinate> {
  // Back over every position the slice covers beyond the base's own step.
  const std::int64_t below = map.step - static_cast<std::int64_t>(count);
  return {.index = base, .shift = map.reversed == up ? below : 0};
}

[[nodiscard]] auto SliceStartOf(
    const hir::RangeBounds& bounds, const PositionMap& map, std::uint64_t count)
    -> SliceStart<hir::ExprId>;

[[nodiscard]] auto SliceStartOf(
    const hir::PublishedRange& range, const PositionMap& map,
    std::uint64_t count) -> SliceStart<std::int32_t>;

// The position `index` names under `map`, moved by `shift` positions, computed
// in the arithmetic of the lowering that turns the select into one:
// `arithmetic` answers a constant position, and the difference, product and
// sum of two positions.
template <typename Position, typename Arithmetic>
auto PositionOfIndex(
    const PositionMap& map, Position index, std::int64_t shift,
    const Arithmetic& arithmetic) -> Position {
  Position position = index;
  if (map.reversed) {
    position = arithmetic.Subtract(arithmetic.Constant(map.origin), position);
  } else if (map.origin != 0) {
    position = arithmetic.Subtract(position, arithmetic.Constant(map.origin));
  }
  if (map.step != 1) {
    position = arithmetic.Multiply(position, arithmetic.Constant(map.step));
  }
  if (shift != 0) {
    position = arithmetic.Add(position, arithmetic.Constant(shift));
  }
  return position;
}

// The position `index` names under `map`, moved by `shift` positions, as the
// program computes it. The index is brought to the position type and moved
// there, where no shift a declaration can ask for wraps it. A constant index
// yields a constant position, which the unit states rather than the program
// computing it.
[[nodiscard]] auto WrapIndexAsPosition(
    const mir::CompilationUnit& unit, mir::Builder block,
    const PositionMap& map, mir::ExprId index, std::int64_t shift)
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
