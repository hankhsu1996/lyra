#pragma once

#include <cstdint>

#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/published_target.hpp"
#include "lyra/hir/range_bounds.hpp"
#include "lyra/hir/type_id.hpp"

namespace lyra::hir {

// How a select's receiver numbers what the select reaches, read off its static
// type. An index of the range that type states (LRM 7.4.5, 11.5.1) becomes
// the value's own numbering from zero, and this is the whole of that step. A
// packed value counts bits from its least significant end, and an index into
// its outermost dimension moves one element's width of bits per step; an
// unpacked array counts elements from its left bound (LRM 7.6); an array sized
// while the program runs, and a string, are declared zero-based, so an index
// into one is already its position.
//
// The rule is the type's, so every layer that turns a select into a position
// asks it here: elaboration, where the numbers every object names alike are
// settled, an object's constructor, where its own are computed, and each
// lowering that computes one as the program runs.
struct PositionMap {
  // The declared index that stands at position zero.
  std::int64_t origin;
  // Whether positions grow as indices fall, as they do from the right bound of
  // an ascending packed range and from the left bound of a descending unpacked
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

[[nodiscard]] auto PositionMapOf(const CompilationUnit& unit, TypeId receiver)
    -> PositionMap;

// How many positions a slice whose value is of type `slice` covers, counted as
// its receiver's numbering counts them: bits, where it is a packed value, and
// elements, where it is an array.
[[nodiscard]] auto SliceCountOf(const CompilationUnit& unit, TypeId slice)
    -> std::uint64_t;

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
// select, a number where a signature carries it or elaboration settled it, or
// the index each object reads where the objects built from one text differ.
// Each layer that turns a select into a position applies this in its own
// arithmetic, as clang's constant evaluator and its code generation each apply
// one record layout.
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
    const RangeBounds& bounds, const PositionMap& map, std::uint64_t count)
    -> SliceStart<ExprId>;

[[nodiscard]] auto SliceStartOf(
    const PublishedRange& range, const PositionMap& map, std::uint64_t count)
    -> SliceStart<std::int32_t>;

// The position `index` names under `map`, moved by `shift` positions, computed
// in the arithmetic of the layer that turns the select into one: `arithmetic`
// answers a constant position, and the difference, product and sum of two
// positions.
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

}  // namespace lyra::hir
