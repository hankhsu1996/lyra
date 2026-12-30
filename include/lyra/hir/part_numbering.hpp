#pragma once

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <limits>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/derived_part.hpp"
#include "lyra/hir/packed_layout.hpp"
#include "lyra/hir/position_map.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/support/part_step.hpp"

namespace lyra::hir {

enum class PositionBinaryOp : std::uint8_t { kSubtract, kMultiply, kAdd };
enum class PositionPredicate : std::uint8_t { kLess, kAtLeast, kEqual };

// A part's numbers are computed in an arithmetic of `Number`s, each a
// `std::variant` whose first alternative is a number every object built from
// the code names alike -- none where an index naming no part leads to it --
// and whose other is one that differs between the objects; and of `Truth`s,
// a `bool` or a condition that differs between them. Elaboration only marks a
// number as differing, and a constructor computes it as its object is built.
// What follows is what the numbering settles without any object's own value,
// which both apply before anything of their own, as LLVM's IR builder asks
// its constant folder first; so a number elaboration settles is the one the
// constructor would have computed.

// What `op` makes of `lhs` and `rhs` where no object's value decides it: a
// number naming no part where an operand names none or the result lies outside
// what an `std::int64_t` holds, the other side where one side leaves it as it
// is, and the result itself where both are the same for every object; nothing
// where an object's value decides it.
template <typename Number>
auto FoldBinaryOp(PositionBinaryOp op, const Number& lhs, const Number& rhs)
    -> std::optional<Number> {
  const auto* lhs_fixed = std::get_if<std::optional<std::int64_t>>(&lhs);
  const auto* rhs_fixed = std::get_if<std::optional<std::int64_t>>(&rhs);
  const auto is = [](const std::optional<std::int64_t>* fixed,
                     std::int64_t value) {
    return fixed != nullptr && *fixed == value;
  };
  if ((lhs_fixed != nullptr && !lhs_fixed->has_value()) ||
      (rhs_fixed != nullptr && !rhs_fixed->has_value())) {
    return Number{std::optional<std::int64_t>{}};
  }
  switch (op) {
    case PositionBinaryOp::kSubtract:
      if (is(rhs_fixed, 0)) return lhs;
      break;
    case PositionBinaryOp::kMultiply:
      if (is(lhs_fixed, 1)) return rhs;
      if (is(rhs_fixed, 1)) return lhs;
      break;
    case PositionBinaryOp::kAdd:
      if (is(lhs_fixed, 0)) return rhs;
      if (is(rhs_fixed, 0)) return lhs;
      break;
  }
  if (lhs_fixed == nullptr || rhs_fixed == nullptr) {
    return std::nullopt;
  }
  std::int64_t out = 0;
  bool overflows = false;
  switch (op) {
    case PositionBinaryOp::kSubtract:
      overflows = __builtin_sub_overflow(**lhs_fixed, **rhs_fixed, &out);
      break;
    case PositionBinaryOp::kMultiply:
      overflows = __builtin_mul_overflow(**lhs_fixed, **rhs_fixed, &out);
      break;
    case PositionBinaryOp::kAdd:
      overflows = __builtin_add_overflow(**lhs_fixed, **rhs_fixed, &out);
      break;
  }
  return Number{
      overflows ? std::optional<std::int64_t>{}
                : std::optional<std::int64_t>{out}};
}

// Whether `op` holds of `lhs` and `rhs` where no object's value decides it:
// it holds of no number naming no part, and of two the same for every object
// as it holds of them; nothing otherwise.
template <typename Number>
auto FoldComparison(PositionPredicate op, const Number& lhs, const Number& rhs)
    -> std::optional<bool> {
  const auto* lhs_fixed = std::get_if<std::optional<std::int64_t>>(&lhs);
  const auto* rhs_fixed = std::get_if<std::optional<std::int64_t>>(&rhs);
  if ((lhs_fixed != nullptr && !lhs_fixed->has_value()) ||
      (rhs_fixed != nullptr && !rhs_fixed->has_value())) {
    return false;
  }
  if (lhs_fixed == nullptr || rhs_fixed == nullptr) {
    return std::nullopt;
  }
  switch (op) {
    case PositionPredicate::kLess:
      return **lhs_fixed < **rhs_fixed;
    case PositionPredicate::kAtLeast:
      return **lhs_fixed >= **rhs_fixed;
    case PositionPredicate::kEqual:
      return **lhs_fixed == **rhs_fixed;
  }
  std::unreachable();
}

// Whether `number` is one an index naming a part leads to, where no object's
// value decides it.
template <typename Number>
auto FoldIsKnown(const Number& number) -> std::optional<bool> {
  if (const auto* fixed = std::get_if<std::optional<std::int64_t>>(&number)) {
    return fixed->has_value();
  }
  return std::nullopt;
}

// The conjunction of `lhs` and `rhs` where no object's value decides it.
template <typename Truth>
auto FoldAnd(const Truth& lhs, const Truth& rhs) -> std::optional<Truth> {
  const auto* lhs_fixed = std::get_if<bool>(&lhs);
  const auto* rhs_fixed = std::get_if<bool>(&rhs);
  if (lhs_fixed != nullptr) return *lhs_fixed ? rhs : Truth{false};
  if (rhs_fixed != nullptr) return *rhs_fixed ? lhs : Truth{false};
  if (lhs == rhs) return lhs;
  return std::nullopt;
}

// `then_value` where `holds`, and `else_value` otherwise, where no object's
// value decides which.
template <typename Truth, typename Number>
auto FoldSelect(
    const Truth& holds, const Number& then_value, const Number& else_value)
    -> std::optional<Number> {
  if (const auto* fixed = std::get_if<bool>(&holds)) {
    return *fixed ? then_value : else_value;
  }
  if (then_value == else_value) return then_value;
  return std::nullopt;
}

// What kind of part one select of a static prefix reaches, as a wait's path
// into storage names it: first the selects reaching the storage the part's
// value is laid out in, then those within that value (LRM 7.2, 7.3, 7.4,
// 6.16).
enum class PartKind : std::uint8_t {
  kElement,
  kAssocElement,
  kComponent,
  kTaggedMember,
  kUnionMember,
  kCharacter,
  kBits,
  kSlice,
  kQueueSlice,
};

// A select as the rule takes it: the kind of part it reaches, the part's type,
// and its number -- an element's or a character's position, a member's index,
// where a run of bits or of elements starts in the numbering of the value it
// selects from -- which is zero where nothing it reaches is numbered.
template <typename Number>
struct NumberedSelect {
  PartKind kind{};
  Number number;
  TypeId part_type;
};

// The positions of the part some selects name, each as the arithmetic it is
// computed in holds it, and the position its least significant bit lies at.
template <typename Number>
struct ComputedPartPositions {
  std::vector<Number> steps;
  Number first;
  Number count;
  Number lowest;
  bool inexact = false;
  bool change_told = false;
};

// `select`, made of a value of type `receiver`, as the rule takes it in
// `arithmetic`.
template <typename Arithmetic>
auto NumberedSelectOf(
    const CompilationUnit& unit, const Arithmetic& arithmetic, TypeId receiver,
    const PartSelect& select) -> NumberedSelect<typename Arithmetic::Number> {
  using Number = Arithmetic::Number;
  using Numbered = NumberedSelect<Number>;
  const Type& type = unit.types.Get(receiver);
  const auto numbered = [&](PartKind kind, Number number) {
    return Numbered{
        .kind = kind,
        .number = std::move(number),
        .part_type = select.part_type};
  };
  const auto zero = Arithmetic::Constant(0);
  return std::visit(
      Overloaded{
          [&](const ElementPartSelect& element) -> Numbered {
            if (type.Is<StringType>()) {
              return numbered(
                  PartKind::kCharacter, arithmetic.IndexOf(element.index));
            }
            const Number position = PositionOfIndex(
                PositionMapOf(unit, receiver),
                arithmetic.IndexOf(element.index), 0, arithmetic);
            return numbered(
                type.IsIntegral() ? PartKind::kBits : PartKind::kElement,
                position);
          },
          [&](const RangePartSelect& range) -> Numbered {
            const Number position = PositionOfIndex(
                PositionMapOf(unit, receiver), arithmetic.IndexOf(range.index),
                range.shift, arithmetic);
            return numbered(
                unit.types.Get(select.part_type).IsIntegral()
                    ? PartKind::kBits
                    : PartKind::kSlice,
                position);
          },
          [&](const MemberPartSelect& member) -> Numbered {
            const auto index = Arithmetic::Constant(member.index.value);
            if (type.Is<UnpackedStructType>()) {
              return numbered(PartKind::kComponent, index);
            }
            if (const auto* overlay = type.As<UnpackedUnionType>()) {
              return unit.DefinitionOf(*overlay).tagged
                         ? numbered(PartKind::kTaggedMember, index)
                         : numbered(PartKind::kUnionMember, zero);
            }
            // A member of a packed aggregate is the bits of its vector it
            // occupies (LRM 7.2.1, 7.3.1).
            const PackedLayout layout = PackedLayoutOf(unit, type);
            if (member.index.value >= layout.members.size()) {
              throw InternalError(
                  "NumberedSelectOf: a member select names a member its "
                  "aggregate declares -- please report this as a bug");
            }
            return numbered(
                PartKind::kBits,
                Arithmetic::Constant(
                    static_cast<std::int64_t>(
                        layout.members[member.index.value].bit_offset)));
          },
          [&](const JoinedPartSelect& joined) -> Numbered {
            return numbered(
                PartKind::kBits, arithmetic.Subtract(
                                     PositionOfIndex(
                                         PositionMapOf(unit, joined.join_type),
                                         arithmetic.IndexOf(joined.index),
                                         joined.shift, arithmetic),
                                     Arithmetic::Constant(joined.bits_below)));
          },
          [&](const UnnumberedPartSelect&) -> Numbered {
            return numbered(
                type.Is<AssociativeArrayType>() ? PartKind::kAssocElement
                                                : PartKind::kQueueSlice,
                zero);
          }},
      select.select);
}

// Whether a part of `kind` is storage of its own, as an element of an array,
// an entry of an associative array, a member of an unpacked structure and a
// member of a tagged union are; what lies within a value is not.
inline auto HoldsStorageOfItsOwn(PartKind kind) -> bool {
  switch (kind) {
    case PartKind::kElement:
    case PartKind::kAssocElement:
    case PartKind::kComponent:
    case PartKind::kTaggedMember:
      return true;
    case PartKind::kUnionMember:
    case PartKind::kCharacter:
    case PartKind::kBits:
    case PartKind::kSlice:
    case PartKind::kQueueSlice:
      return false;
  }
  std::unreachable();
}

// The step a wait's path names a part of `kind` by, none where no path names
// one and the part is the larger one the selects before it reach.
inline auto PathStepOf(PartKind kind) -> std::optional<support::PartStep> {
  switch (kind) {
    case PartKind::kElement:
      return support::PartStep::kElement;
    case PartKind::kAssocElement:
      return support::PartStep::kAssocElement;
    case PartKind::kComponent:
      return support::PartStep::kComponent;
    case PartKind::kTaggedMember:
      return support::PartStep::kTaggedMember;
    case PartKind::kCharacter:
      return support::PartStep::kCharacter;
    case PartKind::kUnionMember:
    case PartKind::kBits:
    case PartKind::kSlice:
    case PartKind::kQueueSlice:
      return std::nullopt;
  }
  std::unreachable();
}

// Whether a part of `kind` is a slice of a fixed-size or dynamic array, as many
// of its elements in a row as the part's type holds (LRM 7.4.5).
inline auto IsSliceOfFixedCount(PartKind kind) -> bool {
  switch (kind) {
    case PartKind::kSlice:
      return true;
    case PartKind::kElement:
    case PartKind::kAssocElement:
    case PartKind::kComponent:
    case PartKind::kTaggedMember:
    case PartKind::kUnionMember:
    case PartKind::kCharacter:
    case PartKind::kBits:
    case PartKind::kQueueSlice:
      return false;
  }
  std::unreachable();
}

// Whether a part of `kind` is bits of a packed value (LRM 7.4.1, 11.5.1).
inline auto IsBitsOfAPackedValue(PartKind kind) -> bool {
  switch (kind) {
    case PartKind::kBits:
      return true;
    case PartKind::kElement:
    case PartKind::kAssocElement:
    case PartKind::kComponent:
    case PartKind::kTaggedMember:
    case PartKind::kUnionMember:
    case PartKind::kCharacter:
    case PartKind::kSlice:
    case PartKind::kQueueSlice:
      return false;
  }
  std::unreachable();
}

// Whether each of `numbered`, taken from a value of type `root`, selects a
// part that type states, so a write along them is told as the part it
// reaches: an element or a slice of a fixed-size array, a member of a
// structure, bits of a packed value.
template <typename Number>
auto TypeStatesEachPart(
    const CompilationUnit& unit, TypeId root,
    std::span<const NumberedSelect<Number>> numbered) -> bool {
  TypeId within = root;
  for (const NumberedSelect<Number>& select : numbered) {
    const bool fixed_array = unit.types.Get(within).Is<UnpackedArrayType>();
    bool stated = false;
    switch (select.kind) {
      case PartKind::kElement:
      case PartKind::kSlice:
        stated = fixed_array;
        break;
      case PartKind::kComponent:
      case PartKind::kBits:
        stated = true;
        break;
      case PartKind::kCharacter:
      case PartKind::kUnionMember:
      case PartKind::kTaggedMember:
      case PartKind::kAssocElement:
      case PartKind::kQueueSlice:
        stated = false;
        break;
    }
    if (!stated) {
      return false;
    }
    within = select.part_type;
  }
  return true;
}

// The positions of the part `selects`, taken from a value of type `root`,
// names (LRM 7.4.5, 7.6, 11.5.1), computed in `arithmetic`: the steps a wait's
// path names it by, then the run of positions within the value those reach
// that the part covers, kept to what every select's value holds.
template <typename Arithmetic>
auto ComputePartPositions(
    const CompilationUnit& unit, const Arithmetic& arithmetic, TypeId root,
    std::span<const PartSelect> selects)
    -> ComputedPartPositions<typename Arithmetic::Number> {
  using Number = Arithmetic::Number;
  using Truth = Arithmetic::Truth;
  const auto constant = [](std::int64_t value) {
    return Arithmetic::Constant(value);
  };
  // The greater or the lesser of two numbers: where either names no part the
  // comparison does not hold and the answer means nothing, so whatever takes
  // one asks first whether both name a part.
  const auto max = [&](const Number& lhs, const Number& rhs) {
    return arithmetic.Select(arithmetic.AtLeast(lhs, rhs), lhs, rhs);
  };
  const auto min = [&](const Number& lhs, const Number& rhs) {
    return arithmetic.Select(arithmetic.Less(lhs, rhs), lhs, rhs);
  };

  std::vector<NumberedSelect<Number>> numbered;
  numbered.reserve(selects.size());
  TypeId receiver = root;
  for (const PartSelect& select : selects) {
    numbered.push_back(NumberedSelectOf(unit, arithmetic, receiver, select));
    receiver = select.part_type;
  }

  ComputedPartPositions<Number> positions{
      .steps = {},
      .first = constant(0),
      .count = constant(0),
      .lowest = constant(0),
      .inexact = false,
      .change_told = false};
  TypeId within = root;
  Truth every_step_names_a_part = true;
  // A run of positions, kept to those from `low` up to `high` where
  // `names_a_part` holds and none otherwise, and the position the select's own
  // first lies at, inside the run or below it, which is where the part's least
  // significant bit lies; none where no select goes on past what the steps
  // reach.
  struct KeptRun {
    Number first;
    Number count;
    Number lowest;
  };
  std::optional<KeptRun> run;
  const auto kept_run = [&](const Number& first, const Number& low,
                            const Number& high, const Truth& names_a_part) {
    const Truth kept = arithmetic.And(names_a_part, arithmetic.Less(low, high));
    return KeptRun{
        .first = arithmetic.Select(kept, low, constant(0)),
        .count = arithmetic.Select(
            kept, arithmetic.Subtract(high, low), constant(0)),
        .lowest = first};
  };
  // `kept`, of a value holding `extent` positions, stated as the whole of the
  // value where it holds every one, since `a[31:0]` and a 32-bit `a` are one
  // part and a reader is to find them one. `widest` is the most positions the
  // selects can keep: where that is fewer than `extent`, no object's part is
  // the whole, and none computes whether its own is.
  const auto whole_where_all = [&](KeptRun kept, std::int64_t extent,
                                   std::int64_t widest) {
    if (widest >= extent) {
      kept.count = arithmetic.Select(
          arithmetic.Equal(kept.count, constant(extent)),
          constant(support::kWholePartCount), kept.count);
    }
    return kept;
  };
  const auto finish = [&](bool inexact) {
    const Number whole =
        run.has_value() ? run->count : constant(support::kWholePartCount);
    positions.count =
        arithmetic.Select(every_step_names_a_part, whole, constant(0));
    positions.first = run.has_value() ? run->first : constant(0);
    positions.lowest = run.has_value() ? run->lowest : constant(0);
    positions.inexact = inexact;
    // A slice is several parts, and a write of one of them takes a step more
    // than the slice to name it.
    const bool ends_in_slice =
        !numbered.empty() && IsSliceOfFixedCount(numbered.back().kind);
    const std::size_t steps_to_a_part =
        positions.steps.size() + (ends_in_slice ? 1 : 0);
    positions.change_told = !inexact &&
                            steps_to_a_part <= support::kMaxPathSteps &&
                            TypeStatesEachPart<Number>(unit, root, numbered);
    return positions;
  };
  // Each step by its number where a wait's path names it, and whether it
  // names a part at all; one no such path names leaves the part the larger
  // one the steps before it reach.
  const auto take_step = [&](const NumberedSelect<Number>& select) {
    const std::optional<support::PartStep> step = PathStepOf(select.kind);
    if (!step.has_value() || !support::FollowingOf(*step).watched) {
      return false;
    }
    Truth names_a_part = true;
    switch (*step) {
      case support::PartStep::kElement:
        names_a_part = arithmetic.AtLeast(select.number, constant(0));
        if (const auto* fixed =
                unit.types.Get(within).As<UnpackedArrayType>()) {
          names_a_part = arithmetic.And(
              names_a_part,
              arithmetic.Less(
                  select.number,
                  constant(
                      static_cast<std::int64_t>(fixed->dim.ElementCount()))));
        }
        break;
      // A character is named as `getc` names one, by an `int` (LRM 6.16.3).
      case support::PartStep::kCharacter:
        names_a_part = arithmetic.And(
            arithmetic.AtLeast(select.number, constant(0)),
            arithmetic.AtLeast(
                constant(std::numeric_limits<std::int32_t>::max()),
                select.number));
        break;
      case support::PartStep::kComponent:
      case support::PartStep::kTaggedMember:
      case support::PartStep::kAssocElement:
        break;
    }
    // A step naming no part has no number worth holding.
    positions.steps.push_back(
        arithmetic.Select(names_a_part, select.number, constant(0)));
    every_step_names_a_part =
        arithmetic.And(every_step_names_a_part, names_a_part);
    within = select.part_type;
    return true;
  };

  std::span<const NumberedSelect<Number>> rest(numbered);
  while (!rest.empty() && HoldsStorageOfItsOwn(rest.front().kind)) {
    if (!take_step(rest.front())) {
      return finish(true);
    }
    rest = rest.subspan(1);
  }
  // A character lies within the string's value, and a wait's path still names
  // it by its number.
  if (!rest.empty() && PathStepOf(rest.front().kind).has_value()) {
    if (!take_step(rest.front())) {
      return finish(true);
    }
    rest = rest.subspan(1);
  }
  if (rest.empty()) {
    return finish(false);
  }
  // A slice ending the path is those elements of the array the steps reach
  // that lie within it (LRM 7.4.5, 11.5.1). An array whose size the program
  // changes may hold an element past where it now ends by the time a write
  // reaches it, so only a fixed-size one is cut short, and another only to
  // the positions a number holds.
  if (rest.size() == 1 && IsSliceOfFixedCount(rest.front().kind)) {
    const Number& first = rest.front().number;
    const auto count =
        static_cast<std::int64_t>(SliceCountOf(unit, rest.front().part_type));
    const Number end = arithmetic.Add(first, constant(count));
    const auto* fixed = unit.types.Get(within).As<UnpackedArrayType>();
    const std::int64_t extent =
        fixed != nullptr ? static_cast<std::int64_t>(fixed->dim.ElementCount())
                         : std::numeric_limits<std::int64_t>::max();
    run = whole_where_all(
        kept_run(
            first, max(first, constant(0)), min(end, constant(extent)),
            arithmetic.IsKnown(first)),
        extent, count);
    return finish(false);
  }
  // What is left names bits of the packed value reached, each select from the
  // start of the one before it, kept to the bits every select's value holds;
  // anything else goes on in a way no path follows.
  if (!std::ranges::all_of(rest, [](const NumberedSelect<Number>& select) {
        return IsBitsOfAPackedValue(select.kind);
      })) {
    return finish(true);
  }
  const auto width_of = [&](TypeId type) {
    return static_cast<std::int64_t>(BitWidthOf(unit, unit.types.Get(type)));
  };
  const std::int64_t extent = width_of(within);
  std::int64_t widest = extent;
  Number first = constant(0);
  Number low = constant(0);
  Number high = constant(extent);
  Truth all_known = true;
  for (const NumberedSelect<Number>& select : rest) {
    all_known = arithmetic.And(all_known, arithmetic.IsKnown(select.number));
    first = arithmetic.Add(first, select.number);
    low = max(low, first);
    const std::int64_t width = width_of(select.part_type);
    widest = std::min(widest, width);
    high = min(high, arithmetic.Add(first, constant(width)));
  }
  run = whole_where_all(kept_run(first, low, high, all_known), extent, widest);
  return finish(false);
}

// How many of the positions `positions` count a wait on an edge of the part is
// told of: an edge is of the part's least significant bit (LRM 9.4.2), which a
// select reaching below what it selects within leaves where no write moves it
// (LRM 11.5.1), so such a wait is told of none.
template <typename Arithmetic>
auto EdgeCountOf(
    const Arithmetic& arithmetic,
    const ComputedPartPositions<typename Arithmetic::Number>& positions)
    -> Arithmetic::Number {
  return arithmetic.Select(
      arithmetic.Equal(positions.lowest, positions.first), positions.count,
      Arithmetic::Constant(0));
}

}  // namespace lyra::hir
