#pragma once

#include <optional>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/component_index.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/range_bounds.hpp"

namespace lyra::hir {

// What one select takes of the value it selects from: an element or a bit at
// an index (LRM 7.4.5, 11.5.1), the elements or bits a part-select's bounds
// take (LRM 7.4.5, 11.5.1), a member of a structure or union (LRM 7.2, 7.3), a
// property of the object a class handle leads to (LRM 8.4), or a component of
// the instance a virtual interface leads to (LRM 25.9). A position is the
// expression the source wrote, never its value, since naming a part evaluates
// nothing.
struct IndexProjection {
  ExprId index;
};
struct SubsliceProjection {
  RangeBounds bounds;
};
struct FieldProjection {
  base::ComponentIndex field;
};
struct PropertyProjection {
  ClassPropertyTarget property;
};
struct InterfaceComponentProjection {};
using ProjectionKind = std::variant<
    IndexProjection, SubsliceProjection, FieldProjection, PropertyProjection,
    InterfaceComponentProjection>;

// One select on the way to a part: the select, the value it selects from, and
// what it takes of that value. A property is selected from the handle naming
// the object, whatever class that handle is converted to for the property.
struct Projection {
  ExprId select;
  ExprId from;
  ProjectionKind kind;
};

// The part of storage an expression names, read off the expression as written
// and evaluating nothing: the expression its selects begin from -- a name, an
// iteration's element, a value computed there -- and the selects, the
// outermost first.
//
// A static member named through a value is the member itself, which the
// value's type fixes (LRM 8.5, 8.9, 8.10, 25.9). The value is still an
// operand, evaluated before the member is reached and its result discarded
// (LRM 11.3.5), so it is kept as `ignored`; it may be a null handle, since
// only a member that is not static needs an object (LRM 8.4).
struct Place {
  ExprId base;
  std::vector<Projection> projections;
  std::optional<ExprId> ignored;
};

// The class handle `handle` converts from another class's, or `handle` itself
// where it is no conversion. Both name one object: a handle is converted to a
// class the object is of already (LRM 8.16).
[[nodiscard]] auto HandleBeforeConversion(
    const base::Arena<Expr, ExprId>& exprs, ExprId handle) -> ExprId;

// The select `id` is, where it is one.
[[nodiscard]] auto ProjectionOf(
    const base::Arena<Expr, ExprId>& exprs, ExprId id)
    -> std::optional<Projection>;

// The place `id` names. An expression that is no select names a place that
// begins from it and takes no select.
[[nodiscard]] auto PlaceOf(const base::Arena<Expr, ExprId>& exprs, ExprId id)
    -> Place;

}  // namespace lyra::hir
