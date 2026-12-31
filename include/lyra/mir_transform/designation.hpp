#pragma once

#include <optional>
#include <variant>

#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/support/builtin_fn.hpp"

// How a write in progress names the part of a variable it lands in: a step at a
// time from the whole.
namespace lyra::mir_transform {

// One step a designation takes within what it is taken on: the element an
// entry reaches, or a field.
struct ElementStep {
  support::BuiltinFn entry;
  mir::ExprId coordinate;
};
using DesignationStep = std::variant<ElementStep, mir::FieldRef>;

// What a designation designates by a step taken on another: the other, and the
// step.
struct DesignatedBy {
  mir::ExprId taken_on{};
  DesignationStep step;
};

// What the designation `expr` is a step taken on; nothing for one that is the
// whole or that a local holds.
[[nodiscard]] auto DesignatedByAt(const mir::Expr& expr)
    -> std::optional<DesignatedBy>;

}  // namespace lyra::mir_transform
