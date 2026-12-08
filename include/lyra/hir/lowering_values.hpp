#pragma once

#include <compare>
#include <cstdint>
#include <string>

#include "lyra/base/indexed_arena.hpp"
#include "lyra/base/pool_id.hpp"
#include "lyra/hir/by_declaration.hpp"
#include "lyra/hir/constant_value.hpp"
#include "lyra/support/def_path.hpp"

namespace lyra::hir {

// The value a parameter holds in one lowering (LRM 6.20), as a constant
// a unit reading the parameter by name folds where it reads it. The parameter
// is named by its own name and the scope of the unit declaring it, `holder`.
struct PublishedParameter {
  std::string name;
  support::DefPath holder;
  ConstantValue value;

  auto operator==(const PublishedParameter&) const -> bool = default;
};

// Where a parameter's value sits among those its lowering published.
struct PublishedParameterId {
  std::uint32_t value = base::kUnassignedId;

  auto operator<=>(const PublishedParameterId&) const
      -> std::strong_ordering = default;
};

// What a lowering holds that the unit it belongs to does not: the value
// of each parameter it declares, found by the declaration. Lowerings of one
// unit publish one structure and may hold different values, so these are kept
// by the lowering a reader reached rather than by the unit.
struct LoweringValues {
  base::IndexedArena<PublishedParameter, PublishedParameterId, ByDeclaration>
      parameters;

  auto operator==(const LoweringValues&) const -> bool = default;
};

}  // namespace lyra::hir
