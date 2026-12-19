#pragma once

#include <string>

#include "lyra/base/id.hpp"
#include "lyra/base/indexed_arena.hpp"
#include "lyra/hir/by_declaration.hpp"
#include "lyra/hir/constant_value.hpp"
#include "lyra/support/def_path.hpp"

namespace lyra::hir {

// The value a parameter of a namespace holds (LRM 6.20), as a constant a unit
// reading the parameter by name folds where it reads it. The parameter is named
// by its own name and the scope of the unit declaring it, `holder`.
struct PublishedParameter {
  std::string name;
  support::DefPath holder;
  ConstantValue value;

  auto operator==(const PublishedParameter&) const -> bool = default;
};

// Where a parameter's value sits among those its namespace published.
using PublishedParameterId = base::Id<struct PublishedParameterIdTag>;

// What a namespace holds beside its signature, the value of each parameter it
// declares, found by the declaration. Kept apart from the signature, so a unit
// reading only what the namespace declares does not depend on what a value
// is. A design element publishes none, since another unit reads its parameters
// off its own elaboration of the instance holding them.
struct NamespaceValues {
  base::IndexedArena<PublishedParameter, PublishedParameterId, ByDeclaration>
      parameters;

  auto operator==(const NamespaceValues&) const -> bool = default;
};

}  // namespace lyra::hir
