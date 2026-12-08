#pragma once

#include <functional>

#include "lyra/support/def_path.hpp"

namespace lyra::hir {

// Finds what a unit published for one of its declarations by the declaration
// it stands for: its `name` and the scope of the unit holding it, `holder`.
// Two scopes of a unit may each declare the same name (LRM 23.9), so the name
// alone does not tell them apart.
struct ByDeclaration {
  using Key = support::QualifiedName;
  using Hash = std::hash<support::QualifiedName>;

  template <typename T>
  auto operator()(const T& declared) const -> support::QualifiedName {
    return support::QualifiedName{
        .within = declared.holder, .name = declared.name};
  }
};

}  // namespace lyra::hir
