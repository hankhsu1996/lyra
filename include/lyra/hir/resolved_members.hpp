#pragma once

#include "lyra/base/arena.hpp"
#include "lyra/hir/class_declaration.hpp"
#include "lyra/hir/resolved_method.hpp"
#include "lyra/hir/value_ref.hpp"

namespace lyra::hir {

// What the code of a specialization relies on of each member it names of a
// class of another unit the specialization settles (LRM 8.25), once however
// often it names it: each static method, constructor or default's evaluator it
// calls, and each static property. Which member each is stands with the
// specialization, at the same position.
struct ResolvedMembers {
  base::Arena<ResolvedMethod, ResolvedMethodId> methods;
  base::Arena<DeclaredStatic, ResolvedStaticId> statics;

  auto operator==(const ResolvedMembers&) const -> bool = default;
};

}  // namespace lyra::hir
