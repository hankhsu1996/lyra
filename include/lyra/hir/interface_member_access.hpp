#pragma once

#include <variant>
#include <vector>

#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/published_modport.hpp"
#include "lyra/hir/published_scope_ref.hpp"
#include "lyra/hir/scope_class_id.hpp"

namespace lyra::hir {

// The instance a virtual interface holds, or a scope inside it -- an interface
// that one instantiates, or a generate block -- reached as a whole (LRM 25.9):
// the value another virtual interface is assigned, or the object one of its
// subroutines is called on. `handle` is the virtual interface, and
// `scope_class` this unit's record of what the interface its type names
// published. `steps` descend from there, each counted out of what the scope
// before it published. The type of the virtual interface names that unit, so
// every position is settled where this unit compiles and only the instance is
// chosen when the access runs -- which is also when a handle holding null
// fails, as the standard requires.
struct InterfaceInstanceAccessExpr {
  ExprId handle;
  ScopeClassId scope_class;
  std::vector<PublishedStep> steps;

  auto operator==(const InterfaceInstanceAccessExpr&) const -> bool = default;
};

// A component of an instance reached through a virtual interface, at the
// position the name was counted out of in `scope_class`, this unit's record of
// the class the descent lands on: a member, or a name a view of the interface
// defines (LRM 25.5.4), which the front end holds as a member access as well.
// What such a name stands for is the translation's to work out, from what the
// interface published.
//
// An expression reads and writes the component through it, and a wait watches
// it through the same designation: which instance's variable that is, is known
// each time the wait evaluates the handle.
struct InterfaceMemberAccessExpr {
  InterfaceInstanceAccessExpr instance;
  ScopeClassId scope_class;
  std::variant<PublishedMemberId, PublishedViewNameId> component;

  auto operator==(const InterfaceMemberAccessExpr&) const -> bool = default;
};

}  // namespace lyra::hir
