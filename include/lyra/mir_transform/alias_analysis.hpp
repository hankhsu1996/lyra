#pragma once

#include <optional>
#include <vector>

#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir_transform/node_ref.hpp"

// Which object a place is part of, whether two may overlap, and whether
// evaluating a node changes anything, in the terms LLVM answers a rewrite that
// moves reads and writes past each other: `getUnderlyingObject`, alias
// analysis, and `mayHaveSideEffects`.
namespace lyra::mir_transform {

// The call `expr` makes to reach storage a write lands in: a write in progress
// opened on it, or the whole of what that write holds.
[[nodiscard]] auto ReachesWritten(const mir::Expr& expr)
    -> const mir::CallExpr*;

// Whether evaluating the node `expr`, its operands aside, computes a value or
// names a place and does nothing else: it writes nothing, calls no code of the
// design and waits for nothing. Only a dereference may stop the run, of a
// handle that is null (LRM 8.4).
[[nodiscard]] auto OnlyComputes(const mir::Expr& expr) -> bool;

// A member taken on the way to a place, and whether it lies where its sibling
// members do, as a union's members do (LRM 7.3).
struct MemberStep {
  mir::FieldRef field;
  bool overlays_siblings = false;

  auto operator==(const MemberStep&) const -> bool = default;
};

// The object a place is part of, as far as telling two places apart needs, as
// LLVM's `getUnderlyingObject` names what a pointer is based on: the local it
// is reached from, whether it is what that local's pointer refers to rather
// than the local, and the members taken from there.
struct UnderlyingObject {
  mir::LocalId root;
  bool through_pointer = false;
  std::vector<MemberStep> members;

  auto operator==(const UnderlyingObject&) const -> bool = default;
};

// The object `place` is part of: through a member, through bits, through what
// a variable holds and through a write in progress opened on it; none where it
// is reached otherwise. What a reference shows is some other object's, so two
// references may show one, and it answers none (LRM 13.5.2, 23.3.3.2). Two
// places answered alike are bits of one place.
[[nodiscard]] auto UnderlyingObjectOf(
    const mir::CompilationUnit& unit, NodeRef place)
    -> std::optional<UnderlyingObject>;

// The same, an element of an array lying in the array, so two places answered
// alike may be parts of two elements of it.
[[nodiscard]] auto UnderlyingObjectHolding(
    const mir::CompilationUnit& unit, NodeRef place)
    -> std::optional<UnderlyingObject>;

// Whether two places may share storage. Two locals never do, nor two members
// of a structure, while two members of a union always do. The object a body
// is entered on holds none of the body's locals, while any other pointer may
// refer to anything.
[[nodiscard]] auto MayAlias(
    const UnderlyingObject& a, const UnderlyingObject& b,
    std::optional<mir::LocalId> receiver) -> bool;

}  // namespace lyra::mir_transform
