#pragma once

#include "lyra/hir/type_id.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/class.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

class UnitLowerer;

// The bodies through which a reader reaching the design by name reaches a data
// object declared at type `declared` in storage of type `storage` -- a
// variable's cell, a net, a `ref` port's reference (LRM 37.15 to 37.17, 38.15,
// 38.34) -- made the first time a data object of those reaches them and shared
// by every one the unit describes, so what the unit holds for its data objects
// follows their types and never their number. Each but the settling one is
// handed the storage as code of no type, which it reads as `storage`, and
// reaches it as the design does: a net through what it shows, a port through
// what it is bound to, a takeover through the variable's own; and each hands
// the value on to the bodies of its type, which take the selection a step at a
// time. What bounds a queue in the value is no part of its type (LRM 6.22.2),
// so objects differing in that alone share them.
[[nodiscard]] auto DataObjectOperationsOf(
    UnitLowerer& owner, hir::TypeId declared, mir::TypeId storage)
    -> mir::DataObjectOperations;

// The one of those bodies that reads, alone: what a constant each object holds
// is reached through, since it holds the value elaboration gave it for the
// whole run (LRM 37.28 detail 1). The operations of a variable of the same
// types share it.
[[nodiscard]] auto DataObjectReadOf(
    UnitLowerer& owner, hir::TypeId declared, mir::TypeId storage)
    -> mir::CallableId;

}  // namespace lyra::lowering::hir_to_mir
