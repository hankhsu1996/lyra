#pragma once

#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/stable_hash/fingerprint.hpp"

namespace lyra::hir {

// The fingerprint of everything a unit holds, each identity at the place its
// pool gave it, read off the same members equality compares: two units have
// one exactly where they are equal. What is made from a unit's HIR alone is
// keyed by it, as rustc keys a query's result by the stable hash of its input.
[[nodiscard]] auto IdentityOf(const CompilationUnit& unit)
    -> stable_hash::Fingerprint;

// The same, of one scope alone.
[[nodiscard]] auto IdentityOf(const StructuralScope& scope)
    -> stable_hash::Fingerprint;

// The fingerprint of what a unit states itself, which is what tells one body of
// the unit from another. A declaration of another unit it holds is left out,
// since that unit states it. A type, a typespec, and a class, covergroup, class
// of a scope or namespace are read by what each is -- a type by its content, a
// declaration by the key every unit names it under -- because where the unit's
// pool placed one follows the order the unit met it in, which a declaration of
// another unit met first moves. A variable a procedure or a pattern declares is
// read without the identifier it was declared under, which the code never reads
// it by. Any other identity is read by its number only where its kind's
// declaration says that number holds still within a body, and the name does
// not compile over a kind that says nothing, so a kind added later is read by
// its number only once someone has said its number is what it means.
[[nodiscard]] auto NameOf(const CompilationUnit& unit)
    -> stable_hash::Fingerprint;

}  // namespace lyra::hir
