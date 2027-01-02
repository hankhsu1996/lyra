#pragma once

// Which elaborated body an instance is read through, and so which lowering
// serves it. The front end elaborates a body for every instance and leaves an
// instance it found alike an earlier one pointing at that one's body
// (`InstanceSymbol::getCanonicalBody`); that record is read as given, and a
// share it gets wrong is the front end's defect.

#include <string>

namespace slang::ast {
class InstanceBodySymbol;
class InstanceSymbol;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

class GenerateConstructs;

// The elaborated body `inst` is read through: its own, or the earlier
// instance's body the front end found it alike and left it pointing at, or,
// where `inst` stands below such an instance, the body at the same place under
// that earlier instance. One lowering serves every instance answering alike
// here.
[[nodiscard]] auto CanonicalBodyOf(const slang::ast::InstanceSymbol& inst)
    -> const slang::ast::InstanceBodySymbol&;

// The instance that body was elaborated for, which the lowering is lowered
// for.
[[nodiscard]] auto CanonicalInstanceOf(const slang::ast::InstanceSymbol& inst)
    -> const slang::ast::InstanceSymbol&;

// The virtual interface instance `inst` is or stands inside, or null where
// `inst` stands in the design: the instance the front end elaborates, outside
// the design, of the interface and parameters a virtual interface's type names
// (LRM 25.9). Such an instance is no object: it says which unit the type is.
[[nodiscard]] auto VirtualInterfaceInstanceOf(
    const slang::ast::InstanceSymbol& inst)
    -> const slang::ast::InstanceSymbol*;

// Whether an object of `a` and one of `b` can exist side by side: both stand in
// the design, or both in one virtual interface instance, whose objects are
// those of whichever instance the virtual interface holds.
[[nodiscard]] auto StandInOneDesign(
    const slang::ast::InstanceSymbol& a, const slang::ast::InstanceSymbol& b)
    -> bool;

// Whether the interface instance body `iface` is elaborated as its interface's
// declaration and its parameters alone make it: no defparam or bind reached it
// or an instance it holds (LRM 25.9, 23.11), and no configuration changed an
// instance it holds (LRM 33.4). Nothing else changes an interface's insides,
// and what follows from its parameters is the type's, so only such an instance
// holds what code reaching through a virtual interface's type reads it as.
[[nodiscard]] auto ElaboratedAsDeclared(
    const slang::ast::InstanceBodySymbol& iface) -> bool;

// The instance standing at the same place under `body` as `inst` stands under
// `under`, two bodies that elaborated alike, so the member at each site on the
// way down is the same declaration in both.
[[nodiscard]] auto CounterpartUnder(
    const slang::ast::InstanceSymbol& inst,
    const slang::ast::InstanceBodySymbol& under,
    const slang::ast::InstanceBodySymbol& body)
    -> const slang::ast::InstanceSymbol&;

// The name of the lowering serving `inst`: the hierarchical path of the
// instance its body was elaborated for (LRM 23.6), or, at or inside a virtual
// interface instance, that type's interface and parameters followed by the path
// below it.
[[nodiscard]] auto LoweringNameOf(
    const slang::ast::InstanceSymbol& inst, const GenerateConstructs& generates)
    -> std::string;

}  // namespace lyra::lowering::ast_to_hir
