#pragma once

#include <functional>
#include <map>
#include <string>

#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/lowering_ref.hpp"
#include "lyra/hir/owned_child_step.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/typespec.hpp"
#include "lyra/lowering/hir_to_mir/design_instantiations.hpp"
#include "lyra/mir/block_body_ordinal.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/constant_value.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/scope_kind.hpp"

namespace lyra::lowering::hir_to_mir {

// The address of the definition every object of `of` carries, as a value of
// `block`: the constant the unit declaring the class emits.
auto BuildDefinitionRead(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ClassId of)
    -> mir::ExprId;

// States the definition of every class `unit` defines, each the constant its
// unit emits, and the constants of the unit that definition points at. A
// definition reads what the class's whole lineage gives -- the body each
// virtual method runs, each interface class's, each of what the runtime
// library asks of an object -- so it is stated once every class of the unit is
// complete.
void StateObjectDefinitions(mir::CompilationUnit& unit);

// The address of the record of the typespec `id` of the unit `hir` (LRM
// 37.25), which a data object's record names, after the typespecs it is built
// from; a structure's or a union's members are the ones its type declares, and
// an enumeration's are the table of the type `translate` answers for it. A
// typedef's record is a static datum of the unit declaring the typedef, which
// `unit` defines where it is that unit and only names otherwise; any other is
// a constant of `unit`.
auto TypespecAddress(
    mir::CompilationUnit& unit, const hir::CompilationUnit& hir,
    hir::TypespecId id,
    const std::function<mir::TypeId(hir::TypeId)>& translate)
    -> mir::PointerValue;

// Defines, in `unit`, the record of every typedef the unit `hir` declares
// outside a body, whether or not anything `unit` describes names it, since a
// data object of another unit may. Where several specializations are the unit
// (LRM 8.25) it defines none: each declares a typedef of its own, whose record
// is a constant of whatever unit describes an object declared with it.
void DefineDeclaredTypedefs(
    mir::CompilationUnit& unit, const hir::CompilationUnit& hir,
    const std::function<mir::TypeId(hir::TypeId)>& translate);

// The record of the definition every scope of the unit `hir` comes from
// (LRM 37.10), as a constant of `unit`: the unit's source name and what the
// definition states of itself.
auto DefinitionRecordConstant(
    const mir::CompilationUnit& unit, const hir::CompilationUnit& hir)
    -> mir::ConstantId;

// The record of a scope one scope declares that the run builds, as a constant
// of `unit`: its kind, the name it declares, and whether that name is the one
// LRM 27.6 gives.
auto ElaboratedScopeRecordConstant(
    const mir::CompilationUnit& unit, support::ElaboratedScopeKind kind,
    const std::string& name, bool implicitly_named) -> mir::ConstantId;

// Defines the one record of what the package or the compilation unit's scope
// `unit` is states of itself, as the unit holds it.
void DefineNamespaceDeclarations(mir::CompilationUnit& unit);

// The address, as a value of `block`, of that record for the package or the
// compilation unit's scope `namespace_name`, which `unit` may only name.
auto BuildNamespaceDeclarationsRead(
    const mir::CompilationUnit& unit, mir::Builder block,
    std::string namespace_name) -> mir::ExprId;

// The type of the entry that makes a block of a block body (LRM 27), answering
// an owning pointer to the block as the base every scope extends. It takes
// where the block hangs, what it adds to a hierarchical name -- the
// declaration it fills, which the scope declaring the generate construct
// states, with its index -- and the construction table it is built with; a
// block of a loop takes the index it stands at too, as the integer parameter
// the language makes of it (LRM 27.4) and the one argument a block is ever
// handed, since it has no parameter ports (Syntax 27-1). Which body a place
// builds is its object's, so the scope building one, the body defining the
// entry and the design root listing it each state the type from here, from
// whether the block is handed its index, the one fact all three know.
auto BlockEntryType(const mir::CompilationUnit& unit, bool handed_its_index)
    -> mir::TypeId;

// Where the block body `body` stands among its unit's, which is the order the
// unit holds them in and the order it publishes their entries in.
[[nodiscard]] inline auto BlockBodyOrdinalOf(hir::BlockBodyId body)
    -> mir::BlockBodyOrdinal {
  return mir::BlockBodyOrdinal{body.value};
}

// States, as constants of the design's root unit, the construction table of
// the root's own lowering `root`, which it answers with, and of every lowering
// `instantiations` holds that an object is made of below it; tables holding
// the same entries are one constant. An instantiation's entry holds the object
// entry of the body that lowering is, at the type `entry_types` gives its
// unit's entry, and a block's the entry that body publishes for the block body
// built there, each with its prototype erased. Where each piece of the text
// supplied to a lowering lies is a static datum of the root, which a table
// holds the address of: `supplied` names each piece as the root numbers it.
auto StateConstructionTables(
    const mir::CompilationUnit& unit, const hir::LoweringRef& root,
    const DesignInstantiations& instantiations, const SuppliedPieces& supplied,
    const std::map<std::string, mir::TypeId, std::less<>>& entry_types)
    -> mir::ConstantId;

}  // namespace lyra::lowering::hir_to_mir
