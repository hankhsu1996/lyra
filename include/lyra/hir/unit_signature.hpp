#pragma once

#include <optional>
#include <span>
#include <string>
#include <variant>
#include <vector>

#include "lyra/base/id.hpp"
#include "lyra/base/indexed_arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/interner.hpp"
#include "lyra/hir/callee_interface.hpp"
#include "lyra/hir/class_declaration.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/class_registry.hpp"
#include "lyra/hir/covergroup.hpp"
#include "lyra/hir/covergroup_ref.hpp"
#include "lyra/hir/namespace.hpp"
#include "lyra/hir/published_callable.hpp"
#include "lyra/hir/published_covergroup.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/published_target.hpp"
#include "lyra/hir/scope_class.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/specialization_name.hpp"
#include "lyra/hir/subroutine_prototype.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_definition.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/type_import.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/port_direction.hpp"
#include "lyra/support/scope_kind.hpp"

namespace lyra::hir {

// A port part carrying data across the boundary: which way it flows, the type
// of what crosses, and what inside this unit's instance it reaches. The type is
// the port expression's own self-determined type (LRM 23.2.2.2), which is
// narrower than the storage behind it whenever that expression names part of an
// internal name, and that of the whole where it joins several.
//
// `target` is the part of each declaration the expression joins, most
// significant first (LRM 11.4.12), which is one part where it is no
// concatenation. It is empty where the port connects to nothing inside the unit
// (LRM 23.2.2.1): data crossing it lands nowhere, and nothing is read back
// through it. Only the declaring unit's own source says which part of a
// declaration a port stands for, so this is carried rather than derived on both
// sides the way a member's position is.
struct DataPortPart {
  support::PortDirection direction{};
  TypeId type{};
  std::vector<MemberProjection> target;

  auto operator==(const DataPortPart&) const -> bool = default;
};

// A port part naming a scope rather than carrying data -- an interface port
// (LRM 25.3). Nothing flows across it in any direction, so it has no direction
// and no value type; what crosses is which member of this unit's instance the
// connection binds, and the type of that member says how many objects it must
// be bound to.
struct InterfacePortPart {
  PublishedMemberId member;

  auto operator==(const InterfacePortPart&) const -> bool = default;
};

// One point of a port that a connection reaches individually. A port of a
// non-ANSI header bundling several internal names (LRM 23.2.2.1) carries data
// separately across each, under directions and types that need not agree, so it
// has one part per bundled name; every other port has exactly one, which is the
// same shape with one entry. A port of an ANSI header has one direction and one
// type whatever its expression joins (LRM 23.2.2.2), so it is one part.
using PortPart = std::variant<DataPortPart, InterfacePortPart>;

// One port a unit publishes (LRM 23.2.2). `name` is the external name -- what
// another unit connects to, which the LRM lets differ from the name of
// whatever the port reaches inside the unit, so what is published is the port
// and never the declaration behind it.
struct PortDecl {
  std::string name;
  // Least significant first, since LRM 23.2.2.1 gives the first bundled name
  // written the most significant bits and a connection reaches them in bit
  // order.
  std::vector<PortPart> parts;
  // What an instance leaving the port unconnected receives (LRM 23.2.2.4). The
  // default is an expression of this unit, evaluated in its own scope and not
  // in the instantiator's, so what crosses is the subroutine that evaluates it.
  // Only an input port declared in the header may have one.
  std::optional<PublishedCallableId> default_value;

  auto operator==(const PortDecl&) const -> bool = default;
};

// Where the class of a generate block sits among those its unit published.
using PublishedBlockId = base::Id<struct PublishedBlockIdTag>;

// What a design element (LRM 23.2.1) publishes beside its classes, which exists
// to be instantiated and wired: its ports and what an input an instance leaves
// unconnected is pulled to, what an instance is handed when it is built, the
// object an instance of it is, and the class of every generate block any of
// its instances built.
struct PublishedDesignElement {
  // In declaration order, which is the order a positional connection counts
  // through (LRM 23.3.2.1). A consumer walking a unit's connections walks these
  // parts in step with them rather than searching for each, so the two cannot
  // disagree about which point is which.
  std::vector<PortDecl> ports;
  // What an input an instance leaves unconnected is pulled to, which the
  // directive in force where the element was written says (LRM 22.9).
  support::UnconnectedDrive unconnected_drive =
      support::UnconnectedDrive::kNone;
  // The type of each parameter an instance is handed when it is built (LRM
  // 23.10), in the order its object entry takes them: what an entry another
  // unit names is declared with, as a class's constructor states what a
  // construction of it is entered with.
  std::vector<TypeId> handed;
  ScopeClassSignature instance_class;
  // However deep (LRM 27), each reached from the scope holding its construct.
  base::IndexedArena<ScopeClassSignature, PublishedBlockId, ByClassPath> blocks;

  auto operator==(const PublishedDesignElement&) const -> bool = default;

  // The class of a scope an instance of this unit is or holds, published under
  // `class_path`, or nothing where the unit published no such scope.
  [[nodiscard]] auto FindScopeClass(const support::DefPath& class_path) const
      -> const ScopeClassSignature* {
    if (instance_class.class_path == class_path) return &instance_class;
    const std::optional<PublishedBlockId> block = blocks.IdOf(class_path);
    return block.has_value() ? &blocks.Get(*block) : nullptr;
  }
};

// Where a class of the source language sits among those its unit published.
using PublishedClassDeclarationId =
    base::Id<struct PublishedClassDeclarationIdTag>;

// Where a covergroup sits among those its unit published.
using PublishedCovergroupId = base::Id<struct PublishedCovergroupIdTag>;

// What a unit publishes: the declarations another unit may name. Derived by the
// unit from its own declarations alone, so nothing it states can contradict
// what the unit is, and nothing about any other unit is needed to produce it --
// which is what lets every unit's be derived at once, in any order.
//
// A unit that publishes nothing has an empty signature rather than none.
//
// Specializations of a generic class that are one unit (LRM 8.25) publish alike
// but for which types they are of, and each has a signature of its own, whose
// declarations are named as that specialization's.
struct UnitSignature {
  std::string unit_name;
  SpecializationName specialization = {};
  // The types the published declarations name, held here rather than named in
  // the publishing unit's pool: a signature is read where that unit's arenas
  // are not, so an identity on one has to index storage the signature carries.
  TypePool types;
  // The definition of each enumeration, unpacked structure and unpacked union
  // this unit declares, which a reader takes the first time it needs what one
  // of them holds.
  TypeDefinitions type_definitions;
  // Every class anything here names, under the pair every unit names it by. A
  // class named in here is named by its position in this list: an identity of
  // the publishing unit means nothing where the signature is read, so the
  // signature carries its own, and a reader maps each to one of its own in one
  // step, as rustc remaps the crate numbers of the metadata it decodes.
  base::Interner<ClassKey, ClassId, ClassKey::Hash> class_keys;
  // The same for every covergroup anything here names.
  base::Interner<CovergroupKey, CovergroupId, CovergroupKey::Hash>
      covergroup_keys;
  // The same for every scope class anything here names.
  base::Interner<ScopeClassKey, ScopeClassId, ScopeClassKey::Hash>
      scope_class_keys;
  // The classes of the source language this unit declares and other units may
  // name (LRM 26.2), each reached by its own name rather than through any
  // instance.
  base::IndexedArena<ClassDeclaration, PublishedClassDeclarationId, ByClassPath>
      classes;
  // The covergroups this unit declares and other units may name (LRM 19.3,
  // 26.2), each by its own path, as a class is.
  base::IndexedArena<PublishedCovergroup, PublishedCovergroupId, ByPath>
      covergroups;
  std::variant<PublishedDesignElement, NamespaceDeclaration> unit;

  auto operator==(const UnitSignature&) const -> bool = default;

  // The covergroup published under `path`, or nothing where the unit published
  // no such covergroup.
  [[nodiscard]] auto FindCovergroup(const support::DefPath& path) const
      -> const PublishedCovergroup* {
    const std::optional<PublishedCovergroupId> found = covergroups.IdOf(path);
    return found.has_value() ? &covergroups.Get(*found) : nullptr;
  }

  // The pair the scope class named `id` here is named by everywhere.
  [[nodiscard]] auto ScopeClassKeyOf(ScopeClassId id) const
      -> const ScopeClassKey& {
    return scope_class_keys.Get(id);
  }

  // The identity `key` has here, taken the first time it is named.
  auto ScopeClassIdOf(const ScopeClassKey& key) const -> ScopeClassId {
    return scope_class_keys.Intern(key);
  }

  // The pair the covergroup named `id` here is named by everywhere.
  [[nodiscard]] auto CovergroupKeyOf(CovergroupId id) const
      -> const CovergroupKey& {
    return covergroup_keys.Get(id);
  }

  // The identity `key` has here, taken the first time it is named.
  auto CovergroupIdOf(const CovergroupKey& key) const -> CovergroupId {
    return covergroup_keys.Intern(key);
  }

  // The pair the class named `id` here is named by everywhere.
  [[nodiscard]] auto ClassKeyOf(ClassId id) const -> const ClassKey& {
    return class_keys.Get(id);
  }

  // The identity `key` has here, taken the first time it is named.
  auto ClassIdOf(const ClassKey& key) const -> ClassId {
    return class_keys.Intern(key);
  }

  // The class published under `class_path`, or nothing where the unit published
  // no such class.
  [[nodiscard]] auto FindClass(const support::DefPath& class_path) const
      -> const ClassDeclaration* {
    const std::optional<PublishedClassDeclarationId> found =
        classes.IdOf(class_path);
    return found.has_value() ? &classes.Get(*found) : nullptr;
  }
};

// What `signature` publishes as a design element. A unit that is instantiated
// is one, so a caller holding the signature of a unit it instantiates reaches
// it without a case for a namespace.
[[nodiscard]] inline auto DesignElementOf(const UnitSignature& signature)
    -> const PublishedDesignElement& {
  const auto* element = std::get_if<PublishedDesignElement>(&signature.unit);
  if (element == nullptr) {
    throw InternalError(
        "hir::DesignElementOf: a unit that is instantiated is a design "
        "element");
  }
  return *element;
}

// An importer taking `signature`'s types into a reader's pool `into`, naming
// every class and covergroup the way the reader's registries do: an identity
// on a signature indexes the lists the signature carries, so each is answered
// again by the reader, once. What a signature names of the specialization
// `reader` is the reader's own declaration, where the reader is lowered as one.
[[nodiscard]] auto ReaderImporter(
    const UnitSignature& signature, const SpecializationName& reader,
    TypePool& into, ClassRegistry& classes, CovergroupRegistry& covergroups,
    ScopeClassRegistry& scope_classes, TypeImportMemo& memo) -> TypeImporter;

// What `declared` is in the context `importer` takes it into: the same
// declaration with every type and every identity in it answered again there.
// Publishing a class and reading one back are this one step, in opposite
// directions.
[[nodiscard]] auto ImportClassDeclaration(
    TypeImporter& importer, const ClassDeclaration& declared)
    -> ClassDeclaration;

// The same for what a namespace declares, every type in it taken into the pool
// `importer` writes, and every position as it was.
[[nodiscard]] auto ImportNamespaceDeclaration(
    TypeImporter& importer, const NamespaceDeclaration& declared)
    -> NamespaceDeclaration;

// `interface` and `callable` with every type they name taken into the pool
// `importer` writes, which is the part of each that cannot cross from one pool
// to another as it stands.
[[nodiscard]] auto ImportCalleeInterface(
    TypeImporter& importer, CalleeInterface interface) -> CalleeInterface;
[[nodiscard]] auto ImportCallable(
    TypeImporter& importer, SubroutinePrototype callable)
    -> SubroutinePrototype;

// The same for the part of a declaration a port or a view names, whose descent
// states the type each step lands on.
[[nodiscard]] auto ImportProjection(
    TypeImporter& importer, MemberProjection projection) -> MemberProjection;

// The same for a whole scope class, every type anywhere on it. The whole
// published list crosses, not the part a referrer happens to name: a member's
// position is counted out of that list.
[[nodiscard]] auto ImportScopeClass(
    TypeImporter& importer, ScopeClassSignature published)
    -> ScopeClassSignature;

// A class's properties and methods taken the same way, in the order given.
[[nodiscard]] auto ImportTypes(
    TypeImporter& importer, std::span<const TypeId> types)
    -> std::vector<TypeId>;
[[nodiscard]] auto ImportProperties(
    TypeImporter& importer, const DeclaredProperties& properties)
    -> DeclaredProperties;
[[nodiscard]] auto ImportStaticProperties(
    TypeImporter& importer, const DeclaredStaticProperties& properties)
    -> DeclaredStaticProperties;
[[nodiscard]] auto ImportMethods(
    TypeImporter& importer, const DeclaredMethods& methods) -> DeclaredMethods;

// What a declared type declares, in the context `importer` takes it into: the
// same definition with every type in it answered again there.
[[nodiscard]] auto ImportTypeDefinition(
    TypeImporter& importer, const TypeDefinition& definition) -> TypeDefinition;

// Takes into `unit`, what a unit published for its first lowering, what
// `later`, the signature of a later one grouped into the unit, publishes
// besides: the class of each generate block its objects built and no earlier
// one did, and what is declared in that block. Which blocks a construction
// built is no part of what a unit is (LRM 27.5), so lowerings of one unit may
// each have built blocks the others did not, and the unit publishes every
// one. What both publish is one declaration, since grouping compared it, and
// each lowering is held to that as its body is lowered.
void PublishBlocksBuiltBy(UnitSignature& unit, const UnitSignature& later);

// Throws where `lowering`, what one lowering grouped into `unit` declares,
// publishes anything differently from the unit: a declaration the unit lacks
// or states otherwise, or one the unit declares outside every block that the
// lowering lacks. Grouping found the two alike by comparing what it writes of
// each, which a declaration it fails to write leaves unseen, so the whole of
// each is compared here, and nothing of it is written.
void VerifyPublishesAsItsUnit(
    const UnitSignature& unit, const UnitSignature& lowering);

// `signature` with the classes, covergroups and generate blocks it publishes
// listed by path. A unit's lowerings each list what they publish in the order
// their own walk met it, and are taken in the order the design lists them;
// neither is a fact of the unit, and a body is written against what its unit
// publishes, so listed by path a body comes out the same whichever lowering
// came first.
[[nodiscard]] auto InPathOrder(UnitSignature signature) -> UnitSignature;

// What the declared type `declaration` declares, as `signature`, the signature
// of the unit declaring it, published it.
[[nodiscard]] auto PublishedTypeDefinition(
    const UnitSignature& signature, const TypeDeclarationRef& declaration)
    -> const TypeDefinition&;

}  // namespace lyra::hir
