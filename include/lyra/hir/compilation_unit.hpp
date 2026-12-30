#pragma once

#include <cstddef>
#include <optional>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/interner.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/class_registry.hpp"
#include "lyra/hir/coverage_library.hpp"
#include "lyra/hir/covergroup.hpp"
#include "lyra/hir/fixed_name.hpp"
#include "lyra/hir/foreign_import.hpp"
#include "lyra/hir/foreign_import_id.hpp"
#include "lyra/hir/integral_constant.hpp"
#include "lyra/hir/namespace.hpp"
#include "lyra/hir/owned_child_step.hpp"
#include "lyra/hir/scope_class.hpp"
#include "lyra/hir/specialization_name.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_definition.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/typespec.hpp"
#include "lyra/hir/unit_definition.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/force_targets.hpp"

namespace lyra::hir {

// Canonical TypeIds for primitives the lowering frequently materializes
// (literal int type, void result of system tasks, etc.). Populated by
// `CompilationUnit`'s constructor; consumers read them off the unit.
struct BuiltinHirTypes {
  TypeId scalar_bit;
  TypeId scalar_logic;
  TypeId void_type;
  TypeId int_type;
  TypeId int_unsigned;
  TypeId longint_type;
  TypeId integer;
  TypeId string;
  TypeId time;
  TypeId realtime;
  TypeId wildcard_index;

  auto operator==(const BuiltinHirTypes&) const -> bool = default;
};

// What one lowering of a unit came out as, which is one body of the unit.
struct CompilationUnit {
  // The unit, which is what it publishes and what every referrer names.
  std::string name;
  // Which body of the unit this is, named by the unit and by the code it
  // states; lowerings whose code comes out alike are one body.
  std::string body_name;
  // The identifier the source declares this unit's design element, package or
  // class under, which is what its author knows it by; `$unit` for a
  // compilation unit's scope (LRM 3.12.1); and for a text of Lyra's own the
  // unit it is compiled as. Units of one definition compiled to more than one
  // unit share it.
  std::string source_name;
  // The unit holding the scope the unit's declarations occur in: the unit
  // itself, but for a class specialization the package or the `$unit` scope
  // declaring the class, whose initialization RNG the class's static
  // initializers take from (LRM 18.14.1).
  std::string declared_in;
  // The unit's own scope's name as far as its text fixes it (LRM 21.2.1.5):
  // the package's, and nothing for a design element or `$unit`.
  FixedName fixed_name;
  UnitDefinition definition;
  SpecializationOfCode code_of;
  // What a force takes over, as the build reads the standard, which a reader
  // reaching the design by name forces under too (LRM 38.34).
  support::ForceTargets force_targets = support::ForceTargets::kWholeVariables;
  TypePool types;
  // What each enumeration, unpacked structure and unpacked union `types` names
  // declares, whichever unit declares it.
  TypeDefinitions type_definitions;
  // The type each data object a reader reaching the design by name finds was
  // declared with.
  TypespecPool typespecs;
  // The typespec of each typedef this unit declares outside a body (LRM 6.18),
  // which is an object of the scope declaring it (LRM 37.10, 37.11) whether or
  // not this unit names it: another unit naming the typedef names that one.
  std::vector<TypespecId> declared_typedefs;
  BuiltinHirTypes builtins;
  // Whether anything builds an object of the unit's scope from this body. A
  // lowering of a virtual interface instance, made for a unit no instance of
  // the design is of, builds none: a value of the type is never anything but
  // null, so the unit is its declarations, which code reaching through such a
  // value compiles against, and no code, which would need an instance for a
  // name in it to land on (LRM 25.9, 23.8).
  bool builds_objects = true;
  StructuralScope root_scope;
  // Every namespace this unit names, the unit itself where it is one.
  NamespaceRegistry namespaces;
  // What this unit defines as a namespace, present exactly where it is one.
  std::optional<NamespaceDefinition> namespace_definition;
  // Every body a generate block of the unit compiles to (LRM 27), each once:
  // blocks stating the same thing are one body, whichever objects build them.
  base::Arena<BlockBody, BlockBodyId> block_bodies;
  ClassRegistry classes;
  CovergroupRegistry covergroups;
  // What every covergroup this unit declares or names is written over, present
  // where there is one.
  std::optional<CoverageLibraryMembers> coverage_library;
  // Every class of a scope of the design hierarchy this unit names: the ones it
  // publishes of its own scopes, and each one of another unit's scope it
  // reaches an object of, recorded where that unit's signature was consumed.
  ScopeClassRegistry scope_classes;
  // Every DPI-C import this unit takes part in (LRM 35.4), whether declared
  // inside it or declared elsewhere and called from it. The unit owns them
  // rather than any scope because an import's foreign symbol is program-global,
  // in a name space of its own that no compilation-unit scope contains -- so a
  // call reaches it without depending on whichever unit spelled the
  // declaration, and one declaration read by several units yields one identical
  // entry in each. Two declarations stating the same import are one entry.
  base::Interner<ForeignImportDecl, ForeignImportId, ForeignImportDecl::Hash>
      foreign_imports;
  // Every piece of source the code names that is supplied to the definition
  // from outside it -- what a bind directive connects (LRM 23.11) -- in the
  // order the lowering numbered them. Where each lies is a fact of each
  // object, which an object is handed in this order.
  std::vector<source::SpanId> supplied_pieces;

  CompilationUnit(std::string name, std::string body_name)
      : name(std::move(name)),
        body_name(std::move(body_name)),
        builtins(MakeBuiltins(types)),
        namespaces(this->name),
        classes(this->name),
        covergroups(this->name),
        scope_classes(this->name) {
  }

  auto operator==(const CompilationUnit&) const -> bool = default;

  // A structural walk reads what equality compares, which is every member.
  static constexpr std::size_t kFieldCount = 24;

  // Whether the type `declaration` names is one this unit declares: a
  // hierarchical name reaching another instance of this same application names
  // the unit the way a reference to any other unit does, by its name.
  [[nodiscard]] auto Declares(const TypeDeclarationRef& declaration) const
      -> bool {
    return DeclaresItself(name, declaration);
  }

  // The name that tells what `key` names from every other of the program: what
  // publishes it, which for a declaration of this unit's own is the
  // specialization the code states it is of, where the unit may be several.
  template <typename Key>
  [[nodiscard]] auto PublisherNameOf(const Key& key) const
      -> const std::string& {
    if (!DeclaresItself(name, key)) return PublisherOf(key);
    return std::visit(
        Overloaded{
            [&](const std::monostate&) -> const std::string& { return name; },
            [](const OneSpecialization& of) -> const std::string& {
              return of.name;
            },
            [](const AnySpecialization&) -> const std::string& {
              throw InternalError(
                  "hir::CompilationUnit::PublisherNameOf: code any "
                  "specialization of its unit runs is asked which it is of "
                  "-- please report this as a bug");
            }},
        code_of);
  }

  // What the declaration an enumeration, an unpacked structure or an unpacked
  // union names declares.
  [[nodiscard]] auto DefinitionOf(const EnumType& type) const
      -> const EnumDefinition& {
    return type_definitions.Of<EnumDefinition>(type.declaration);
  }
  [[nodiscard]] auto DefinitionOf(const UnpackedStructType& type) const
      -> const UnpackedStructDefinition& {
    return type_definitions.Of<UnpackedStructDefinition>(type.declaration);
  }
  [[nodiscard]] auto DefinitionOf(const UnpackedUnionType& type) const
      -> const UnpackedUnionDefinition& {
    return type_definitions.Of<UnpackedUnionDefinition>(type.declaration);
  }

 private:
  // The single-bit leaves and the predefined-width integers are the primitive
  // canonical types. The leaves are added first; the predefined integers are
  // single-dimension packed arrays over them (LRM 7.4.1: an integer type with a
  // predefined width matches a single-dimension packed array).
  static auto MakeBuiltins(TypePool& types) -> BuiltinHirTypes {
    const auto add = [&](auto arm) {
      return types.Intern(Type{std::move(arm)});
    };
    const TypeId scalar_bit = add(ScalarBitType{.atom = BitAtom::kBit});
    const TypeId scalar_logic = add(ScalarBitType{.atom = BitAtom::kLogic});
    return BuiltinHirTypes{
        .scalar_bit = scalar_bit,
        .scalar_logic = scalar_logic,
        .void_type = add(VoidType{}),
        .int_type =
            add(PackedArrayType{
                .dim = PackedRange{.left = 31, .right = 0},
                .element_type = scalar_bit,
                .signedness = Signedness::kSigned}),
        .int_unsigned =
            add(PackedArrayType{
                .dim = PackedRange{.left = 31, .right = 0},
                .element_type = scalar_bit,
                .signedness = Signedness::kUnsigned}),
        .longint_type =
            add(PackedArrayType{
                .dim = PackedRange{.left = 63, .right = 0},
                .element_type = scalar_bit,
                .signedness = Signedness::kSigned}),
        .integer =
            add(PackedArrayType{
                .dim = PackedRange{.left = 31, .right = 0},
                .element_type = scalar_logic,
                .signedness = Signedness::kSigned}),
        .string = add(StringType{}),
        .time =
            add(PackedArrayType{
                .dim = PackedRange{.left = 63, .right = 0},
                .element_type = scalar_logic,
                .signedness = Signedness::kUnsigned}),
        .realtime = add(RealTimeType{}),
        .wildcard_index = add(WildcardIndexType{}),
    };
  }
};

}  // namespace lyra::hir
