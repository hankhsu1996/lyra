// A body's name reads what the unit itself states and its identity what the
// declarations of other units it read say too, each type and declaration by
// what it is: so what another unit declares moves the identity alone, and the
// order this unit happened to meet it in moves neither.

#include "lyra/hir/structural_identity.hpp"

#include <functional>
#include <gtest/gtest.h>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "lyra/hir/class_declaration.hpp"
#include "lyra/hir/class_id.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/specialization_name.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_definition.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/force_targets.hpp"

namespace {

using lyra::hir::AnySpecialization;
using lyra::hir::ClassDeclaration;
using lyra::hir::ClassHandleType;
using lyra::hir::ClassId;
using lyra::hir::ClassKey;
using lyra::hir::CompilationUnit;
using lyra::hir::DeclaredProperty;
using lyra::hir::DynamicArrayType;
using lyra::hir::EnumDefinition;
using lyra::hir::IdentityOf;
using lyra::hir::NameOf;
using lyra::hir::RunTimeClassMaker;
using lyra::hir::Type;
using lyra::hir::TypeDeclarationRef;
using lyra::hir::TypeId;
using lyra::support::ClassStep;
using lyra::support::DefPath;
using lyra::support::TypeStep;

constexpr std::string_view kUnit = "M";
constexpr std::string_view kOther = "P";

auto Unit() -> CompilationUnit {
  return {std::string{kUnit}, ""};
}

auto ClassPath(std::string name) -> DefPath {
  return DefPath{
      .data = {ClassStep{.name = std::move(name), .arguments = std::nullopt}}};
}

auto TypeDeclaredBy(std::string_view unit, std::string name)
    -> TypeDeclarationRef {
  return TypeDeclarationRef{
      .unit_name = std::string{unit},
      .path = DefPath{.data = {TypeStep{.name = std::move(name)}}}};
}

auto ClassOf(std::string_view unit, std::string name) -> ClassKey {
  return ClassKey{
      .unit_name = std::string{unit}, .class_path = ClassPath(name)};
}

// An enumeration whose base type is the one `base` names, with no members.
auto EnumOver(TypeId base) -> EnumDefinition {
  return EnumDefinition{.base_type = base, .members = {}};
}

// A dynamic array of handles to the class `element`.
auto ArrayOfHandles(CompilationUnit& unit, ClassId element) -> TypeId {
  const TypeId handle = unit.types.Intern(Type{ClassHandleType{element}});
  return unit.types.Intern(Type{DynamicArrayType{.element_type = handle}});
}

// What the class `name` declares: one property, of the type `held`.
auto Declaring(std::string name, TypeId held) -> ClassDeclaration {
  ClassDeclaration declared{
      .class_path = ClassPath(std::move(name)),
      .base = std::nullopt,
      .is_interface_class = false,
      .implements = {},
      .properties = {},
      .static_properties = {},
      .constructor = std::nullopt,
      .methods = {},
      .run_time_classes = RunTimeClassMaker::kNone,
      .instance_scope = std::nullopt,
      .conforming = {}};
  declared.properties.Add(DeclaredProperty{.name = "held", .type = held});
  return declared;
}

auto Changed(const std::function<void(CompilationUnit&)>& change)
    -> CompilationUnit {
  CompilationUnit unit = Unit();
  change(unit);
  return unit;
}

TEST(StructuralIdentity, EqualUnitsAreOneIdentityAndOneName) {
  const auto declare = [](CompilationUnit& unit) {
    unit.classes.DeclareOwn(ClassPath("C"));
  };
  const CompilationUnit one = Changed(declare);
  const CompilationUnit other = Changed(declare);

  ASSERT_EQ(one, other);
  EXPECT_EQ(IdentityOf(one), IdentityOf(other));
  EXPECT_EQ(NameOf(one), NameOf(other));
}

// A member changed alone moves the identity, among them each one held in a
// representation of its own -- a registry, the type definitions -- which read
// only in part would leave two units saying different things one identity.
TEST(StructuralIdentity, EachMemberOfAUnitMovesItsIdentity) {
  const std::vector<
      std::pair<std::string_view, std::function<void(CompilationUnit&)>>>
      changes = {
          {"source_name",
           [](CompilationUnit& unit) { unit.source_name = "N"; }},
          {"force_targets",
           [](CompilationUnit& unit) {
             unit.force_targets = lyra::support::ForceTargets::kParts;
           }},
          {"type_definitions",
           [](CompilationUnit& unit) {
             unit.type_definitions.Define(
                 TypeDeclaredBy(kUnit, "e"), EnumOver(unit.builtins.int_type));
           }},
          {"builds_objects",
           [](CompilationUnit& unit) { unit.builds_objects = false; }},
          {"classes, one declared",
           [](CompilationUnit& unit) {
             unit.classes.DeclareOwn(ClassPath("C"));
           }},
          {"classes, one of another unit",
           [](CompilationUnit& unit) {
             unit.classes.SetDeclaration(
                 unit.classes.Import(ClassOf(kOther, "C")),
                 Declaring("C", unit.builtins.int_type));
           }},
          {"supplied_pieces",
           [](CompilationUnit& unit) {
             unit.supplied_pieces.push_back(
                 lyra::source::SpanId{
                     .owner = lyra::source::OwnerId{1},
                     .local_id = lyra::source::LocalSpanId{0}});
           }},
      };

  const CompilationUnit plain = Unit();
  for (const auto& [member, change] : changes) {
    const CompilationUnit changed = Changed(change);
    ASSERT_NE(changed, plain) << member;
    EXPECT_NE(IdentityOf(changed), IdentityOf(plain)) << member;
  }
}

// What another unit declares, held here because this one names it, is not
// what this unit states; what this unit declares is.
TEST(StructuralIdentity, ANameReadsWhatTheUnitDeclares) {
  const CompilationUnit plain = Unit();

  const CompilationUnit holding_a_class = Changed([](CompilationUnit& unit) {
    unit.classes.SetDeclaration(
        unit.classes.Import(ClassOf(kOther, "C")),
        Declaring("C", unit.builtins.int_type));
  });
  EXPECT_NE(IdentityOf(holding_a_class), IdentityOf(plain));
  EXPECT_EQ(NameOf(holding_a_class), NameOf(plain));

  const CompilationUnit holding_a_type = Changed([](CompilationUnit& unit) {
    unit.type_definitions.Define(
        TypeDeclaredBy(kOther, "e"), EnumOver(unit.builtins.int_type));
  });
  EXPECT_NE(IdentityOf(holding_a_type), IdentityOf(plain));
  EXPECT_EQ(NameOf(holding_a_type), NameOf(plain));

  const CompilationUnit declaring_a_class = Changed(
      [](CompilationUnit& unit) { unit.classes.DeclareOwn(ClassPath("C")); });
  EXPECT_NE(NameOf(declaring_a_class), NameOf(plain));

  const CompilationUnit declaring_a_type = Changed([](CompilationUnit& unit) {
    unit.type_definitions.Define(
        TypeDeclaredBy(kUnit, "e"), EnumOver(unit.builtins.int_type));
  });
  EXPECT_NE(NameOf(declaring_a_type), NameOf(plain));
}

// A unit numbers the classes and types it meets in the order it meets them,
// which another unit's text decides. Both read a type by what it is and a class
// by which it is, so the same declaration over the same class is one name and
// one identity whichever order the unit met the classes in, and another of each
// over another class.
TEST(StructuralIdentity, ATypeAndAClassAreReadByWhatEachIs) {
  const auto declaring_over = [](std::string_view first,
                                 std::string_view second,
                                 std::string_view element) {
    return Changed([&](CompilationUnit& unit) {
      unit.classes.Import(ClassOf(kOther, std::string{first}));
      unit.classes.Import(ClassOf(kOther, std::string{second}));
      const ClassId held =
          *unit.classes.Find(ClassOf(kOther, std::string{element}));
      unit.type_definitions.Define(
          TypeDeclaredBy(kUnit, "e"), EnumOver(ArrayOfHandles(unit, held)));
    });
  };

  const CompilationUnit met_in_order = declaring_over("A", "B", "B");
  const CompilationUnit met_reversed = declaring_over("B", "A", "B");
  const CompilationUnit over_another = declaring_over("A", "B", "A");

  ASSERT_NE(met_in_order, met_reversed);
  EXPECT_EQ(IdentityOf(met_in_order), IdentityOf(met_reversed));
  EXPECT_EQ(NameOf(met_in_order), NameOf(met_reversed));
  EXPECT_NE(IdentityOf(met_in_order), IdentityOf(over_another));
  EXPECT_NE(NameOf(met_in_order), NameOf(over_another));
}

// Code that is any specialization's holds handles to the classes its arguments
// name (LRM 8.25) and says of none which it is. Where a declaration it read of
// another unit happens to hold a handle to one of them too, the unit holds one
// class where another specialization holds two, and the code is the same: one
// name and one identity. Code holding handles to two classes is other code than
// code holding handles to one, though.
TEST(StructuralIdentity, AClassOnlyHeldIsReadByWhereTheCodeComesToIt) {
  const auto holding = [](std::string_view in_the_declaration_read,
                          std::string_view first, std::string_view second) {
    return Changed([&](CompilationUnit& unit) {
      const auto handle_to = [&](std::string_view cls) {
        return unit.types.Intern(
            Type{ClassHandleType{
                unit.classes.Import(ClassOf(kOther, std::string{cls}))}});
      };
      unit.classes.SetDeclaration(
          unit.classes.Import(ClassOf(kOther, "Read")),
          Declaring("Read", handle_to(in_the_declaration_read)));
      unit.type_definitions.Define(
          TypeDeclaredBy(kUnit, "a"), EnumOver(handle_to(first)));
      unit.type_definitions.Define(
          TypeDeclaredBy(kUnit, "b"), EnumOver(handle_to(second)));
      unit.classes.NameByPosition();
      unit.code_of = AnySpecialization{};
    });
  };

  const CompilationUnit apart = holding("X", "A", "B");
  const CompilationUnit coinciding = holding("B", "A", "B");
  const CompilationUnit one_class = holding("X", "A", "A");

  ASSERT_NE(apart, coinciding);
  EXPECT_EQ(NameOf(apart), NameOf(coinciding));
  EXPECT_EQ(IdentityOf(apart), IdentityOf(coinciding));
  EXPECT_NE(NameOf(apart), NameOf(one_class));
  EXPECT_NE(IdentityOf(apart), IdentityOf(one_class));
}

}  // namespace
