// Two units have one identity exactly where they say the same thing, so what is
// compiled from a unit's LIR can be found under it. Each part of a unit a code
// generator reads is changed alone here, and each moves the identity.

#include "lyra/lir/structural_identity.hpp"

#include <cstdint>
#include <gtest/gtest.h>
#include <string>
#include <string_view>
#include <utility>
#include <vector>

#include "lyra/base/component_index.hpp"
#include "lyra/base/translation.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/constant.hpp"
#include "lyra/lir/constant_id.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/lir/function_registry.hpp"
#include "lyra/lir/type.hpp"
#include "lyra/lir/type_id.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/float_width.hpp"
#include "lyra/support/library_trait.hpp"
#include "lyra/support/linkage.hpp"

namespace lyra::lir {
namespace {

// What a unit is built from, each part a case changes alone. The unit holds a
// pair of integers, a real constant, and one body copying a component of one
// pair into a slot.
struct Parts {
  std::string body_name = "M#1";
  Signedness signedness = Signedness::kSigned;
  double real = 0.0;
  const support::LibraryTrait* trait = &support::kStreamWrite;
  FunctionDecl declaration = {.name = "f"};
  std::uint32_t component = 0;
  std::uint32_t piece = 1;
  LocalKind local = LocalKind::kPlace;
  std::string global = "g";
};

auto UnitOf(const Parts& parts) -> CompilationUnit {
  CompilationUnit unit;
  unit.name = "M";
  unit.body_name = parts.body_name;
  const TypeId integer = unit.types.Intern(
      Type{MachineIntType{
          .width = MachineIntWidth::k32, .signedness = parts.signedness}});
  const TypeId pair =
      unit.types.Intern(Type{TupleType{.elements = {integer, integer}}});
  const TypeId real = unit.types.Intern(
      Type{MachineFloatType{.width = support::FloatWidth::k64}});
  unit.constants = base::Translation<ConstantId, ConstantDecl>(
      1, {ConstantDecl{
             .type = real,
             .value = Constant{ConstantFloating{.value = parts.real}}}});
  unit.implemented_traits[pair] = {parts.trait};
  unit.static_storage.push_back(
      StaticStorage{.symbol = parts.global, .type = integer});

  Function fn;
  fn.result_type = unit.types.Intern(Type{VoidType{}});
  const LocalId slot =
      fn.locals.Add(LocalDecl{.type = integer, .kind = parts.local});
  const LocalId from =
      fn.locals.Add(LocalDecl{.type = pair, .kind = LocalKind::kPlace});
  const Place component{
      .base = Use{.value = from},
      .chain = {ComponentProjection{
          .index = base::ComponentIndex{.value = parts.component}}}};
  fn.blocks.Add(
      BasicBlock{
          .instrs = {Instr{
              .data =
                  AssignInstr{
                      .destination =
                          Place{.base = Use{.value = slot}, .chain = {}},
                      .value = LoadInstr{.place = component}},
              .span =
                  source::SpanId{
                      .owner = {.value = 0},
                      .local_id = {.value = parts.piece}}}},
          .terminator = Terminator{.data = ReturnTerm{}}});
  unit.functions.Add(parts.declaration, std::move(fn));
  return unit;
}

TEST(LirStructuralIdentity, UnitsSayingTheSameThingAreOneIdentity) {
  EXPECT_EQ(IdentityOf(UnitOf({})), IdentityOf(UnitOf({})));
}

TEST(LirStructuralIdentity, EachPartOfAUnitMovesItsIdentity) {
  const std::vector<std::pair<std::string_view, Parts>> changes = {
      {"the body", {.body_name = "M#2"}},
      {"a type", {.signedness = Signedness::kUnsigned}},
      {"a real", {.real = 1.0}},
      // Equal to the other zero, and another value to the program.
      {"the sign of a zero", {.real = -0.0}},
      {"a trait a type implements", {.trait = &support::kStreamRead}},
      {"a function's symbol", {.declaration = {.name = "h"}}},
      {"a function's linkage",
       {.declaration = {.name = "f", .linkage = support::Linkage::kInternal}}},
      {"whether a call unwinds",
       {.declaration = {.name = "f", .can_unwind = false}}},
      {"whether a call stays one",
       {.declaration = {.name = "f", .never_inline = true}}},
      {"the component a place reaches", {.component = 1}},
      {"the piece of source an instruction is of", {.piece = 2}},
      {"what a local is", {.local = LocalKind::kValue}},
      {"storage", {.global = "h"}}};
  const auto unchanged = IdentityOf(UnitOf({}));
  for (const auto& [part, parts] : changes) {
    EXPECT_NE(IdentityOf(UnitOf(parts)), unchanged) << part;
  }
}

// Every trait the library declares is told from every other, including two that
// require the same operations, since a code generator asks for one by itself.
TEST(LirStructuralIdentity, EachLibraryTraitIsItsOwn) {
  const std::vector<const support::LibraryTrait*> traits = {
      &support::kValueLife,     &support::kChangeTest,
      &support::kElementAccess, &support::kIndexedWrite,
      &support::kResize,        &support::kTakeover,
      &support::kNetPositions,  &support::kWholeValueQuestions,
      &support::kStream,        &support::kStreamWrite,
      &support::kStreamRead,    &support::kFixedStream};
  for (const support::LibraryTrait* one : traits) {
    for (const support::LibraryTrait* other : traits) {
      EXPECT_EQ(
          IdentityOf(UnitOf({.trait = one})) ==
              IdentityOf(UnitOf({.trait = other})),
          one == other)
          << one->name << " and " << other->name;
    }
  }
}

}  // namespace
}  // namespace lyra::lir
