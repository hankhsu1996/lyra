#include "lyra/lir/value_step.hpp"

#include <gtest/gtest.h>
#include <optional>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/lir/class_id.hpp"
#include "lyra/lir/compilation_unit.hpp"
#include "lyra/lir/record_id.hpp"
#include "lyra/lir/type.hpp"
#include "lyra/lir/type_id.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/linkage.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/support/runtime_object.hpp"
#include "lyra/support/value_domain.hpp"
#include "lyra/support/value_step.hpp"

namespace lyra::lir {
namespace {

// A unit naming an integral type, a string, and what is made of them.
struct Types {
  CompilationUnit unit;
  TypeId integral = unit.types.Intern(
      Type{IntegralType{
          .bit_width = 32,
          .signedness = Signedness::kSigned,
          .state_kind = IntegralStateKind::kFourState}});
  TypeId string = unit.types.Intern(
      Type{LibraryType{.decl = support::LibraryDecl::kString, .args = {}}});

  auto Record(RecordKind kind, std::vector<TypeId> members) -> TypeId {
    const RecordId id = unit.records.Add(
        RecordDecl{
            .defining_unit = std::nullopt,
            .path = {},
            .linkage = support::Linkage::kExternal,
            .kind = kind,
            .elements = std::move(members),
            .methods = {}});
    return unit.types.Intern(Type{RecordType{.declaration = id}});
  }

  [[nodiscard]] auto Tuple(std::vector<TypeId> components) const -> TypeId {
    return unit.types.Intern(
        Type{TupleType{.elements = std::move(components)}});
  }

  [[nodiscard]] auto Owning(TypeId pointee) const -> TypeId {
    return unit.types.Intern(
        Type{PointerType{
            .pointee = pointee,
            .ownership = PointerOwnership::kUnique,
            .mutability = support::Mutability::kMutable}});
  }

  [[nodiscard]] auto Step(TypeId type, support::ValueStep step) const
      -> StepKind {
    return StepOf(unit, type, step);
  }
};

template <typename Realization>
auto Is(const StepKind& realized) -> bool {
  return std::holds_alternative<Realization>(realized);
}

// A value made only of what ends with nothing to do is its bytes for every
// step, however it is laid out.
TEST(ValueStepTest, AValueWithNothingToEndIsTrivial) {
  Types t;
  const TypeId plain = t.Record(RecordKind::kStruct, {t.integral, t.integral});
  for (const support::ValueStep step :
       {support::ValueStep::kCopy, support::ValueStep::kRelocate,
        support::ValueStep::kAssign, support::ValueStep::kEnd}) {
    EXPECT_TRUE(Is<TrivialStep>(t.Step(t.integral, step)));
    EXPECT_TRUE(Is<TrivialStep>(t.Step(plain, step)));
  }
  EXPECT_FALSE(NeedsEnd(t.unit, plain));
}

// The same holds of an object of the library's own: one with nothing to end is
// its bytes, so the library has no entry stepping it.
TEST(ValueStepTest, ALibraryObjectWithNothingToEndIsTrivial) {
  Types t;
  const auto library = [&](support::LibraryDecl decl,
                           std::vector<LibraryType::Arg> args) {
    return t.unit.types.Intern(
        Type{LibraryType{.decl = decl, .args = std::move(args)}});
  };
  for (const TypeId type :
       {library(support::LibraryDecl::kStringView, {}),
        library(support::LibraryDecl::kFormatArg, {}),
        library(support::LibraryDecl::kPartNetDriver, {t.integral}),
        library(support::LibraryDecl::kWholeNetDriver, {t.integral}),
        library(support::LibraryDecl::kVariableReference, {t.integral}),
        library(
            support::LibraryDecl::kDesignation, {t.integral, t.integral})}) {
    EXPECT_FALSE(NeedsEnd(t.unit, type));
    for (const support::ValueStep step :
         {support::ValueStep::kCopy, support::ValueStep::kRelocate,
          support::ValueStep::kAssign, support::ValueStep::kEnd}) {
      EXPECT_TRUE(Is<TrivialStep>(t.Step(type, step)));
    }
  }
}

// A value the library holds that has something to end is stepped by the
// library's entry for what it is held as.
TEST(ValueStepTest, ALibraryValueIsSteppedByTheLibrary) {
  Types t;
  for (const support::ValueStep step :
       {support::ValueStep::kCopy, support::ValueStep::kRelocate,
        support::ValueStep::kAssign, support::ValueStep::kEnd}) {
    const StepKind realized = t.Step(t.string, step);
    ASSERT_TRUE(Is<LibraryStep>(realized));
    EXPECT_EQ(
        std::get<LibraryStep>(realized).object,
        support::RuntimeObject{support::ValueDomain::kString});
  }
}

// A value laid out by its type that holds something to end is stepped by its
// own function, part by part, at every depth and whichever kind of product
// or tagged union it is.
TEST(ValueStepTest, AValueHoldingSomethingToEndIsSteppedByItsGlue) {
  Types t;
  const TypeId named = t.Record(RecordKind::kStruct, {t.integral, t.string});
  const TypeId nested = t.Tuple({t.integral, named});
  const TypeId elements =
      t.unit.types.Intern(Type{ArrayType{.element = t.string, .size = 4}});
  const TypeId tagged =
      t.Record(RecordKind::kTaggedUnion, {t.integral, t.string});
  for (const TypeId type : {named, nested, elements, tagged}) {
    EXPECT_TRUE(NeedsEnd(t.unit, type));
    for (const support::ValueStep step :
         {support::ValueStep::kCopy, support::ValueStep::kRelocate,
          support::ValueStep::kAssign, support::ValueStep::kEnd}) {
      EXPECT_TRUE(Is<GlueStep>(t.Step(type, step)));
    }
  }
}

// An owning pointer relocates as the address it is and is never copied; ending
// it ends what it points at, as its type says where the pointer ends, and
// through the definition an object opens with where only that knows. A value
// holding one has no copy and no write over it, and relocates as its bytes,
// since a relocation ends nothing of what it took. It still ends.
TEST(ValueStepTest, AnOwningPointerRelocatesAndEndsButIsNeverCopied) {
  Types t;
  const TypeId boxed = t.Owning(t.string);
  EXPECT_TRUE(Is<TrivialStep>(t.Step(boxed, support::ValueStep::kRelocate)));
  EXPECT_TRUE(Is<DeletedStep>(t.Step(boxed, support::ValueStep::kCopy)));
  EXPECT_TRUE(Is<DeletedStep>(t.Step(boxed, support::ValueStep::kAssign)));
  EXPECT_TRUE(Is<BoxStep>(t.Step(boxed, support::ValueStep::kEnd)));

  const ClassId cls = t.unit.classes.Add(Class{});
  const TypeId object = t.unit.types.Intern(Type{ObjectType{.class_id = cls}});
  EXPECT_TRUE(
      Is<VirtualStep>(t.Step(t.Owning(object), support::ValueStep::kEnd)));

  const TypeId holding = t.Tuple({t.integral, boxed});
  EXPECT_TRUE(Is<DeletedStep>(t.Step(holding, support::ValueStep::kCopy)));
  EXPECT_TRUE(Is<DeletedStep>(t.Step(holding, support::ValueStep::kAssign)));
  EXPECT_TRUE(Is<TrivialStep>(t.Step(holding, support::ValueStep::kRelocate)));
  EXPECT_TRUE(Is<GlueStep>(t.Step(holding, support::ValueStep::kEnd)));
}

}  // namespace
}  // namespace lyra::lir
