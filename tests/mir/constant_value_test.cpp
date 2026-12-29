#include "lyra/mir/constant_value.hpp"

#include <cstdint>
#include <gtest/gtest.h>
#include <utility>

#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/integral_constant.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::mir {
namespace {

auto Bits(std::uint64_t word) -> IntegralConstant {
  return IntegralConstant{.value_words = {word}, .state_words = {}};
}

auto Intern(
    const CompilationUnit& unit, TypeId type, const IntegralConstant& value)
    -> ConstantId {
  return unit.constants.Intern(
      ConstantDecl{
          .type = type,
          .value = ConstantValue{IntegralValue{.planes = value}}});
}

// Two occurrences of the same value at the same type are one entity, which is
// what makes a use a reference rather than a construction.
TEST(MirConstantValueTest, OneValueIsOneEntry) {
  const CompilationUnit unit;
  const ConstantId first = Intern(unit, unit.builtins.int_type, Bits(7));
  const ConstantId again = Intern(unit, unit.builtins.int_type, Bits(7));
  EXPECT_EQ(first, again);
  EXPECT_EQ(unit.constants.size(), 1U);
}

// The type is part of what a constant is: the same bits read as a different
// width, a different signedness, or with an unknown plane are different values,
// and folding them would hand a use the wrong one.
TEST(MirConstantValueTest, TheTypeIsPartOfTheValue) {
  const CompilationUnit unit;
  const ConstantId as_int = Intern(unit, unit.builtins.int_type, Bits(1));
  const ConstantId as_unsigned =
      Intern(unit, unit.builtins.int_unsigned, Bits(1));
  const ConstantId as_integer = Intern(unit, unit.builtins.integer, Bits(1));
  const ConstantId as_bit = Intern(unit, unit.builtins.bit1, Bits(1));

  EXPECT_NE(as_int, as_unsigned);
  EXPECT_NE(as_int, as_integer);
  EXPECT_NE(as_int, as_bit);
  EXPECT_EQ(unit.constants.size(), 4U);
}

// A value and the same value carrying an unknown plane are different entries.
// The plane is absent for a two-state type, which is an empty run of words
// rather than a run of zeros, so the two spellings must not meet.
TEST(MirConstantValueTest, AnUnknownPlaneIsPartOfTheValue) {
  const CompilationUnit unit;
  const ConstantId known = Intern(
      unit, unit.builtins.integer,
      IntegralConstant{.value_words = {1}, .state_words = {0}});
  const ConstantId unknown = Intern(
      unit, unit.builtins.integer,
      IntegralConstant{.value_words = {1}, .state_words = {1}});
  EXPECT_NE(known, unknown);
}

// A constant holding a location holds the address of the static datum
// recording the piece of source it was written at, and nothing of where that
// piece lies: two holding one piece are one constant naming one datum, and two
// holding different pieces are two.
TEST(MirConstantValueTest, ALocationIsItsPiece) {
  const CompilationUnit unit;
  const auto holding = [&](std::uint32_t local) {
    return unit.constants.Intern(
        ConstantDecl{
            .type = unit.builtins.source_location,
            .value = ConstantValue{SourceLocationAddress(
                unit, source::SpanId{
                          .owner = source::OwnerId{0},
                          .local_id = source::LocalSpanId{local}})}});
  };
  EXPECT_EQ(holding(1), holding(1));
  EXPECT_NE(holding(1), holding(2));
  EXPECT_EQ(unit.static_data.size(), 2U);
}

// A table is what it holds: two tables holding the same entries, each pointing
// at the same constant, are one constant, and one holding another entry is
// another, so whoever states a table states it once however many ask for it.
TEST(MirConstantValueTest, ATableIsWhatItHolds) {
  const CompilationUnit unit;
  const TypeId held = unit.builtins.int_type;
  const ConstantId seven = Intern(unit, held, Bits(7));
  const TypeId entry = unit.types.Intern(
      Type{PointerType{
          .pointee = held,
          .ownership = PointerOwnership::kBorrowed,
          .mutability = support::Mutability::kReadOnly}});
  const auto table_of = [&](std::uint32_t entries) {
    ArrayValue array;
    for (std::uint32_t i = 0; i < entries; ++i) {
      array.elements.push_back(
          ConstantValue{PointerValue{
              .to = ConstantRef{.constant = seven}, .type = held}});
    }
    return unit.constants.Intern(
        ConstantDecl{
            .type = MachineArrayOf(unit.types, entry, entries),
            .value = ConstantValue{std::move(array)}});
  };
  EXPECT_EQ(table_of(2), table_of(2));
  EXPECT_NE(table_of(2), table_of(1));
}

}  // namespace
}  // namespace lyra::mir
