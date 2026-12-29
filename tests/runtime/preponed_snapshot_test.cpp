#include "lyra/runtime/preponed_snapshot.hpp"

#include <bit>
#include <cstddef>
#include <cstdint>
#include <gtest/gtest.h>
#include <memory>
#include <optional>
#include <stdexcept>

#include "lyra/runtime/part_path.hpp"
#include "lyra/value/layout.hpp"
#include "lyra/value/value_type.hpp"
#include "lyra/value/value_type_kind.hpp"

namespace {

using lyra::runtime::PartPath;
using lyra::runtime::PreponedSnapshot;
using lyra::value::ValueType;
using lyra::value::ValueTypeKind;
using lyra::value::ValueWitnessTable;

// A value as small as most variables, and one more strictly aligned than what
// is kept beside it.
struct Small {
  std::uint8_t number;
};
struct alignas(256) Strict {
  std::uint8_t number;
};

// The type's record, opening with what every type states, then how many of its
// values were built and ended, and whether a copy fails.
struct CountedType {
  ValueType type;
  mutable int built = 0;
  mutable int ended = 0;
  bool copy_fails = false;

  static auto Of(const ValueType& type) -> const CountedType& {
    return type.RecordOpened<CountedType>();
  }
};

template <class T>
constexpr ValueWitnessTable kCountedWitnesses{
    .copy =
        [](const ValueType& type, const void* value, void* out) {
          if (CountedType::Of(type).copy_fails) {
            throw std::runtime_error("the copy fails");
          }
          std::construct_at(
              static_cast<T*>(out), *static_cast<const T*>(value));
          ++CountedType::Of(type).built;
        },
    .relocate =
        [](const ValueType&, void* value, void* out) noexcept {
          std::construct_at(static_cast<T*>(out), *static_cast<T*>(value));
        },
    .destroy = [](const ValueType& type,
                  void*) noexcept { ++CountedType::Of(type).ended; },
    .assign =
        [](const ValueType&, void* storage, const void* value) {
          *static_cast<T*>(storage) = *static_cast<const T*>(value);
        },
    .bit_identical =
        [](const ValueType&, const void* lhs, const void* rhs) {
          return static_cast<const T*>(lhs)->number ==
                 static_cast<const T*>(rhs)->number;
        },
    .steps = nullptr,
    .assignment = nullptr};

template <class T>
class PreponedSnapshotTest : public ::testing::Test {
 protected:
  CountedType counted{
      .type = ValueType(
          kCountedWitnesses<T>, sizeof(T), alignof(T), ValueTypeKind::kOther)};
};

using Values = ::testing::Types<Small, Strict>;
TYPED_TEST_SUITE(PreponedSnapshotTest, Values);

// A read in a slot that modified the place answers what the place held as the
// slot began, and a read in any other slot answers from the place (LRM 16.5.1).
TYPED_TEST(PreponedSnapshotTest, AnswersWhatThePlaceHeldAsTheSlotBegan) {
  TypeParam place{.number = 1};
  const auto kept =
      PreponedSnapshot::Make(this->counted.type, &place, std::nullopt);

  for (std::uint8_t slot = 1; slot < 4; ++slot) {
    EXPECT_EQ(kept->Preponed(&place, slot), &place);
    kept->BeforeModify(PartPath{}, slot);
    place.number = 100;
    kept->BeforeModify(PartPath{}, slot);
    place.number = slot + 1;

    const void* const preponed = kept->Preponed(&place, slot);
    ASSERT_NE(preponed, &place);
    // The image lies right behind what keeps it, as strictly aligned as its
    // type asks.
    EXPECT_EQ(
        preponed, lyra::value::Offset(
                      static_cast<const void*>(kept.get()),
                      lyra::value::AlignTo(
                          sizeof(PreponedSnapshot), alignof(TypeParam))));
    EXPECT_EQ(
        std::bit_cast<std::uintptr_t>(preponed) % alignof(TypeParam),
        std::size_t{0});
    EXPECT_EQ(static_cast<const TypeParam*>(preponed)->number, slot);
  }
}

TYPED_TEST(PreponedSnapshotTest, EndsTheValueItKeepsOnce) {
  const TypeParam place{.number = 1};
  auto kept = PreponedSnapshot::Make(this->counted.type, &place, std::nullopt);
  EXPECT_EQ(this->counted.built, 1);
  EXPECT_EQ(this->counted.ended, 0);
  kept.reset();
  EXPECT_EQ(this->counted.ended, 1);
}

TYPED_TEST(PreponedSnapshotTest, EndsNoValueWhereTheCopyFails) {
  const TypeParam place{.number = 1};
  this->counted.copy_fails = true;
  EXPECT_THROW(
      static_cast<void>(
          PreponedSnapshot::Make(this->counted.type, &place, std::nullopt)),
      std::runtime_error);
  EXPECT_EQ(this->counted.ended, 0);
}

}  // namespace
