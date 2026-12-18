#pragma once

#include <array>
#include <cstddef>
#include <cstdint>
#include <map>
#include <optional>
#include <set>
#include <string>
#include <string_view>
#include <type_traits>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/fields.hpp"
#include "lyra/base/fixed_array.hpp"
#include "lyra/base/id.hpp"
#include "lyra/base/indexed_arena.hpp"
#include "lyra/base/interner.hpp"
#include "lyra/base/segmented_vector.hpp"

namespace lyra::base {

// A container whose value is the elements it holds, in order, and nothing
// more: whatever else it keeps is derived from them, as an index for finding
// one is.
template <typename T>
inline constexpr bool kIsSequence = false;
template <typename T, typename Allocator>
inline constexpr bool kIsSequence<std::vector<T, Allocator>> = true;
template <typename T, std::size_t N>
inline constexpr bool kIsSequence<std::array<T, N>> = true;
template <typename T, typename Compare, typename Allocator>
inline constexpr bool kIsSequence<std::set<T, Compare, Allocator>> = true;
template <typename K, typename V, typename Compare, typename Allocator>
inline constexpr bool kIsSequence<std::map<K, V, Compare, Allocator>> = true;
template <typename T>
inline constexpr bool kIsSequence<SegmentedVector<T>> = true;
template <typename T, std::size_t N>
inline constexpr bool kIsSequence<FixedArray<T, N>> = true;
template <typename T, typename Id, typename KeyOf>
inline constexpr bool kIsSequence<IndexedArena<T, Id, KeyOf>> = true;
template <typename T, typename Id, typename Hash, typename Equal>
inline constexpr bool kIsSequence<Interner<T, Id, Hash, Equal>> = true;

template <typename T>
inline constexpr bool kIsOptional = false;
template <typename T>
inline constexpr bool kIsOptional<std::optional<T>> = true;

template <typename T>
inline constexpr bool kIsVariant = false;
template <typename... T>
inline constexpr bool kIsVariant<std::variant<T...>> = true;

template <typename T>
inline constexpr bool kIsPair = false;
template <typename A, typename B>
inline constexpr bool kIsPair<std::pair<A, B>> = true;

// Whether `visitor` reads a value of type `T` its own way. A visitor states
// the types it reads by an overload of `Interpret` for each, beside a deleted
// template taking any other, so a type converting to one it reads is not taken
// for it.
template <typename Visitor, typename T>
concept Interprets =
    requires(Visitor& visitor, const T& value) { visitor.Interpret(value); };

// Hands `visitor` what `value` is made of, down to numbers and texts, in an
// order that is the same for every value of its type, so two values hand over
// the same sequence exactly where they are equal. Each part that could hold
// more or fewer things -- a sequence, an optional, a variant -- first hands
// over how many or which, so the parts of two values cannot be read as each
// other's. A number is handed over at its value whatever its width, which its
// type, being fixed where it is held, already says.
//
// A type is taken apart by what it is: a type `visitor` interprets, a number,
// a text, an optional, a variant, a pair, a sequence, or else its data members
// one by one. A type that is none of these does not compile, rather than being
// read by something that would leave part of it out.
//
// An id is a position in a pool the walk does not hold, so its number alone
// may mean something else in another pool or another build. It is never taken
// apart as a member holding a number: a visitor that does not say how it reads
// an id of that kind does not compile.
template <typename Visitor, typename T>
void WalkStructure(Visitor& visitor, const T& value) {
  if constexpr (kIsId<T>) {
    static_assert(
        Interprets<Visitor, T>,
        "this visitor does not say how it reads an id of this kind");
    visitor.Interpret(value);
  } else if constexpr (Interprets<Visitor, T>) {
    visitor.Interpret(value);
  } else if constexpr (std::is_enum_v<T>) {
    visitor.AddNumber(static_cast<std::uint64_t>(std::to_underlying(value)));
  } else if constexpr (std::is_integral_v<T>) {
    visitor.AddNumber(static_cast<std::uint64_t>(value));
  } else if constexpr (std::is_same_v<T, std::string>) {
    visitor.AddText(std::string_view{value});
  } else if constexpr (kIsOptional<T>) {
    visitor.AddNumber(value.has_value() ? 1 : 0);
    if (value.has_value()) WalkStructure(visitor, *value);
  } else if constexpr (kIsVariant<T>) {
    visitor.AddNumber(value.index());
    std::visit(
        [&visitor](const auto& alternative) {
          WalkStructure(visitor, alternative);
        },
        value);
  } else if constexpr (kIsPair<T>) {
    WalkStructure(visitor, value.first);
    WalkStructure(visitor, value.second);
  } else if constexpr (kIsSequence<T>) {
    visitor.AddNumber(value.size());
    for (const auto& element : value) {
      WalkStructure(visitor, element);
    }
  } else {
    static_assert(
        !std::is_floating_point_v<T>,
        "a floating-point value has two zeros and many NaNs; hold its bits");
    static_assert(
        !std::is_pointer_v<T>,
        "a pointer's value is an address, which says nothing of what it "
        "points to");
    FieldAccess::ForEach(value, [&visitor](const auto& field) {
      WalkStructure(visitor, field);
    });
  }
}

}  // namespace lyra::base
