#pragma once

#include <concepts>
#include <cstdint>
#include <memory>

#include "lyra/base/source_location.hpp"
#include "lyra/value/concepts.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_value_type.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/ptr_read.hpp"
#include "lyra/value/real.hpp"
#include "lyra/value/unmanaged_ref.hpp"
#include "lyra/value/value_type.hpp"
#include "lyra/value/value_type_kind.hpp"

namespace lyra::value {

// LRM 6.24.3: a real and a reference owning nothing -- a chandle, a virtual
// interface -- are the kinds that hold no stream of bits, so a streaming
// conversion of one is a program the front end rejected. Every other kind is
// one a program may stream.
template <typename T>
inline constexpr bool kIsBitStreamType = true;
template <typename Host>
inline constexpr bool kIsBitStreamType<RealValue<Host>> = false;
template <>
inline constexpr bool kIsBitStreamType<UnmanagedRef> = false;

// A value of `T` written into a stream of bits, the stream being an integral
// value (LRM 6.24.3).
template <typename T>
concept WritesBitStream = requires(
    const T& value, const IntegralView& written, std::uint64_t filled) {
  { value.WriteToStream(written, filled) } -> std::same_as<std::uint64_t>;
};

// A value of `T` read out of a stream of bits, in place of the one there.
template <typename T>
concept ReadsBitStream =
    requires(T& value, const ConstIntegralView& read, std::uint64_t taken) {
      {
        value.ReadFromStream(read, taken, taken)
      } -> std::same_as<std::uint64_t>;
    };

// A question about a value's stream of bits the language defines for a kind
// and Lyra does not yet answer, which a legal program can ask.
[[noreturn]] void StreamNotYetSupported();

// The type a value of `T`, whole or a part of another, is handed with to code
// that reads it where it lies: an integral value's is the library's integral
// type of it, so its bits can be read.
template <LyraValue T>
auto TypeOfPart() -> const ValueType&;

// A value of `T` answers the part each step of a path names in it, read and
// written, each kind of value holding parts by its own layout: an array its
// element at a position (LRM 7.4, 7.5, 7.10), a product its component by the
// component's index (LRM 7.2).
template <typename T>
concept AnswersPartsAtSteps =
    requires(const T& value, T& written, std::uint32_t step) {
      { value.PartAtStep(step) } -> std::same_as<ValuePart>;
      { written.PartAtStepMut(step) } -> std::same_as<ValuePartMut>;
    };

// The part a step of a path names in a value of `T`, which `T` answers.
template <AnswersPartsAtSteps T>
inline constexpr StepWitnessTable kStepWitnessTableOf{
    .part = [](const ValueType&, const void* value, std::uint32_t step)
        -> ValuePart { return static_cast<const T*>(value)->PartAtStep(step); },
    .part_mut = [](const ValueType&, void* value,
                   std::uint32_t step) -> ValuePartMut {
      return static_cast<T*>(value)->PartAtStepMut(step);
    }};

// A value of `T` answers whether, assigned any value of `T`, it then equals
// that value, which an array does, since a queue in it may be held to a bound
// (LRM 7.10.5). Every value of a type answering nothing does equal it.
template <typename T>
concept AnswersWhatItAdmits = requires(const T& held) {
  { held.AdmitsEveryValue() } -> std::same_as<bool>;
};

// What a value of `T` answers about being assigned, which `T` answers.
template <AnswersWhatItAdmits T>
inline constexpr AssignmentWitnessTable kAssignmentWitnessTableOf{
    .admits_every_value = [](const ValueType&, const void* held) -> bool {
      return static_cast<const T*>(held)->AdmitsEveryValue();
    }};

// What `T` answers each operation of its table with, which is what `T` itself
// does: C++ states a type's operations as its own members, so the table is
// made from them rather than written. Each reads the value as a `T`, and none
// reads anything off the type it is handed, which is `T`'s alone.
template <LyraValue T>
struct ValueWitnessesOf {
  static auto Of(const void* value) -> const T& {
    return *static_cast<const T*>(value);
  }

  static void Copy(
      [[maybe_unused]] const ValueType& type, const void* value, void* out) {
    std::construct_at(static_cast<T*>(out), Of(value));
  }
  static void Relocate(
      [[maybe_unused]] const ValueType& type, void* value, void* out) noexcept {
    lyra::value::Relocate<T>(value, out);
  }
  static void Destroy(
      [[maybe_unused]] const ValueType& type, void* value) noexcept {
    std::destroy_at(static_cast<T*>(value));
  }
  static void Assign(
      [[maybe_unused]] const ValueType& type, void* storage,
      const void* value) {
    *static_cast<T*>(storage) = Of(value);
  }

  static auto BitIdentical(
      [[maybe_unused]] const ValueType& type, const void* lhs, const void* rhs)
      -> bool {
    return Of(lhs).IsBitIdentical(Of(rhs));
  }
  static constexpr const StepWitnessTable* kSteps =
      []() -> const StepWitnessTable* {
    if constexpr (AnswersPartsAtSteps<T>) {
      return &kStepWitnessTableOf<T>;
    } else {
      return nullptr;
    }
  }();
  static constexpr const AssignmentWitnessTable* kAssignment =
      []() -> const AssignmentWitnessTable* {
    if constexpr (AnswersWhatItAdmits<T>) {
      return &kAssignmentWitnessTableOf<T>;
    } else {
      return nullptr;
    }
  }();
};

// The language's operations on a value of `T`, a kind of value no other type
// parameterizes, each what `T` itself does.
template <LyraValue T>
struct OperationsOf {
  static auto Of(const void* value) -> const T& {
    return *static_cast<const T*>(value);
  }

  static auto Equal(
      [[maybe_unused]] const ValueOperations& self, const void* lhs,
      const void* rhs) -> FourStateBit {
    return AnswerScalar(Of(lhs) == Of(rhs));
  }
  static auto CaseEqual(
      [[maybe_unused]] const ValueOperations& self,
      [[maybe_unused]] const void* lhs, [[maybe_unused]] const void* rhs)
      -> bool {
    if constexpr (CaseEqualComparable<T>) {
      return Of(lhs).CaseEqual(Of(rhs)).IsTruthy();
    } else {
      LacksOperation();
    }
  }
  static auto HasUnknown(
      [[maybe_unused]] const ValueOperations& self, const void* value) -> bool {
    return Of(value).HasUnknown();
  }

  static void BitstreamWidth(
      [[maybe_unused]] const ValueOperations& self,
      [[maybe_unused]] const void* value, [[maybe_unused]] void* out) {
    if constexpr (kIsBitStreamType<T>) {
      std::construct_at(
          static_cast<Int*>(out),
          Of(value).BitstreamWidth(base::SourceLocation{}));
    } else {
      LacksOperation();
    }
  }
  static void CountBits(
      [[maybe_unused]] const ValueOperations& self,
      [[maybe_unused]] const void* value,
      [[maybe_unused]] const LogicVector<4>& control_bits,
      [[maybe_unused]] void* out) {
    if constexpr (kIsBitStreamType<T>) {
      std::construct_at(
          static_cast<Int*>(out),
          Of(value).CountBits(control_bits, base::SourceLocation{}));
    } else {
      LacksOperation();
    }
  }
  static auto WriteToStream(
      [[maybe_unused]] const ValueOperations& self,
      [[maybe_unused]] const void* value,
      [[maybe_unused]] const IntegralView& stream,
      [[maybe_unused]] std::uint64_t filled) -> std::uint64_t {
    if constexpr (WritesBitStream<T>) {
      return Of(value).WriteToStream(stream, filled);
    } else if constexpr (kIsBitStreamType<T>) {
      StreamNotYetSupported();
    } else {
      LacksOperation();
    }
  }
  static auto ReadFromStream(
      [[maybe_unused]] const ValueOperations& self,
      [[maybe_unused]] const ConstIntegralView& stream,
      [[maybe_unused]] std::uint64_t taken,
      [[maybe_unused]] std::uint64_t until, [[maybe_unused]] void* out)
      -> std::uint64_t {
    if constexpr (ReadsBitStream<T>) {
      return static_cast<T*>(out)->ReadFromStream(stream, taken, until);
    } else if constexpr (kIsBitStreamType<T>) {
      StreamNotYetSupported();
    } else {
      LacksOperation();
    }
  }
};

// The library's type of `T`: its numbers and its table.
template <LyraValue T>
constexpr auto LibraryValueType() -> ValueType {
  return ValueType(
      kValueWitnessTableFor<ValueWitnessesOf<T>>,
      static_cast<std::uint32_t>(sizeof(T)),
      static_cast<std::uint32_t>(alignof(T)), ValueTypeKind::kOther);
}

// The type of a value of `T`, which code holding a value of it beside its type
// names, stated once for `T`.
template <LyraValue T>
inline constexpr ValueType kValueTypeOf = LibraryValueType<T>();

template <LyraValue T>
auto TypeOfPart() -> const ValueType& {
  if constexpr (IntegralValue<T>) {
    return IntegralValueType::Of<T>().Type();
  } else {
    return kValueTypeOf<T>;
  }
}

}  // namespace lyra::value
