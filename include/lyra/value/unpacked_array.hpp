#pragma once

#include <array>
#include <cstddef>
#include <cstdint>
#include <format>
#include <memory>
#include <span>
#include <utility>

#include "lyra/base/internal_error.hpp"
#include "lyra/value/container_core.hpp"
#include "lyra/value/element_policy.hpp"
#include "lyra/value/formation.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/position.hpp"
#include "lyra/value/value_type.hpp"
#include "lyra/value/value_type_kind.hpp"
#include "lyra/value/value_witnesses_of.hpp"

namespace lyra::value {

// The C++ class of a fixed-size unpacked array type (LRM 7.4.2): `N` elements
// of the C++ type `T`, one after another, which is all an array is, and every
// operation of the language on its whole value a body the compiler builds for
// the type. `Impl` is the struct the C++ backend writes for the type's
// implementation of the library's traits, each item a static function whose
// body is the type's own; each question a library template asks of the array
// is asked of the item answering it, under the name the template asks by, so
// this class states no algorithm over its elements. Its steps are its
// elements', in order, as C++ copies, moves and destroys an array member.
//
// One C++ layer per declared unpacked dimension; multi-dim composes as
// `UnpackedArray<UnpackedArray<...>, N, ...>`, each inner array lying in its
// place in the outer. The elements lie in the array, and an element keeps its
// address for as long as the array holds it.
//
// An access names an element by its ordinal, counted from the left (LRM 7.6),
// because the declared range is a fact of the static type the select was
// written against and is read there.
//
// It is an aggregate as `std::array` is, so a braced list of every element's
// value (LRM 10.9) makes each where it lies and in order, however many there
// are.
template <typename T, std::size_t N, typename Impl>
struct UnpackedArray {
  static_assert(N >= 1, "a fixed-size unpacked array has at least one element");

  static constexpr ValueTypeKind kKind = ValueTypeKind::kFixedArray;

  std::array<T, N> items{};

  // The array `unit` fills when laid down again and again from the left:
  // element `i` is a copy of `unit[i % unit.size()]`. One element default
  // (LRM Table 7-1) and the items of a `'{n{...}}` pattern (LRM 10.9.1) are
  // each such a unit. How many elements the array has is the type's, so a unit
  // that is empty, or of which no whole number fills the array, is a lowering
  // defect. Each element is begun as a copy rather than assigned one, since an
  // assignment leaves a queue the bound it was begun with (LRM 7.10.5) and the
  // bound the unit states is the one meant.
  [[nodiscard]] static auto Filled(std::span<const T> unit) -> UnpackedArray {
    if (unit.empty() || N % unit.size() != 0) {
      throw InternalError(
          std::format(
              "an unpacked array of {} elements was built from a unit of {}", N,
              unit.size()));
    }
    UnpackedArray filled{};
    for (std::size_t i = 0; i < N; ++i) {
      std::destroy_at(&filled.items[i]);
      std::construct_at(&filled.items[i], unit[i % unit.size()]);
    }
    return filled;
  }

  // LRM 7.4.2: size() yields an SV int.
  [[nodiscard]] auto Size() const -> Int {
    return Int::FromInt(static_cast<std::int64_t>(N));
  }

  [[nodiscard]] static constexpr auto Count() -> std::size_t {
    return N;
  }

  // The element at the index `i`, which names one the array holds, as Rust's
  // `get_unchecked` reaches one: nothing checks it, so only a caller that
  // counts below `N` asks; a position the program computed goes through the
  // checked element access, which answers the element default where it names
  // none (LRM 7.4.5).
  [[nodiscard]] auto GetUnchecked(std::size_t i) const -> const T& {
    return items[i];
  }
  [[nodiscard]] auto GetUnchecked(std::size_t i) -> T& {
    return items[i];
  }

  // The element a path's step names where it lies, with its type (LRM 7.4);
  // no place past the last.
  [[nodiscard]] auto PartAtStep(std::uint32_t step) const -> ValuePart {
    if (step >= N) {
      return {.at = nullptr, .type = nullptr};
    }
    return {.at = &items[step], .type = &TypeOfPart<T>()};
  }
  [[nodiscard]] auto PartAtStepMut(std::uint32_t step) -> ValuePartMut {
    if (step >= N) {
      return {.at = nullptr, .type = nullptr};
    }
    return {.at = &items[step], .type = &TypeOfPart<T>()};
  }

  // LRM 7.4.5: an invalid-index write lands where no read reaches, which is no
  // element of the array.
  [[nodiscard]] auto ElementMut(const Position& position, Formation& formed)
      -> T& {
    const auto ordinal = ElementOrdinal(position, N);
    formed = ordinal ? Formation::kExisting : Formation::kNowhere;
    return ordinal ? items[*ordinal] : detail::DiscardedWriteOf<T>();
  }
  [[nodiscard]] auto ElementMut(const Position& position) -> T& {
    Formation formed{};
    return ElementMut(position, formed);
  }

  // LRM 7.4.5: an invalid-index read returns the element default (LRM Table
  // 7-1).
  [[nodiscard]] auto Element(const Position& position) const -> const T& {
    const auto ordinal = ElementOrdinal(position, N);
    return ordinal ? items[*ordinal] : DefaultOf<T>();
  }

  // The value a declaration starts as: each queue in it held to the limit the
  // declaration states, or to none where nothing states any.
  [[nodiscard]] static auto DeclaredDefault(
      const QueueBounds* bounds = &lyra_rt_unbounded) -> UnpackedArray {
    return Impl::DeclaredDefault(bounds);
  }
  // Whether the array, assigned any other of its type, then equals it (LRM
  // 7.10.5), which it answers as its first element does: every element is
  // declared as that one is, and there is always one (LRM 7.4.2).
  [[nodiscard]] auto AdmitsEveryValue() const -> bool
    requires AnswersWhatItAdmits<T>
  {
    return items[0].AdmitsEveryValue();
  }
  [[nodiscard]] auto IsBitIdentical(const UnpackedArray& other) const
      -> decltype(auto) {
    return Impl::IsBitIdentical(*this, other);
  }
  [[nodiscard]] auto operator==(const UnpackedArray& other) const
      -> decltype(auto) {
    return Impl::Equal(*this, other);
  }
  [[nodiscard]] auto operator!=(const UnpackedArray& other) const
      -> decltype(auto) {
    return Impl::Unequal(*this, other);
  }
  [[nodiscard]] auto CaseEqual(const UnpackedArray& other) const
      -> decltype(auto) {
    return Impl::CaseEqual(*this, other);
  }
  [[nodiscard]] auto HasUnknown() const -> decltype(auto) {
    return Impl::HasUnknown(*this);
  }

  template <typename... Args>
    requires requires(const UnpackedArray& a, Args&&... args) {
      Impl::BitstreamWidth(a, std::forward<Args>(args)...);
    }
  [[nodiscard]] auto BitstreamWidth(Args&&... args) const -> decltype(auto) {
    return Impl::BitstreamWidth(*this, std::forward<Args>(args)...);
  }
  template <typename... Args>
    requires requires(const UnpackedArray& a, Args&&... args) {
      Impl::CountBits(a, std::forward<Args>(args)...);
    }
  [[nodiscard]] auto CountBits(Args&&... args) const -> decltype(auto) {
    return Impl::CountBits(*this, std::forward<Args>(args)...);
  }
  template <typename... Args>
    requires requires(const UnpackedArray& a, Args&&... args) {
      Impl::ToBitstream(a, std::forward<Args>(args)...);
    }
  [[nodiscard]] auto ToBitstream(Args&&... args) const -> decltype(auto) {
    return Impl::ToBitstream(*this, std::forward<Args>(args)...);
  }
  template <typename... Args>
    requires requires(Args&&... args) {
      Impl::FromBitstream(std::forward<Args>(args)...);
    }
  [[nodiscard]] static auto FromBitstream(Args&&... args) -> decltype(auto) {
    return Impl::FromBitstream(std::forward<Args>(args)...);
  }
  template <typename... Args>
    requires requires(const UnpackedArray& a, Args&&... args) {
      Impl::ToBitVec(a, std::forward<Args>(args)...);
    }
  [[nodiscard]] auto ToBitVec(Args&&... args) const -> decltype(auto) {
    return Impl::ToBitVec(*this, std::forward<Args>(args)...);
  }
  template <typename... Args>
    requires requires(Args&&... args) {
      Impl::FromBitVec(std::forward<Args>(args)...);
    }
  [[nodiscard]] static auto FromBitVec(Args&&... args) -> decltype(auto) {
    return Impl::FromBitVec(std::forward<Args>(args)...);
  }

  [[nodiscard]] static auto PositionCount() -> std::int64_t
    requires requires { Impl::PositionCount(); }
  {
    return Impl::PositionCount();
  }
  template <typename... Args>
    requires requires(const UnpackedArray& a, Args&&... args) {
      Impl::TakePositions(a, std::forward<Args>(args)...);
    }
  [[nodiscard]] auto TakePositions(Args&&... args) const -> decltype(auto) {
    return Impl::TakePositions(*this, std::forward<Args>(args)...);
  }
  template <typename... Args>
    requires requires(UnpackedArray& a, Args&&... args) {
      Impl::WritePositions(a, std::forward<Args>(args)...);
    }
  auto WritePositions(Args&&... args) -> decltype(auto) {
    return Impl::WritePositions(*this, std::forward<Args>(args)...);
  }
  [[nodiscard]] auto ToPositions() const -> decltype(auto)
    requires requires(const UnpackedArray& a) { Impl::ToPositions(a); }
  {
    return Impl::ToPositions(*this);
  }
};

}  // namespace lyra::value
