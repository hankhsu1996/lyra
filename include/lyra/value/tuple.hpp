#pragma once

#include <array>
#include <cstddef>
#include <cstdint>
#include <type_traits>
#include <utility>

#include "lyra/value/pack_element.hpp"
#include "lyra/value/value_type.hpp"
#include "lyra/value/value_witnesses_of.hpp"

namespace lyra::value {

namespace detail {

// One component of a product, told apart from every other by its position, so
// two components of one type are still two bases.
template <std::size_t I, typename T>
struct TupleComponent {
  T value{};
};

// The type of the component at position `I`, as a pack's position answers it.
template <std::size_t I, typename T>
auto TypeAt(const TupleComponent<I, T>& component) -> std::type_identity<T>;

// Every component of a product, each a base of its own, so a product of any
// length is a list of bases, as libc++ lays out its tuple. libstdc++'s is a
// chain of bases each holding the rest, which nests as deep as the product is
// long.
template <typename Indices, typename... Ts>
struct TupleComponents;

template <std::size_t... Is, typename... Ts>
struct TupleComponents<std::index_sequence<Is...>, Ts...>
    : TupleComponent<Is, Ts>... {};

}  // namespace detail

// A heterogeneous product value: a positional, fixed list of component value
// types, each reached by its declaration-order index. It holds the components
// and copies, moves and ends them with itself; a component that owns
// variable-size storage carries its own copy semantics, so a Tuple copy is a
// shallow copy of its components.
//
// A product a lowering composes for itself -- a task's output pack, an
// associative entry's (key, value) pair, what a tagged union's `void` member
// holds (LRM 7.3.2) -- is this and nothing more: every operation on its whole
// value is a body the compiler builds for the type, which code naming the
// product calls. A structure the source declares (LRM 7.2) is a type of its
// declaring unit built on this one, whose members are the methods its
// declaration states for those operations.
//
// It is an aggregate, so a braced list of its components' values,
// `Tuple<A, B>{a(), b()}`, makes each where it lies and in order. No component
// passes through a parameter, which would lie in a frame, so a component may
// be larger than a frame holds.
template <typename... Ts>
struct Tuple : detail::TupleComponents<std::index_sequence_for<Ts...>, Ts...> {
  using Components =
      detail::TupleComponents<std::index_sequence_for<Ts...>, Ts...>;

  template <std::size_t I>
  using Element = detail::PackElement<I, Components>;

  // Component `I`, by declaration-order index, in the product's own value
  // category: one to read through a product that may not be changed, one to
  // write or reach further through, and one to move out of an expiring
  // product. Every component of a product is live at once, so reaching one
  // settles nothing about the others, and reading and writing it are the one
  // access.
  template <std::size_t I>
  [[nodiscard]] auto Component() const& -> const Element<I>& {
    return static_cast<const Stored<I>&>(*this).value;
  }
  template <std::size_t I>
  [[nodiscard]] auto Component() & -> Element<I>& {
    return static_cast<Stored<I>&>(*this).value;
  }
  template <std::size_t I>
  [[nodiscard]] auto Component() && -> Element<I>&& {
    return std::move(static_cast<Stored<I>&>(*this).value);
  }

  // Component `step` where it lies, with its type, as a path stepping into the
  // product names it (LRM 7.2); no place past the last.
  [[nodiscard]] auto PartAtStep(std::uint32_t step) const -> ValuePart {
    using Locate = ValuePart (*)(const Tuple&);
    static constexpr auto kLocates =
        []<std::size_t... Is>(std::index_sequence<Is...>) {
          return std::array<Locate, sizeof...(Is)>{
              +[](const Tuple& product) -> ValuePart {
                return {
                    .at = &product.template Component<Is>(),
                    .type = &TypeOfPart<Element<Is>>()};
              }...};
        }(std::index_sequence_for<Ts...>{});
    if (step >= kLocates.size()) {
      return {.at = nullptr, .type = nullptr};
    }
    return kLocates.at(step)(*this);
  }
  [[nodiscard]] auto PartAtStepMut(std::uint32_t step) -> ValuePartMut {
    using Locate = ValuePartMut (*)(Tuple&);
    static constexpr auto kLocates =
        []<std::size_t... Is>(std::index_sequence<Is...>) {
          return std::array<Locate, sizeof...(Is)>{
              +[](Tuple& product) -> ValuePartMut {
                return {
                    .at = &product.template Component<Is>(),
                    .type = &TypeOfPart<Element<Is>>()};
              }...};
        }(std::index_sequence_for<Ts...>{});
    if (step >= kLocates.size()) {
      return {.at = nullptr, .type = nullptr};
    }
    return kLocates.at(step)(*this);
  }

 private:
  template <std::size_t I>
  using Stored = detail::TupleComponent<I, Element<I>>;
};

}  // namespace lyra::value
