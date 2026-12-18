#pragma once

#include <concepts>
#include <cstddef>
#include <type_traits>

namespace lyra::base {

// The most data members a type may have and still be taken apart here. A type
// with more fails to compile, and the answer is to raise this and extend both
// the initializations counting members and the bindings below to the new count.
inline constexpr std::size_t kMostFields = 40;

// A type that is not an aggregate -- one with a constructor, or with private
// members -- states how many data members it has, and befriends `FieldAccess`
// where they are private. The structured binding that takes it apart has
// exactly that many names, so a member added without the count moving does not
// compile.
template <typename T>
concept StatesItsFieldCount = requires {
  { T::kFieldCount } -> std::convertible_to<std::size_t>;
};

namespace detail {

// How many members an aggregate has: the most initializers it takes, each `{}`
// value-initializing one member, as many as it has and no more. A member `{}`
// cannot initialize makes this come out short, and the binding of that count
// then fails to compile, so a wrong count is never taken silently. A braced
// initializer cannot be expanded from a pack, which is why each count is
// written out.
template <typename T>
consteval auto CountByInitialization() -> std::size_t {
  if constexpr (requires {
                  T{{}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                    {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                    {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}};
                }) {
    return 41;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 40;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 39;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 38;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 37;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 36;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 35;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 34;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 33;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 32;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 31;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 30;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 29;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 28;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 27;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 26;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 25;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 24;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 23;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 22;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 21;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 20;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 19;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 18;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 17;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 16;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 15;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {},
                           {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 14;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 13;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 12;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 11;
  } else if constexpr (requires {
                         T{{}, {}, {}, {}, {}, {}, {}, {}, {}, {}};
                       }) {
    return 10;
  } else if constexpr (requires { T{{}, {}, {}, {}, {}, {}, {}, {}, {}}; }) {
    return 9;
  } else if constexpr (requires { T{{}, {}, {}, {}, {}, {}, {}, {}}; }) {
    return 8;
  } else if constexpr (requires { T{{}, {}, {}, {}, {}, {}, {}}; }) {
    return 7;
  } else if constexpr (requires { T{{}, {}, {}, {}, {}, {}}; }) {
    return 6;
  } else if constexpr (requires { T{{}, {}, {}, {}, {}}; }) {
    return 5;
  } else if constexpr (requires { T{{}, {}, {}, {}}; }) {
    return 4;
  } else if constexpr (requires { T{{}, {}, {}}; }) {
    return 3;
  } else if constexpr (requires { T{{}, {}}; }) {
    return 2;
  } else if constexpr (requires { T{{}}; }) {
    return 1;
  } else {
    return 0;
  }
}

template <typename T>
consteval auto FieldCountOf() -> std::size_t {
  static_assert(
      !std::is_union_v<T>,
      "a union holds one member at a time, which nothing outside it can tell; "
      "state it as a variant");
  static_assert(
      !std::is_polymorphic_v<T>,
      "a type with virtual functions is reached through its dynamic type, "
      "which its members do not say");
  if constexpr (StatesItsFieldCount<T>) {
    return T::kFieldCount;
  } else if constexpr (std::is_empty_v<T>) {
    return 0;
  } else {
    static_assert(
        std::is_aggregate_v<T>,
        "a type that is not an aggregate states its kFieldCount");
    return CountByInitialization<T>();
  }
}

}  // namespace detail

// How many data members `T` has.
template <typename T>
inline constexpr std::size_t kFieldCount = detail::FieldCountOf<T>();

// Hands each data member of a value to a function, in declaration order, each
// as const as the value is. A class with private members names this a friend,
// which is what lets the binding below reach them (a structured binding names
// the members accessible where it is written).
struct FieldAccess {
  template <typename Value, typename F>
  static void ForEach(Value& value, const F& each) {
    constexpr std::size_t kCount = kFieldCount<std::remove_const_t<Value>>;
    static_assert(
        kCount <= kMostFields,
        "a type has more data members than base::kMostFields; raise it and "
        "extend the counts and the bindings");
    if constexpr (kCount == 1) {
      auto& [f0] = value;
      Each(each, f0);
    } else if constexpr (kCount == 2) {
      auto& [f0, f1] = value;
      Each(each, f0, f1);
    } else if constexpr (kCount == 3) {
      auto& [f0, f1, f2] = value;
      Each(each, f0, f1, f2);
    } else if constexpr (kCount == 4) {
      auto& [f0, f1, f2, f3] = value;
      Each(each, f0, f1, f2, f3);
    } else if constexpr (kCount == 5) {
      auto& [f0, f1, f2, f3, f4] = value;
      Each(each, f0, f1, f2, f3, f4);
    } else if constexpr (kCount == 6) {
      auto& [f0, f1, f2, f3, f4, f5] = value;
      Each(each, f0, f1, f2, f3, f4, f5);
    } else if constexpr (kCount == 7) {
      auto& [f0, f1, f2, f3, f4, f5, f6] = value;
      Each(each, f0, f1, f2, f3, f4, f5, f6);
    } else if constexpr (kCount == 8) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7] = value;
      Each(each, f0, f1, f2, f3, f4, f5, f6, f7);
    } else if constexpr (kCount == 9) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8] = value;
      Each(each, f0, f1, f2, f3, f4, f5, f6, f7, f8);
    } else if constexpr (kCount == 10) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9] = value;
      Each(each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9);
    } else if constexpr (kCount == 11) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10] = value;
      Each(each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10);
    } else if constexpr (kCount == 12) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11] = value;
      Each(each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11);
    } else if constexpr (kCount == 13) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12] = value;
      Each(each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12);
    } else if constexpr (kCount == 14) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13] =
          value;
      Each(each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13);
    } else if constexpr (kCount == 15) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14] =
          value;
      Each(
          each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13,
          f14);
    } else if constexpr (kCount == 16) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15] =
          value;
      Each(
          each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14,
          f15);
    } else if constexpr (kCount == 17) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16] =
          value;
      Each(
          each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14,
          f15, f16);
    } else if constexpr (kCount == 18) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17] =
          value;
      Each(
          each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14,
          f15, f16, f17);
    } else if constexpr (kCount == 19) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18] =
          value;
      Each(
          each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14,
          f15, f16, f17, f18);
    } else if constexpr (kCount == 20) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19] =
          value;
      Each(
          each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14,
          f15, f16, f17, f18, f19);
    } else if constexpr (kCount == 21) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20] =
          value;
      Each(
          each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14,
          f15, f16, f17, f18, f19, f20);
    } else if constexpr (kCount == 22) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20, f21] =
          value;
      Each(
          each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14,
          f15, f16, f17, f18, f19, f20, f21);
    } else if constexpr (kCount == 23) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20, f21, f22] =
          value;
      Each(
          each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14,
          f15, f16, f17, f18, f19, f20, f21, f22);
    } else if constexpr (kCount == 24) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20, f21, f22, f23] =
          value;
      Each(
          each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14,
          f15, f16, f17, f18, f19, f20, f21, f22, f23);
    } else if constexpr (kCount == 25) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20, f21, f22, f23, f24] =
          value;
      Each(
          each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14,
          f15, f16, f17, f18, f19, f20, f21, f22, f23, f24);
    } else if constexpr (kCount == 26) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25] =
          value;
      Each(
          each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14,
          f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25);
    } else if constexpr (kCount == 27) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26] =
          value;
      Each(
          each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14,
          f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26);
    } else if constexpr (kCount == 28) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27] =
          value;
      Each(
          each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14,
          f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27);
    } else if constexpr (kCount == 29) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28] =
          value;
      Each(
          each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14,
          f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28);
    } else if constexpr (kCount == 30) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28, f29] =
          value;
      Each(
          each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14,
          f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28,
          f29);
    } else if constexpr (kCount == 31) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28, f29, f30] =
          value;
      Each(
          each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14,
          f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28,
          f29, f30);
    } else if constexpr (kCount == 32) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28, f29, f30, f31] =
          value;
      Each(
          each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14,
          f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28,
          f29, f30, f31);
    } else if constexpr (kCount == 33) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28, f29, f30, f31, f32] =
          value;
      Each(
          each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14,
          f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28,
          f29, f30, f31, f32);
    } else if constexpr (kCount == 34) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28, f29, f30, f31, f32, f33] =
          value;
      Each(
          each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14,
          f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28,
          f29, f30, f31, f32, f33);
    } else if constexpr (kCount == 35) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28, f29, f30, f31, f32, f33, f34] =
          value;
      Each(
          each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14,
          f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28,
          f29, f30, f31, f32, f33, f34);
    } else if constexpr (kCount == 36) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28, f29, f30, f31, f32, f33, f34, f35] =
          value;
      Each(
          each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14,
          f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28,
          f29, f30, f31, f32, f33, f34, f35);
    } else if constexpr (kCount == 37) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28, f29, f30, f31, f32, f33, f34, f35, f36] =
          value;
      Each(
          each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14,
          f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28,
          f29, f30, f31, f32, f33, f34, f35, f36);
    } else if constexpr (kCount == 38) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28, f29, f30, f31, f32, f33, f34, f35, f36, f37] =
          value;
      Each(
          each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14,
          f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28,
          f29, f30, f31, f32, f33, f34, f35, f36, f37);
    } else if constexpr (kCount == 39) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28, f29, f30, f31, f32, f33, f34, f35, f36, f37, f38] =
          value;
      Each(
          each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14,
          f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28,
          f29, f30, f31, f32, f33, f34, f35, f36, f37, f38);
    } else if constexpr (kCount == 40) {
      auto& [f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14, f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28, f29, f30, f31, f32, f33, f34, f35, f36, f37, f38, f39] =
          value;
      Each(
          each, f0, f1, f2, f3, f4, f5, f6, f7, f8, f9, f10, f11, f12, f13, f14,
          f15, f16, f17, f18, f19, f20, f21, f22, f23, f24, f25, f26, f27, f28,
          f29, f30, f31, f32, f33, f34, f35, f36, f37, f38, f39);
    }
  }

 private:
  template <typename F, typename... Fields>
  static void Each(const F& each, Fields&... fields) {
    (each(fields), ...);
  }
};

}  // namespace lyra::base
