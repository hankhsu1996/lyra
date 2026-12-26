#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <string>
#include <string_view>
#include <variant>
#include <vector>

#include "lyra/support/range_direction.hpp"

namespace lyra::support {

// The C type a scalar SV value is presented as at the DPI-C boundary (LRM
// 35.5.6, Table H.1): `void` for a result that is none, `svBit` / `svLogic`
// for a 1-bit value, the C integer of a predefined integer type, unsigned where
// the type is (Annex H.7.4), `double` and `float`, `const char*`, and `void*`.
// The SV type is classified once at AST-to-HIR, where the front end's types are
// available; every layer below reads the category.
enum class DpiScalarAbi : std::uint8_t {
  kVoid,
  kBitScalar,
  kLogicScalar,
  kByte,
  kByteUnsigned,
  kShortInt,
  kShortIntUnsigned,
  kInt,
  kIntUnsigned,
  kLongInt,
  kLongIntUnsigned,
  kReal,
  kShortReal,
  kString,
  kChandle,
};

// A packed value in canonical form (LRM Annex H.7.7, H.10.1.2): an array of
// 32-bit groups, `svBitVecVal` for a 2-state value and `svLogicVecVal` for a
// 4-state one. `width` is the value's width, or nothing where an open array's
// unsized packed dimension leaves it to the actual (Annex H.7.6).
struct DpiCanonical {
  std::optional<std::uint32_t> width;
  bool four_state = false;

  auto operator==(const DpiCanonical&) const -> bool = default;
};

// The 32-bit groups a packed value of `width` bits takes in canonical form
// (LRM Annex H.7.7, H.10.1.2, `SV_PACKED_DATA_NELEMS`).
[[nodiscard]] constexpr auto CanonicalGroups(std::uint64_t width)
    -> std::size_t {
  return static_cast<std::size_t>((width + 31U) / 32U);
}

// One unpacked dimension as declared, `[left:right]`. Spelled here rather than
// reused from an IR layer so the representation stays IR-agnostic.
struct DpiRange {
  std::int64_t left = 0;
  std::int64_t right = 0;

  auto operator==(const DpiRange&) const -> bool = default;

  // How many elements the dimension holds.
  [[nodiscard]] constexpr auto Extent() const -> std::int64_t {
    return (left >= right ? left - right : right - left) + 1;
  }
  [[nodiscard]] constexpr auto Direction() const -> RangeDirection {
    return DeclaredDirection(left, right);
  }
};

struct DpiRepresentation;

// An unpacked structure as a C structure (LRM Annex H.7.8): its members in
// declaration order, each in its own C representation, and the name the source
// declared the type with where it declared one.
struct DpiStruct {
  std::optional<std::string> name;
  std::vector<DpiRepresentation> members;

  auto operator==(const DpiStruct& other) const -> bool;
};

// What one element is presented to C as: a C scalar, a packed value's
// canonical groups, or a C structure.
using DpiElement = std::variant<DpiScalarAbi, DpiCanonical, DpiStruct>;

// What a value of one SV type is presented to C as (LRM Annex H.7): an element
// in its C form, under the fixed-size unpacked dimensions the type declares,
// outermost first. A C array runs in natural order, its element 0 the one at
// the lower bound of each dimension (Annex H.7.3), so a dimension keeps the
// range it was declared with.
struct DpiRepresentation {
  std::vector<DpiRange> dimensions;
  DpiElement element;

  auto operator==(const DpiRepresentation&) const -> bool = default;
};

inline auto DpiStruct::operator==(const DpiStruct& other) const -> bool {
  return name == other.name && members == other.members;
}

// The C scalar `rep` is, where it is one: an element presented as a C scalar
// under no unpacked dimension. Only such a value is small enough to pass by
// value (LRM Annex H.8.7) or to be a function's result (LRM 35.5.5).
[[nodiscard]] auto CScalarOf(const DpiRepresentation& rep)
    -> std::optional<DpiScalarAbi>;

// How a formal's value is handed over (LRM Annex H.8). A small input scalar is
// passed by value (H.8.3, H.8.7); every other formal passes the address of its
// representation (H.8.7, H.8.8), and an open array a handle to a descriptor of
// the actual (H.8.6).
struct DpiByValue {
  auto operator==(const DpiByValue&) const -> bool = default;
};

struct DpiByReference {
  auto operator==(const DpiByReference&) const -> bool = default;
};

// An open array (LRM 35.5.6.1): the formal's unpacked dimensions outermost
// first, each the range it declares or nothing where the actual supplies one
// (Annex H.7.6), around an element the representation states.
struct DpiByHandle {
  std::vector<std::optional<DpiRange>> unpacked;

  auto operator==(const DpiByHandle&) const -> bool = default;
};

using DpiPassing = std::variant<DpiByValue, DpiByReference, DpiByHandle>;

// Whether what crosses for a formal passed so is a value of the formal's own
// type. An open array has no type of its own to bring the actual to: its
// shape is the actual's, fixed only at the call (LRM 35.6.1.1).
[[nodiscard]] auto CrossesAtFormalType(const DpiPassing& passing) -> bool;

// The direction of a DPI-C formal argument (LRM 35.5.1.2). `ref` is illegal in
// import declarations, so the set is exactly input / output / inout.
enum class DpiDirection : std::uint8_t {
  kInput,
  kOutput,
  kInout,
};

// Whether the direction writes the actual back after the call: output and inout
// copy the foreign-written value back into the SV actual, input does not.
[[nodiscard]] constexpr auto DpiDirectionWritesBack(DpiDirection dir) -> bool {
  return dir != DpiDirection::kInput;
}

// The SV keyword a direction corresponds to, for dumps.
[[nodiscard]] constexpr auto DpiDirectionName(DpiDirection dir)
    -> std::string_view {
  switch (dir) {
    case DpiDirection::kInput:
      return "input";
    case DpiDirection::kOutput:
      return "output";
    case DpiDirection::kInout:
      return "inout";
  }
  return "unknown";
}

// The SV keyword a scalar ABI category corresponds to. The shared
// human-readable spelling every HIR and MIR dump names the category by, so the
// two dumps agree without each restating the mapping.
[[nodiscard]] constexpr auto DpiScalarAbiName(DpiScalarAbi abi)
    -> std::string_view {
  switch (abi) {
    case DpiScalarAbi::kVoid:
      return "void";
    case DpiScalarAbi::kBitScalar:
      return "bit";
    case DpiScalarAbi::kLogicScalar:
      return "logic";
    case DpiScalarAbi::kByte:
      return "byte";
    case DpiScalarAbi::kByteUnsigned:
      return "byte unsigned";
    case DpiScalarAbi::kShortInt:
      return "shortint";
    case DpiScalarAbi::kShortIntUnsigned:
      return "shortint unsigned";
    case DpiScalarAbi::kInt:
      return "int";
    case DpiScalarAbi::kIntUnsigned:
      return "int unsigned";
    case DpiScalarAbi::kLongInt:
      return "longint";
    case DpiScalarAbi::kLongIntUnsigned:
      return "longint unsigned";
    case DpiScalarAbi::kReal:
      return "real";
    case DpiScalarAbi::kShortReal:
      return "shortreal";
    case DpiScalarAbi::kString:
      return "string";
    case DpiScalarAbi::kChandle:
      return "chandle";
  }
  return "unknown";
}

// A human-readable spelling of a representation and of how it is passed, for
// HIR and MIR dumps.
[[nodiscard]] auto DpiRepresentationName(const DpiRepresentation& rep)
    -> std::string;
[[nodiscard]] auto DpiPassingName(const DpiPassing& passing) -> std::string;

}  // namespace lyra::support
