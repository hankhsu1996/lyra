#pragma once

#include <cstdint>
#include <string>
#include <string_view>

#include "lyra/support/port_direction.hpp"

namespace lyra::support {

// What a declared type is (LRM 37.25): the predefined type it names, or the
// kind of the type it declares -- a vector of single bits being its bit or
// logic type, a packed array of structures, unions or enumerations a packed
// array (LRM 37.17, 37.18), and an unpacked array one of the four kinds of
// array LRM 7.4 to 7.10 declare. The front end, which reads the declaration,
// states it, and every reader that reaches the design by name reads it, so it
// lives beside both.
enum class TypespecKind : std::uint8_t {
  kBit,
  kLogic,
  kInt,
  kShortInt,
  kLongInt,
  kByte,
  kInteger,
  kTime,
  kReal,
  kShortReal,
  kRealtime,
  kEnum,
  kPackedStruct,
  kPackedUnion,
  kPackedArray,
  kEvent,
  kString,
  kChandle,
  kClass,
  kVirtualInterface,
  kUnpackedStruct,
  kUnpackedUnion,
  kFixedArray,
  kDynamicArray,
  kAssociativeArray,
  kQueue,
};

// The range a declared type states (LRM 37.25): its left and right bounds as
// the source wrote them.
struct Range {
  std::int64_t left;
  std::int64_t right;

  auto operator==(const Range&) const -> bool = default;
};

// The net type of a net data object (LRM 6.6, Table 6-1): it fixes how the
// net's contributions resolve and what the net shows where nothing drives it.
// `wire` and `tri` are one net type under two spellings, as are `wand` and
// `triand`, and `wor` and `trior` (LRM 6.6.1, 6.6.3). The source spelling is
// kept, since a reader by name reports it, and what it states is derived where
// the net type is translated.
enum class NetType : std::uint8_t {
  kWire,
  kTri,
  kWand,
  kTriand,
  kWor,
  kTrior,
  kTri0,
  kTri1,
  kSupply0,
  kSupply1,
  kUwire,
  kTrireg,
};

// Which declaration of a constant elaboration fixes a data object is (LRM
// 6.20, 30.4.1): a parameter an instantiation may override, a localparam none
// may -- the index a generate loop builds a block at among them (LRM 27.4) --
// or a specparam. A reader by name answers which (LRM 37.28).
enum class ParameterKind : std::uint8_t {
  kParameter,
  kLocalparam,
  kSpecparam,
};

// A constant elaboration fixes, as a reader by name sees its declaration: which
// declaration it is, and whether it takes its range from its value, writing no
// type or range of its own (LRM 6.20.2), so that a reader finds no range it
// declares (LRM 37.28 detail 5).
struct DeclaredParameter {
  ParameterKind kind = ParameterKind::kParameter;
  bool range_from_value = false;

  auto operator==(const DeclaredParameter&) const -> bool = default;
};

// Where a reader by name finds a data object's value: in storage each object
// holds, read by the bodies compiled for that storage's type, or, for a
// constant every object of one body holds alike, given as the value itself in
// the reader's terms (LRM 38.15) -- a run of bits written as binary digits from
// the most significant, without the 0 digits leading them, a real, or a text --
// or `$`, which represents no value (LRM 6.20.2.1), or none where no format the
// reader asks for carries it, as for an unpacked aggregate, or where no
// constant is yet formed of its type.
enum class DataObjectValue : std::uint8_t {
  kStored,
  kBits,
  kReal,
  kText,
  kUnbounded,
  kNone,
};

// The keyword the source declares a net of `net_type` by.
[[nodiscard]] auto NetTypeKeyword(NetType net_type) -> std::string_view;

// The one spelling of the net type `net_type` spells, as Table 23-1 tells net
// types apart: `wire` for `tri`, `wand` for `triand` and `wor` for `trior`.
[[nodiscard]] auto CanonicalNetType(NetType net_type) -> NetType;

// Whether a net of `net_type` admits one driver alone, which a `uwire` does
// (LRM 6.6.2).
[[nodiscard]] auto IsSingleDriver(NetType net_type) -> bool;

// A port of a scope connecting a data object the scope declares (LRM
// 23.2.2): the port's name, or the object's where the port was given none, as a
// hierarchical name writes it (LRM 23.6), the direction data flows across it,
// and its position among the scope's ports in the order the declaration gives
// them, a port written as a concatenation being one position for each part (LRM
// 21.7.4.2). Two ports may connect one object, and each is a port of its own.
struct DescribedPort {
  std::string name;
  PortDirection direction;
  std::uint32_t position;

  auto operator==(const DescribedPort&) const -> bool = default;
};

}  // namespace lyra::support
