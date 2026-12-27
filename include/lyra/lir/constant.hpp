#pragma once

#include <cstdint>
#include <variant>
#include <vector>

#include "lyra/lir/constant_id.hpp"
#include "lyra/lir/integral_constant.hpp"
#include "lyra/lir/member_ref.hpp"
#include "lyra/lir/referent.hpp"

namespace lyra::lir {

struct Constant;

// A machine integer, or a machine boolean, 1 where it holds and 0 where it does
// not. The type it is a value of says whether the 64 bits are signed, which
// decides the number a wider type holds.
struct ConstantInt {
  std::int64_t value = 0;
};

// A value of an integral type: its bits, laid out as the value layer lays a
// value of that type out.
struct ConstantIntegral {
  IntegralConstant value;
};

// How far into a value of the class that declares it `member` lies, in bytes
// from the value's start, as a machine integer the target works out from how
// it lays that class out.
struct ConstantOffsetOf {
  StatedMemberRef member;
};

// A value naming nothing, the sole literal of the types that refer: an
// address, a class handle (LRM 8.4), a chandle (LRM 6.14), a virtual interface
// (LRM 25.9).
struct ConstantNull {};

// The address of what `to` names.
struct ConstantPointer {
  Referent to;
};

// A floating-point value, which a type of single precision holds rounded to
// its width.
struct ConstantFloating {
  double value = 0.0;
};

// A structure, a part per member its type declares, in that order -- a
// structure of the runtime library or one the source declares -- a member that
// is a structure of its own given as a record of its own. Of no parts, it is
// the one value of the void type, as rustc writes `()`.
struct ConstantRecord {
  std::vector<Constant> parts;
};

// Values of the array's element type, one after another.
struct ConstantArray {
  std::vector<Constant> elements;
};

// A view of every entry of the array constant `array` of this unit: where the
// first is and how many there are, which is how long the array's type says it
// is.
struct ConstantSpan {
  ConstantId array;
};

// A value fixed where the unit is compiled and built from nothing that runs --
// literals, addresses, and structures, arrays and views of them -- so a target
// emits it as data. It carries no type: whatever holds it states the type it is
// a value of, which says how it is laid out.
struct Constant {
  std::variant<
      ConstantInt, ConstantIntegral, ConstantFloating, ConstantOffsetOf,
      ConstantNull, ConstantPointer, ConstantRecord, ConstantArray,
      ConstantSpan>
      value;
};

}  // namespace lyra::lir
