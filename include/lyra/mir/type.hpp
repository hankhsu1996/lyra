#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/interner.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/closure_id.hpp"
#include "lyra/mir/integral_constant.hpp"
#include "lyra/mir/record_id.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/callable_bounds.hpp"
#include "lyra/support/float_width.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/library_type.hpp"
#include "lyra/support/movability.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/value/integral_fwd.hpp"

namespace lyra::mir {

// How many values a bit of an integral value can take (LRM 6.11.2). A source
// keyword chooses it -- `bit` two, `logic` four -- but the keyword does not
// reach this layer; what a consumer needs to know is the count.
enum class IntegralStateKind : std::uint8_t {
  kTwoState,
  kFourState,
};

enum class Signedness {
  kSigned,
  kUnsigned,
};

// An integral value's type is how many bits it has, whether they are read as
// signed, and how many values a bit can take (LRM 6.11). How a declaration
// divides those bits into dimensions or members is the source's account of
// them, and reaches this layer only as the bit positions a select names.
struct IntegralType {
  std::uint64_t bit_width;
  Signedness signedness;
  IntegralStateKind state_kind;

  auto operator==(const IntegralType&) const -> bool = default;
};

// The states a bit of a type holds, as the value library names them.
[[nodiscard]] auto StateDomainOf(IntegralStateKind state) -> value::StateDomain;

// Whether a bit of a type of `state` can be x or z.
[[nodiscard]] auto IsFourState(IntegralStateKind state) -> bool;

// The planes a value of `integral` is held in, every position clear: one word
// per 64 bits of its width, and an unknown plane only where a bit of the type
// can be x or z.
[[nodiscard]] auto BlankIntegralConstant(const IntegralType& integral)
    -> IntegralConstant;

// A member is its whole value at the enumeration's base type: over a 4-state
// base it may hold x or z bits, and the base may be wider than a machine word
// (LRM 6.19).
struct EnumMember {
  std::string name;
  IntegralConstant value;

  auto operator==(const EnumMember&) const -> bool = default;
};

struct EnumType {
  IntegralType base;
  std::vector<EnumMember> members;

  auto operator==(const EnumType&) const -> bool = default;
};

// Folds into `seed` what decides an integral type's meaning -- its width,
// signedness and state domain -- and, for an enumeration, that plus every
// member's name and whole value. Shared by every pool keyed on one of these,
// so equal keys cannot hash apart.
void HashIntegral(std::size_t& seed, const IntegralType& integral);
void HashEnumeration(std::size_t& seed, const EnumType& enumeration);

// A fixed-size unpacked array: an element type and how many elements it
// holds, numbered from the left (LRM 7.6), as LLVM's array type is an element
// type and a count. How the source declared the range is a coordinate system a
// select resolves where it is lowered, and no part of the value: two arrays of
// equivalent element types and one count are one type, whatever ranges they
// were declared with (LRM 6.22.2).
struct UnpackedArrayType {
  TypeId element_type;
  std::uint64_t count;

  [[nodiscard]] auto Size() const -> std::uint64_t {
    return count;
  }

  auto operator==(const UnpackedArrayType&) const -> bool = default;
};

// A borrowed pointer to machine characters (the generic-language `*const
// c_char`, C `const char*`), distinct from the owning string the library
// declares, which is a simulation value. It names raw character storage the
// value does not own, so it copies nothing and carries no length: the text
// ends at a NUL, or, where a literal holds one, at a count passed beside it.
struct MachineCStringType {
  auto operator==(const MachineCStringType&) const -> bool = default;
};

// A primitive machine boolean (the generic-language `bool`, C `_Bool`): the
// two-valued scalar a predicate reduction produces and a condition consumes.
// Distinct from a 1-bit SV `IntegralType`, a simulation value reached through
// a value wrapper, and not a width of `MachineIntType`, whose values are the
// integers and admit arithmetic a boolean's two do not.
struct MachineBoolType {
  auto operator==(const MachineBoolType&) const -> bool = default;
};

// The widths a machine scalar comes in. Machine data is what crosses to a
// target on the target's own terms -- a foreign call's by-value argument, a
// table the runtime reads as raw storage -- so the widths are the ones a C
// type system names outright, and the two-word integer C's `__int128` and
// Rust's `u128` are, which a body over a value's words takes a word's product
// and a two-word quotient in.
enum class MachineIntWidth : std::uint8_t { k8, k16, k32, k64, k128 };

// The width as a number. A target names the type it has for each width rather
// than spelling one from a count, so this is for a reader of the width and not
// for composing a type name.
[[nodiscard]] auto BitsOf(MachineIntWidth width) -> std::uint32_t;

// A primitive machine integer (the generic-language `iN` / `uN`, C `intN_t`):
// a fixed-width 2-state scalar, distinct from the SV `IntegralType`.
// It is plain machine data, not a simulation value, and lowers to a raw target
// integer rather than a value wrapper -- a scope's time precision power
// (LRM 3.14.2), a foreign call's by-value integer argument.
struct MachineIntType {
  MachineIntWidth width;
  Signedness signedness;

  auto operator==(const MachineIntType&) const -> bool = default;
};

// A primitive machine float (the generic-language `fN`, C `float` / `double`):
// plain machine data, what crosses a foreign boundary or a runtime entry as a
// raw target float. Distinct from the SV `RealType` for the reason a machine
// integer is distinct from an integral value: a real is a value of the design,
// carrying the language's own operators and conversions (LRM 11.4.3 `**`, the
// rounding of LRM 6.12.1) and held in a variable's cell, and machine data is
// neither.
struct MachineFloatType {
  support::FloatWidth width;

  auto operator==(const MachineFloatType&) const -> bool = default;
};

// A fixed-size contiguous aggregate (the generic-language `[T; N]`, C++
// `std::array<T, N>`) holding each of its elements as its own: the entries of a
// table the runtime reads, or the list of values an entry is handed. Its
// element is of any type -- a machine scalar, a runtime-library record, a
// string, an execution -- while the array is no value of the design, which is
// what sets it apart from `UnpackedArrayType`.
struct MachineArrayType {
  TypeId element;
  std::uint32_t size;

  auto operator==(const MachineArrayType&) const -> bool = default;
};

// A read-only view of a run of plain machine data that something else owns
// (Rust `&[T]`, C++ `std::span<const T>`): which entries, and how many. It is
// made from a machine array, whose type says how many there are, so a view
// and the entries it counts cannot disagree. A table a runtime record names is
// one, and every target lays one out as the runtime lays out its own view.
struct MachineSpanType {
  TypeId element;

  auto operator==(const MachineSpanType&) const -> bool = default;
};

// A pointer to code (the generic-language `fn(A, B) -> R`, C++ `R (*)(A, B)`).
// It completes the machine family on the callable axis: the machine scalars are
// plain data, the machine array is an aggregate of values, the machine span a
// view of one, and this is the plain code address. Distinct from
// a callable declaration, which is a named body this unit owns and calls by
// name; this is the type an address has when code is a value -- held in a
// table, handed to a runtime that calls back through it.
struct MachineFunctionType {
  std::vector<TypeId> params;
  TypeId result;

  auto operator==(const MachineFunctionType&) const -> bool = default;
};

// An SV floating-point value (LRM 6.12), laid out as the IEEE 754 value of its
// width, whose arithmetic and comparisons are the IEEE ones.
struct RealType {
  support::FloatWidth width;

  auto operator==(const RealType&) const -> bool = default;
};

struct VoidType {
  auto operator==(const VoidType&) const -> bool = default;
};

// The type of an instance of a class some compilation unit declares -- a module
// instance, a generate scope, an interface, or a SystemVerilog class --
// named by the class's identity in this unit's registry, one per class
// whichever unit defines it. Reaching a member is a separate act from naming
// the type.
struct ObjectType {
  ClassId of;

  auto operator==(const ObjectType&) const -> bool = default;
};

// A type the runtime library declares, named by its declaration and the
// arguments the language gives it. MIR makes, takes apart and lays out no
// value of one: a value is built and reached through the library's calls, and
// whatever MIR asks of one -- whether a temporary may stand in for it, how
// large a frame holding one is, whether it is storage reached where it lies --
// it reads off the declaration, which states it once for every layer.
using LibraryType = support::LibraryType<TypeId>;

// The call protocol of a coroutine callable: invoking it yields a coroutine the
// site must await or spawn, and awaiting it produces a value of `payload` --
// the completion payload. A task's is the product of its return value and its
// output values, a product at every count including none (LRM 13.5); an
// execution that completes with nothing, as a process does, has `Void`. A fork
// branch (LRM 9.3.2) is a closure whose result type is this. What an execution
// completes with lands in storage of its own that its awaiter is handed, never
// in the frame that made it, so `payload` is never boxed, whatever its size.
// The scheduler holds a single coroutine-handle type regardless of `payload`.
struct CoroutineType {
  TypeId payload;

  auto operator==(const CoroutineType&) const -> bool = default;
};

// A structure, a union or a tagged union the source declared (LRM 7.2, 7.3), as
// clang's record type names its record declaration and rustc's ADT type its
// definition: two declarations with the same members are two types (LRM
// 6.22.1). The type is the declaration; which aggregate it is and its members'
// types are the declaration's. A structure's members each hold storage of their
// own; an untagged union's are views of one storage of bits, read and written
// through any member (LRM 7.3); a tagged union's overlay one storage, with the
// position of the member it holds observable as its tag (LRM 7.3.2, 11.9), and
// a `void` member carries the tuple of no
// components. A member is reached by position. A value of one is a value:
// reference semantics come from the wrapper around it, never from the type.
struct RecordType {
  // Where the declaration sits in the unit's record registry, whichever unit
  // defines it.
  RecordId declaration;

  auto operator==(const RecordType&) const -> bool = default;
};

// The type of a closure value: an anonymous concrete callable value, named by
// its unit-wide identity; the unit's closure registry resolves the id to the
// declaration (its capture fields and one invoke body). Distinct per closure
// site, so two closures of the same signature but different captures are
// different types. Callable directly: a call resolves its signature from the
// declaration's invoke. A separate category from `RecordType`: a closure has an
// invoke body, and a record is a value with none.
struct ClosureType {
  ClosureId closure_id;

  auto operator==(const ClosureType&) const -> bool = default;
};

// A closure whose type is not known where it is called: the generic-language
// `dyn` callable of a signature, `dyn FnMut(A, B) -> R`. What a library
// compiled before the program holds a closure as, behind a box it owns or a
// borrow, and calls without knowing its captures. Its parameters and its
// result are machine types, since the library knows no other. Its kind is the
// trait the erased closure is known to serve, as the principal trait of a
// rustc `dyn` type is part of that type: what the closure's body does to the
// closure, so a holder asking a kind reads whether it is served off the type.
// How long the holder keeps the closure is the holder's to state, as a Rust
// callee states it on its parameter. A closure is made one by a cast of the
// box or the borrow it is held through.
struct ErasedCallableType {
  support::ClosureKind kind;
  std::vector<TypeId> params;
  TypeId result;

  auto operator==(const ErasedCallableType&) const -> bool = default;
};

enum class PointerOwnership {
  kUnique,
  kShared,
  kBorrowed,
};

// One level of indirection on two orthogonal axes: `ownership` is the lifetime
// discipline (`kUnique` / `kShared` own the pointee as `unique_ptr<T>` /
// `shared_ptr<T>`; `kBorrowed` owns nothing and only refers as `T*`), and
// `mutability` is the write capability the handle grants -- a read-only borrow
// renders `const T*`, the immutable-receiver (`&self`) case. The two axes are
// independent: ownership says who frees, mutability says who may write.
struct PointerType {
  TypeId pointee;
  PointerOwnership ownership;
  // A pointer reaches storage the holder may write unless the declaration that
  // built it says otherwise, so read-only is the case that has to be stated.
  support::Mutability mutability = support::Mutability::kMutable;

  auto operator==(const PointerType&) const -> bool = default;
};

// A reference: another name for an object that exists elsewhere, bound once
// and never null, as `&T` in Rust and `T&` in C++. Unlike a borrowed pointer it
// cannot be rebound or tested, so holding one says only that its referent is
// reached without being copied; `mutability` says whether it may be written
// through. A whole-value operation takes its operands this way, as Rust's
// `PartialEq::eq(&self, other: &Self)` does, so that a value is read where it
// lies rather than copied in to be asked about.
struct ReferenceType {
  TypeId referent;
  support::Mutability mutability;

  auto operator==(const ReferenceType&) const -> bool = default;
};

// A managed reference (LRM 8.3 class handle): a traced edge to a
// garbage-collected object on the managed heap. It is not a `PointerType` --
// its target's lifetime is governed by reachability, not by RAII ownership, so
// the tracing collector follows it as an edge. Null is a legal value, identity
// is comparable, copies are shallow, and the target is retained while
// reachable. The pointee is the reference's static view at the program point
// holding it -- what may be reached through it there -- and says nothing about
// how a target realizes the reference, which is why one cell reached under two
// views is ordinary rather than a conflict.
struct ManagedRefType {
  TypeId pointee;

  auto operator==(const ManagedRefType&) const -> bool = default;
};

// A reference that owns nothing: the address of an object that lives for its
// own reasons, or null, as C's `T*` and Rust's `*const T` are. It is a value of
// the simulation all the same -- a variable holds one in a cell, it defaults to
// null, it is printed and compared by identity -- which is what separates it
// from a `PointerType`, a quantity of the machine no variable is declared as.
// SystemVerilog has two: a `chandle` (LRM 6.14), whose pointee is `void`
// because the simulation never reaches through it, and a virtual interface
// (LRM 25.9), whose pointee is the object of the interface its type names and
// which an access reaches through, the instance living as long as the
// simulation does. A `null` that meets no handle is held as a chandle is.
struct UnmanagedRefType {
  TypeId pointee;

  auto operator==(const UnmanagedRefType&) const -> bool = default;
};

// A heterogeneous fixed product identified by its components (the Rust / Python
// tuple, C++ `std::tuple`), where a structure's `RecordType` is the one
// identified by its declaration. A lowering composes one for itself -- the
// `(key, value)` pair an associative literal is a sequence of, a call's
// completion -- so two with the same components are one type.
//
// The tuple of no components has exactly one value, so it is the type of a
// value carrying no information, as Rust's `()` is. SystemVerilog reaches it
// through a tagged union's `void` member (LRM 7.3.2), the one position where
// `void` names a data type: a member is a value slot, which `VoidType`, the
// absence of a type, cannot fill.
struct TupleType {
  std::vector<TypeId> elements;

  auto operator==(const TupleType&) const -> bool = default;
};

// A type one MIR compilation unit names, and the vocabulary for asking what it
// is. The alternatives are a closed set, consumed by visiting them: a visitor
// that names each one rather than defaulting is what makes an alternative added
// here fail to compile until every consumer says what the new one means.
//
// A question belongs to the type when its answer spans several alternatives or
// states a rule over them. Testing for one alternative, or reaching into it,
// stays at the call site; a question about how a later stage will treat a type
// belongs to that stage.
class Type {
 private:
  using Data = std::variant<
      IntegralType, EnumType, UnpackedArrayType, MachineCStringType,
      MachineBoolType, MachineIntType, MachineFloatType, MachineArrayType,
      MachineSpanType, MachineFunctionType, RealType, VoidType, ObjectType,
      LibraryType, CoroutineType, PointerType, ReferenceType, ManagedRefType,
      UnmanagedRefType, TupleType, RecordType, ClosureType, ErasedCallableType>;

 public:
  explicit Type(Data data) : data_(std::move(data)) {
  }

  // True for any type whose value is a single vector of bits: an integral
  // type, or an enumeration through its base. A site that treats the type as
  // its integral representation asks this; one that must tell them apart
  // matches on the alternatives directly.
  [[nodiscard]] auto IsIntegral() const -> bool;

  // The integral type a value of this type is, an enumeration's being its
  // base. A type that is not integral has none and is a caller error, never a
  // width guess.
  [[nodiscard]] auto Integral() const -> const IntegralType&;

  // True for a type the library declares by `decl`, whatever its arguments.
  [[nodiscard]] auto IsDeclaredBy(support::LibraryDecl decl) const -> bool;

  // The declaration of the library class a value of this type is an object
  // of, where it is one rather than a class some unit declares or no
  // object at all.
  [[nodiscard]] auto LibraryClassOf() const
      -> std::optional<support::LibraryDecl>;

  // Whether a call may make a value of this type the receiver of `entry`, as
  // the declaration of a type the library declares states.
  [[nodiscard]] auto Defines(support::BuiltinFn entry) const -> bool;

  // What a drive of the storage of this type acquires, where it is a net's,
  // which takes a value only through a driver (LRM 6.5); nothing for storage
  // written any other way.
  [[nodiscard]] auto Driving() const -> std::optional<support::NetDriving>;

  // Whether a value of this type is a reference the library declares to
  // storage somebody else keeps (LRM 13.5.2), reached through operations of
  // its own.
  [[nodiscard]] auto Borrows() const -> bool;

  // Whether a reference built over storage of this type names the value the
  // storage holds rather than the storage itself, as its declaration states: a
  // variable's cell, or a net.
  [[nodiscard]] auto LentAsItsValue() const -> bool;

  // Whether a value of this type is a wait a stop is handed: the object of
  // its own class that the construct a body stops at builds (LRM 9.4).
  [[nodiscard]] auto IsAWait() const -> bool;

  // Whether a value of this type refers to something without keeping it
  // alive, so that it may not outlive it, as clang's
  // `isReferenceOrPointerLikeType` says of a C++ type: a reference, a borrowed
  // pointer, a machine string or span, or a value of a type the library
  // declares to be a pointer.
  [[nodiscard]] auto IsReferenceOrPointerLike() const -> bool;

  // Whether a value of this type names storage kept elsewhere -- the run's own
  // state, a table it keeps, an object of a library class -- as the
  // declaration of a type the library declares states, so that it owns none
  // of what it names and ending it ends none of it.
  [[nodiscard]] auto NamesStorageElsewhere() const -> bool;

  // What a dereference through a value of this type reaches, as its
  // declaration states, and nothing for a type no declaration states one of.
  [[nodiscard]] auto DereferenceReaches() const
      -> std::optional<support::DereferenceReaches>;

  // Whether a dereference reaches the storage a value of this type stands for.
  [[nodiscard]] auto DereferencesToStorage() const -> bool;

  // Whether a dereference reaches the part a write in progress lands on.
  [[nodiscard]] auto DereferencesToLanding() const -> bool;

  // Whether a dereference reaches the object a write into its properties
  // writes.
  [[nodiscard]] auto DereferencesToWrittenObject() const -> bool;

  // Whether a dereference takes what it opens, of this type, as the storage
  // itself rather than as a value it reads. A dereference reads its pointer, as
  // clang reads the operand of builtin `*p`, except where the pointer owns what
  // it reaches, which is entered as an object, as C++ `*unique_ptr` enters
  // `operator*` on it, and where it is a write in progress or a place
  // designated within one, whose own end reports what was written.
  [[nodiscard]] auto DereferenceTakesStorage() const -> bool;

  // The type of the value the storage this type stands for holds, as its
  // declaration's value parameter names it: nothing for a type naming none,
  // and a caller's error for the second where it names none.
  [[nodiscard]] auto FindValueType() const -> std::optional<TypeId>;
  [[nodiscard]] auto ValueType() const -> TypeId;

  // True for storage that has no value to read and is only ever reached
  // through where it lies: an observable cell, a net's resolved cell, an
  // object, an event, a history, an attempt record. A place of one stands as
  // itself wherever it is handed on, since there is nothing to read out of it.
  [[nodiscard]] auto IsAddressOnly() const -> bool;

  // True for a pointer that owns what it reaches. One is an object with an
  // owner's duties, so `*owner` reaches the pointee through the owner itself,
  // as C++ `*unique_ptr` enters `operator*` on it rather than reading it as
  // builtin `*p` reads a pointer.
  [[nodiscard]] auto OwnsPointee() const -> bool;

  // True for a value built of other values or represented by the library --
  // an array of any kind, a structure, a union, a string, a class handle -- as
  // opposed to an integral value, a real, a machine quantity or an address
  // whose value is the address, which whoever holds it holds as one quantity
  // entire.
  //
  // Narrower than being a domain the runtime realizes values of, which a
  // reference owning nothing also is: its value is the address it carries, and
  // the address is in the holder's own hands.
  [[nodiscard]] auto IsAggregateOrLibraryValue() const -> bool;

  // True for a value whose bits lie contiguously (LRM 7.4.1), so a write into
  // some of them lands on those bits where they lie, at the cost of those bits,
  // rather than writing the whole they are part of.
  [[nodiscard]] auto BitsAreWrittenInPlace() const -> bool;

  // The type of the elements this one holds a sequence of, or nothing where it
  // holds none: the unpacked array (LRM 7.4), the dynamic array (7.5), the
  // associative array (7.8) and the queue (7.10). Narrower than holding
  // values: a machine array and a machine span hold a sequence of them and are
  // still not containers, being shapes a lowering builds rather than types a
  // declaration named, and the library's sequence of the objects one
  // declaration stands for is no data type (LRM 6.2).
  [[nodiscard]] auto ContainerElementType() const -> std::optional<TypeId>;

  // True for a container the library declares, whose declaration names its
  // element type among its arguments (LRM 7.5, 7.8, 7.10): every container but
  // the fixed-size unpacked array, which MIR lays out.
  [[nodiscard]] auto IsLibraryContainer() const -> bool;

  // True for a run-time-sized array, a dynamic array or a queue (LRM 7.5,
  // 7.10): such a container whose elements are reached by position, as opposed
  // to an associative array, whose elements are reached by an index of a type
  // of its own.
  [[nodiscard]] auto IsRunTimeSizedArray() const -> bool;

  // The type an associative array is indexed by (LRM 7.8), and nothing for a
  // type whose elements are reached by position.
  [[nodiscard]] auto IndexType() const -> std::optional<TypeId>;

  template <typename T>
  [[nodiscard]] auto Is() const -> bool {
    return std::holds_alternative<T>(data_);
  }

  // Null where the type is a different alternative, for a caller whose next
  // step depends on which one it met.
  template <typename T>
  [[nodiscard]] auto As() const -> const T* {
    return std::get_if<T>(&data_);
  }

  // For a caller that has already established which alternative this is, so
  // meeting another one is that caller's own invariant broken.
  template <typename T>
  [[nodiscard]] auto Get() const -> const T& {
    const T* arm = std::get_if<T>(&data_);
    if (arm == nullptr) {
      throw InternalError(
          "mir::Type::Get: type is not the alternative asked for");
    }
    return *arm;
  }

  template <typename Visitor>
  auto Visit(Visitor&& visitor) const -> decltype(auto) {
    return std::visit(std::forward<Visitor>(visitor), data_);
  }

  auto operator==(const Type&) const -> bool = default;

  // How a pool spreads the types it holds. It reads the type's alternative and
  // the identities that alternative names rather than walking a member list,
  // because equality decides the answer and a hash only has to separate the
  // types one unit actually holds.
  struct Hash {
    auto operator()(const Type& type) const -> std::size_t;
  };

 private:
  Data data_;
};

// The types one compilation unit names. Interning canonicalizes: within one
// unit a semantic type maps to one `TypeId`, so equal types share an id and a
// `TypeId` comparison is a semantic-type comparison. A class type reaches
// itself through its own declaration identity, which is what lets a recursive
// type graph be built out of complete requests alone.
using TypePool = base::Interner<Type, TypeId, Type::Hash>;

// Whether `type` is a data type of the program (LRM 6.2): what a variable
// declaration names, whose data object is value storage (LRM 6.5) and answers
// every operation a value of the program does -- its default, `==`, `===`,
// whether two are the same bits, whether it holds an unknown. A tuple is one
// exactly where every component is, as rustc's `tuple_impls!` gives a tuple
// `PartialEq` where every component has it, so the tuple of no components is
// one. Everything a lowering builds to carry such a value, reach it, or run
// the program around it is not.
[[nodiscard]] auto IsDataType(const TypePool& types, TypeId type) -> bool;

// Whether a temporary can hold a value of `type` and stand in its place, and
// whether it is then read out as a copy or moved out, as rustc's builder
// consumes a place by `Operand::Copy` where its type is `Copy` and by
// `Operand::Move` otherwise.
[[nodiscard]] auto ValueMovability(const TypePool& types, TypeId type)
    -> support::Movability;

// The kinds of type whose operations are built from their parts for each unit
// using one: a fixed-size unpacked array, which the language identifies by its
// element and its range rather than by a declaration (LRM 6.22.1 f), and a
// tuple, which is identified by its components, so no declaration states them
// once for every unit, as a structure's and a union's does.
enum class StructuralOperationsType : std::uint8_t { kFixedArray, kTuple };

// Which of those kinds `type` is, and nothing for every other type.
[[nodiscard]] auto StructuralOperationsTypeOf(const Type& type)
    -> std::optional<StructuralOperationsType>;

// What the body of an operation of a type no declaration states it for is built
// from: the parts of a value no declaration states operations for, or the
// default of a data type, which code holding an array asks for by the element
// type alone (LRM 7.4.5), every operation of a run-time-sized container (LRM
// 7.5, 7.8, 7.10), built over the core the library keeps its elements in, and
// an operator on an integral value wider than a machine operates on at once,
// built over its words.
enum class TypeOperationKind : std::uint8_t {
  kStructural,
  kDefault,
  kContainer,
  kExpandedIntegral
};

// Whether `type` is an integral type wider than the widest integer a machine
// operates on as a value of its own, whose operators are bodies built at its
// width, a word at a time, as LLVM's type legalization expands an integer type
// no register holds (`TypeExpandInteger`).
[[nodiscard]] auto IsExpandedIntegral(const TypePool& types, TypeId type)
    -> bool;

// Whether `type` is a run-time-sized container (LRM 7.5, 7.8, 7.10) whose
// operations are bodies built for its type, over the core the library keeps
// its elements in.
[[nodiscard]] auto IsLaidOutContainer(const TypePool& types, TypeId type)
    -> bool;

// Whether a value of `type` is a queue, or an array one of whose elements'
// dimensions is one. Only the variable holding such a value says how many
// elements each queue may hold (LRM 7.10), so storing one drops what does not
// fit and says so (LRM 7.10.5). A structure holds its own members to their
// bounds, so an array of structures has no such dimension.
[[nodiscard]] auto HasQueueDimension(const TypePool& types, TypeId type)
    -> bool;

}  // namespace lyra::mir
