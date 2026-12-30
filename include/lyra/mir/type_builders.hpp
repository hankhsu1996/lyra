#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>

#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::mir {

// Pure builders for the types a lowering synthesizes rather than reads off a
// declaration -- stateless, unlike the lowering passes that call them. One test
// decides what belongs here: whether building the type correctly needs a fact
// its fields do not carry. Where every field comes from what the caller already
// knows, the caller interns the alternative directly; where a width, an
// emptiness, a nesting, or a classification has to be right, that fact lives
// here so it is decided once. How many sites want the type is not the test: an
// alternative whose fields are all the caller's own is spelled at each of them
// and shares nothing.

// `width` bits whose width follows from an operation -- composing,
// replicating, slicing, counting -- rather than from any declared type. It is
// unsigned, and that is the fact this settles: signedness reaches a value from
// the declaration that named it, and nothing declared these, so treating them
// as signed would invent a sign bit the program never wrote. LRM 11.8.1 says
// the same of the composed case it covers. How many states the bits have does
// not follow from the width, so it is passed in.
auto PackedVectorOf(
    const TypePool& types, std::uint64_t width, IntegralStateKind state_kind)
    -> TypeId;

// The type a position is stated in (LRM 7.4.5, 11.5.1), which is the type the
// value library reads a position at: signed and four-state at a width no index
// wraps in, so an index of any width shifts by a declared range, and one
// holding x or z stays unknown through every step.
auto PositionType(const TypePool& types) -> TypeId;

// Whether `id` is that type.
auto IsPositionType(const TypePool& types, TypeId id) -> bool;

// The plain-data aggregate of `size` elements: the type of an aggregate
// literal, which is machine data whatever it is later constructed into. The
// count is narrowed to the width the aggregate carries.
auto MachineArrayOf(const TypePool& types, TypeId element, std::size_t size)
    -> TypeId;

// The containers the library declares (LRM 7.5, 7.8, 7.10): a dynamic array of
// `element`, a queue of `element`, and an associative array of `element`
// indexed by `index`. Which argument each type is named with where is its
// declaration's, settled here once.
auto DynamicArrayOf(const TypePool& types, TypeId element) -> TypeId;
auto QueueOf(const TypePool& types, TypeId element) -> TypeId;
auto AssociativeArrayOf(const TypePool& types, TypeId index, TypeId element)
    -> TypeId;

// `container`, an array of any kind, holding elements of `element`: everything
// else it is named with -- a fixed-size array's count, an associative array's
// index type -- kept.
auto WithElementType(const TypePool& types, TypeId container, TypeId element)
    -> TypeId;

// What a declaration standing for several objects covers with `dimensions` of
// its dimensions open (LRM 23.3.2): `element` held in a sequence once per open
// dimension, a multidimensional declaration being a sequence of sequences, and
// `element` itself where none is open; and the one type `sequence` holds.
auto SequenceOf(const TypePool& types, TypeId element, std::size_t dimensions)
    -> TypeId;
auto SequenceElementType(const TypePool& types, TypeId sequence) -> TypeId;

// The type the library declares by `decl`, one taking no arguments, and one
// taking only `value` -- what stands for storage holding it, keeps its samples
// or writes the properties of an object of that class, as a variable's cell, a
// net of either kind, the driver of each, a history of samples and a write
// into an object do (LRM 6.5, 6.6, 6.6.7, 16.9.3, 8.4).
auto LibraryTypeOf(const TypePool& types, support::LibraryDecl decl) -> TypeId;
auto LibraryTypeOf(
    const TypePool& types, support::LibraryDecl decl, TypeId value) -> TypeId;

// The type of the wait the library's entry `maker` builds, the one its caller
// then stops at; a caller's error for an entry building none.
auto WaitBuiltBy(const TypePool& types, support::BuiltinFn maker) -> TypeId;

// A reference the library declares by `decl` to storage holding `value`, bound
// as it is created or held as a member and bound after, which may be written
// through where `mutability` says (LRM 13.5.2, 23.3.3).
auto VariableReferenceTo(
    const TypePool& types, support::LibraryDecl decl, TypeId value,
    support::Mutability mutability) -> TypeId;

// What a write opened on `storage` reports to (LRM 11.5.1): storage an owner
// keeps over values, and a reference to such storage however it is held, is
// written through a reference that may write it; the one driver of a net
// through that driver itself.
auto WriteSinkOf(const TypePool& types, TypeId storage) -> TypeId;

// A write in progress reporting to `sink`, and a place designated within one,
// holding a value of `part`.
auto OpenWriteTo(const TypePool& types, TypeId sink) -> TypeId;
auto DesignationWithin(const TypePool& types, TypeId sink, TypeId part)
    -> TypeId;

// A code address with its prototype erased: no parameters and no result, which
// names an address and says nothing about calling it. This is the type a table
// of entries with differing prototypes holds, and the one every side of such a
// table spells, so erasing and restoring cannot drift apart.
auto ErasedFunction(const TypePool& types) -> TypeId;

// Whether `id` is that type. Answered against the builder above rather than by
// restating the shape, so a consumer recognizing an erased entry and a producer
// making one cannot describe it differently.
auto IsErasedFunction(const TypePool& types, TypeId id) -> bool;

// An address with its referent erased: it says where something is and nothing
// about what is there. The peer of the entry above and spelled once for the
// same reason -- it is what both sides of a boundary that carries addresses
// without types write, so what one side erases and the other reads back cannot
// drift apart. Reading it as something takes a conversion, which is the step
// that says what was assumed. `mutability` says whether what is there may be
// written through it, which holds whatever it is.
auto ErasedPointer(const TypePool& types, support::Mutability mutability)
    -> TypeId;

// An address of `pointee` owning nothing, through which it is read, or also
// written where `mutability` says, as Rust's `&T` and `&mut T` are.
auto BorrowedPointerTo(
    const TypePool& types, TypeId pointee, support::Mutability mutability)
    -> TypeId;

// A box of `value`: a pointer uniquely owning storage of dynamic duration
// holding one, as Rust's `Box` is.
auto BoxOf(const TypePool& types, TypeId value) -> TypeId;

// What a new-expression yielding `owner` allocates: the pointee of a uniquely
// owning pointer, or the object a class handle refers to. Nothing for a type no
// new-expression yields.
auto AllocatedType(const TypePool& types, TypeId owner)
    -> std::optional<TypeId>;

// The machine function type `code` has, named as code: every parameter it
// takes, its receiver among them, and what it results in.
auto FunctionTypeOf(const TypePool& types, const CallableCode& code) -> TypeId;

// A pointer to the root every object is: how the library hands an object over
// to a body it enters, whatever class the object is of.
auto ObjectRootPointer(const TypePool& types) -> TypeId;

// A handle to an object of whatever class, as the library holds one: a share
// of the root every object is.
auto ObjectRootHandle(const TypePool& types) -> TypeId;

// A pointer to an instance of the design hierarchy, whichever scope it
// realizes, as the library and the code a unit compiles hand one over.
auto ScopePointer(const TypePool& types) -> TypeId;

// A box of an instance of the design hierarchy, whichever scope it realizes:
// what the code making an object of one unit hands to whoever asked for it,
// which knows no class of that unit.
auto ScopeBox(const TypePool& types) -> TypeId;

// A pointer to a class of the design applied to the instances its parts belong
// to, as the run made it (LRM 6.22, 8.25).
auto RunTimeClassPointer(const TypePool& types) -> TypeId;

// The address of the table a constructor of the design hierarchy is handed,
// through which it is only read.
auto ConstructionTablePointer(const TypePool& types) -> TypeId;

// Where each of `pieces` pieces of text a bind directive wrote into one object
// (LRM 23.11) lies, the address of the library's record for each, in order;
// and what the object holds of it, which only reads it.
auto SuppliedPositionsType(const TypePool& types, std::size_t pieces) -> TypeId;
auto SuppliedPositionsPointerType(const TypePool& types, std::size_t pieces)
    -> TypeId;

// The observable-cell type for a variable of `value_type`: a variable of a
// data type is value storage (LRM 6.5) and so an observable cell, whose writes
// fire subscribers and whose value is reached through the cell; any other type
// is its own storage and passes through unwrapped.
auto ObservableCellOf(const TypePool& types, TypeId value_type) -> TypeId;

}  // namespace lyra::mir
