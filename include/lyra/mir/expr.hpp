#pragma once

#include <compare>
#include <cstdint>
#include <optional>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/component_index.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/block_id.hpp"
#include "lyra/mir/bring_up_entry.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/closure.hpp"
#include "lyra/mir/closure_id.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/local_ref.hpp"
#include "lyra/mir/object_of_body.hpp"
#include "lyra/mir/static_data_id.hpp"
#include "lyra/mir/static_property_id.hpp"
#include "lyra/mir/static_variable_id.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/unary_op.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/value_operation.hpp"

namespace lyra::mir {

struct BuiltinMirTypes;

struct StringLiteral {
  std::string value;
};

// The null of its type, which the type alone decides: a class handle naming no
// object (LRM 8.4), a reference owning nothing (LRM 6.14, 25.9), or a pointer.
// Distinct from a zero integral value, and from a construction taking nothing,
// which C++ rejects for a pointer (`T*()`).
struct NullLiteral {};

// A machine-boolean literal: a plain scalar, not a simulation value. It is what
// a runtime entry's signature takes where it wants a plain two-valued flag
// rather than an SV-typed value.
struct MachineBoolLiteral {
  bool value;
};

// A machine-integer literal: a plain scalar, not a simulation value. It is what
// a runtime entry's signature takes where it wants a machine scalar (a bit
// width, an element count) rather than an SV-typed value, so no runtime value
// is ever built for it. Its type says whether the 64 bits are signed, which
// decides the number a wider type holds.
struct MachineIntLiteral {
  std::int64_t value;
};

// A floating-point literal, as clang's `FloatingLiteral` is: typed at a
// machine float or at a real (LRM 6.12), each the IEEE 754 value of its width,
// so its type carries the precision it is read back at and whether it is a
// value of the design, and the literal states neither.
struct FloatingLiteral {
  double value;
};

struct UnaryExpr {
  UnaryOp op;
  ExprId operand;
};

// The operand read as the type this expression has. A cast sits between two
// types and carries both already: the operand's own type is what the value
// comes from, `Expr::type` is what it goes to. That pair is the whole
// statement, so nothing beside it names which cast this is -- a consumer that
// has to tell them apart reads the two types, which is type dispatch and
// belongs where a target answers every other question about a type.
//
// What reaches here moves no simulation value between representations, so
// every target writes it in its own conversion syntax. A destination whose
// representation differs is a reshape, which is a library call that lands at
// that type on its own; and so is asking whether a handle's object is of a
// class, which only the object answers. So the pairs that arrive are a value
// read as the machine boolean a condition tests (LRM 12.4); a machine integer
// at another; a pointer at another pointee, and a code address at the
// signature its definition was generated with; a class handle as one of
// another class, the same object whatever class it is seen as (LRM 8.15,
// 8.26.5); an integral value at a type laying it out alike, an enumeration's
// and its base's; a real as the machine float of its width, and a reference
// owning nothing as the pointer it holds, and back, each the same bits (LRM
// 6.12, 6.14); a reference at the same referent read-only; and a reference
// held as a member, or a driven variable, read as the reference it holds. The
// verification refuses every other.
struct CastExpr {
  ExprId operand;
};

struct BinaryExpr {
  BinaryOp op;
  ExprId lhs;
  ExprId rhs;
};

struct ConditionalExpr {
  ExprId condition;
  ExprId then_value;
  ExprId else_value;
};

// A sequence of statements followed by the value the whole yields. It is the
// one node that puts a statement sequence in value position, which is how an
// evaluation of several steps stands where only an expression may: the steps
// run in order, where the expression is written, and the last one names what it
// evaluates to. Every statement form becomes value-producing by standing inside
// one, so this is the only node that lifts statements into value position.
//
// `value` names an expression of `scope`, and is always present: a sequence of
// steps that settles no value is a statement, which is what a block statement
// over the same scope says.
//
// It sequences and nothing else. It is not a callable boundary, so a local
// declared among the steps belongs to the enclosing body and a reference out of
// them needs no capture -- the whole difference from a callable value that
// happens to be invoked at once. And it has no control-flow effect, so the
// steps do not return: a construct whose answer depends on a test states that
// answer as a value the steps settle, never as an exit from the middle. Every
// consumer may therefore run the steps and take the value with no question of
// control leaving from among them. Each statement is a full-expression of its
// own and ends what it makes, as each statement of a C++ statement-expression
// does, so a value a later step uses is a local one of them declares.
struct BlockExpr {
  BlockId scope;
  ExprId value;
};

// A write, which yields nothing: its type is `void`, as an assignment's is in
// Rust's MIR. Where the source reads the value of an assignment, the lowering
// binds what the write stores and reads that binding (LRM 11.3.6), so no
// consumer works out what a write yields.
//
// `value` is already typed to match `target`. An assignment operator (LRM
// 11.4.1) is the operator applied to what the target held and then the write
// an assignment of the target makes, which the lowering states as those two
// steps.
//
// `target` is a place -- a variable, a dereference, or a field step on a place
// -- and the write stores into it. What settles that a write is meant is this
// position, not what the target is. A target is never several places: a source
// language's write to a join of them reaches this layer as a held value and one
// write per place.
struct AssignExpr {
  ExprId target;
  ExprId value;
};

// A callable this unit declares, named by its declaration whoever declares it,
// as clang's `DeclRefExpr` names one `FunctionDecl` and rustc's `FnDef` one
// `DefId`: a method, static method, process or lifecycle body of a class, a
// class's constructor, a closure's body, a record's operation, a subroutine of
// a unit's namespace, a DPI-C import. One of another unit's is declared in this
// unit's table too, with what that unit published, and is spelled from that.
//
// The unit records who declares the callable, which is the declaring class and
// not the receiver's class where a method is inherited from a base. A backend
// reads the callable's name and signature from its declaration rather than
// deriving them from the receiver's type.
//
// This target is a concrete direct callable identity; a virtual call site does
// not name a `CallableTarget`; virtual dispatch is a separate reference form --
// a logical dispatch slot -- that a receiver and slot together identify.
//
// A closure's body is entered on what its receiver parameter states: the
// closure itself where the body borrows it, and the closure's box where the
// body takes it over -- a body started as a coroutine, which outlives the call
// and ends the box when it ends.
struct CallableTarget {
  CallableId callable;

  auto operator<=>(const CallableTarget&) const
      -> std::strong_ordering = default;
};

// Identity of a body another unit's namespace publishes for bringing its cells
// up. The source declares neither of them, so neither can be named (LRM
// 5.6.1); the two ends agree on which is meant by which of them it is, so this
// is its own identity space rather than a name in the unit's. Making one of a
// unit's objects is never called this way: which body is made at an
// instantiation is decided where the program is assembled, so a construction
// reads the entry off the table it was handed.
struct ExternalBringUpTarget {
  std::string unit_name;
  BringUpEntry entry;

  auto operator==(const ExternalBringUpTarget&) const -> bool = default;
};

// An operation of a type no declaration states it for, named by the type, the
// operation and the types it is instantiated at: an operation of a fixed-size
// unpacked array (LRM 7.4.2), a tuple or a run-time-sized container, or a data
// type's default (LRM 7.4.5). The arguments are what the body takes or answers
// that the type does not fix -- the array a container is built out of, the
// array a run of its elements is read as -- so each instantiation is a body of
// its own, as rustc's `Instance` is a definition at its generic arguments. MIR
// holds no body for it: each unit using one has it built once something below
// MIR finds the use, from this and nothing else.
struct TypeOperationTarget {
  TypeId type;
  support::ValueOperation answers;
  std::vector<TypeId> arguments = {};

  auto operator<=>(const TypeOperationTarget&) const
      -> std::strong_ordering = default;
};

// Identity of a class field at an access site: the class that declares the
// field, and the slot that class gave it. Owner is the declaring class, not the
// receiver's class; the two coincide when the receiver's class declares the
// field itself and diverge when the field is inherited from a base (LRM 8.14).
// A class another unit defines is declared here with what it published, whose
// properties are the first of its fields in the order it published them, so
// the slot is the same coordinate whichever unit defines the class.
struct ClassFieldTarget {
  ClassId owner;
  FieldId slot;

  auto operator==(const ClassFieldTarget&) const -> bool = default;
};

// Identity of a captured binding, which the closure declaration holds as a
// field like any other storage a declaration declares.
struct ClosureFieldTarget {
  ClosureId owner;
  FieldId slot;

  auto operator==(const ClosureFieldTarget&) const -> bool = default;
};

// A component of a product -- a struct's member, a tuple's component -- or a
// member of a union or a tagged union, by its declaration-order position (LRM
// 7.2, 7.3). Neither has an arena naming its parts: where each lies is the
// type's layout, which the receiver's type states, as rustc projects a field of
// a struct or a union by its index alone.
struct ComponentFieldTarget {
  base::ComponentIndex position;

  auto operator==(const ComponentFieldTarget&) const -> bool = default;
};

// A member of a tagged union as the source selects it (LRM 7.3.2). The member
// is there only while the tag names it, so the access checks that first and
// raises the design's error where it does not (LRM 11.9), as C++'s
// `std::get` checks the alternative it is asked for and GNAT's selected
// component of a variant carries its discriminant check. The check is the
// access's own and runs once every operand of the access has, so it is stated
// where the evaluation order is made explicit, which leaves the component step
// in its place; no later layer meets this. A member a pattern or an operation
// on the whole value reaches behind its own test of the tag is the component
// step from the start, as rustc's downcast after a match checks nothing.
struct TagCheckedMemberTarget {
  base::ComponentIndex position;

  auto operator==(const TagCheckedMemberTarget&) const -> bool = default;
};

// The tag a member of a tagged union lying in bits is there under: the
// `tag_bits` most significant bits of the union's bits hold the
// declaration-order position of `member`, above the member itself, which lies
// from the first (LRM 7.3.2).
//
//   typedef union tagged packed { logic [3:0] a; logic [3:0] b; } u_t;
//   u.b    bits [3:0] of `u`, there only while bit 4 of `u` is 1
struct TagInBits {
  std::uint32_t tag_bits = 0;
  base::ComponentIndex member = {};

  auto operator==(const TagInBits&) const -> bool = default;
};

// The tag a member of an unpacked tagged union is there under: the union's
// discriminant, which it keeps beside its members, holds the declaration-order
// position of `member` (LRM 7.3.2).
struct TagInDiscriminant {
  base::ComponentIndex member = {};

  auto operator==(const TagInDiscriminant&) const -> bool = default;
};

// The tag a member of a tagged union is there under, where the union keeps it.
using TagRequirement = std::variant<TagInBits, TagInDiscriminant>;

// Which field a `FieldAccessExpr` reaches. A field an object or a closure
// keeps is stated as the declaration that declares it and the slot that
// declaration gave it, one alternative per declaration kind, because the
// declaration kinds are what the arenas holding field names are keyed by, and
// a name is resolved by reading the arena the access states rather than by
// classifying what the receiver turned out to be.
using FieldRef = std::variant<
    ClassFieldTarget, ClosureFieldTarget, ComponentFieldTarget,
    TagCheckedMemberTarget>;

// The part a call acts on where the call itself fixes it: a component of a
// product or a member of a tagged union, by position, or a property of an
// object, by the class declaring it. A member of a tagged union a write in
// progress designates as the source selects it owes the check a field step
// into it owes, and names it as that step does. A closure's captures are
// reached only from inside the closure, so no call names one.
using CallPart = std::variant<
    base::ComponentIndex, ClassFieldTarget, TagCheckedMemberTarget>;

// The target of a `Direct` call -- the symbol identity. Each alternative is one
// identity space, told apart by the table that resolves the name: the callables
// this unit declares (`CallableTarget`), the closed set of runtime library
// entries (`BuiltinFn`), an operation of a type with no declaration, whose body
// is built below MIR (`TypeOperationTarget`), and the bodies another unit's
// namespace is brought up through (`ExternalBringUpTarget`). Nothing here says
// whether the call dispatches on an object -- that is the callee's receiver --
// and none is recovered from the receiver's runtime type.
using DirectTarget = std::variant<
    CallableTarget, support::BuiltinFn, TypeOperationTarget,
    ExternalBringUpTarget>;

// A direct call whose callee is settled at compile time. The single shape for
// every direct invocation: a user method, a built-in, a subroutine of this
// unit's namespace or of another's, a DPI-C import.
//
// The object the call dispatches on rides here, distinct from user-supplied
// `CallExpr::arguments`, so the call carries exactly the arguments the SV
// source wrote and the receiver is not conflated with them. It is absent for a
// call that dispatches on nothing -- a type-associated method (LRM 8.10), a
// package subroutine (LRM 26.3), a runtime entry the program reaches by name.
// The target says where the code is found and this says what it is applied to,
// so the two vary independently. It is the object itself, as a field access's
// receiver is: one a pointer reaches is dereferenced to it first, so `p->f()`
// is a call on `*p`.
// `part` names the part an entry acts on where that part is fixed by the call
// itself. It rides with the callee rather than among the arguments because the
// part named has a type of its own, so a target with a type system settles the
// part where it settles types -- which is naming the operation, not handing it
// a value. Absent for every entry that names no part.
// `type_arguments` are the types a library entry generic over a type is called
// at, as a C++ call names a template's arguments: the destination of a
// conversion, the type some bits of a value are read or written at. They are
// part of which function is called, and what the call answers with follows
// from them. Empty for every other callee.
struct Direct {
  DirectTarget target;
  std::optional<ExprId> receiver = std::nullopt;
  std::optional<CallPart> part = std::nullopt;
  std::vector<TypeId> type_arguments = {};
};

// A call through a code address the program computed -- the indirect-call
// shape, the dual of `Direct`. `code` evaluates to the address, which is
// machine data like any other, so nothing about which body runs is known where
// the call is written. The entry an export publishes reaches its
// implementation this way (LRM 35.5.4), the address having been resolved by
// name.
struct Indirect {
  ExprId code;
};

// A virtually-dispatched call: the receiver -- the object, as a direct call's
// is -- is evaluated once and then the body the object's class gives the
// behavior `slot` runs (LRM 8.20). A behavior an interface introduces is
// one too, which the object's class answers for that interface (LRM
// 8.26.5); where that body is found is the realization's, as clang's one
// member call becomes a table load only in code generation. The receiver rides
// here, distinct from user-supplied `CallExpr::arguments`, so the call carries
// exactly the arguments the SV source wrote and the receiver is not conflated
// with them.
struct Virtual {
  ExprId receiver;
  VirtualSlot slot;
};

// Builds a value of the call's result type from the positional arguments --
// the library type's own way of coming into existence, which each type has
// exactly one of, so naming the type names the entry (Python's `T(args)`,
// Rust's `T::new(args)`). A value that is instead its own parts is a
// value-build primitive and never reaches here, and a value whose type has
// more than one way to be built names which one through `Direct`.
struct Construct {};

// One call site's invocation semantics. The arm is a property of the call
// node, independent of the callee's own dispatch-family membership: a
// super-qualified call to a virtual-family method carries `Direct` because
// the source demands the base implementation regardless of the receiver's
// dynamic type, while a plain unqualified call to the same method carries
// `Virtual`. A backend reads the invocation semantic from the arm and never
// re-derives it from the callee declaration.
using Callee = std::variant<Direct, Indirect, Construct, Virtual>;

struct CallExpr {
  Callee callee;
  std::vector<ExprId> arguments;
};

// Where a placement new-expression's storage comes from: the library entry it
// calls, an allocation function or the reserved placement form, and the
// arguments handed to it.
struct PlacementAllocation {
  support::BuiltinFn allocate;
  std::vector<ExprId> arguments;
};

// Allocates storage for one value of the pointee type and initializes it from
// `initializer`, whose value is formed in that storage rather than handed over
// as an argument: C++'s `new T(init)`, and SV's `new` (LRM 8.7). `Expr::type`
// is what owns the storage from there -- a uniquely owning pointer, or a class
// handle -- and `initializer` has the pointee's type. An object's initializer
// is its construction from its constructor's arguments. The object is first
// created whole, every member of every class of its lineage in existence and
// its own class's tables in place, and its constructor is then entered on it,
// so it is of its own class while every constructor runs (LRM 8.17).
//
// `placement`, where present, is where the storage comes from instead of the
// heap: a placement new-expression, `new (args) T(init)`, which names the
// allocation function it calls and the arguments handed to it, as clang's
// `CXXNewExpr` names its `operator new` and its placement arguments. An
// allocation function is asked for storage of the size and alignment of a
// value of the pointee type, which the backend supplies; the reserved
// placement form is asked for neither and answers where its one argument
// points. The expression owns neither, so it answers a pointer owning nothing,
// and an initializer that raises gives nothing back (no deallocation function
// matches, as in C++).
//
// An object created with no `initializer` exists whole and of its class with
// none of its constructors run, as a JVM `new` answers one before its
// `invokespecial`. Whoever made the expression enters the class's construction
// on what it answers, having first evaluated on the object what that
// construction is handed (LRM 8.7, 13.5.3). Machine data allocated with no
// `initializer` holds no value yet, as C++'s `new T` leaves a scalar or an
// array of scalars and Rust's `Box::new_uninit` leaves any value: storage the
// code writes before it reads, as a local declared with no value is.
struct NewExpr {
  std::optional<ExprId> initializer;
  std::optional<PlacementAllocation> placement = std::nullopt;
};

// Names the place its operand stands for: the object a borrowed pointer or a
// managed handle refers to, or the storage a capability wrapper represents.
// This is place formation rather than an operation -- reading it loads the
// referent, storing into it writes the referent, a descent rooted at it reaches
// part of the referent, and passing it by reference lends the referent.
// The bare operand keeps naming the pointer or the wrapper itself, so rebinding
// one is a store carrying no dereference. `Expr::type` is the referent's type.
// Taking the address of a dereferenced managed handle is how a borrowed pointer
// to a managed object is obtained. A unit as built dereferences a handle
// itself; a legalized unit dereferences only what the library's opening of it
// answers, so no target dereferences a managed handle.
struct DerefExpr {
  ExprId pointer;
};

// Takes the address of a place expression, yielding a borrowed pointer to
// that storage. The dual of `DerefExpr`. `operand` must be an addressable
// place -- a reference to storage, a dereference, or a field step on ordinary
// storage; a value names no storage, and neither does a union's member (LRM
// 13.5.2).
// `Expr::type` is `PointerType{ ownership = kBorrowed, pointee = operand.type
// }`. Over a managed handle the address of the handle's object is not the
// handle, so the address of a dereference is not its operand.
struct AddressOfExpr {
  ExprId operand;
};

// Binds a reference to its operand, as Rust's `&operand` does: `Expr::type` is
// a `ReferenceType` to the operand's type. A place is referred to where it
// lies. A value names no place, so it is held for the reference in storage
// that lasts to the end of the full-expression, as a C++ reference bound to a
// temporary holds it (clang's `MaterializeTemporaryExpr`). Reading through the
// reference is a `DerefExpr` over it.
struct BorrowExpr {
  ExprId operand;
};

// A consuming (transfer) read of a place, rustc's `Operand::Move`: its value
// flows into the enclosing expression together with the place's ownership of
// it, so the place owns nothing afterwards, keeps no object in use, and ends
// with nothing to release. `Expr::type` is the operand's type -- a move changes
// how ownership crosses, not the value. The unit's verification takes it only
// of the whole value a local holds, in the local or in the box it holds, and,
// where a build asks for every check, as that local's last use on every way
// that reaches the local's end, run exactly once there.
// An ordinary read is a copy.
//
// Operand must be a type whose value can be transferred. Alias-style handle
// types carry no ownership to move, so lowering never wraps them here -- a
// move primitive over an alias is a semantic type error.
struct MoveExpr {
  ExprId operand;
};

// The value a place holds, read where it lies: clang's lvalue-to-rvalue
// conversion, rustc's `Operand::Copy`. A place stands in a value position only
// under this node or a move, so where storage is read is stated rather than
// worked out from where a place happens to stand. `Expr::type` is the place's
// type.
struct CopyExpr {
  ExprId place;
};

// The position of the member the tagged union `tagged` holds: rustc's
// `Rvalue::Discriminant`, which its MIR reads before it switches on a variant
// (LRM 11.9). The union is taken as an object an operation is entered on, read
// where it lies when it names storage. Whether it holds a given member is this
// compared with that member's position. `Expr::type` is a machine integer.
struct DiscriminantExpr {
  ExprId tagged;
};

// Field access on an explicit receiver: `receiver.field`. The receiver is the
// object of whichever declaration the field names, or the product or union
// whose component or member it is, as a place; a value a computation makes is
// held for the full-expression, as C++ materializes the base of a member
// access. An object a handle, a pointer, or a write in progress reaches is
// first dereferenced to it, so `p->field` is this node over `*p`, as in rustc's
// MIR, where a field is projected from a place that is itself a dereference. So
// a backend never asks "what is the current receiver?", never asks whether the
// receiver must first be opened, and never derives which arena declares the
// name from what the receiver's type turns out to be.
//
// One node serves reading the field and writing it. Which of the two an
// occurrence is follows from what takes it -- a read reads it, an assignment
// writes it -- exactly as it does in the languages MIR is a peer of, where
// `u.f` is one syntax and its value category settles the rest.
struct FieldAccessExpr {
  ExprId receiver;
  FieldRef field;
};

// The run of bits a select names within a packed value: `receiver[start +: n]`
// where `n` is `Expr::type`'s width and `start` is a position in the
// receiver's own numbering, its least significant bit 0 (LRM 7.4.1, 11.5.1).
// It is a step of the place `receiver` is, as a field access is, and one node
// serves reading the bits and writing them, which follows from what takes it --
// a copy reads it, an assignment writes it -- as a part-select is one syntax in
// the source. A receiver a computation makes is held for the full-expression,
// as a field access's is. A receiver that is a write in progress designating a
// value makes the bits a step of that designation, as an element designated
// within the write is, so a write of them tells the write which bits move. A
// part of a part is this node over this node, so
// a chain of selects names one run of bits and is read or written once. Where
// the bits start is evaluated before the receiver is reached, as a call's
// arguments are before the object it is entered on.
//
// Each step names only what lies inside its own receiver: a position of the run
// outside the receiver reads x, or 0 where the part has no unknown plane, and
// takes no write, and a start that names no position (an x or z index) names
// no bits at all (LRM 11.5.1). A run within a run is held to both.
//
// Where the receiver is the bits of a tagged union -- a packed one, or one
// laid out in an untagged union's storage -- and the run is a member of it,
// `required_tag` is the tag the member is there under, and the access checks
// it as a member access of the union in its own storage does.
struct SliceExpr {
  ExprId receiver;
  ExprId start;
  std::optional<TagInBits> required_tag = std::nullopt;
};

// The element of the machine array `receiver` names at the machine integer
// `index`, as clang's `ArraySubscriptExpr` and rustc THIR's `ExprKind::Index`
// name one: a step of the place `receiver` is, as a field access is, in the
// storage that place lies in. A machine array is the compiler's own -- the
// words a body built for a type reads a value laid out as words through -- so
// the index lies within it by that body's construction and nothing is asked of
// it, as C++ asks nothing of a subscript and rustc's `get_unchecked` nothing
// of a slice. The index is evaluated before the array is reached, as a slice's
// start is.
struct IndexExpr {
  ExprId receiver;
  ExprId index;
};

// A value that is its parts and nothing more, composed from them in order. It
// decomposes into nothing further, which is what makes it a primitive rather
// than a call: no entry is named and no library is asked to do anything.
//
// Which value is composed is `Expr::type`, the way a brace initializer's
// meaning is the type it initializes -- a product from its components, a
// fixed-size unpacked array or a contiguous element list from its elements,
// every one stated, as rustc's aggregate of an array kind and clang's
// `InitListExpr` of an array type state one. Each of those has exactly one way
// to be built, so the type answers completely and nothing chooses. A value that
// has more than one way to come into existence is not this node: a union is
// built by the expression naming its member, and a library type through its own
// constructor with this list among the arguments.
struct CompositeExpr {
  std::vector<ExprId> parts;
};

// A tagged union's value holding the member at `member` as `value`, which a
// tagged union expression names (LRM 7.3.2, 11.9), as rustc's aggregate names
// the variant an enum expression gives, with the tag naming the member.
// `Expr::type` is the tagged union. An untagged union is built as its one
// storage, the member's positions over zero (LRM 7.3).
struct TaggedUnionExpr {
  base::ComponentIndex member;
  ExprId value;
};

// Waiting for an execution to reach its end (LRM 13.3 task enable): the
// execution `execution` evaluates to takes over the thread, and control comes
// back here once it completes, with the value it completed with. `Expr::type`
// is that value, the awaited coroutine's completion payload.
//
// Invariant, shared with `WaitExpr`: it appears only at statement top level --
// as the expression of an `ExprStmt`, or as the right-hand side of the
// local-decl / assignment that binds its completion value -- because SV
// suspends only at statement position (LRM 13.4). It is an expression rather
// than a statement because it yields a value.
struct AwaitExpr {
  ExprId execution;
};

// Stopping the activation this body runs as at the wait `wait` names (LRM 9.4
// timing controls, 9.6 `wait fork`, 9.7 `await`, a foreign task's call): a
// place of the runtime's wait type, which whatever construct reached here
// built, and which says where the activation carries on -- at once, where what
// it waits for has already happened, or once that happens, after control has
// left here. The activation stopping is the one evaluating this, as a C++
// awaiter is handed the coroutine suspending at it, so nothing names it.
// Yields nothing. A different operation from awaiting an execution: what ends
// the wait is the scheduler rather than another body, and nothing is handed
// back.
struct WaitExpr {
  ExprId wait;
};

// A value the unit settled before the program runs, named by the entry holding
// it: an integral value, an enumeration's member table, a table the library
// reads. It is shared by every use that reaches it, so a use says which one.
// `Expr::type` is the entry's own type.
struct ConstantRef {
  ConstantId constant;

  auto operator==(const ConstantRef&) const -> bool = default;
};

// A static datum the body's code names, by the entry holding its key, as a C++
// object declared `extern` is named and as rustc names a global allocation by
// what it is of. The code only declares it; whoever the key names as its
// definer defines it. A datum is named by its key, never by its value, so two
// records that hold each other's address -- those of two subroutines that call
// each other -- can each be stated. `Expr::type` is the datum's own type.
struct StaticDataRef {
  StaticDataId data;

  auto operator==(const StaticDataRef&) const -> bool = default;
};

// A place naming a cell a class owns rather than an object of it: a static
// property (`Class::name`, LRM 8.9), or a variable one of the class's bodies
// declares static (LRM 6.21). `owner` is the class whose static-property
// arena declares the cell (a derived source access like
// `Derived::inherited_prop` still names the base class here, mirroring the
// owner-qualification rule for inherited instance access). `Expr::type` is the
// cell's observable-cell type, so a read wraps it in `Get` and a write in
// `Set`. No object holds the variable, so a process other than the one writing
// it may wait on it (LRM 9.4.2), and a static property may be a continuous
// assignment's operand (LRM 10.3.2).
struct StaticPropertyRef {
  ClassId owner;
  StaticPropertyId prop;

  auto operator==(const StaticPropertyRef&) const -> bool = default;
};

// A place naming a variable a unit's namespace owns (LRM 26.2), by the position
// the variable's declaration sits at, whichever unit's namespace owns it: one
// of another unit's is declared among this unit's cells. A namespace has no
// instance and no receiver, so the variable is reached directly rather than
// through a `self`-based field access. `Expr::type` is the variable's
// observable-cell type, so a read wraps it in `Get` and a write in `Set`.
struct StaticVariableRef {
  StaticVariableId variable;

  auto operator==(const StaticVariableRef&) const -> bool = default;
};

// A callable named as the code it is rather than called, by its declaration
// as a call names it: one of a class this unit defines, or one of a unit's
// namespace. `Expr::type` is the machine function type the body has: every
// parameter it takes, the receiver among them, and what it results in. Read as
// a value it is the body's address, the way a function's name is in C.
struct FunctionRef {
  CallableId callable;

  auto operator==(const FunctionRef&) const -> bool = default;
};

// The entry that makes `object` of one body of another unit, named as the code
// it is, as `FunctionRef` names a body of this unit. The source declares no
// such entry, so it is named by what it makes, the body making it and the unit
// that body realizes, and every target spells it from those. `Expr::type` is
// the machine function type the unit published the entry with, not the
// prototype-erased type a construction table holds it at, which is a
// conversion of this.
struct ExternalObjectEntryRef {
  std::string unit_name;
  std::string body_name;
  ObjectOfBody object;

  auto operator==(const ExternalObjectEntryRef&) const -> bool = default;
};

// The entry of the method `method`: the body, stated by the class defining the
// method, that is handed the object as the root every object is and calls the
// method on it, which is how the runtime library and a dispatching call reach a
// method of a class they do not know. `method` is a method of a class some unit
// declares, whichever unit defines it, so an entry is named by the method it
// enters. `Expr::type` is the entry's machine function type.
struct DispatchEntryRef {
  CallableId method;

  auto operator==(const DispatchEntryRef&) const -> bool = default;
};

// The code of the method `name` of the class `of`, or of its constructor where
// there is no name, as code that knows neither the class nor the method's
// prototype enters it: with the object it runs on first, as the root every
// object is, where it runs on one, and then every other parameter as the method
// takes it. `of` is a class some unit declares, and the reference reads nothing
// of what it declares, as a C declaration `extern void f();` states a function
// and none of its prototype. `Expr::type` is the function type with its
// prototype erased.
struct MethodRef {
  ClassId of;
  std::optional<std::string> name;

  auto operator==(const MethodRef&) const -> bool = default;
};

// The cell of the static property `name` of the class `of` (LRM 8.9), as code
// that knows neither the class nor the property's type names it: `of` is a
// class some unit declares, and the reference reads nothing of what it
// declares. Only its address is taken, at the type of a pointer to nothing in
// particular, so `Expr::type` is the void type.
struct NamedStaticPropertyRef {
  ClassId of;
  support::QualifiedName name;

  auto operator==(const NamedStaticPropertyRef&) const -> bool = default;
};

// The code of what `ExternalBringUpTarget` calls: a body the namespace of the
// unit `unit_name` publishes for bringing its cells up. `Expr::type` is its
// machine function type, taking nothing and answering nothing.
struct BringUpRef {
  std::string unit_name;
  BringUpEntry entry;

  auto operator==(const BringUpRef&) const -> bool = default;
};

// What creates an object of the class `of` in storage of its own, every member
// of every class of its lineage at the value its type starts with, and runs no
// constructor, as a C++ allocating constructor of a class with an empty
// constructor body does. `of` is a class some unit declares that is no
// interface, whichever unit defines it. `Expr::type` is its machine function
// type, taking nothing and answering the object as the root every object is.
struct CreationRef {
  ClassId of;

  auto operator==(const CreationRef&) const -> bool = default;
};

// What ends an object of the class `of`: each member, the class's own and then
// those of what it extends, and then the storage the object was created in, as
// a deleting destructor does. `of` is a class some unit declares that is no
// interface, whichever unit defines it. `Expr::type` is its machine
// function type, taking the object as the root every object is.
struct DestructorRef {
  ClassId of;

  auto operator==(const DestructorRef&) const -> bool = default;
};

// The table of the bodies an object of the class `of` runs for the behaviors
// it dispatches on (LRM 8.20), and the table of those answering what the
// interface `iface` declares itself on an object of `of` (LRM 8.26.5),
// each as the address the class's definition holds. Which entry fills each
// place is what `of` states of its dispatch; how a table is laid out is the
// target's to decide, so neither is a value this layer builds. `of` is a class
// this unit defines. `Expr::type` is a pointer to read-only data of no type.
struct DispatchTableRef {
  ClassId of;

  auto operator==(const DispatchTableRef&) const -> bool = default;
};

struct InterfaceTableRef {
  ClassId of;
  ClassId iface;

  auto operator==(const InterfaceTableRef&) const -> bool = default;
};

// Which declared thing a reference names. The alternatives differ in the table
// that resolves the name -- a body's own bindings, a class's arena, another
// unit's signature, the constants and the static data this unit holds -- and
// that is the referent's business: every one of them reaches storage, a
// constant or code that exists whether or not this expression names it.
using ReferenceTarget = std::variant<
    LocalRef, ConstantRef, StaticDataRef, StaticPropertyRef, StaticVariableRef,
    FunctionRef, DispatchEntryRef, MethodRef, NamedStaticPropertyRef,
    BringUpRef, CreationRef, DestructorRef, DispatchTableRef, InterfaceTableRef,
    ExternalObjectEntryRef>;

// Names a declared thing. Reading it loads what the name reaches, assigning to
// it stores there, and taking its address yields a pointer to it -- one node
// for all of that, because which of them an occurrence is follows from where it
// stands, exactly as it does for a field access.
struct ReferenceExpr {
  ReferenceTarget target;
};

using ExprData = std::variant<
    StringLiteral, NullLiteral, MachineBoolLiteral, MachineIntLiteral,
    FloatingLiteral, ReferenceExpr, UnaryExpr, BinaryExpr, CastExpr,
    ConditionalExpr, BlockExpr, AssignExpr, CallExpr, NewExpr, DerefExpr,
    AddressOfExpr, BorrowExpr, MoveExpr, CopyExpr, DiscriminantExpr,
    FieldAccessExpr, SliceExpr, IndexExpr, ClosureExpr, CompositeExpr,
    TaggedUnionExpr, AwaitExpr, WaitExpr>;

struct Expr {
  ExprData data;
  TypeId type;
  // The piece of source the node was lowered from, or none where it was
  // lowered from none; where that piece lies is asked only of the spans of the
  // lowering it came from.
  source::SpanId span{};
};

[[nodiscard]] inline auto MakeLocalRefExpr(LocalId var, TypeId type) -> Expr {
  return Expr{
      .data = ReferenceExpr{.target = LocalRef{.var = var}}, .type = type};
}

// Whether `data` names storage rather than making a value, which is what its
// kind is: a reference to storage, a dereference, a field of a place, or bits
// of one, as rustc's `Category::of` reads a THIR expression's kind. A reference
// to a constant or to code names something that is no storage, so it is a
// value.
[[nodiscard]] auto IsPlace(const ExprData& data) -> bool;

// Whether `data` suspends the execution evaluating it: awaiting another
// execution, or stopping at a wait. Such a node stands only at the top of a
// statement.
[[nodiscard]] inline auto IsSuspension(const ExprData& data) -> bool {
  return std::holds_alternative<AwaitExpr>(data) ||
         std::holds_alternative<WaitExpr>(data);
}

// Whether `data` is a constant: a value the same wherever and whenever it is
// evaluated, which is what its kind is -- a literal, or a reference to a value
// the unit states once, such as an integral constant, an enumeration's table
// or a body's code. Nothing about such a node changes between two evaluations,
// so it computes nothing and may be stated again wherever it is wanted, as C++
// names a variable usable in constant expressions without odr-using it.
[[nodiscard]] auto IsConstant(const ExprData& data) -> bool;

// The value the place `place` of type `type` holds.
[[nodiscard]] inline auto MakeCopyExpr(ExprId place, TypeId type) -> Expr {
  return Expr{.data = CopyExpr{.place = place}, .type = type};
}

// The value the place `place` of type `type` holds, taken by its one reader: a
// copy where the type has one, and otherwise moved out, as rustc's builder
// consumes a place.
[[nodiscard]] auto ConsumeByCopyOrMove(
    const TypePool& types, ExprId place, TypeId type) -> Expr;

// The local a reference names, for a consumer following where storage lives;
// absent for a reference to anything a body does not bind.
[[nodiscard]] inline auto ReferencedLocal(const ExprData& data)
    -> std::optional<LocalId> {
  const auto* reference = std::get_if<ReferenceExpr>(&data);
  if (reference == nullptr) {
    return std::nullopt;
  }
  const auto* local = std::get_if<LocalRef>(&reference->target);
  return local != nullptr ? std::optional{local->var} : std::nullopt;
}

// The library entry a call names outright, if it names one. A call whose callee
// is anything but a library entry names none, so a consumer asking which
// operation this is gets nothing rather than a guess.
[[nodiscard]] inline auto DirectBuiltinFn(const CallExpr& call)
    -> std::optional<support::BuiltinFn> {
  const auto* direct = std::get_if<Direct>(&call.callee);
  if (direct == nullptr) {
    return std::nullopt;
  }
  const auto* fn = std::get_if<support::BuiltinFn>(&direct->target);
  return fn != nullptr ? std::optional{*fn} : std::nullopt;
}

// The call `expr` makes of the library entry `entry`, if that is what it is.
[[nodiscard]] inline auto BuiltinCallOf(
    const Expr& expr, support::BuiltinFn entry) -> const CallExpr* {
  const auto* call = std::get_if<CallExpr>(&expr.data);
  if (call == nullptr || DirectBuiltinFn(*call) != entry) {
    return nullptr;
  }
  return call;
}

// The callee of a call to the library entry `entry` that answers with a value
// of `answer`, for an entry generic over nothing or over the type it answers
// with. An entry generic over the type of something it reads into -- the
// variable a plusarg is converted for, the outputs of a scan -- is told that
// type by its caller, since the answer does not name it.
[[nodiscard]] inline auto BuiltinCalleeAnswering(
    support::BuiltinFn entry, std::optional<ExprId> receiver, TypeId answer)
    -> Direct {
  const auto type_arguments = [&] -> std::vector<TypeId> {
    switch (support::RuntimeEntryOf(entry).type_parameters) {
      case support::TypeParameters::kNone:
        return {};
      case support::TypeParameters::kOne:
        return {answer};
      case support::TypeParameters::kPack:
        throw InternalError(
            "BuiltinCalleeAnswering: an entry generic over a list of types was "
            "called at its answer's type, which names none of them");
    }
    std::unreachable();
  };
  return Direct{
      .target = entry,
      .receiver = receiver,
      .type_arguments = type_arguments()};
}

[[nodiscard]] inline auto MakeSliceExpr(
    ExprId receiver, ExprId start, TypeId type,
    std::optional<TagInBits> required_tag = std::nullopt) -> Expr {
  return Expr{
      .data =
          SliceExpr{
              .receiver = receiver,
              .start = start,
              .required_tag = required_tag},
      .type = type};
}

[[nodiscard]] inline auto MakeIndexExpr(
    ExprId receiver, ExprId index, TypeId element) -> Expr {
  return Expr{
      .data = IndexExpr{.receiver = receiver, .index = index}, .type = element};
}

[[nodiscard]] inline auto MakeFieldAccessExpr(
    ExprId receiver, FieldRef field, TypeId type) -> Expr {
  return Expr{
      .data = FieldAccessExpr{.receiver = receiver, .field = field},
      .type = type};
}

// A write of `value` into `target`. Typed `void`, which is the whole of what a
// write yields.
[[nodiscard]] auto MakeAssignExpr(
    const BuiltinMirTypes& builtins, ExprId target, ExprId value) -> Expr;

struct Block;
struct CompilationUnit;

// The run write `direct`, a call in `block`, makes on the designation a write
// in progress answers, where its receiver is one: the operation of the array
// type it names, carried out on the part the designation answers, which then
// tells the write the positions it changed (LRM 4.3). Null for any other call.
// The one place the question is answered, so no consumer tells a designation
// receiver apart by its own test.
[[nodiscard]] auto RunWrittenOnDesignation(
    const CompilationUnit& unit, const Block& block, const Direct& direct)
    -> const TypeOperationTarget*;

// The object the call dispatches on, absent for a call that dispatches on
// nothing. The one place the question is answered, so no consumer works out
// which operand a receiver is from a signature, a namespace, or an operand's
// type.
[[nodiscard]] auto CalleeReceiver(const Callee& callee)
    -> std::optional<ExprId>;

// The receiver of `call`, which a caller asks only of a call made on one.
[[nodiscard]] auto ReceiverOf(const CallExpr& call) -> ExprId;

// `callee(arguments...)`, answering `type`.
[[nodiscard]] inline auto MakeCallExpr(
    Callee callee, std::vector<ExprId> arguments, TypeId type) -> Expr {
  return Expr{
      .data =
          CallExpr{
              .callee = std::move(callee), .arguments = std::move(arguments)},
      .type = type};
}

// The running simulation's services, reached with no receiver, so every kind
// of body -- a module's process, a class's method, a package's function, a
// class's static method -- reaches them one way.
[[nodiscard]] inline auto MakeCurrentRuntimeCallExpr(TypeId effects) -> Expr {
  return Expr{
      .data =
          CallExpr{
              .callee = Direct{.target = support::BuiltinFn::kCurrentRuntime},
              .arguments = {}},
      .type = effects};
}

// `new T`, an object with no constructor run yet, owned by `owner`.
[[nodiscard]] inline auto MakeCreatedObjectExpr(TypeId owner) -> Expr {
  return Expr{.data = NewExpr{.initializer = std::nullopt}, .type = owner};
}

// `new T(initializer)`, or `new T` where there is no initializer, owned by
// `owner`.
[[nodiscard]] inline auto MakeNewExpr(
    std::optional<ExprId> initializer, TypeId owner) -> Expr {
  return Expr{.data = NewExpr{.initializer = initializer}, .type = owner};
}

// `new (arguments) T(initializer)` in storage `allocate` hands out, answering
// `place`, a pointer owning nothing.
[[nodiscard]] inline auto MakePlacementNewExpr(
    ExprId initializer, PlacementAllocation placement, TypeId place) -> Expr {
  return Expr{
      .data =
          NewExpr{
              .initializer = initializer, .placement = std::move(placement)},
      .type = place};
}

// The construction of an object of `object_type` by its constructor, which a
// new-expression initializes the storage it allocates with.
[[nodiscard]] inline auto MakeObjectConstructionExpr(
    TypeId object_type, std::vector<ExprId> constructor_arguments) -> Expr {
  return Expr{
      .data =
          CallExpr{
              .callee = Construct{},
              .arguments = std::move(constructor_arguments)},
      .type = object_type};
}

// `*pointer` -- names the storage `pointer` reaches. `referent_type` is what
// that storage holds: the pointee for a pointer or handle.
[[nodiscard]] inline auto MakeDerefExpr(ExprId pointer, TypeId referent_type)
    -> Expr {
  return Expr{.data = DerefExpr{.pointer = pointer}, .type = referent_type};
}

// A check an access owes, stated before the access: raises `message` as a
// run-time error unless the machine boolean `condition` holds, as rustc's
// `Assert` stands before the projection it guards.
[[nodiscard]] inline auto MakeAssertExpr(
    ExprId condition, ExprId message, TypeId void_type) -> Expr {
  return Expr{
      .data =
          CallExpr{
              .callee = Direct{.target = support::BuiltinFn::kAssert},
              .arguments = {condition, message}},
      .type = void_type};
}

// The position of the member the tagged union `tagged` holds.
[[nodiscard]] inline auto MakeDiscriminantExpr(
    ExprId tagged, TypeId machine_int) -> Expr {
  return Expr{.data = DiscriminantExpr{.tagged = tagged}, .type = machine_int};
}

// A tagged union's value holding `value` as its member `member`.
[[nodiscard]] inline auto MakeTaggedUnionExpr(
    ExprId value, base::ComponentIndex member, TypeId built) -> Expr {
  return Expr{
      .data = TaggedUnionExpr{.member = member, .value = value}, .type = built};
}

// Asking a capability wrapper for what its storage holds, answering
// `reference`, a read-only reference whose dereference is that storage. An
// operation on the wrapper rather than a way of naming its storage: the
// wrapper decides what it shows, which is why a bare wrapper place -- the
// wrapper read as a value, or rebound -- stays a different program.
[[nodiscard]] inline auto MakeCellGetCallExpr(ExprId cell, TypeId reference)
    -> Expr {
  return Expr{
      .data =
          CallExpr{
              .callee =
                  Direct{.target = support::BuiltinFn::kGet, .receiver = cell},
              .arguments = {}},
      .type = reference};
}

// What a capability wrapper's storage held in the Preponed region of the
// current time slot (LRM 16.5.1). The wrapper keeps that value apart from its
// storage and answers a reference to it, as an ordinary read answers one to the
// storage, so a select into it reads only the part it names.
[[nodiscard]] inline auto MakeCellSampledGetCallExpr(
    ExprId cell, TypeId reference) -> Expr {
  return Expr{
      .data =
          CallExpr{
              .callee =
                  Direct{
                      .target = support::BuiltinFn::kSampledGet,
                      .receiver = cell},
              .arguments = {}},
      .type = reference};
}

// Arming a capability wrapper to answer for a sampled value (LRM 16.5.1), and
// installing the one it answers with until a later slot first changes it. Runs
// once the design's variable initializers have, so what it installs is the
// value a declaration assigned.
[[nodiscard]] inline auto MakeCellArmSamplingCallExpr(
    ExprId cell, TypeId void_type) -> Expr {
  return Expr{
      .data =
          CallExpr{
              .callee =
                  Direct{
                      .target = support::BuiltinFn::kArmSampling,
                      .receiver = cell},
              .arguments = {}},
      .type = void_type};
}

// Installs what a capability wrapper's declaration gives it, once at
// construction. `entry` names which install this is, and `prototype` is a value
// of the declared type: the wrapper takes its representation and holds it. No
// runtime handle: it runs before any process, so there are no subscribers to
// fire.
[[nodiscard]] inline auto MakeCapabilityInstallCallExpr(
    ExprId wrapper, ExprId prototype, support::BuiltinFn entry,
    TypeId void_type) -> Expr {
  return Expr{
      .data =
          CallExpr{
              .callee = Direct{.target = entry, .receiver = wrapper},
              .arguments = {prototype}},
      .type = void_type};
}

// Installs what a net's declaration gives it, once at construction. `entry`
// names which resolution the net performs (LRM 6.6), and `arguments` are the
// contribution the net type makes to the net's own resolution: the scalar the
// net shows where nothing drives it, and the strength it holds that scalar at
// (LRM 6.7.1, 28.11). A
// net with no resolution function (LRM 6.6.7) is handed a value of its type
// alone, which it shows where nothing drives it.
[[nodiscard]] inline auto MakeNetInstallCallExpr(
    ExprId net, std::vector<ExprId> arguments, support::BuiltinFn entry,
    TypeId void_type) -> Expr {
  return Expr{
      .data =
          CallExpr{
              .callee = Direct{.target = entry, .receiver = net},
              .arguments = std::move(arguments)},
      .type = void_type};
}

// Attaches a driver of a net's positions from `first`, contributing its 0s at
// `strength0` and its 1s at `strength1` to their resolution, and yields the
// driver handle (the result type is the driver type). The driver gives them as
// one integral value of `part`, whose width says how many: the part of the net
// they are where it is integral, and its positions otherwise; of them it
// drives those within the `reached_count` from `reached_first`, the run the
// net has of the part. `entry` says which driver attaches: one giving its
// value, or a three-state driver (LRM 28.6), whose handle gives with its value
// where it drives.
[[nodiscard]] inline auto MakeNetAttachPositionsDriverCallExpr(
    ExprId net, ExprId strength0, ExprId strength1, ExprId first,
    ExprId reached_first, ExprId reached_count, TypeId part,
    support::BuiltinFn entry, TypeId driver_type) -> Expr {
  return Expr{
      .data =
          CallExpr{
              .callee =
                  Direct{
                      .target = entry,
                      .receiver = net,
                      .type_arguments = {part}},
              .arguments =
                  {strength0, strength1, first, reached_first, reached_count}},
      .type = driver_type};
}

// Attaches a driver of the whole of a net resolving positions, contributing its
// 0s at `strength0` and its 1s at `strength1`, and yields the driver handle.
// The driver gives a value of the net's own type.
[[nodiscard]] inline auto MakeNetAttachWholeDriverCallExpr(
    ExprId net, ExprId strength0, ExprId strength1, TypeId driver_type)
    -> Expr {
  return Expr{
      .data =
          CallExpr{
              .callee =
                  Direct{
                      .target = support::BuiltinFn::kAttachWholeDriver,
                      .receiver = net},
              .arguments = {strength0, strength1}},
      .type = driver_type};
}

// Attaches the one driver of a net of a nettype with no resolution function,
// which has no strength levels (LRM 6.6.7, 28.12), and yields the driver
// handle.
[[nodiscard]] inline auto MakeUnresolvedNetAttachDriverCallExpr(
    ExprId net, TypeId driver_type) -> Expr {
  return Expr{
      .data =
          CallExpr{
              .callee =
                  Direct{
                      .target = support::BuiltinFn::kUnresolvedNetAttachDriver,
                      .receiver = net},
              .arguments = {}},
      .type = driver_type};
}

// `net.DriveFrom(object, ...)` -- attaches a driver of the whole of the net
// that gives it the whole of the object the first of `arguments` is, a
// borrowed pointer to a variable's cell, to another net or to a reference, of
// the net's own type, unchanged. A net resolving positions is handed after it
// the strengths the driver drives a 0 and a 1 at (LRM 28.11); a net with no
// resolution function has no strength levels (LRM 6.6.7, 28.12), and is handed
// none.
[[nodiscard]] inline auto MakeDriveFromCallExpr(
    ExprId net, std::vector<ExprId> arguments, TypeId void_type) -> Expr {
  return Expr{
      .data =
          CallExpr{
              .callee =
                  Direct{
                      .target = support::BuiltinFn::kDriveFrom,
                      .receiver = net},
              .arguments = std::move(arguments)},
      .type = void_type};
}

// One side of a join: where its positions start in its net, and the run of
// the part it names that the net has, outside which it joins nothing (LRM
// 7.4.5, 11.5.1).
struct NetJoinSide {
  ExprId position;
  ExprId reached_first;
  ExprId reached_count;
};

// `net.Join(other, here, there, width)` -- states that `width` positions of
// `net` starting at `here.position`, and the same many of `other` starting at
// `there.position`, of which only those both sides' runs reach are joined, are
// one physical net whose contributions resolve together (LRM 23.3.3.7,
// 10.11). `other` is a borrowed pointer to the net on the other side, since
// what crosses is that net itself and not its value; the positions are counted
// from each value's least significant one. A connection naming a whole net on
// each side states every position of it. The two sides are interchangeable,
// with their positions: a connection that states this states no direction.
[[nodiscard]] inline auto MakeNetJoinCallExpr(
    ExprId net, ExprId other, const NetJoinSide& here, const NetJoinSide& there,
    ExprId width, TypeId void_type) -> Expr {
  return Expr{
      .data =
          CallExpr{
              .callee =
                  Direct{
                      .target = support::BuiltinFn::kNetJoin, .receiver = net},
              .arguments =
                  {other, here.position, there.position, width,
                   here.reached_first, here.reached_count, there.reached_first,
                   there.reached_count}},
      .type = void_type};
}

// `net.JoinWhole(other)` -- states that the whole of `net` and the whole of
// `other`, nets of one type, are one simulated net, so every name of it shows
// one value where it lies (LRM 23.3.3.7). `other` crosses as a borrowed
// pointer, as it does for a join of positions.
[[nodiscard]] inline auto MakeNetJoinWholeCallExpr(
    ExprId net, ExprId other, TypeId void_type) -> Expr {
  return Expr{
      .data =
          CallExpr{
              .callee =
                  Direct{
                      .target = support::BuiltinFn::kNetJoinWhole,
                      .receiver = net},
              .arguments = {other}},
      .type = void_type};
}

// `net.StrengthText(first, count, reached_first, reached_count)` -- the text
// the strength conversion writes `count` positions of `net` from `first` as
// (LRM 21.2.1.4), of which the net has those of the run reached.
[[nodiscard]] inline auto MakeNetStrengthTextCallExpr(
    ExprId net, ExprId first, ExprId count, ExprId reached_first,
    ExprId reached_count, TypeId string_type) -> Expr {
  return Expr{
      .data =
          CallExpr{
              .callee =
                  Direct{
                      .target = support::BuiltinFn::kNetStrengthText,
                      .receiver = net},
              .arguments = {first, count, reached_first, reached_count}},
      .type = string_type};
}

// `cell.BeginTakeover(level, first, count)` -- puts the `count` positions from
// `first` of what a cell holds, as its type numbers them, under a procedural
// continuous assignment, superseding whatever held them at that level, and
// yields the generation the new evaluation carries (LRM 10.6).
[[nodiscard]] inline auto MakeBeginTakeoverCallExpr(
    ExprId cell, ExprId level, ExprId first, ExprId count,
    TypeId generation_type) -> Expr {
  return Expr{
      .data =
          CallExpr{
              .callee =
                  Direct{
                      .target = support::BuiltinFn::kBeginTakeover,
                      .receiver = cell},
              .arguments = {level, first, count}},
      .type = generation_type};
}

// `cell.DriveTakeover(level, generation, value)` -- states what a takeover's
// evaluation produced, as a value of what the cell holds of which the
// positions the takeover holds are read, and yields whether that evaluation
// still holds any (LRM 10.6).
[[nodiscard]] inline auto MakeDriveTakeoverCallExpr(
    ExprId cell, ExprId level, ExprId generation, ExprId value,
    TypeId bool_type) -> Expr {
  return Expr{
      .data =
          CallExpr{
              .callee =
                  Direct{
                      .target = support::BuiltinFn::kDriveTakeover,
                      .receiver = cell},
              .arguments = {level, generation, value}},
      .type = bool_type};
}

// `cell.EndTakeover(level, first, count)` -- takes the `count` positions from
// `first` of what a cell holds back out of the procedural continuous
// assignment at `level` (LRM 10.6).
[[nodiscard]] inline auto MakeEndTakeoverCallExpr(
    ExprId cell, ExprId level, ExprId first, ExprId count, TypeId void_type)
    -> Expr {
  return Expr{
      .data =
          CallExpr{
              .callee =
                  Direct{
                      .target = support::BuiltinFn::kEndTakeover,
                      .receiver = cell},
              .arguments = {level, first, count}},
      .type = void_type};
}

// `&place` -- the address-of dual of `DerefExpr`. `pointer_type` must be
// `PointerType{ kBorrowed, pointee = <operand expr's type> }`; the caller
// supplies it so this helper need not look up the operand's type.
[[nodiscard]] inline auto MakeAddressOfExpr(ExprId operand, TypeId pointer_type)
    -> Expr {
  return Expr{.data = AddressOfExpr{.operand = operand}, .type = pointer_type};
}

}  // namespace lyra::mir
