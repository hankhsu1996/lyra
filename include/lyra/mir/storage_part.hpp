#pragma once

#include <cstdint>
#include <functional>
#include <optional>
#include <variant>
#include <vector>

#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::mir {

// How a call names the part it reaches, and nothing for a call that reaches
// none. The entry's own declaration says, so reading and writing one part
// answer alike.
auto SelectionOf(const CallExpr& call) -> std::optional<support::PartSelection>;

// Whether a call names a library entry answering with a reference into the
// storage it is taken on, whose dereference is part of that storage.
auto AnswersReferenceIntoReceiver(const CallExpr& call) -> bool;

// Whether a call names a library entry answering with a reference through
// which the storage it is taken on can be written, so a write through the
// answer changes that storage.
auto AnswersMutableReferenceIntoReceiver(const CallExpr& call) -> bool;

// Whether `call`, a node of `block`, names a library entry that writes the
// place its receiver names, as rustc's borrow check counts a mutating use of a
// place: one changing the object it acts on, one answering a reference through
// which that object can be written, or one the receiver's own declaration says
// writes the storage it is. A call writing what a reference refers to writes
// the referent and not the place the reference lies in, and rebinding a
// reference writes neither.
auto WritesItsReceiver(
    const CompilationUnit& unit, const Block& block, const CallExpr& call)
    -> bool;

// Whether `call`, answering `type`, binds a reference variable to the storage
// its one argument names rather than building a value of it, as a C++
// reference parameter binds an lvalue. One built over nothing binds nothing,
// and is a reference to a value of any type that refers to nothing (LRM
// 15.4.9), as an empty `function_ref` is.
auto BindsReference(const TypePool& types, const CallExpr& call, TypeId type)
    -> bool;

// What a write landing on `target` reaches the part it lands on through, where
// `target` selects a part of a whole, and nothing where `target` names where
// it lands itself. A selection is reached through its whole, so a chain of
// them is followed to the storage the write lands in.
auto SelectedFrom(const Block& block, ExprId target) -> std::optional<ExprId>;

// What a place names, as its nodes say (LRM 7.3.2, 13.5.2). Ordinary storage
// has an address of its own. A member of a tagged union, and anything reached
// under one, has none of its own, and neither has a run of bits of a packed
// value, so no reference the program holds ends there. An untagged union's
// members are views of its storage rather than places (LRM 7.3), and its
// storage is ordinary.
enum class PlaceKind : std::uint8_t {
  kOrdinary,
  kNoAddress,
};

// The kind of the storage the place `place` of `block` names. Bits have no
// address; a field step takes the kind of the place it is taken on, or a
// tagged union's member's where it reaches one; a dereference of what a call
// answers into its receiver takes the receiver's, and one of a place
// designated within a write takes the kind of what the steps designating it
// reached; every other place is ordinary.
auto KindOfPlace(const CompilationUnit& unit, const Block& block, ExprId place)
    -> PlaceKind;

// Whether the place `place` of `block` is ordinary storage, at whose address a
// pointer may be taken and held.
auto HasAnAddressOfItsOwn(
    const CompilationUnit& unit, const Block& block, ExprId place) -> bool;

// A read-only reference to `operand` where it lies: to the storage it names, or
// reads where a borrow may bind that storage, and otherwise to its value, held
// to the end of the full-expression -- as a C++ `const T&` binds an lvalue
// where it lies and a prvalue in a temporary. Bits lie at no address of their
// own, so a borrow of them binds what they hold, as a C++ `const T&` binds a
// bit-field's value in a temporary.
auto Borrow(const CompilationUnit& unit, Builder block, ExprId operand)
    -> ExprId;

// What a place is based on, as rustc names a place by `Place::local` and its
// projections: a local the body declares, a constant of the unit, or a field
// of the closure the body runs on, which the body reaches through its receiver
// as rustc's THIR names a captured variable (`ExprKind::UpvarRef`) the way it
// names a local.
using PlaceBase = std::variant<LocalId, ConstantId, ClosureFieldTarget>;

// What the place `place` of `block` is based on, where nothing but that base
// reaches it: the base itself, then field steps and dereferences of a uniquely
// owning pointer, whose pointee nothing reaches but through its owner. A place
// reached through any other pointer lies wherever the pointer points, and has
// no base unless it is a field of the closure the body runs on. Storage with a
// base is changed only by what names that base.
auto BaseOfPlace(const TypePool& types, const Block& block, ExprId place)
    -> std::optional<PlaceBase>;

// Where the whole value a local holds lies: in the local, or in the storage the
// uniquely owning pointer it holds owns, which holds a value only for its
// owner, as a Rust `Box`'s contents are its owner's.
enum class HeldIn : std::uint8_t {
  kTheLocal,
  kItsBox,
};

// The whole value of a local, and where that value lies.
struct WholeValue {
  LocalId local{};
  HeldIn held_in{};
};

// The whole value of a local the place `place` of `block` names: the value of
// the local `place` names, or that of the local holding the box whose pointee
// `place` names. It is what a move takes, as rustc moves out of a `Box`'s
// contents, and the storage a local keeps its value in. Nothing for any other
// place, which holds part of a value or one something else owns.
auto WholeValueAt(const TypePool& types, const Block& block, ExprId place)
    -> std::optional<WholeValue>;

// Whether `data` names a constant of the unit, which lies in the read-only
// storage the unit keeps it in, as a C++ `static const` object or a constant
// rustc promotes to static memory does, so a borrow of it refers to it there.
auto NamesAConstant(const ExprData& data) -> bool;

// Where a local is declared: the block declaring it and what initializes it,
// where something does.
struct LocalDeclaration {
  const Block* block = nullptr;
  std::optional<ExprId> init;
};

// What a value depends on staying alive, as clang's lifetime check names a
// local variable and a temporary (`Local`, CheckExprLifetime.cpp): the
// storage a local holds, which lives with its block; a temporary a node
// makes, which lives with its full-expression; an object that lives while it
// is referenced, which a reference reaches holding no share of it; or the
// referent of a reference read out of a local whose binding the walk does not
// follow -- a parameter, which its caller bound -- or out of a capture of the
// closure the body runs on, which that closure's maker bound, as rustc gives
// each a universal region (`universal_regions.rs`).
struct Local {
  LocalId local{};
};
struct Temporary {
  const Block* block = nullptr;
  ExprId node{};
};
struct ManagedObject {};
struct Universal {
  const Block* block = nullptr;
  ExprId place{};
};

// One thing a value depends on, and whether it is reached only through an arm
// of a choice or the value a nested block yields, and so is made only once
// that is chosen.
struct Retained {
  std::variant<Local, Temporary, ManagedObject, Universal> root;
  bool chosen = false;
};

// The capture of the closure a body runs on that the place `place` of `block`
// lies in, where it lies in one: a body reaches what its closure captured
// through its receiver, however the receiver holds the closure, as rustc's
// THIR names a captured variable apart from the receiver it is reached
// through (`ExprKind::UpvarRef`).
auto CaptureOf(const Block& block, ExprId place)
    -> std::optional<ClosureFieldTarget>;

// Each thing the value `value` of `in` depends on staying alive, as clang's
// `visitLocalsRetainedByInitializer` hands its visitor each local and
// temporary an initializer retains (CheckExprLifetime.cpp). A part lies in
// what it is taken on; a borrow and an address refer into what they are taken
// of; a cast, a composite, a tagged value, a closure, a box and a closure made
// one of no known type refer into what they are made of, as a Rust `Box<T>`
// carries `T`'s lifetimes and its unsizing keeps them; a reference to an
// object that lives for the whole run reaches nothing that ends, and one to an
// object that lives while it is referenced, and a dereference of one, reach
// the object and what keeps the reference; a dereference reaches what any
// other reference refers to or what an owner keeps; a call answering a value
// that holds a reference anywhere in it refers into what it is entered on, as
// Rust's elision ties a method's answer to `&self`, or into its arguments
// where it is entered on nothing; and a call's answer refers into every
// operand its entry asks to outlive the answer, as clang reads a parameter
// marked `[[clang::lifetimebound]]`, whatever the answer's type. A value read
// out of a place is taken as it lies there, so what it keeps is that place's.
// A value holding a reference anywhere in it -- a component, an element, a
// capture, what a box holds -- read out of a local whose declaration
// `declared` answers is followed into what initialized it; one read out of
// any other storage that is no capture refers to what was stored there --
// what the value made here, or the followed local, that the storage is part
// of was made from -- and, stored beyond a pointer, to what outlives the
// storage, as a Rust `&'a &'b T` implies `'b: 'a`, so it depends on what that
// storage does; and an owner's keeper is the storage it is read out of.
auto RetainedBy(
    const CompilationUnit& unit, const Block& in, ExprId value,
    const std::function<std::optional<LocalDeclaration>(LocalId)>& declared =
        [](LocalId) { return std::optional<LocalDeclaration>{}; })
    -> std::vector<Retained>;

// Whether the value the node `id` of `block` stands for already lies in
// storage -- a place, a read of one that takes the value as it lies, a
// constant of the unit, or what an execution completed with in the storage its
// awaiter handed it -- rather than being made here. Bits lie at no address of
// their own, so a read of them makes the value it answers, as a C++ read of a
// bit-field does.
auto ValueLiesInStorage(const Block& block, ExprId id) -> bool;

// Whether the node `id` of `block` lies in storage or is part of a value that
// does, rather than being or being part of a value made here: a field step is
// part of what it is taken on, and a dereference of a reference a call answers
// into its receiver part of that receiver, as a C++ subobject is part of its
// complete object.
auto WholeLiesInStorage(const Block& block, ExprId id) -> bool;

}  // namespace lyra::mir
