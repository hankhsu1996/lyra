#pragma once

#include <cstddef>
#include <optional>
#include <vector>

#include "lyra/mir/builder.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/code_source.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/language_trait.hpp"
#include "lyra/support/library_trait.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/support/value_operation.hpp"

namespace lyra::mir {

// The implementation, for the type `self_type`, of the library's traits, as
// rustc's impl of a trait for a type names its items: each trait the type
// implements, and each operation of the type's answering a requirement of
// one. A library declaration lists the traits its types implement, a
// run-time-sized container's value's life among them, its elements being no
// parts a type lays out. A fixed-size array, which no declaration states, has
// as items each operation of its interface some trait requires, since the
// library asks each of a value apart from the rest; its steps follow from its
// parts. Each target's library asks the items it needs, however it is told
// of them, and no target decides which items the type has.
struct Impl {
  TypeId self_type;
  std::vector<const support::LibraryTrait*> traits;
  std::vector<support::ValueOperation> items;
};

// The implementation of the library's traits for `type`, where it has one.
[[nodiscard]] auto ImplOf(const CompilationUnit& unit, TypeId type)
    -> std::optional<Impl>;

// The operations a value of a type has, as rustc's impl block for a type
// names its items: each operation of a fixed signature, and each family
// of operations taken at a type argument. It names them and nothing more; what
// each takes and answers is its declaration, stated where it is asked, and its
// body is built only where something needs it. Every call of an operation of
// the type names one of them, and a backend represents the interface as its
// own target spells a type's operations.
// A type implementing the library's traits has every operation they
// require among its operations, as a C++ class declares its constructors,
// assignments and destructor, or a Rust type implements `Clone` and `Drop`.
struct TypeInterface {
  TypeId type;
  std::vector<support::ValueOperation> operations;
  std::vector<support::ValueOperation> families;
};

// The interface of `type`, a type no declaration of the source states its
// operations for -- a fixed-size array (LRM 7.4), a tuple, a dynamic array
// (LRM 7.5), an associative array (LRM 7.8), a queue (LRM 7.10) -- or a
// record, whose declaration's methods are each one of it: the operations on a
// whole value its parts decide, as a generic impl of rustc's exists where its
// type arguments meet its bounds, and a container's own. A type whose
// operations are stated otherwise has none here.
[[nodiscard]] auto TypeInterfaceOf(const CompilationUnit& unit, TypeId type)
    -> std::optional<TypeInterface>;

// The allocation function a new element of a dynamic array of `type` is built
// in -- the generation the array is building, told the generation and the
// position -- with how many arguments it takes, the container first; nothing
// for any other type.
struct ElementAllocation {
  support::BuiltinFn allocate;
  std::size_t arguments;
};
[[nodiscard]] auto ElementAllocationOf(const CompilationUnit& unit, TypeId type)
    -> std::optional<ElementAllocation>;

// What a run-time-sized array's write of an element through a position answers
// (LRM 7.10.1): where the element of `element` lies, no address where the
// position names none, and whether the write made it there.
[[nodiscard]] auto FoundElementType(const CompilationUnit& unit, TypeId element)
    -> TypeId;

// Whether `interface` declares `answers`, as an operation or as a family.
[[nodiscard]] auto Declares(
    const TypeInterface& interface, support::ValueOperation answers) -> bool;

// The operation `source` names, declared and not defined, as rustc's fn_sig
// states an item's signature apart from its body: each parameter as the
// operation takes it, the first the receiver where it is asked of a value, then
// where it was called where it reports there, and its answer. An operation
// takes and answers the same at every type its interface declares it for. A
// body built for `source` is this declaration with its body; an operation its
// type's interface does not declare has none.
[[nodiscard]] auto OperationDeclarationOf(
    const CompilationUnit& unit, const TypeOperationTarget& source)
    -> std::optional<CallableCode>;

// The receiver and the operands of a call of the operation `declared`
// declares, each handed as its parameter takes it: borrowed where it takes a
// reference, mutably where the operation writes through it, and as the value
// where it takes the value. The operands follow the receiver among the
// parameters, and where the operation reports where it was called the call
// names that last.
struct PassedOperands {
  std::optional<ExprId> receiver;
  std::vector<ExprId> arguments;
};
[[nodiscard]] auto PassedAsDeclared(
    const CompilationUnit& unit, Builder block, const CallableCode& declared,
    std::optional<ExprId> receiver, std::vector<ExprId> operands)
    -> PassedOperands;

// The call of `method` on `receiver` as the container's own operation, where
// MIR declares the method an operation of the receiver's type, an array of
// any kind: the body is handed the receiver and each operand by reference, the
// receiver one it may write through where the method changes it, among them
// where an element of a run-time-sized array lies, to read it or to write it.
// A method taken at a type -- an LRM 7.12 method's form with a `with` clause,
// at the clause's closure -- names it in `type_arguments`. Nothing for a
// receiver whose type declares no such operation.
[[nodiscard]] auto ContainerOperationCall(
    const CompilationUnit& unit, Builder block, support::ValueOperation method,
    ExprId receiver, const std::vector<ExprId>& operands, TypeId result_type,
    const std::vector<TypeId>& type_arguments = {}) -> std::optional<Expr>;

// How an element is reached: the entry that answers a reference to it, handed
// `coordinate` -- a position, or an associative array's index -- and whether
// the reference may write it. Reading and writing are two entries, since
// reading a position that names no element answers the element default and
// creates nothing while writing one creates or discards it (LRM 7.4.5, 7.8.6,
// 7.8.7), as rustc's `*Index::index(&a, i)` and `*IndexMut::index_mut(&mut a,
// i)` are two calls.
struct ElementAccess {
  support::BuiltinFn entry{};
  ExprId coordinate;
  support::Mutability mutability{};
};

// What `access` answers on the array `receiver`, whose dereference is the
// element of type `element`: where the array's type has an operation for it --
// a run-time-sized array's own body answering where the element lies, as
// rustc's `Index::index` on a library container is a call of the container's
// method -- the call of it, and otherwise the reference the entry answers, the
// element being a part of the type's layout.
[[nodiscard]] auto MakeElementAccess(
    const CompilationUnit& unit, Builder block, const ElementAccess& access,
    ExprId receiver, TypeId element) -> Expr;

// The operation of `type`'s interface a call naming the library entry `entry`
// asks: the type's own method or the item of a language trait it implements of
// that name, or the item of a library trait it implements that the entry names,
// as rustc finds a method by its name among the items of the receiver type's
// impls. Nothing where the type declares none, and the library's entry answers
// the call.
[[nodiscard]] auto OperationNamedByEntry(
    const CompilationUnit& unit, TypeId type, support::BuiltinFn entry)
    -> std::optional<support::ValueOperation>;

// Whether `type` implements the language trait `trait`: whether its interface
// declares every requirement, which a construct asks of its operand's type
// before it calls one, as rustc selects an impl for a lang item.
[[nodiscard]] auto ImplementsLanguageTrait(
    const CompilationUnit& unit, TypeId type,
    const support::LanguageTrait& trait) -> bool;

// Which of the kinds of body the operation `answers` at `type` is, and
// nothing where no unit can state it.
[[nodiscard]] auto TypeOperationKindOf(
    const CompilationUnit& unit, TypeId type, support::ValueOperation answers)
    -> std::optional<TypeOperationKind>;

// What a call of a closure of the type `closure` answers.
[[nodiscard]] auto ClosureAnswerType(
    const CompilationUnit& unit, TypeId closure) -> TypeId;

// What names an element of an array of the type `array` to its operations: a
// position for an array whose elements a position names, and an associative
// array's index (LRM 7.8).
[[nodiscard]] auto ElementIndexType(const TypePool& types, TypeId array)
    -> TypeId;

// The type an access of an array of the index type `index` is handed the index
// at: the index type itself, but four-state where that is integral, since an
// index the program writes can hold x or z whatever the index type, and one
// that does names no element (LRM 7.4.5, 7.8.4).
[[nodiscard]] auto IndexExpressionType(const TypePool& types, TypeId index)
    -> TypeId;

// The type an LRM 7.12 method hands the program an entry's index at -- a `with`
// clause's index (LRM 7.12.4) and what an index locator collects (LRM 7.12.1):
// `int` for an array whose elements a position names, and an associative
// array's index.
[[nodiscard]] auto SeenIndexType(const CompilationUnit& unit, TypeId array)
    -> TypeId;

// The type of the order an ordering method builds and applies, a dynamic array
// of longint positions (LRM 7.12.2).
[[nodiscard]] auto OrderType(const TypePool& types) -> TypeId;

// The type a write of several elements in a row answers what it changed at:
// the position of the first element that took a different value and the one
// past the last, the same position twice where none did (LRM 4.3, 7.6).
[[nodiscard]] auto ChangedRangeType(const TypePool& types) -> TypeId;

// How many values a bit can hold: 0, 1, x and z.
inline constexpr unsigned kBitValueCount = 4;

// The type of the set a count is taken under: a bit holds one of four values,
// each at most once in the set, one per bit position. A set naming fewer
// repeats one it names, which admits nothing twice (LRM 20.9), so every set is
// a value of this one type.
[[nodiscard]] auto BitCountControlType(const TypePool& types) -> TypeId;

}  // namespace lyra::mir
