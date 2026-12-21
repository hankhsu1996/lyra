#pragma once

#include <cstdint>
#include <optional>
#include <span>
#include <string_view>
#include <utility>
#include <variant>

#include "lyra/backend/cpp/precedence.hpp"
#include "lyra/backend/cpp/target_text.hpp"
#include "lyra/base/component_index.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_value.hpp"
#include "lyra/mir/static_data_key.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::backend::cpp {

// Runtime library types for things MIR states as structure rather than as a
// type, so no MIR type maps to them. They are spelled here because this file is
// where every runtime library type is spelled.

// The object that runs a `finally` cleanup from its destructor. C++ has no
// `finally`, so the cleanup is an object declared ahead of the body, and it
// runs however the body is left, a `return` or `break` included.
[[nodiscard]] auto BodyCleanupExtentCppType() -> std::string_view;

// A MIR type, written into the output as its C++ type. An enum is written as
// its base type; there is no C++ enum. It holds a view of the unit, which
// outlives the writing.
class CppType {
 public:
  CppType(const mir::CompilationUnit& unit, mir::TypeId type)
      : unit_(&unit), type_(type) {
  }
  [[nodiscard]] auto Unit() const -> const mir::CompilationUnit& {
    return *unit_;
  }
  [[nodiscard]] auto Type() const -> mir::TypeId {
    return type_;
  }

 private:
  const mir::CompilationUnit* unit_;
  mir::TypeId type_;
};

void WriteOne(TargetText& out, const CppType& spelling);

// What follows a type to say whether it may be written through, ` const` for
// read-only and nothing otherwise. It is written after the type, so it
// qualifies that type whatever the type is, a pointer included.
struct CppConstQualifier {
  support::Mutability of;
};

void WriteOne(TargetText& out, const CppConstQualifier& qualifier);

// A value of the integral type `type`, written as the value its words are: the
// value plane's words and then the unknown plane's, least significant first,
// and a value every bit of which is 0 as the type's own zero, `T::Zero()`,
// which is that value without a word of it written out.
struct CppIntegralLiteral {
  CppType type;
  std::span<const std::uint64_t> value_words;
  std::span<const std::uint64_t> state_words;
};

void WriteOne(TargetText& out, const CppIntegralLiteral& literal);

// A machine integer, written as the number it is: an unsigned one in hex,
// `0xffULL`, since a signed spelling of a large one would be negative, and a
// signed one in decimal, `-5LL`, which a negative one spells as a prefix form.
struct CppMachineIntLiteral {
  std::int64_t value = 0;
  mir::Signedness signedness = mir::Signedness::kSigned;
};

void WriteOne(TargetText& out, const CppMachineIntLiteral& literal);

// How tightly `literal`'s spelling binds: a negative one is a prefix form.
[[nodiscard]] auto PrecedenceOf(const CppMachineIntLiteral& literal)
    -> Precedence;

// What a construction call names before its argument list: usually the type
// itself, `T(args)`; for a shared pointer the function that allocates what it
// holds, and for a library type its class without the qualifier saying whether
// it may be written through, which a functional cast cannot spell.
struct CppConstructorName {
  CppType of;
};

void WriteOne(TargetText& out, const CppConstructorName& constructor);

// How C++ list-initializes a value of a type from every part in order, as
// clang's `InitListExpr` builds one. A structure, a tuple and a machine array
// take the parts in their braces, `T{a, b}`. A fixed-size unpacked array takes
// the C++ array of its elements, `T{std::array<E, N>{a, b}}`: its class is
// built through a constructor, whose parameters a C++ compiler bounds in
// number, while a brace list initializes a C++ array of any length. Any other
// type is not built of its parts and is refused.
struct InitListOfParts {};

struct InitListOfElementArray {
  mir::ArrayShape elements;
};

using InitListSpelling = std::variant<InitListOfParts, InitListOfElementArray>;

[[nodiscard]] auto InitListSpellingAsCpp(
    const mir::CompilationUnit& unit, mir::TypeId type) -> InitListSpelling;

// How C++ names a component of a product by its position, as the product's
// C++ type declares it. A tuple, a record of the language's own values and a
// structure the library declares are the library's product class, whose
// member template `Component<N>()` reaches one. A structure C code reads is a
// plain aggregate whose members are named by their positions. Any other type
// has no components and is refused.
struct ComponentByAccessor {};

struct ComponentByMemberName {};

using ComponentSpelling =
    std::variant<ComponentByAccessor, ComponentByMemberName>;

[[nodiscard]] auto ComponentSpellingAsCpp(
    const mir::CompilationUnit& unit, mir::TypeId type) -> ComponentSpelling;

// A value of `built` list-initialized from its parts, which `write_parts`
// writes separated as a list.
template <typename WriteParts>
void WriteInitList(
    TargetText& out, const CppType& built, WriteParts write_parts) {
  std::visit(
      Overloaded{
          [&](InitListOfParts) {
            Write(out, built, "{");
            write_parts();
            out += "}";
          },
          [&](const InitListOfElementArray& array) {
            Write(
                out, built, "{std::array<",
                CppType(built.Unit(), array.elements.element), ", ",
                array.elements.count, ">{");
            write_parts();
            out += "}}";
          }},
      InitListSpellingAsCpp(built.Unit(), built.Type()));
}

// What says which member a tagged union is built holding, ahead of that
// member's value: `lyra::value::kMemberIndex<I>`, the position a union type's
// constructor takes, as `std::variant`'s takes `std::in_place_index<I>`. The
// constructor places the member at the start of the union's storage with
// every other byte zero.
struct CppTaggedUnionMemberTag {
  base::ComponentIndex member;
};

void WriteOne(TargetText& out, const CppTaggedUnionMemberTag& tag);

// The view of the bits of type `part` a select names in what it is taken on,
// ahead of the argument list naming that and where the bits start:
// `lyra::value::SliceOf<P>`, a proxy for bits that lie at no address of their
// own, as `std::bitset::reference` is for one bit, which an assignment writes
// through and a further select is taken on.
struct CppBitsView {
  CppType part;
};

void WriteOne(TargetText& out, const CppBitsView& view);

// The read of the same bits, ahead of the same argument list:
// `lyra::value::Slice<P>`, answering their value.
struct CppBitsRead {
  CppType part;
};

void WriteOne(TargetText& out, const CppBitsRead& read);

// The type a cast converts `from` into, `(T)x`. Between pointers to two
// classes the conversion follows the derivation joining them, which C++ reads
// only where both classes are defined: the cast notation over a class only
// declared may reinterpret the pointer instead (C++ [expr.cast]/5). So the
// text naming the cast needs each class it passes between defined.
struct CppCastType {
  CppType to;
  CppType from;
};

void WriteOne(TargetText& out, const CppCastType& cast);

// What takes ownership of the storage a `new` allocated for a value, applied
// to the pointer `new` yields: `std::unique_ptr<T>(new T(init))`.
struct CppNewOwner {
  CppType of;
};

void WriteOne(TargetText& out, const CppNewOwner& owner);

// The library function a `new` of an object of the class `built` is, which
// creates it whole and of its class, makes `of` the owner holding it, and then
// enters its constructor with the arguments that follow:
// `lyra::runtime::CreateObject<C>(&sv_definition_C, &C::sv_construct` for a
// class handle, `lyra::runtime::CreateOwned<C>(...` for a uniquely owning
// pointer.
struct CppObjectCreation {
  CppType of;
  CppType built;
};

void WriteOne(TargetText& out, const CppObjectCreation& creation);

// The call creating an object of `built` and entering no constructor.
struct CppUnconstructedObject {
  CppType built;
};
void WriteOne(TargetText& out, const CppUnconstructedObject& creation);

// The library's product of a product type's components, `Tuple<Ts...>`: what a
// tuple is spelled as.
struct CppTupleComponents {
  const mir::CompilationUnit* unit = nullptr;
  std::span<const mir::TypeId> of;
};

void WriteOne(TargetText& out, const CppTupleComponents& components);

// The library type a struct or a union the unit declares is built on: the
// product of its components, `Tuple<Ts...>` -- a struct's members, or an
// untagged union's one storage (LRM 7.3) -- or a tagged union's members
// overlaid under its tag, `TaggedUnion<Ts...>` (LRM 7.3.2).
struct CppRecordBase {
  const mir::CompilationUnit* unit = nullptr;
  const mir::RecordDecl* of = nullptr;
};

void WriteOne(TargetText& out, const CppRecordBase& base);

// The part of every closure the runtime library keeps, which a closure's type
// extends: the definition it is called and ended through.
[[nodiscard]] auto CppClosureBase() -> std::string_view;

// What builds that definition, a constant each closure's type states, from the
// closure's type, `DefinitionOf<C>()`: the library reads the signature of the
// closure's body off the type, and the constant's type follows from it.
[[nodiscard]] auto CppClosureDefinitionOf() -> std::string_view;

// The signature a closure of no known type is called at, `R(Ts...)`, as a
// borrow or a box of one names it.
class CppCallSignature {
 public:
  CppCallSignature(const mir::CompilationUnit& unit, mir::TypeId erased)
      : unit_(&unit), erased_(erased) {
  }
  [[nodiscard]] auto Unit() const -> const mir::CompilationUnit& {
    return *unit_;
  }
  [[nodiscard]] auto Erased() const -> mir::TypeId {
    return erased_;
  }

 private:
  const mir::CompilationUnit* unit_;
  mir::TypeId erased_;
};

void WriteOne(TargetText& out, const CppCallSignature& signature);

// A name written into a file needs its declaration ahead of it, and how the
// name is used says whether a declaration is enough or the definition is
// needed. A class's name says so as it is written, as a struct's does, so what
// a file includes and declares forward is what its own text asked for.

// A class a reference names, as C++: its own name for a class this unit
// defines, `::sv_unit_P::sv_class_c1_C` for one another unit defines, and the
// runtime's name for a library class. An object is reached through a pointer,
// so the name needs the class declared and no more, which the text holding it
// declares itself; a class nested in another is declared only inside that one,
// so its name needs that one's file.
class CppClassRef {
 public:
  CppClassRef(const mir::CompilationUnit& unit, mir::ClassRef ref)
      : unit_(&unit), ref_(std::move(ref)) {
  }
  CppClassRef(const mir::CompilationUnit& unit, mir::ClassId id)
      : CppClassRef(unit, mir::ClassRef{id}) {
  }
  [[nodiscard]] auto Unit() const -> const mir::CompilationUnit& {
    return *unit_;
  }
  [[nodiscard]] auto Ref() const -> const mir::ClassRef& {
    return ref_;
  }

 private:
  const mir::CompilationUnit* unit_;
  mir::ClassRef ref_;
};

void WriteOne(TargetText& out, const CppClassRef& ref);

// The struct holding a run-time-sized container type's implementation of the
// library's traits, which the type's spelling and a call of an item name,
// and whose header each needs.
struct CppImplStruct {
  const mir::CompilationUnit* unit = nullptr;
  mir::TypeId type;
};

void WriteOne(TargetText& out, const CppImplStruct& impl);

// A class named as the base of another (LRM 8.13). C++ lays the derived
// class out over its base, so the name needs the base defined.
struct CppBaseClass {
  CppClassRef of;
};

void WriteOne(TargetText& out, const CppBaseClass& base);

// The table type the class `of` declares, `C::sv_table`, which a class
// extending it declares its own over and a class implementing it, where it is
// an interface, holds a table of; the text naming it needs the class
// defined, as it needs a base.
struct CppDispatchTableOf {
  CppClassRef of;
};

void WriteOne(TargetText& out, const CppDispatchTableOf& table);

// The type a variable of static storage duration is declared as: its own type
// held as an object the program builds and never ends,
// `lyra::runtime::NoDestructor<T>`, which every name of the variable reaches
// as `s.value`. Such a variable lives as long as the simulation (LRM 6.21,
// 8.9), and C++ would otherwise end it at exit while the design's thread can
// still read it.
struct CppNoDestructor {
  CppType of;
};

void WriteOne(TargetText& out, const CppNoDestructor& holder);

// The member of that holder a name of the variable reaches the variable as.
[[nodiscard]] auto CppNoDestructorMember() -> std::string_view;

// What ends an object of the class `of`, a class C++ knows whole: every member,
// then the storage the object was created in,
// `lyra::runtime::EndObjectOf<C>`.
struct CppObjectEnd {
  CppClassRef of;
};

void WriteOne(TargetText& out, const CppObjectEnd& end);

// The static datum `key` as text in the unit names it, qualified by the scope
// it is a member of. Naming a class's definition needs it declared and no
// more, as naming the class does, so the text declares the two forward as the
// unit declaring the class spells them.
struct CppStaticDatumRef {
  const mir::CompilationUnit* unit = nullptr;
  mir::StaticDataKey key;
};

void WriteOne(TargetText& out, const CppStaticDatumRef& datum);

// The definition every object of the class `of` carries (LRM 8.16 asks it
// whether an object is of a class).
struct CppDefinitionOf {
  CppClassRef of;
};

void WriteOne(TargetText& out, const CppDefinitionOf& definition);

// The type of a member of a class's table: a pointer to the entry of a method
// taking what `code` takes after its receiver, handed the object as the root
// every object is, `std::add_pointer_t<R(lyra::runtime::GcObject*, A)>`.
struct CppEntryPointerType {
  const mir::CompilationUnit* unit = nullptr;
  const mir::CallableCode* code = nullptr;
};

void WriteOne(TargetText& out, const CppEntryPointerType& type);

// What a call dispatching on `behavior` names, entered on the object and handed
// the call's arguments: where a class introduced the behavior (LRM 8.20), the
// library's `Dispatch` told the introducer's table and the behavior's member in
// it, `lyra::runtime::Dispatch<B::sv_table, &B::sv_table::f>`; where an
// interface did (LRM 8.26.5), its `InterfaceDispatch`, told also the
// interface's definition, by which the object's class's table for it is
// found, `lyra::runtime::InterfaceDispatch<I::sv_table, &I::sv_table::f,
// &sv_definition_I>`.
struct CppDispatchCallee {
  const mir::CompilationUnit* unit = nullptr;
  mir::VirtualSlot behavior;
};

struct CppInterfaceDispatchCallee {
  const mir::CompilationUnit* unit = nullptr;
  mir::VirtualSlot requirement;
};

void WriteOne(TargetText& out, const CppDispatchCallee& callee);
void WriteOne(TargetText& out, const CppInterfaceDispatchCallee& callee);

// How C++ dereferences a value of this type. A pointer takes the indirection
// operator built in; a `ref` to a cell (LRM 23.3.3.2) and a write in progress
// take it through the `operator*` and `operator->` their library types declare.
// A reference owning nothing declares neither, being one type whatever it
// refers to, so it is opened as the class the code assumes, what reaches
// through it having already refused a null one (LRM 25.9). A class handle is
// never dereferenced: MIR opens it by the library's call, which answers a
// pointer. Any other type reaches nothing to dereference and is refused. A
// reference is already its referent wherever C++ names it ([expr.type]), so
// opening one writes nothing.
struct DerefByOperator {};

struct DerefAsClass {
  mir::TypeId pointee;
};

struct DerefImplicit {};

using DerefSpelling =
    std::variant<DerefByOperator, DerefAsClass, DerefImplicit>;

[[nodiscard]] auto DerefSpellingAsCpp(
    const mir::CompilationUnit& unit, mir::TypeId type_id) -> DerefSpelling;

// C++'s indirection over a value of `pointer_type`, `(*p)` ([expr.unary.op]),
// `r.Deref<T>()` for a reference owning nothing, or `r` itself for a
// reference. `write_pointer` writes the pointer and is told the precedence its
// position needs.
template <typename WritePointer>
void WriteDeref(
    TargetText& out, const mir::CompilationUnit& unit, mir::TypeId pointer_type,
    WritePointer write_pointer) {
  std::visit(
      Overloaded{
          [&](DerefByOperator) {
            out += "(*";
            write_pointer(Precedence::kPrefix);
            out += ")";
          },
          [&](const DerefAsClass& as) {
            write_pointer(Precedence::kPostfix);
            Write(out, ".Deref<", CppType(unit, as.pointee), ">()");
          },
          [&](DerefImplicit) { write_pointer(Precedence::kPostfix); }},
      DerefSpellingAsCpp(unit, pointer_type));
}

// A member access through what `pointer_type` designates, up to the member's
// name: `p->`, which C++ defines as `(*p).` ([expr.ref]), `r.Deref<T>().` for
// a reference owning nothing, or `r.` for a reference. `write_pointer` writes
// the pointer and is told the precedence its position needs.
template <typename WritePointer>
void WriteArrowAccess(
    TargetText& out, const mir::CompilationUnit& unit, mir::TypeId pointer_type,
    WritePointer write_pointer) {
  write_pointer(Precedence::kPostfix);
  std::visit(
      Overloaded{
          [&](DerefByOperator) { out += "->"; },
          [&](const DerefAsClass& as) {
            Write(out, ".Deref<", CppType(unit, as.pointee), ">().");
          },
          [&](DerefImplicit) { out += "."; }},
      DerefSpellingAsCpp(unit, pointer_type));
}

// How C++ hands a body the object it runs against, as the body's receiver of
// this type holds it. C++ hands a member function it as `this`, a pointer that
// is read-only exactly where the function is qualified `const` ([class.this]),
// so a receiver pointing at its object is bound from `this` and one referring
// to it from `*this`, the function read-only where the receiver is. A body
// taking its object over is handed a box, which `this` cannot be, so it is a
// static member function taking the box as its first parameter. A body handed
// a type of the library's -- the reference to a variable's storage, which
// carries the variable as well as the place (LRM 6.5) -- is a non-member
// function declared after its type, taking that value as its first parameter,
// since a library type may need its object's type complete, which a class is
// not within its own definition. Any other type holds no object and is
// refused.
struct ReceiverFromThis {
  support::Mutability object;
  std::string_view bound_from;
};

struct ReceiverAsParameter {};

struct ReceiverOfNonMemberFunction {};

using ReceiverSpelling = std::variant<
    ReceiverFromThis, ReceiverAsParameter, ReceiverOfNonMemberFunction>;

[[nodiscard]] auto ReceiverSpellingAsCpp(
    const mir::CompilationUnit& unit, mir::TypeId receiver_type)
    -> ReceiverSpelling;

// The same for a body of a type, which is handed no object where its caller
// enters it on none (LRM 8.10), or hands it a scope it narrows itself.
[[nodiscard]] auto MemberReceiverOf(
    const mir::CompilationUnit& unit, const mir::CallableCode& code)
    -> std::optional<ReceiverSpelling>;

// How a value of a type that names nothing is written (LRM 8.4, 6.14). An
// object reference and a reference owning nothing are values of their own
// types, `T{}`; a pointer and a code address are the null address. Any other
// type has no such value on this target and is refused as unsupported.
struct NullAsEmptyValue {
  mir::TypeId type;
};

struct NullAsNullAddress {};

using NullSpelling = std::variant<NullAsEmptyValue, NullAsNullAddress>;

[[nodiscard]] auto NullSpellingAsCpp(
    const mir::CompilationUnit& unit, mir::TypeId type)
    -> diag::Result<NullSpelling>;

void WriteNull(
    TargetText& out, const mir::CompilationUnit& unit,
    const NullSpelling& spelling);

}  // namespace lyra::backend::cpp
