#pragma once

#include <cstdint>
#include <functional>
#include <map>
#include <optional>
#include <span>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/base/translation.hpp"
#include "lyra/lir/class_id.hpp"
#include "lyra/lir/closure_id.hpp"
#include "lyra/lir/constant_id.hpp"
#include "lyra/lir/function.hpp"
#include "lyra/lir/function_id.hpp"
#include "lyra/lir/function_registry.hpp"
#include "lyra/lir/integral_constant.hpp"
#include "lyra/lir/record_id.hpp"
#include "lyra/lir/referent.hpp"
#include "lyra/lir/type.hpp"
#include "lyra/lir/type_id.hpp"
#include "lyra/lir/value_step.hpp"
#include "lyra/support/class_name.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/library_trait.hpp"
#include "lyra/support/linkage.hpp"
#include "lyra/support/value_operation.hpp"
#include "lyra/support/value_step.hpp"

namespace lyra::lir {

// An operation of a type no declaration states it for: the type, which
// operation, and the types it is instantiated at.
struct TypeOperation {
  TypeId type;
  support::ValueOperation answers;
  std::vector<TypeId> arguments = {};
  auto operator<=>(const TypeOperation&) const = default;
};

// The operations of types something finds a unit uses, each call answering what
// the unit gained since the last.
using UsedTypeOperations = std::function<std::vector<TypeOperation>()>;

// A typed member of whatever declares it -- the storage a member place reaches
// by a member projection. Its position in the declaring list is its member
// identity there, and it carries no other, because nothing below here reaches a
// member by a name. Where it sits in the value is decided below this layer,
// when the declaration is laid out. A member of a class begins, as an object is
// created, holding what `initializer` answers, a function taking nothing, or
// as its type does where it has none.
struct Member {
  TypeId type;
  std::optional<FunctionId> initializer = std::nullopt;
};

struct Constant;

// A machine integer, at the width of whatever it is placed in.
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

// An address naming nothing.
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
// is a structure of its own given as a record of its own.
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

// One value the unit settled before the program runs, and its type. It is data
// of this artifact alone, which nothing outside it names, so it carries no
// symbol: a target places it where it likes, as clang does an unnamed constant.
struct ConstantDecl {
  TypeId type;
  Constant value;
};

// Read-only data this unit defines, linked under `symbol` and holding
// `initializer`, a value of `type`, from before the program starts. Everything
// naming it from another artifact does so by that symbol, which is stated here
// and composed nowhere below.
struct GlobalConstant {
  std::string symbol;
  support::Linkage linkage = support::Linkage::kInternal;
  TypeId type;
  Constant initializer;
};

// One behavior an object of a class dispatches on (LRM 8.20) and the body
// answering it, none where the class leaves it abstract (LRM 8.21) and for a
// class another unit defines, whose table this unit lays out nothing of.
struct DispatchedBehavior {
  StatedDispatchRef behavior;
  std::optional<TableBody> answered_by;
};

// What an object of a class answers the methods one interface declares
// itself with (LRM 8.26.5), in the order it declares them.
struct InterfaceTable {
  TypeId of;
  std::vector<std::optional<TableBody>> answered_by;
};

// One compiled class: its identity, the members it declares and what an object
// of it dispatches on -- what a target needs to hold a value of it, lay one out
// and lay out its tables. Which body each behavior runs is resolved above, and
// only where each lies in a table is the target's.
//
// A class states its own members and not its base's. What a value of it holds
// is read from the lineage, which is what keeps one declaration's meaning
// independent of what extends it. What its constructor links under and what its
// definition links under are two different symbols over the same parts, each
// composed by the one function that owns its category.
struct Class {
  // The unit that defines the class, where it is another unit's. Such a class
  // is declared here, as that unit published it: its members at the slots that
  // class gave them -- the ones another unit may name first, then its `local`
  // ones, which this unit never names but a class of it extending this one is
  // placed after. This unit emits nothing of it.
  std::optional<std::string> defining_unit;
  // The path another unit reaches this class by, or its place among the
  // classes the lowering built for its own use, which nothing outside this unit
  // names. Every symbol qualified by this class is composed from it, and the
  // two ranges never meet.
  support::ClassName identity;
  // How everything this class links under is linked: its definition, how its
  // objects are created and ended, and its bodies.
  support::Linkage linkage = support::Linkage::kExternal;
  // The type of what this class's members are placed after -- the class it
  // extends, of this unit or another, or a class of the runtime library -- and
  // absent for an interface, which holds no storage and of which no value
  // is built.
  std::optional<TypeId> base;
  std::vector<Member> members;
  // Every behavior an object of the class dispatches on: those of the class it
  // extends first, in that class's order, then those it introduces, in the
  // order it declares them.
  std::vector<DispatchedBehavior> dispatch;
  // Each interface an object of the class is also an object of, once
  // however many ways it is reached (LRM 8.26.6.3). Empty for a class another
  // unit defines.
  std::vector<InterfaceTable> interface_tables;
};

// One compiled closure: the captures it holds and the one body that reads them.
// Its captures are initialized where a value of it is built rather than by a
// body of its own, and nothing dispatches on it, so it shares the member
// vocabulary with a class and no part of its interface.
// It carries no name: the source declares no closure, so its position in its
// unit is the whole of its identity and what it links under is composed from
// that.
struct Closure {
  std::vector<Member> captures;
  FunctionId invoke{};
};

// The function of the unit a record answers one operation on its whole value
// with.
struct RecordMethod {
  support::ValueOperation answers;
  FunctionId function;
};

// Which aggregate a record is laid out as: a structure (LRM 7.2), which is
// also what an untagged union is, the structure of its one storage (LRM 7.3),
// or a tagged union, its members overlaid and then its tag (LRM 7.3.2).
enum class RecordKind : std::uint8_t {
  kStruct,
  kTaggedUnion,
};

// A structure or a union a unit declares: which declaration of its unit it is,
// which is what another unit reaches it by, which aggregate it is, its
// components' types in position order (an untagged union's one storage), and
// the function it answers each operation on a whole value with.
//
// The runtime asks the same questions of values it holds, and it was compiled
// before the type existed, so a target hands it these methods along with the
// functions the unit states for each step of a value's life, and where the
// components lie, which the target lays out.
struct RecordDecl {
  // The unit that defines the record, where it is another unit's. Such a
  // record is declared here as this unit read it, and its methods are that
  // unit's, so it lists none and this unit emits nothing of it.
  std::optional<std::string> defining_unit;
  support::DefPath path;
  // How everything this record links under is linked: its type and its
  // methods.
  support::Linkage linkage = support::Linkage::kExternal;
  RecordKind kind;
  std::vector<TypeId> elements;
  std::vector<RecordMethod> methods;
};

// Storage this unit defines that no instance owns: one cell for the whole
// program, reached by its linkage symbol rather than through a receiver.
// `type` is the storage's own type, which is what tells whoever realizes it
// what to build; a reference to it is an operand typed as a pointer to that.
// The unit that declares the storage lists it, and only that unit does, so
// every referrer -- this one included -- names it and none defines it twice.
struct StaticStorage {
  std::string symbol;
  TypeId type;
};

// The LIR of one compilation unit: its own type graph, its classes and those of
// other units it compiled against, its closures, its records and those of
// other units it holds values of, the storage it shares program-wide, every
// function it compiles, and the class its object tree is rooted at, when it
// roots one -- a unit that declares only a namespace compiles functions and
// roots no objects. Self-contained -- it holds no reference to the MIR it was
// lowered from.
//
// Every body is a function here, whatever declared it, and its position is the
// identity a call names. A class reaches its own bodies the same way any other
// caller does.
struct CompilationUnit {
  // The unit's own name, carried from the program this one was lowered from.
  // Every identity below indexes a pool this unit owns and numbers from zero,
  // so a reader holding two units needs the pool named to know which one an id
  // belongs to.
  std::string name;
  // Which body of the unit this is, carried the same way: what only this body
  // holds is linked under it, and it is the artifact's name.
  std::string body_name;
  TypePool types;
  base::Registry<Class, ClassId> classes;
  base::Registry<Closure, ClosureId> closures;
  base::Registry<RecordDecl, RecordId> records;
  // The types of the members of each structure of the runtime library, by its
  // declaration, in the order the library declares them, as the unit this one
  // was lowered from states them.
  std::map<support::LibraryDecl, std::vector<TypeId>> library_records;
  FunctionRegistry functions;
  // Each operation of a type no declaration states it for that the unit needs,
  // with the function answering it -- an array's operations on a whole value
  // (LRM 7.4.2), an array's element default (LRM 7.4.5, 7.5.1). None where the
  // language gives the type no such operation.
  std::map<TypeOperation, std::optional<FunctionId>> type_operations;
  // The function carrying out each step of a value's life the unit states for
  // a type, by the type and the step: what copying, moving, writing over and
  // ending a value of the type does, built from its parts. A step of a value
  // calls it, and code compiled before the type existed reaches it through
  // the type's table.
  std::map<std::pair<TypeId, support::ValueStep>, FunctionId> type_steps;
  // The library's traits each type implements, as the unit this one was
  // lowered from states the type's implementation; a type implementing none
  // has no entry.
  std::map<TypeId, std::vector<const support::LibraryTrait*>>
      implemented_traits;
  std::vector<StaticStorage> static_storage;
  // Read-only data the unit defines under a symbol: the definition of each
  // class the unit defines, which the runtime library reads of it, under the
  // class's definition symbol and linked as the class is; the record of what
  // each callable the unit defines accesses, linked as the callable is; and,
  // in the unit a build writes beside a body's code, each static datum
  // recording a place that code names. The
  // tables a class's objects dispatch through are not among them: the class
  // states what they hold and a target lays them out.
  std::vector<GlobalConstant> definitions;
  // Each value the unit settled before the program runs, which an operand, a
  // definition or another constant names: integral values, enumeration member
  // tables, the tables a definition points at.
  base::Translation<ConstantId, ConstantDecl> constants;
  std::optional<ClassId> root;
};

// The components' types of the record `record`, wherever it was declared, in
// position order: a structure's members, an untagged union's one storage, a
// tagged union's members.
[[nodiscard]] inline auto RecordElements(
    const CompilationUnit& unit, RecordId record) -> std::span<const TypeId> {
  return unit.records.Get(record).elements;
}

// Which aggregate the record `record` is, wherever it was declared.
[[nodiscard]] inline auto RecordKindOf(
    const CompilationUnit& unit, RecordId record) -> RecordKind {
  return unit.records.Get(record).kind;
}

// The record declaration `type` is, and nothing for any other type.
[[nodiscard]] inline auto RecordOf(const Type& type) -> const RecordId* {
  if (const auto* record = type.As<RecordType>()) {
    return &record->declaration;
  }
  return nullptr;
}

// Which aggregate `type` is, where it is a record, and nothing for any other
// type.
[[nodiscard]] inline auto RecordKindOf(const CompilationUnit& unit, TypeId type)
    -> std::optional<RecordKind> {
  const RecordId* record = RecordOf(unit.types.Get(type));
  if (record == nullptr) {
    return std::nullopt;
  }
  return RecordKindOf(unit, *record);
}

// The components of a product -- a tuple, a structure or a structure of machine
// data, which are reached the same way -- or nothing for a type that is no
// product.
[[nodiscard]] inline auto ProductElements(
    const CompilationUnit& unit, TypeId type)
    -> std::optional<std::span<const TypeId>> {
  using Elements = std::optional<std::span<const TypeId>>;
  const auto none = []() -> Elements { return std::nullopt; };
  return unit.types.Get(type).Visit(
      Overloaded{
          [](const TupleType& t) -> Elements {
            return std::span<const TypeId>{t.elements};
          },
          [](const MachineStructType& t) -> Elements {
            return std::span<const TypeId>{t.elements};
          },
          // A record is a product where it is a structure; a tagged union's
          // members are overlaid rather than side by side.
          [&](const RecordType& t) -> Elements {
            switch (RecordKindOf(unit, t.declaration)) {
              case RecordKind::kStruct:
                return RecordElements(unit, t.declaration);
              case RecordKind::kTaggedUnion:
                return std::nullopt;
            }
            throw InternalError("lir: unknown record kind");
          },
          // A sequence of one type, a scalar, an address, or a declaration
          // reached through a handle: none is parts side by side.
          [&](const ArrayType&) { return none(); },
          [&](const MachineSpanType&) { return none(); },
          [&](const LibraryType&) { return none(); },
          [&](const IntegralType&) { return none(); },
          [&](const RealType&) { return none(); },
          [&](const MachineCStringType&) { return none(); },
          [&](const MachineBoolType&) { return none(); },
          [&](const MachineIntType&) { return none(); },
          [&](const MachineFloatType&) { return none(); },
          [&](const VoidType&) { return none(); },
          [&](const PointerType&) { return none(); },
          [&](const ManagedRefType&) { return none(); },
          [&](const UnmanagedRefType&) { return none(); },
          [&](const CoroutineType&) { return none(); },
          [&](const MachineFunctionType&) { return none(); },
          [&](const ErasedCallableType&) { return none(); },
          [&](const ObjectType&) { return none(); },
          [&](const ClosureType&) { return none(); }});
}

// The members of the tagged union `type` is, in declaration order, each lying
// at the start of the union's storage (LRM 7.3.2), and nothing for any other
// type.
[[nodiscard]] inline auto OverlaidMembers(
    const CompilationUnit& unit, TypeId type)
    -> std::optional<std::span<const TypeId>> {
  const RecordId* record = RecordOf(unit.types.Get(type));
  if (record == nullptr) {
    return std::nullopt;
  }
  switch (RecordKindOf(unit, *record)) {
    case RecordKind::kStruct:
      return std::nullopt;
    case RecordKind::kTaggedUnion:
      return RecordElements(unit, *record);
  }
  throw InternalError("lir: unknown record kind");
}

// Whether `type` is a tagged union, whose member is chosen by its tag (LRM
// 7.3.2).
[[nodiscard]] inline auto IsTaggedUnion(
    const CompilationUnit& unit, TypeId type) -> bool {
  return OverlaidMembers(unit, type).has_value();
}

// The parts a component step reaches in a value of `type`, by position: a
// structure's components -- an untagged union's one storage among them -- a
// tagged union's members, a tuple's components, the members of a structure of
// machine data, or the members of a structure of the runtime library; nothing
// for any other type.
[[nodiscard]] inline auto ComponentTypes(
    const CompilationUnit& unit, TypeId type)
    -> std::optional<std::span<const TypeId>> {
  using Parts = std::optional<std::span<const TypeId>>;
  const auto none = []() -> Parts { return std::nullopt; };
  return unit.types.Get(type).Visit(
      Overloaded{
          [](const TupleType& t) -> Parts {
            return std::span<const TypeId>{t.elements};
          },
          [](const MachineStructType& t) -> Parts {
            return std::span<const TypeId>{t.elements};
          },
          [&](const RecordType& t) -> Parts {
            return RecordElements(unit, t.declaration);
          },
          // A type of the library has members a step reaches where the
          // library states it as a structure.
          [&](const LibraryType& t) -> Parts {
            const auto found = unit.library_records.find(t.decl);
            if (found == unit.library_records.end()) return std::nullopt;
            return std::span<const TypeId>{found->second};
          },
          // A sequence of one type, a scalar, an address, or a declaration
          // reached through a handle: none has components a step reaches.
          [&](const ArrayType&) { return none(); },
          [&](const MachineSpanType&) { return none(); },
          [&](const IntegralType&) { return none(); },
          [&](const RealType&) { return none(); },
          [&](const MachineCStringType&) { return none(); },
          [&](const MachineBoolType&) { return none(); },
          [&](const MachineIntType&) { return none(); },
          [&](const MachineFloatType&) { return none(); },
          [&](const VoidType&) { return none(); },
          [&](const PointerType&) { return none(); },
          [&](const ManagedRefType&) { return none(); },
          [&](const UnmanagedRefType&) { return none(); },
          [&](const CoroutineType&) { return none(); },
          [&](const MachineFunctionType&) { return none(); },
          [&](const ErasedCallableType&) { return none(); },
          [&](const ObjectType&) { return none(); },
          [&](const ClosureType&) { return none(); }});
}

}  // namespace lyra::lir
