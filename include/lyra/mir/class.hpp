#pragma once

#include <map>
#include <optional>
#include <span>
#include <string>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/mir/callable.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/constant_value.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/field.hpp"
#include "lyra/mir/lexical_scope_ordinal.hpp"
#include "lyra/mir/static_property_id.hpp"
#include "lyra/mir/static_variable_id.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/class_name.hpp"
#include "lyra/support/data_object.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/library_callback.hpp"
#include "lyra/support/scope_kind.hpp"

namespace lyra::mir {

// The bodies through which a reader reaching the design by name reaches a data
// object whose storage is of one type -- a variable's cell, a net, a `ref`
// port's reference -- built once for that type in the unit and shared by every
// data object of it: one settles a selection by the types alone, and the rest
// are handed the storage, as code of no type that each reads as the type it
// was built for, and what the reader gave: one hands the serializer the value
// of the part a selection names, one writes that part what the deserializer
// holds as the design's own write of it does, one forces positions of that
// part to what the deserializer holds and one releases them (LRM 38.34,
// 10.6.2), each answering what it came to, and one hands the subscriber the
// trigger a wait for a change of it enrols. Each hands the value on to the
// bodies of its type, which reach a part one step at a time.
struct DataObjectOperations {
  CallableId settle;
  CallableId read;
  CallableId write;
  CallableId force;
  CallableId release;
  CallableId subscribe;

  auto operator==(const DataObjectOperations&) const -> bool = default;
};

// Where storage a scope describes lies: a field of each instance of the
// scope's class, or, for a namespace, which keeps what it describes as
// variables of the program, one of those.
using StorageLocation = std::variant<ClassFieldTarget, StaticVariableId>;

// Where a reader by name finds a described data object's value, as a DWARF
// entry states a location or a constant value (`DW_AT_location`,
// `DW_AT_const_value`): in storage, where it lies and the bodies reaching
// storage of its type -- for a constant each object holds, the reading body
// alone, since it holds the value elaboration gave it for the whole run (LRM
// 37.28 detail 1); or, for a constant every object of the body holds alike,
// the value itself in the reader's terms (LRM 38.15) -- the binary digits of
// an integral value from the most significant, without the 0 digits leading
// them, which a reader puts back up to the value's width, a real, or a text --
// or `$`, which represents no value (LRM 6.20.2.1), or none where no format
// carries it, as for an unpacked aggregate, or where no constant is yet formed
// of its type.
struct StoredValue {
  StorageLocation location;
  DataObjectOperations operations;

  auto operator==(const StoredValue&) const -> bool = default;
};
struct StoredConstant {
  StorageLocation location;
  CallableId read;

  auto operator==(const StoredConstant&) const -> bool = default;
};
struct FixedBits {
  std::string binary_digits;

  auto operator==(const FixedBits&) const -> bool = default;
};
struct FixedReal {
  FloatingValue value;

  auto operator==(const FixedReal&) const -> bool = default;
};
struct FixedText {
  std::string text;

  auto operator==(const FixedText&) const -> bool = default;
};
struct UnboundedValue {
  auto operator==(const UnboundedValue&) const -> bool = default;
};
struct NoValue {
  auto operator==(const NoValue&) const -> bool = default;
};
using DescribedValue = std::variant<
    StoredValue, StoredConstant, FixedBits, FixedReal, FixedText,
    UnboundedValue, NoValue>;

// One data object a scope describes (LRM 21.7.1.2, 37.28): what its
// declaration states -- the name it is declared under as a hierarchical name
// writes it (LRM 23.6), the net type it is declared with, none for a variable,
// how a constant is declared, none for what is not one, whether it is a
// variable declared `const`, whether it is the name a `ref` port gives the
// variable connected to it, and the address of its type as the source declared
// it -- each port of the scope connecting it, the position among the scope's
// lexical scopes of the block, task or function enclosing it, and where its
// value is found.
struct DescribedDataObject {
  std::string name;
  std::optional<support::NetType> net_type;
  std::optional<support::DeclaredParameter> parameter;
  bool constant = false;
  bool reference = false;
  PointerValue typespec;
  std::vector<support::DescribedPort> ports;
  std::optional<LexicalScopeOrdinal> enclosing;
  DescribedValue value;

  auto operator==(const DescribedDataObject&) const -> bool = default;
};

// A type parameter a scope declares (LRM 6.20.3, 37.28): the name it is
// declared under as a hierarchical name writes it (LRM 23.6), the position
// among the scope's lexical scopes of the block, task or function enclosing it,
// the type it settled to with its typedef aliases kept, none for a
// covergroup's, the type its declaration defaults to, none where it states
// none, each by its address, and whether it is local.
struct DescribedTypeParameter {
  std::string name;
  std::optional<LexicalScopeOrdinal> enclosing;
  std::optional<PointerValue> typespec;
  std::optional<PointerValue> default_typespec;
  bool local = false;

  auto operator==(const DescribedTypeParameter&) const -> bool = default;
};

// A defparam a scope declares (LRM 23.10.1, 37.28): the hierarchical name of
// the parameter it sets, from the declaring scope where the parameter lies
// inside it and from a top-level scope otherwise.
struct DescribedDefParam {
  std::string target;
  bool from_declaring = false;

  auto operator==(const DescribedDefParam&) const -> bool = default;
};

// What a parameter value assignment gives the parameter it overrides (LRM
// 37.28 `vpiRhs`): an expression for a value parameter, which no field carries
// yet, or for a type parameter the address of the type, none for a
// covergroup's.
struct AssignedExpression {
  auto operator==(const AssignedExpression&) const -> bool = default;
};
struct AssignedType {
  std::optional<PointerValue> typespec;

  auto operator==(const AssignedType&) const -> bool = default;
};

// One parameter value assignment that gave a parameter of an instance a scope
// declares its value (LRM 23.10.2, 37.28), the instantiation's own or the
// configuration's that takes its place (LRM 33.4.3): the record of the
// instance or the array of them it declares, among the scope's elaborated
// records, the name of the parameter it overrides, whether it named it rather
// than taking its position, and what it assigns.
struct DescribedParamAssign {
  ConstantId instance;
  std::string parameter;
  bool by_name = false;
  std::variant<AssignedExpression, AssignedType> assigned;

  auto operator==(const DescribedParamAssign&) const -> bool = default;
};

// One scope a scope of the design hierarchy declares that the run builds
// nothing for (LRM 37.12): what kind of declaration it is, the name it
// declares, none for a block the source did not name, the position among the
// scope's lexical scopes of the one it lies inside, which comes before it, and
// where the target a disable of it ends lies (LRM 9.6.2), none for one that
// owns no target in the scope.
struct LexicalScope {
  support::LexicalScopeKind kind{};
  std::optional<std::string> name;
  std::optional<LexicalScopeOrdinal> enclosing;
  std::optional<StorageLocation> disable_target;

  auto operator==(const LexicalScope&) const -> bool = default;
};

// What a scope of the design hierarchy states of itself (LRM 37.10, 37.12):
// the record of the definition it comes from, the record of each scope it
// declares that the run builds, a constant of the unit, each scope it builds
// nothing for, each data object it declares, the static prefix naming the whole
// of each variable and net it declares that some statement of the design may
// take over (LRM 10.6), a constant of the unit, each type parameter, each
// defparam, each parameter its instantiations assign, and each DPI-C export it
// declares -- the C identifier the foreign side calls it by and the body it
// reaches (LRM 35.5.3) -- each in the order it lists them.
struct ScopeDeclarations {
  ConstantId definition;
  std::vector<ConstantId> elaborated;
  std::vector<LexicalScope> lexical;
  std::vector<DescribedDataObject> data_objects;
  std::vector<ConstantId> may_be_taken_over;
  std::vector<DescribedTypeParameter> type_parameters;
  std::vector<DescribedDefParam> def_params;
  std::vector<DescribedParamAssign> param_assigns;
  std::vector<NamedCallable> exports;

  auto operator==(const ScopeDeclarations&) const -> bool = default;
};

// A class static property (LRM 8.9): a mutable type-associated storage cell
// the class owns, shared by every object of it. Only a class that is a type of
// no instance owns one; the static properties of a class that is a type of
// instances are its run-time classes' (LRM 8.25).
// What the cell starts out holding is a design-init fact (LRM 10.5) and is not
// on this declaration: the assignment lands in the bring-up of the namespace
// unit declaring the class. Initializer timing and per-cell identity are
// separate concerns, and a statement list is the one home a backend reads for
// either.
// It carries no name, for the reason a field carries none: the pool also takes
// what a class's bodies keep for the whole class, and those cells the source
// never declared.
struct StaticPropertyDecl {
  TypeId type;
};

// One entry of the relation between a class and the type-associated storage it
// answers by name: the name the source reaches it by within the class -- a
// static property, or a static variable one of its methods declares (LRM
// 6.21) -- and the cell it reaches.
struct NamedStaticProperty {
  support::QualifiedName name;
  StaticPropertyId slot;
};

// The name `slot` answers to among `named`, or nothing where nothing names it.
[[nodiscard]] inline auto NameOf(
    std::span<const NamedStaticProperty> named, StaticPropertyId slot)
    -> const support::QualifiedName* {
  for (const NamedStaticProperty& entry : named) {
    if (entry.slot == slot) {
      return &entry.name;
    }
  }
  return nullptr;
}

// One behavior of an interface a class answers (LRM 8.26.2), and the
// behavior of the class's lineage answering it, each named the way a call
// names one. A class extending this one that takes the answering behavior over
// answers the interface's with its own body too. Nothing answers it where an
// abstract class leaves the implementation to a class extending it.
struct ConformingBehavior {
  VirtualSlot interface_behavior;
  std::optional<VirtualSlot> answered_by;
};

// A method the class defines that something reaches without knowing the
// object's class, and the body of the class through which it is entered on an
// object handed over as the root every object is.
struct MethodEntry {
  CallableId method;
  CallableId entry;
};

// One behavior an object of a class dispatches on (LRM 8.20) and the method
// whose entry answers it on such an object: the one the nearest class of its
// lineage gives, or none where the class leaves the behavior abstract (LRM
// 8.21).
struct DispatchedBehavior {
  VirtualSlot behavior;
  std::optional<CallableId> answered_by;
};

// What an object of a class answers the methods one interface declares
// itself with (LRM 8.26.5), in the order it declares them: for each, the method
// of the class's lineage whose entry answers it, or none where an abstract
// class leaves it.
struct InterfaceTable {
  ClassId of;
  std::vector<std::optional<CallableId>> answered_by;
};

struct Class {
  // The unit that defines the class, where it is another unit's. Such a class
  // is declared here and defined there, as an imported declaration is: its
  // fields are its storage as that unit published it, the named ones first and
  // the rest by type alone; the callables it declares and its construction
  // state what each takes and, for a method, its name and dispatch, and no
  // body; and it has no constant or record value here, which are that unit's
  // to emit.
  //
  // What the class declares among the unit's callables is read off their
  // owners, which name the class, so a class still being built already
  // declares them.
  std::optional<std::string> defining_unit;
  // Which of the specializations of a generic class sharing `defining_unit`
  // the class is of (LRM 8.25), told apart by this unit alone. One definition
  // serves them all, while what each declares is stated at types of its own, so
  // this unit declares one per specialization it names, a sibling of its own
  // among them. Absent for any other class.
  std::optional<std::string> specialization;
  // The path another unit reaches this class by, for a class the source
  // declared (LRM 8.3) and for what a scope of the design hierarchy published,
  // which a hierarchical name reaches (LRM 23.6); for a class the lowering
  // builds for its own use, which nothing outside this unit names, its place
  // among those. It is the class's identity, which is why it sits here rather
  // than in a relation: what a referrer resolves and what a symbol is made from
  // are the same steps.
  support::ClassName identity;
  std::optional<ClassRef> base;
  // The interfaces the class's declaration names, in the order written. A
  // value of the class is also a value of each, of every interface those
  // extend, and of whatever its base is; none of that is restated here.
  std::vector<ClassId> implements;
  // For each behavior of each interface a value of this class is also a value
  // of, what answers it. Empty for an interface, which answers nothing.
  std::vector<ConformingBehavior> conforming;
  // The entry of each method of this class that takes part in dispatch or
  // answers what the runtime library asks of an object. Empty for a class
  // another unit defines, whose entries are named by their methods.
  std::vector<MethodEntry> entries;
  // What an object of the class runs for each behavior it dispatches on: those
  // of the class it extends first, in that class's order, then those it
  // introduces, in the order it declares them -- so a class extending another
  // lists each of the other's behaviors in the same order. A class another unit
  // defines lists its behaviors and answers none.
  std::vector<DispatchedBehavior> dispatch;
  // What an object of the class answers each interface it is also an
  // object of with (LRM 8.26), each interface once however many ways it
  // is reached (LRM 8.26.6.3). Empty for an interface and for a class
  // another unit defines.
  std::vector<InterfaceTable> interface_tables;
  bool is_final = false;
  bool is_interface = false;
  TypeId self_pointer_type;
  // What a class realizing a scope of the design hierarchy states of its
  // instances, which the class's own definition points the runtime at. Absent
  // for every other class.
  std::optional<ScopeDeclarations> scope_declarations;
  base::Arena<FieldDecl, FieldId> fields;
  // The identifiers the source wrote for storage this class holds, each paired
  // with the field it reaches. A declared variable, an instance and a signal a
  // scope offers take part; the storage a lowering synthesized for its own use
  // does not, which is what makes "did the source write this" a question the
  // class answers rather than one a consumer reads out of a spelling.
  std::vector<NamedField> named_fields;
  // The classes this one structurally owns -- the children it builds. Each
  // names a registry identity, in construction order. Ownership of the
  // declarations is the unit's registry; this is the containment relation over
  // those identities. Where a backend places a class is the backend's own
  // affair and is not stated here.
  std::vector<ClassId> contained;
  // The class's static properties (LRM 8.9): mutable type-associated storage
  // cells shared by every instance. Peer to `fields` on the instance-versus-
  // type-associated axis: a static property is one cell owned by the type,
  // never a member replicated into each instance.
  base::Arena<StaticPropertyDecl, StaticPropertyId> static_properties;
  // The identifiers the source declared for type-associated storage this class
  // holds. A property the source wrote takes part; a cell a body keeps for the
  // whole class does not.
  std::vector<NamedStaticProperty> named_static_properties;
  // The names this class answers and which body each reaches (LRM 8.3, one
  // name space over a class's members). A method the source declared is here
  // because its symbol is spelled from that name, the one a call site outside
  // this unit spells where this is the class it names. A body the compiler
  // synthesized is here only where its kind gives it a name every unit spells
  // alike, as a covergroup's operations have; one another unit calls for a
  // role of its own is spelled by the role.
  std::vector<NamedCallable> named_callables;
  // The bodies of this class the runtime library calls on its objects (LRM
  // 18.6, and the phases a scope is driven through), each under the callback
  // it answers. A body answering one is no method of the source and takes no
  // part in dispatch; the library finds it through the class's definition.
  std::map<support::LibraryCallback, CallableId> library_callbacks;
  // The field an object of a class with run-time classes (LRM 6.22, 8.25)
  // records the one it was made of in, which the first class of a lineage
  // recording one declares and every class extending that one has by
  // inheritance. None for any other class.
  std::optional<FieldId> run_time_class;
  // The class each run-time class of this one makes the object holding its
  // static properties of (LRM 8.9), or a class extending it: a field for each,
  // in the order this one declares them. None for a class with no run-time
  // class, which keeps them itself.
  std::optional<ClassId> statics;
  // The body recording in an object being created of a covergroup's class what
  // declares the covergroup, where that tells its type from others (LRM 6.22,
  // 8.25, 19.3), which whatever creates the object and every class extending
  // this one call, from any unit; none for any other class.
  std::optional<CallableId> declarer_recorder;
  // The body assigning to an object of the class what each property holds in
  // another object of it (LRM 8.12), as C++'s implicit copy assignment assigns
  // each member, after the one of the class extended assigns that class's own.
  // The shallow copy of an object of the class runs it on the object it makes,
  // and a class extending this one runs it from its own, from any unit. None
  // for an interface class, which has no object (LRM 8.26), and for a class no
  // source text declares.
  std::optional<CallableId> copy_assignment;
  // The bodies the run calls on each run-time class of the class: one linking
  // it, once the run has loaded it, with the run-time classes it resolves; one
  // making its static properties at the value each type starts with; one giving
  // those the values their declarations assign (LRM 10.5); and one starting to
  // keep what the class's code samples (LRM 16.5.1, 16.9.3), where a run-time
  // class keeps it. None for a class with no run-time class and for a class
  // another unit defines. A run-time class the program states whole is never
  // linked, and itself names what makes its static properties
  // (`CompilationUnit::object_entries`), so its class has neither of the first
  // two.
  std::optional<CallableId> link;
  std::optional<CallableId> prepare;
  std::optional<CallableId> initialize;
  std::optional<CallableId> activate;

  // The callable this class answers the library's `callback` with, or nothing
  // where the class gives it none of its own.
  [[nodiscard]] auto CallbackBody(support::LibraryCallback callback) const
      -> std::optional<CallableId> {
    const auto answered = library_callbacks.find(callback);
    if (answered == library_callbacks.end()) {
      return std::nullopt;
    }
    return answered->second;
  }

  // The library callback `callable` answers, or nothing where it answers none.
  [[nodiscard]] auto CallbackAnsweredBy(CallableId callable) const
      -> std::optional<support::LibraryCallback> {
    for (const auto& [callback, body] : library_callbacks) {
      if (body == callable) {
        return callback;
      }
    }
    return std::nullopt;
  }

  // The body through which `method` is entered on an object handed over as the
  // root every object is, or nothing where the class gives it none.
  [[nodiscard]] auto EntryOf(CallableId method) const
      -> std::optional<CallableId> {
    for (const MethodEntry& entry : entries) {
      if (entry.method == method) {
        return entry.entry;
      }
    }
    return std::nullopt;
  }
};

}  // namespace lyra::mir
