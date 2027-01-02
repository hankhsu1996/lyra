#pragma once

#include <cstddef>
#include <cstdint>
#include <optional>
#include <tuple>

#include "lyra/base/source_location.hpp"
#include "lyra/base/time.hpp"
#include "lyra/support/access_summary.hpp"
#include "lyra/support/data_object.hpp"
#include "lyra/support/port_direction.hpp"
#include "lyra/support/random_qualifier.hpp"
#include "lyra/support/scope_execution.hpp"
#include "lyra/support/scope_kind.hpp"
#include "lyra/support/start_kind.hpp"
#include "lyra/support/waits_on_every_input.hpp"
#include "lyra/value/constant_span.hpp"
#include "lyra/value/enumeration.hpp"
#include "lyra/value/object_ref.hpp"

// The structures the runtime library reads out of the data a compiled design
// states: what each class is, what a scope of the design hierarchy is and the
// data objects it declares, how each object of the design is constructed, each
// static process an instance starts, where an operation was written, and an
// enumeration's members. Each is declared once, here, or for the last two in
// the layer that reads them -- the base layer's reports and the value layer --
// and both sides read the declaration: the library to read a value of one, and
// the compiler, which is built
// against it, to state one -- the type of each member it fills and where the
// member lies. A record's members are the ones `ForEachField` hands over, in
// the order the record declares them; a member that is a structure of its own
// is handed over whole.

namespace lyra::runtime {
class GcObject;
struct LoadedRunTimeClass;
class Scope;
class Selection;
class SelectionSettler;
class Subscriber;
class ValueDeserializer;
class ValueSerializer;
class WatchedPlace;
}  // namespace lyra::runtime

namespace lyra::abi {

struct AccessSummary;
struct StaticPrefix;
struct ObjectDefinition;
struct ConstructionTable;
struct RunTimeClass;
struct RunTimeClassPattern;

// What a definition is, as every scope of the run that comes from it answers
// (LRM 37.10): what kind of definition, its name as a hierarchical name writes
// it (LRM 23.6), the library it was read from (LRM 33.3) and its cell name
// (LRM 33.2.1), its time unit and precision as powers of ten (LRM Table 20-2)
// -- its own timescale, the one it inherits, or the default where the source
// states none (LRM 3.14.2.3) -- and whether the source stated them, since only
// a stated one takes part in the design's global precision (LRM 3.14.3), and
// the directives in force where it was written: whether `celldefine marks it
// (LRM 22.10), the net type of an implicit net (LRM 22.8), the pull of an
// unconnected input (LRM 22.9), and whether its subroutines are automatic
// (LRM 23.2.1). A generate block's class answers its definition's. Each
// enumeration is held as the number a constant record writes.
struct DefinitionRecord {
  const char* name = nullptr;
  const char* library = nullptr;
  const char* cell = nullptr;
  std::int8_t time_unit_power = kDefaultTimeUnitPower;
  std::int8_t time_precision_power = kDefaultTimePrecisionPower;
  std::uint8_t time_stated = 0;
  std::uint8_t kind = 0;
  std::uint8_t default_net_type = 0;
  std::uint8_t unconnected_drive = 0;
  std::uint8_t celldefine = 0;
  std::uint8_t automatic = 0;

  [[nodiscard]] auto Kind() const -> support::DefinitionKind {
    return static_cast<support::DefinitionKind>(kind);
  }
  [[nodiscard]] auto TimeStated() const -> bool {
    return time_stated != 0;
  }
  [[nodiscard]] auto DefaultNetType() const -> support::DefaultNetType {
    return static_cast<support::DefaultNetType>(default_net_type);
  }
  [[nodiscard]] auto UnconnectedDrive() const -> support::UnconnectedDrive {
    return static_cast<support::UnconnectedDrive>(unconnected_drive);
  }
  [[nodiscard]] auto Execution() const -> support::ScopeExecution {
    return support::ExecutionOf(Kind());
  }
};

// A scope one scope declares that the run builds -- an instance, an array of
// them, a generate block, the blocks a loop generate counts out -- or the
// implicit root of the design hierarchy, as a constant of the declaring
// scope's class: what kind of declaration it is, the name it declares as a
// hierarchical name writes it (LRM 23.6), and whether that name is the one
// LRM 27.6 gives a generate block the source did not name. A scope a
// construction builds is handed the declaration it fills, and is named by it.
struct ElaboratedScopeRecord {
  const char* name = nullptr;
  std::uint8_t kind = 0;
  std::uint8_t implicitly_named = 0;

  [[nodiscard]] auto Kind() const -> support::ElaboratedScopeKind {
    return static_cast<support::ElaboratedScopeKind>(kind);
  }
  // Whether its name is LRM 27.6's rather than the source's (LRM 37.85).
  [[nodiscard]] auto ImplicitlyNamed() const -> bool {
    return implicitly_named != 0;
  }
};

// Where storage a scope of the design hierarchy, a package or the compilation
// unit's scope states lies, as a part of a constant of its unit: at `address`,
// a variable of the program a package or the compilation unit's scope keeps,
// or, with no address, `offset` bytes into each instance of a class of the
// hierarchy, which its unit's layout of the class decides. The offset is
// counted from the address the library holds the instance by, which is where
// every class the instance's class extends begins too. A class extends at most
// one class (LRM 8.13) and holds it at its start, so a field lies at one offset
// in every class extending the one declaring it.
struct StorageLocation {
  void* address = nullptr;
  std::size_t offset = 0;
};

// A scope one scope declares that the run builds nothing for, the declaration
// being the whole of it (LRM 37.12), as a constant of the declaring scope's
// class: what kind of declaration it is, the name it declares as a
// hierarchical name writes it (LRM 23.6) -- empty for a block the source did
// not name, which no written name can be -- the one it lies inside, if any,
// where it stands among the class's declarations, and whether it owns a
// target a disable of it ends (LRM 9.6.2) and where that lies. A unit holds
// each distinct constant once, so the position is what keeps two declarations
// alike in all else two records.
struct LexicalScopeRecord {
  const char* name = nullptr;
  const LexicalScopeRecord* enclosing = nullptr;
  std::uint32_t position = 0;
  std::uint8_t kind = 0;
  std::uint8_t has_target = 0;
  StorageLocation target;

  [[nodiscard]] auto Kind() const -> support::LexicalScopeKind {
    return static_cast<support::LexicalScopeKind>(kind);
  }
  // Whether the source named the scope.
  [[nodiscard]] auto Named() const -> bool {
    return *name != '\0';
  }
};

// A body as a table of the runtime holds it: a code address with its prototype
// erased, so entries of every prototype share one table. It stays a function
// pointer rather than becoming a data pointer, because converting between the
// two is not something the language guarantees.
//
// An erased entry is only ever called after being restored to the exact type
// its definition was generated with. Both the definition and the restoring call
// site are generated from one description of the body, so the two cannot
// disagree -- which is what makes the erasure safe rather than conventional.
using ErasedEntry = void (*)();

// One DPI-C export a scope answers (LRM 35.5.3): the C identifier the foreign
// side calls, and the entry adapting that call to this scope's own subroutine.
// The caller supplies the scope as the entry's first argument, the way every
// callable takes its receiver. The name is the declaring unit's own
// NUL-terminated constant.
struct ScopeCallable {
  const char* name = nullptr;
  ErasedEntry entry = nullptr;
};

// The body a class of the design hierarchy runs on an instance in one phase.
using ScopePhase = void (*)(runtime::GcObject*);

struct TypespecMember;

// A data object's type as the source declared it (LRM 37.25), a constant of
// the unit describing the object: the typedef that names it, empty text where
// none does, and the typespec of the type that typedef aliases where that is
// named too; what kind of type it is, how many bits a value of it holds and
// whether it is signed where it is packed, its range -- a vector's outermost
// packed range, a fixed-size unpacked array's -- and what it is built from:
// the typespec of one element of an array, packed or unpacked, a single bit's
// for a vector of bits (LRM 37.25 detail 8), an associative array's index
// (none for a wildcard index), a structure's or a union's members in declared
// order, and an enumeration's base type (LRM 6.19) and members; and whether a
// union is tagged and whether it is soft (LRM 7.3). Each enumeration is held
// as the number a constant record writes.
struct Typespec {
  const char* name = nullptr;
  const Typespec* alias = nullptr;
  const Typespec* base = nullptr;
  const Typespec* element = nullptr;
  const Typespec* index = nullptr;
  const value::Enumeration* enumeration = nullptr;
  value::ConstantSpan<const TypespecMember*> members;
  std::int64_t left = 0;
  std::int64_t right = 0;
  std::uint32_t width = 0;
  std::uint8_t kind = 0;
  std::uint8_t has_range = 0;
  std::uint8_t is_signed = 0;
  std::uint8_t tagged = 0;
  std::uint8_t soft = 0;

  [[nodiscard]] auto Kind() const -> support::TypespecKind {
    return static_cast<support::TypespecKind>(kind);
  }
  [[nodiscard]] auto Range() const -> std::optional<support::Range> {
    if (has_range == 0) {
      return std::nullopt;
    }
    return support::Range{.left = left, .right = right};
  }
  [[nodiscard]] auto IsSigned() const -> bool {
    return is_signed != 0;
  }
  [[nodiscard]] auto Tagged() const -> bool {
    return tagged != 0;
  }
  [[nodiscard]] auto Soft() const -> bool {
    return soft != 0;
  }
};

// A member of a structure or a union a typespec lists (LRM 37.25, 37.26), as a
// constant of the unit: its name as a hierarchical name writes it (LRM 23.6),
// its own typespec, and how it is declared random.
struct TypespecMember {
  const char* name = nullptr;
  const Typespec* typespec = nullptr;
  std::uint8_t random = 0;

  [[nodiscard]] auto Random() const -> support::RandomQualifier {
    return static_cast<support::RandomQualifier>(random);
  }
};

// The bodies reaching a data object whose storage is of one type -- a
// variable's cell, a net, a `ref` port's reference -- as a constant of a unit
// declaring one, compiled where that type is known, so a unit holds them once
// for each such type however many data objects of it it declares. Each but the
// first is handed the storage, which the type it was compiled for lays out;
// each is handed what the reader gave, and last where the reader's own call was
// made, where what fails in it is reported: one settles a selection by the
// types alone, into the key each entry it names is kept by and the positions a
// takeover counts before the part (LRM 7.8.4, 10.6.2), one hands the
// serializer the value of the part a selection names, one writes that part
// what the deserializer holds as the design's own write of it does, one forces
// the positions of the part a selection names to what the deserializer holds
// -- the first and how many of them, in the part's own numbering -- and one
// releases them (LRM 38.34, 10.6.2), each answering what it came to as the
// build reads the standard, and one hands the subscriber the trigger a wait for
// a change of it would enrol.
struct DataObjectOperations {
  void (*settle)(
      const runtime::Selection&, runtime::SelectionSettler&,
      base::SourceLocation) = nullptr;
  void (*read)(
      void*, const runtime::Selection&, runtime::ValueSerializer&,
      base::SourceLocation) = nullptr;
  void (*write)(
      void*, const runtime::Selection&, runtime::ValueDeserializer&,
      base::SourceLocation) = nullptr;
  std::int64_t (*force)(
      void*, const runtime::Selection&, runtime::SelectionSettler&,
      std::int64_t, std::int64_t, runtime::ValueDeserializer&,
      base::SourceLocation) = nullptr;
  std::int64_t (*release)(
      void*, const runtime::Selection&, runtime::SelectionSettler&,
      std::int64_t, std::int64_t, base::SourceLocation) = nullptr;
  void (*subscribe)(void*, runtime::Subscriber&, base::SourceLocation) =
      nullptr;
};

// One data object a scope of the design hierarchy, a package or the
// compilation unit's scope declares that a reader reaching the design by name
// finds -- a variable, a net, a named event (LRM 21.7.1.2), or a parameter, a
// localparam or a specparam (LRM 37.28) -- as a constant of its unit, the same
// for every instance: its name as a hierarchical name writes it (LRM 23.6), the
// named block, task or function it lies in, if any, the net type it is declared
// with, none for a variable, which declaration of a constant it is and whether
// it takes its range from its value, none for what is not one, its type,
// whether it is a variable declared `const` (LRM 6.20.6), whether it is the
// name a `ref` port gives the variable connected to it (LRM 37.15), and where
// its value is found: in its storage, through the bodies reaching storage of
// its type and where that storage lies -- for a constant each object holds, the
// reading body alone, the rest none -- or, for a constant every object of the
// body holds alike, in `fixed_text` -- binary digits from the most significant,
// without the 0 digits leading them, or a text -- or `fixed_real`. Each
// enumeration is held as the number a constant record writes.
struct DataObjectRecord {
  const char* name = nullptr;
  const LexicalScopeRecord* enclosing = nullptr;
  const Typespec* typespec = nullptr;
  std::uint8_t net_type = 0;
  std::uint8_t has_net_type = 0;
  std::uint8_t parameter = 0;
  std::uint8_t has_parameter = 0;
  std::uint8_t range_from_value = 0;
  std::uint8_t constant = 0;
  std::uint8_t reference = 0;
  std::uint8_t value = 0;
  const DataObjectOperations* operations = nullptr;
  StorageLocation location;
  const char* fixed_text = nullptr;
  double fixed_real = 0;

  [[nodiscard]] auto NetType() const -> std::optional<support::NetType> {
    if (has_net_type == 0) {
      return std::nullopt;
    }
    return static_cast<support::NetType>(net_type);
  }
  [[nodiscard]] auto Parameter() const
      -> std::optional<support::DeclaredParameter> {
    if (has_parameter == 0) {
      return std::nullopt;
    }
    return support::DeclaredParameter{
        .kind = static_cast<support::ParameterKind>(parameter),
        .range_from_value = range_from_value != 0};
  }
  [[nodiscard]] auto Constant() const -> bool {
    return constant != 0;
  }
  [[nodiscard]] auto Reference() const -> bool {
    return reference != 0;
  }
  [[nodiscard]] auto Value() const -> support::DataObjectValue {
    return static_cast<support::DataObjectValue>(value);
  }
};

// A type parameter a scope of the design hierarchy, a package or the
// compilation unit's scope declares (LRM 6.20.3, 37.28), as a constant of its
// unit: its name as a hierarchical name writes it (LRM 23.6), the named block,
// task or function it lies in, if any, the type it settled to with its typedef
// aliases kept (detail 2), none for a covergroup's, which no typespec
// describes, the type its declaration defaults to, none where it states none
// (detail 3), and whether it is local.
struct TypeParameterRecord {
  const char* name = nullptr;
  const LexicalScopeRecord* enclosing = nullptr;
  const Typespec* typespec = nullptr;
  const Typespec* default_typespec = nullptr;
  std::uint8_t local = 0;

  [[nodiscard]] auto Local() const -> bool {
    return local != 0;
  }
};

// A defparam a scope declares (LRM 23.10.1, 37.28), as a constant of its unit:
// the hierarchical name of the parameter it sets, from the declaring scope
// where the parameter lies inside it and from a top-level scope otherwise.
struct DefParamRecord {
  const char* target = nullptr;
  std::uint8_t from_declaring = 0;

  [[nodiscard]] auto FromDeclaring() const -> bool {
    return from_declaring != 0;
  }
};

// One parameter value assignment that gave a parameter of an instance a scope
// declares its value (LRM 23.10.2, 37.28), the instantiation's own or the
// configuration's that takes its place (LRM 33.4.3), as a constant of the
// declaring scope's unit: the record of the instance or the array of them the
// instantiation declares, the name of the parameter of the instantiated scope
// it overrides, whether it named that parameter rather than taking its
// position (LRM 23.10.2.2), whether that parameter is a type parameter, and
// the type it assigns one, none for a covergroup's, which no typespec
// describes. What it assigns a value parameter is an expression, which no
// field carries yet.
struct ParamAssignRecord {
  const ElaboratedScopeRecord* instance = nullptr;
  const char* parameter = nullptr;
  const Typespec* type = nullptr;
  std::uint8_t by_name = 0;
  std::uint8_t assigns_type = 0;

  [[nodiscard]] auto ByName() const -> bool {
    return by_name != 0;
  }
  [[nodiscard]] auto AssignsType() const -> bool {
    return assigns_type != 0;
  }
};

// One port of a scope of the design hierarchy that connects a data object the
// scope declares (LRM 23.2.2), as a constant of its unit: the port's name as a
// hierarchical name writes it (LRM 23.6), the position among the scope's data
// objects of the one it connects, and the direction data flows across it. Two
// ports connecting one object are two of these.
struct DescribedPort {
  const char* name = nullptr;
  std::uint32_t connects = 0;
  std::uint8_t direction = 0;

  [[nodiscard]] auto Direction() const -> support::PortDirection {
    return static_cast<support::PortDirection>(direction);
  }
};

// What a scope of the design hierarchy states of itself (LRM 37.10, 37.12): the
// definition it comes from, the scopes it declares, the data objects it
// declares, in the order it declares them, the ports connecting them, in the
// order the declaration gives the ports (LRM 21.7.4.2), the whole of each
// variable and net it declares that some statement of the design, in whatever
// unit, may take over by a `force` or a procedural `assign` (LRM 10.6), one no
// reader by name finds among them, its type parameters, its defparams, the
// parameters its instantiations assign (LRM 37.28), and the entry of each DPI-C
// export it declares. An export's name is the
// program-global C identifier the foreign side calls (LRM 35.4), so the foreign
// side has no type to reach the body through and finds it in the current scope
// by that name (LRM 35.5.3). A class of the hierarchy states it of its
// instances; a package and the compilation unit's scope, each one object of the
// run, state it once, handed to the library as its storage is installed, and
// have no ports, defparams or instantiations.
struct ScopeDeclarations {
  const DefinitionRecord* definition = nullptr;
  value::ConstantSpan<const ElaboratedScopeRecord*> elaborated;
  value::ConstantSpan<const LexicalScopeRecord*> lexical;
  value::ConstantSpan<const DataObjectRecord*> data_objects;
  value::ConstantSpan<const DescribedPort*> ports;
  value::ConstantSpan<const StaticPrefix*> may_be_taken_over;
  value::ConstantSpan<const TypeParameterRecord*> type_parameters;
  value::ConstantSpan<const DefParamRecord*> def_params;
  value::ConstantSpan<const ParamAssignRecord*> param_assigns;
  value::ConstantSpan<ScopeCallable> exports;
};

// What a class of the design hierarchy tells the library about its instances:
// what they state of themselves; the entry connecting the interface ports of
// the instances one holds (LRM 25.3), null where it connects none, which the
// library runs whenever one of those ports is asked for; and what an instance
// does in each phase the library drives it through. The phases are listed in
// the order they run -- every route and alias is bound, then every cell takes
// the value its declaration gives it (LRM 10.5), then every process is created
// (LRM 9.2); each is entered on the instance, as every entry of a class's
// definition is. What a unit publishes of its object has none of this, since no
// instance is built of it.
struct ScopeInfo {
  ScopeDeclarations scope_declarations;
  ScopePhase bind_child_ports = nullptr;
  ScopePhase resolve = nullptr;
  ScopePhase initialize = nullptr;
  ScopePhase create_processes = nullptr;
};

// One interface class an object's class implements (LRM 8.26), directly or
// through what it extends, and the table of the bodies answering what that
// interface class declares itself, which only the code calling one reads. An
// interface class's own definition is its identity. Beside the table, at the
// same position, is the summary of what each of those bodies accesses, for a
// call through the interface that LRM 9.2.2.2.1 follows -- the one a
// definition a connected module binds is reached by (LRM 25.7) -- and nothing
// where no such call names it.
struct InterfaceRow {
  const ObjectDefinition* of = nullptr;
  const void* table = nullptr;
  value::ConstantSpan<const AccessSummary*> summaries;
};

// What the language asks of an object of a class that only the class can
// answer. `randomize()` asks it (LRM 18.6) to declare its random variables (LRM
// 18.4) and state its constraints (LRM 18.5) to the call's problem, to name the
// random objects its handles reach, and the hooks before and after (LRM
// 18.6.2). Each of those is the body the nearest class of the object's lineage
// declaring one gives, which does what its base does and then what it adds;
// none where no class does, which does nothing. No statement of the design
// makes the calls naming the variables and the random objects, so each is
// handed where the call of `randomize()` was written, to report what fails in
// it there.
//
// A shallow copy (LRM 8.12) asks it for a new object of its own class holding
// what each of the object's properties holds, written into the handle it is
// handed; none for a class whose objects no source text can copy. It too is
// handed where the copy was written, as the place each handle it opens is
// opened at, which every opening of one names (LRM 8.4).
//
// A write of the object in a time slot nothing has written it in yet asks each
// class of its lineage to keep what each property its own bodies read the
// sampled value of holds then, which such a read answers for the rest of the
// slot (LRM 16.5.1); none for a class whose bodies read none. A class keeps
// only what its own bodies read, so what it states depends on what the classes
// it extends declare and never on their bodies.
struct ClassObjectInfo {
  void (*rand_variables)(
      runtime::GcObject*, const value::ObjectRef&,
      base::SourceLocation) = nullptr;
  void (*constrain)(runtime::GcObject*, const value::ObjectRef&) = nullptr;
  void (*rand_objects)(
      runtime::GcObject*, const value::ObjectRef&,
      base::SourceLocation) = nullptr;
  void (*pre_randomize)(runtime::GcObject*) = nullptr;
  void (*post_randomize)(runtime::GcObject*) = nullptr;
  void (*clone)(runtime::GcObject*, value::ObjectRef*, base::SourceLocation) =
      nullptr;
  void (*keep_sampled)(runtime::GcObject*) = nullptr;
};

// The definition of one class: what it extends, what a class whose values
// stand in the design hierarchy or are class objects (LRM 8.3) states of them,
// how an object of it is created and ends, the interface classes it implements,
// the body each of its virtual methods runs (LRM 8.20), and, for a class with
// run-time classes (LRM 6.22, 8.25), which of them an object of it is of and
// how one of them is linked, prepared, initialized and activated. Which body
// initializes a value is settled where the value is asked for rather than by
// the class it is of (LRM 8.7), so what a definition carries is what every
// value of the class shares and nothing about any one of them.
//
// Every entry but the one creating an object is a body entered on an object
// whose class the caller does not know, on an instance, or on a run-time class
// of the class. One driving or randomizing the object is handed it as the root
// every object is and views it as the class whose body it calls; the one ending
// it is handed its storage, which is what the class's destructor takes. The
// unit declaring the class emits the definition as one constant, which every
// unit naming the class reaches by the symbol it is linked under; nothing is
// declared to the library while the program runs.
struct ObjectDefinition {
  // The class this one extends (LRM 8.13), or nothing where it extends none.
  const ObjectDefinition* base = nullptr;
  // What only a class whose values stand in the design hierarchy has, absent
  // for every other class.
  const ScopeInfo* scope = nullptr;
  // What only a class of the language has, whether the source or the library
  // defines it, absent for every other class.
  const ClassObjectInfo* class_object = nullptr;
  // Creates an object of the class in storage of its own, every member of every
  // class of its lineage at the value its type starts with and no constructor
  // run, for code that learns only as it runs which class `new` names (LRM
  // 8.7). Absent for a class no code creates an object of so: one whose values
  // stand in the design hierarchy, and an interface class.
  runtime::GcObject* (*create)() = nullptr;
  // Ends an object of the class: every member, the class's own and then what
  // it extends, and then the storage it was created in. Absent for an
  // interface class, of which no object is created.
  void (*end)(void*) = nullptr;
  // Every interface class the class implements, each once however many ways
  // it is reached (LRM 8.26.6.3).
  value::ConstantSpan<InterfaceRow> interfaces;
  // The table of the body each behavior runs on an object of the class (LRM
  // 8.20), laid out by the code that dispatches on one and read by nothing
  // here. Absent for an interface class.
  const void* methods = nullptr;
  // The summary of what the body answering each method that the class this one
  // extends introduces accesses, at the method's position among those, for a
  // caller that knows only that class: of an instance's class, each subroutine
  // its scope publishes, at its position in the scope's signature, for a call
  // from another scope (LRM 23.8, 25.7), and the code compiled for each class
  // the scope declares; and of the class of the object holding a
  // specialization's code (LRM 8.25), that code. A method no call of the source
  // names -- what lands a clocking block's drives, what a definer binds --
  // states nothing. Empty for a class of the language, since no implicit list
  // follows a method called on an object (LRM 9.2.2.2.1).
  value::ConstantSpan<const AccessSummary*> summaries;
  // How many bytes into an object of this class lies the pointer to the
  // run-time class it was made of (LRM 6.22, 8.25), counted from the root every
  // object is; zero, where that root itself lies, for a class with no run-time
  // class, whose definition is the whole of what it is, and for an interface
  // class, of which no object is made.
  std::size_t run_time_class_offset = 0;
  // How many bytes into the object a run-time class of this class holds its
  // static properties in lies the cell of each (LRM 8.9), in the order the
  // class declares them, for code of another class that knows the property only
  // through its own run-time class. Empty where the class has no run-time
  // class.
  value::ConstantSpan<std::size_t> static_property_offsets;
  // Links a run-time class of this class once the run has loaded it: reads off
  // the instance declaring the class the run-time classes of what it extends
  // and of each interface class its declaration names. Those are linked first,
  // since a run-time class holds what they hold of their supertypes. Absent
  // where no instance declares the class, whose specialization states what its
  // run-time classes name.
  void (*link)(const RunTimeClass*) = nullptr;
  // The `prepare` of each run-time class of this class the run loads, all of
  // them running one code. Absent wherever `link` is.
  void (*prepare)(const RunTimeClass*) = nullptr;
  // Gives what a run-time class of this class keeps the value its declaration
  // assigns (LRM 10.5). Absent where the class has no run-time class.
  void (*initialize)(const RunTimeClass*) = nullptr;
  // Starts keeping, for a run-time class of this class, what the class's code
  // reads as of the Preponed region or of an earlier tick (LRM 16.5.1, 16.9.3),
  // once every initializer of the design has run. Absent where that code reads
  // nothing so, and where what replicates the class keeps it instead.
  void (*activate)(const RunTimeClass*) = nullptr;
};

// A class the code of a specialization creates an object of or casts to, which
// the specialization names (LRM 8.7, 8.16, 8.25): its definition, and the
// run-time class meant where the class has any, which is then the type the
// object is made of and the cast is toward.
struct ResolvedDefinition {
  const ObjectDefinition* definition = nullptr;
  const RunTimeClass* run_time_class = nullptr;
};

// A method the code of a specialization calls of a class the specialization
// names (LRM 8.25), as that code enters it: `code`, entered with the object it
// runs on first where it runs on one, and with `run_time_class` first where it
// runs on none and its class has run-time classes (LRM 8.10); and what it
// accesses, which an implicit list follows a call of it by (LRM 9.2.2.2.1). A
// constructor states no accesses, since no list follows a construction.
//
// The prototype is erased so methods of every prototype share one array, and
// the code calling one restores the prototype it was written against.
struct ResolvedMethod {
  ErasedEntry code = nullptr;
  const AccessSummary* accesses = nullptr;
  const RunTimeClass* run_time_class = nullptr;
};

// A static property (LRM 8.9) the code of a specialization names of a class the
// specialization names. Where that class has no run-time class, it is the one
// cell `cell`, and `initialize` gives the static storage of the namespace
// declaring it the values its declarations assign (LRM 10.5), which an
// initializer reading the cell runs first. Otherwise it is the one
// `run_time_class` holds, `position` among those the class declares, and it is
// that run-time class whose initialization comes first.
//
// The cell's type is erased so cells of every type share one array, and the
// code reading one restores the type it was written against.
struct ResolvedStatic {
  void* cell = nullptr;
  void (*initialize)() = nullptr;
  const RunTimeClass* run_time_class = nullptr;
  std::size_t position = 0;
};

// One type among those the code of one class serves, as the run has it -- a
// specialization, a class of instances of the design hierarchy, or a class
// extending or implementing either: the class's definition applied to the
// instances its parts belong to (LRM 6.22, 8.25), as a JVM's run-time class is
// a class file applied to the loader defining it. The definition is the code
// every such type shares; this is the type an object is of, what reaches its
// static properties, and what a cast toward the type compares (LRM 8.16). One
// of no instance is a single type for the whole program, which states it as a
// constant; two of instances are one type exactly where the class, the
// specialization and their instances are, so the run loads each once.
//
// `name` is what a construct in the class reports the class as (LRM 21.2.1.5),
// its parameters' values included, and nothing for a class an instance
// declares, whose code reports it by the instance's name.
//
// `instances` is first the one declaring the class, where an instance does,
// then those its parameters' types belong to, each once, in the order the
// class's declaration first reaches them. What the run knows of its supertypes
// is held once for every object of it, as a JVM's run-time class holds them:
// `primary_supers` is the run-time class of each class of its lineage that has
// one, from the first such down to this one, so the code of a class at depth d
// finds its own at position d, and a cast toward a class compares one entry;
// `transitive_interfaces` is every interface class it is of, each once however
// many ways it is reached (LRM 8.26.6.3). The run-time class of each class its
// text names is in `resolved_classes`, at the position its bodies read it
// at. The specializations one code serves each name classes of their own, so
// each class of another unit that code creates an object of or casts to is in
// `resolved_definitions`, at the position that code reads it at; each method of
// one that code calls, constructors among them, is in `resolved_methods` the
// same way, as each static property of one it names is in `resolved_statics`,
// each entry saying whether the class has a run-time class, so code creating an
// object of one that has any is the code creating one of a class that has none.
// Each value parameter that code reads which those specializations hold apart
// is in `resolved_values`, the address of its value as data -- a number in the
// form its type lies in, a string as the machine C string it is made of -- its
// type erased so values of every type share one array.
// `prepare` makes the object holding its static properties (LRM 8.9), at the
// value each type starts with, before any initializer of the design may read
// one (LRM 10.5), as a JVM prepares a class it has linked. What code the class
// runs is found through that object, and two specializations of one class may
// run different code, so each names its own. `statics` is where the address of
// that object is kept, written as `prepare` hands the object to the run, which
// owns it. `loaded` is what the run keeps of one it loaded, and nothing for one
// the program states.
struct RunTimeClass {
  const char* name = nullptr;
  const ObjectDefinition* definition = nullptr;
  value::ConstantSpan<runtime::Scope*> instances;
  value::ConstantSpan<const RunTimeClass*> primary_supers;
  value::ConstantSpan<const RunTimeClass*> transitive_interfaces;
  value::ConstantSpan<const RunTimeClass*> resolved_classes;
  value::ConstantSpan<ResolvedDefinition> resolved_definitions;
  value::ConstantSpan<ResolvedMethod> resolved_methods;
  value::ConstantSpan<ResolvedStatic> resolved_statics;
  value::ConstantSpan<const void*> resolved_values;
  void (*prepare)(const RunTimeClass*) = nullptr;
  runtime::GcObject** statics = nullptr;
  runtime::LoadedRunTimeClass* loaded = nullptr;
};

// A run-time class as a constant names it. `stated` is one of no instance,
// which the program states whole; otherwise it is the one the run loads of the
// class `definition` defines, from `pattern` where the class is a
// specialization's, applied to the instances at `positions` among those the
// type naming it is applied to. Every member is empty where the class named has
// no run-time class.
struct RunTimeClassReference {
  const RunTimeClass* stated = nullptr;
  const ObjectDefinition* definition = nullptr;
  const RunTimeClassPattern* pattern = nullptr;
  value::ConstantSpan<std::int32_t> positions;
};

// What the program states of the run-time classes of one specialization of a
// class that is a type of instances (LRM 6.22, 8.25), which the run fills in
// for each tuple of instances it is applied to, as the Swift runtime makes the
// metadata of a generic type from the pattern its compiler states. Each such
// run-time class has the name, the methods, the values and the `prepare` stated
// here, and what it holds of other run-time classes is what a reference here
// names from its instances: `base` is the class it extends,
// `local_interfaces` the interface classes its declaration names,
// `declared` the classes declared in it, which are types of the same instances
// and are made whether or not anything names them (LRM 10.5), and
// `resolved_classes` the classes its text names. `definition_classes`,
// `method_classes` and `static_classes` name the run-time class of the entry at
// the same position of the list each is beside, since the entry itself cannot
// state one the run loads.
struct RunTimeClassPattern {
  const char* name = nullptr;
  RunTimeClassReference base;
  value::ConstantSpan<RunTimeClassReference> local_interfaces;
  value::ConstantSpan<RunTimeClassReference> declared;
  value::ConstantSpan<RunTimeClassReference> resolved_classes;
  value::ConstantSpan<ResolvedDefinition> resolved_definitions;
  value::ConstantSpan<RunTimeClassReference> definition_classes;
  value::ConstantSpan<ResolvedMethod> resolved_methods;
  value::ConstantSpan<RunTimeClassReference> method_classes;
  value::ConstantSpan<ResolvedStatic> resolved_statics;
  value::ConstantSpan<RunTimeClassReference> static_classes;
  value::ConstantSpan<const void*> resolved_values;
  void (*prepare)(const RunTimeClass*) = nullptr;
};

// How the object at one place of a scope's construction is made: one object
// an instantiation stands for (LRM 23.3.2), or a block at a place of a
// generate (LRM 27): the entry that makes an object of the body built there,
// and the table that object is constructed with in turn. Which body that is
// depends on the object being built, never on the code compiled for it, so it
// is stated where the program is assembled and handed to the code.
//
// The entry's prototype is erased so entries of every prototype share one
// array, and a construction restores it to the prototype of the class it
// reads at that place.
struct Instantiation {
  ErasedEntry entry = nullptr;
  const ConstructionTable* table = nullptr;
};

// How the block at each place of one generate is made (LRM 27): a loop's
// places in the order the loop counts its blocks out, as many as it counted
// for the object being built, a conditional's one per alternative the source
// wrote, and a block standing alone at its one place. A generate whose places
// all hold one entry lists it once, so a loop of blocks built alike states as
// much however many it counts out.
struct GeneratePlaces {
  value::ConstantSpan<Instantiation> places;
};

// What a constructor of a scope of the design hierarchy is handed: how each
// object of each instantiation the scope declares is made, the instantiations
// in the order the scope declares them and each one's objects in row-major
// order; the places of each of its generates, in the order it declares them;
// the value of each elaboration constant the scope's code reads, which
// elaboration settles for this object; and the record of where each piece of
// the text supplied to the scope's definition from outside it lies for this
// object -- what a bind directive connects (LRM 23.11) -- in the order the code
// names them. A scope's code names only positions of its own table, so it is
// the same code wherever the scope stands. The tables are constants of the
// assembled program, and each record they name is its static data, so moving
// supplied text rewrites the record and no table.
struct ConstructionTable {
  value::ConstantSpan<Instantiation> instantiations;
  value::ConstantSpan<GeneratePlaces> generates;
  value::ConstantSpan<std::int32_t> elaboration_constants;
  value::ConstantSpan<const base::SourceLocation::Impl*> supplied_positions;
};

// One step of a location. The kind is held as the number a constant record
// writes; the value is the number of bytes an offset steps on, the position or
// the depth a step into a run-time class names, and nothing for the others.
struct LocationOp {
  std::uint8_t kind = 0;
  std::int64_t value = 0;

  [[nodiscard]] auto Kind() const -> support::LocationOpKind {
    return static_cast<support::LocationOpKind>(kind);
  }
};

// Where storage a body names lies, as a debugger reads a variable's location
// (DWARF's location expressions, LLVM's stack map locations): an address to
// start from -- the object the body runs on, or `address` -- and the steps
// from there. Inside a class of the design hierarchy every step is fixed by
// how its unit lays the class out, so one location serves every instance.
struct Location {
  std::uint8_t base = 0;
  void* address = nullptr;
  value::ConstantSpan<LocationOp> ops;

  [[nodiscard]] auto Base() const -> support::LocationBase {
    return static_cast<support::LocationBase>(base);
  }
};

// A position of a part path or of a run of positions: the number itself, or,
// where the objects running one body each have their own, through a genvar or
// a parameter (LRM 27.4, 23.10), the
// 64-bit number the object the body runs on computed as it was constructed,
// which `field` locates in that object. The kind is held as the number a
// constant record writes.
struct Position {
  std::uint8_t kind = 0;
  std::int64_t value = 0;
  const Location* field = nullptr;

  [[nodiscard]] auto Kind() const -> support::PositionKind {
    return static_cast<support::PositionKind>(kind);
  }
};

// The longest static prefix of a name a body reads, writes or declares (LRM
// 11.5.3): where the storage it starts at lies, the body reaching the place
// that storage reports occurrences to -- one for each type of storage a unit
// names, whatever lays it out -- the steps of the part of it the prefix names,
// and the run of positions of that part, given as a report is told a part.
struct StaticPrefix {
  Location storage;
  runtime::WatchedPlace (*reports_to)(const void* storage) = nullptr;
  value::ConstantSpan<Position> steps;
  Position first;
  Position count;
};

// The static prefix of a write a body makes, when the write lands, and whether
// it reaches all of the part the prefix names or only somewhere inside it. Each
// enumeration is held as the number a constant record writes.
struct WrittenPart {
  StaticPrefix prefix;
  std::uint8_t lands = 0;
  std::uint8_t reach = 0;

  [[nodiscard]] auto Lands() const -> support::WriteLands {
    return static_cast<support::WriteLands>(lands);
  }
  [[nodiscard]] auto Reach() const -> support::WriteReach {
    return static_cast<support::WriteReach>(reach);
  }
};

// A call a body makes of a function LRM 9.2.2.2.1 analyzes as one -- the
// function the source calls, or the one evaluating a default the call leaves
// to it (LRM 13.5.3), which the caller calls as well: where the object it is
// made on lies, none for a callee run on nothing, and what the callee
// accesses. That is the callee's own, `named`; or, where the object says which
// body runs, the one of the body at `position` -- among the methods the scope
// class of the object introduces, which the object's class gives, or among the
// methods of the interface class `interface`, which the object's class states
// beside the table answering them; or, where the calling code's run-time class
// says it, the one of the method at `position` among those that run-time class
// resolves, `on` then locating the run-time class, and the method being one
// run on nothing. The kind is held as the number a constant record writes.
// `in_action` says the call stands in an immediate assertion's action block, so
// an implicit list takes nothing of what the callee reads, and still excludes
// what it writes and declares.
struct CallSite {
  Location on;
  std::uint8_t kind = 0;
  bool in_action = false;
  const AccessSummary* named = nullptr;
  const ObjectDefinition* interface = nullptr;
  std::uint32_t position = 0;

  [[nodiscard]] auto Kind() const -> support::CalleeKind {
    return static_cast<support::CalleeKind>(kind);
  }
};

// Where a body only passes control on to the body another object's class gives
// it -- the entry of a class whose code is held apart from it, into the code of
// the body realizing the design element declaring it or of the body its
// specialization shares -- the body it enters, which runs on the same object,
// so what that body accesses is what this one does: the method whose summary
// the class of the object `receiver` locates lists at `position`. A debugger
// reads a trampoline's target the same way (DWARF's `DW_AT_trampoline`), to
// step through it rather than into it.
struct Trampoline {
  Location receiver;
  std::uint32_t position = 0;
};

// Why what a body reads cannot be stated, and where the text reading it is
// written, which a report asking what the body reads is refused with (LRM
// 9.4.2).
struct Refusal {
  const char* why = nullptr;
  const base::SourceLocation::Impl* at = nullptr;
};

// A summary of what a body accesses, read without running it (LRM 9.2.2.2.1):
// the static prefixes of what it reads, those of them whose value only a
// comparison tells changed, the static variables it declares, the parts it
// writes, and the calls it makes, each stated outright. A watch of a compared
// part's value needs the value read on the object the body runs on, so
// `observe` makes one on that object for each compared part, in the order the
// parts are listed, into a sequence of the library's observations handed over
// erased, since one signature serves every body; it is asked only by a report
// listing what wakes a procedure, and is absent where the body compares
// nothing. Where what the body reads cannot be stated, `unreportable` says why
// and where, and the lists are empty. Where the body is a trampoline,
// `trampoline` says into what, and the lists are empty. Every instance running
// the body shares it, since a unit holds each distinct constant once.
//
// `only_accesses_storage` says that running the body does nothing beside what
// this states and what the bodies `calls` reach do, as LLVM's `memory`
// attribute says a function touches no memory but what it names; so the body
// run again with none of that changed does again what it did. Unset says
// nothing: the body may do more, or what it reads and schedules is not all
// stated.
//
// A variable an activation of the body declares is not stated: no walk of the
// constant has an activation to find it in, and the one such a body can be
// handed from outside, a `ref` formal, is an actual the calling text states
// as both read and written itself (LRM 13.5.2).
struct AccessSummary {
  value::ConstantSpan<StaticPrefix> reads;
  value::ConstantSpan<StaticPrefix> compared_reads;
  value::ConstantSpan<StaticPrefix> declared_statics;
  value::ConstantSpan<WrittenPart> writes;
  value::ConstantSpan<CallSite> calls;
  void (*observe)(const void* on, void* observations) = nullptr;
  const Refusal* unreportable = nullptr;
  const Trampoline* trampoline = nullptr;
  bool only_accesses_storage = false;
};

// What the source writes a procedure as, for a report naming it: the
// construct, in the standard's words, and the name the source gives it, empty
// where it gives none, as it gives none to a procedure (LRM 9.2) and need not
// to an assertion (LRM 16.14); and whether it runs to evaluate assertions, what
// a clocking event has evaluated being one evaluation for every assertion and
// every sampled value function's history under it (LRM 16.5, 16.9.3). Every
// object running the procedure shares it, a bind directive's included, since
// none of it depends on where the text lies.
struct ProcedureDescription {
  const char* construct = nullptr;
  const char* name = nullptr;
  bool for_assertions = false;
};

// A static process as compiled (Annex P): what kind of process it is, which
// says when it starts with its instance and what created its thread (LRM 9.2,
// 9.7), the summary of what its body accesses, which the run reads where the
// process is registered, none where the build states none: a hint the run may
// leave unused, and one left unsaid costs the run what it would have saved,
// never an answer; where the source writes it, where every object starting it
// shares that; and what the source writes it as. Every instance starting the
// process shares it, since a unit holds each distinct constant once. Where the
// source writes it is handed beside it as well, and is that alone where a bind
// directive wrote it apart for each object (LRM 23.11), so the record states
// none. A process whose body holds a block or a task's scope a `disable` can
// name (LRM 9.6.2) has its activation of that body kept by each instance, and
// states whether it has one and how far into the instance that lies. The kind
// is held as the number a constant record writes.
//
// `demanded` answers, as a `support::ReadSet`, which of its reads the result
// rests on as things stand: a change of any other has the body write again what
// is there. It answers every read where a variable the process writes holds
// something else than the body would write. It is entered on the object the
// process belongs to and changes nothing. Where there is none,
// `waits_on_every_input` says why, as the number of a
// `support::WaitsOnEveryInput`, and it says nothing anywhere else.
struct ProcessDefinition {
  std::uint8_t kind = 0;
  std::uint8_t has_activation = 0;
  std::uint8_t waits_on_every_input = 0;
  const AccessSummary* summary = nullptr;
  std::int64_t (*demanded)(void* receiver) = nullptr;
  const base::SourceLocation::Impl* written_at = nullptr;
  const ProcedureDescription* description = nullptr;
  std::size_t activation_offset = 0;

  [[nodiscard]] auto Kind() const -> support::StartKind {
    return static_cast<support::StartKind>(kind);
  }
  // Asked only where `demanded` is none.
  [[nodiscard]] auto WhyItWaitsOnEveryInput() const
      -> support::WaitsOnEveryInput {
    return static_cast<support::WaitsOnEveryInput>(waits_on_every_input);
  }
};

// The parts of a process that stops only at the head of its loop, each entered
// on the object the process belongs to, erased, since one run serves the
// processes of every class. The setup is the statements before the loop, and is
// entered on the reaction too, which it makes wait where the body would build a
// wait no record says; the pass is the loop's statements without the stop at
// its head, the one statement naming the wait, so it is entered on the object
// alone. Neither stops: the run stops the process at its wait once a part
// returns. The setup answers whether the body reaches its loop, which it does
// unless it returns before it.
using ReactionSetup = bool (*)(void* receiver, void* reaction);
using ReactionPass = void (*)(void* receiver);

struct JoinedProcess;

// How a static process whose body runs to its end each time it is triggered
// is compiled: the setup, none where the body has nothing to run before its
// loop; the pass that runs the loop's statements once; the form saying how the
// run calls them; and the process it is. A body that never stops is its setup
// alone, and states no pass. The form is held as the number a constant record
// writes.
//
// `waits_on` states what the body accesses where its wait follows from that,
// and `wait` which wait it then is, a `support::RecordedWait`: the run builds
// it once the setup has run, and no unit compiles code building it. None where
// the setup builds the wait, or the body never stops.
//
// `joined` are the processes a pass runs one after another as one, in that
// order; a process that is one by itself has none.
struct ReactionDefinition {
  ReactionSetup setup = nullptr;
  ReactionPass pass = nullptr;
  std::uint8_t form = 0;
  std::uint8_t wait = 0;
  const AccessSummary* waits_on = nullptr;
  const ProcessDefinition* process = nullptr;
  value::ConstantSpan<JoinedProcess> joined;

  [[nodiscard]] auto Form() const -> support::ReactionForm {
    return static_cast<support::ReactionForm>(form);
  }
  [[nodiscard]] auto Wait() const -> support::RecordedWait {
    return static_cast<support::RecordedWait>(wait);
  }
};

// One of the processes that run as one: how it is compiled to run by itself,
// and, for each of its reads in the order its summary states them, the reads
// of the one that stands for, as the number of a `support::ReadSet`. A read of
// what another of them writes stands for none, since the one waits for no
// change of that.
struct JoinedProcess {
  const ReactionDefinition* alone = nullptr;
  value::ConstantSpan<std::int64_t> reads_of_the_one;
};

// Hands each member of a record to `visit`, in the order the record declares
// them, as Boost.PFR's `for_each_field` does. A structured binding names every
// member, so a record gaining or losing one stops these from compiling until
// they say so.

template <typename Visit>
constexpr void ForEachField(
    const DefinitionRecord& record, const Visit& visit) {
  const auto& [name, library, cell, time_unit_power, time_precision_power, time_stated, kind, default_net_type, unconnected_drive, celldefine, automatic] =
      record;
  visit(name);
  visit(library);
  visit(cell);
  visit(time_unit_power);
  visit(time_precision_power);
  visit(time_stated);
  visit(kind);
  visit(default_net_type);
  visit(unconnected_drive);
  visit(celldefine);
  visit(automatic);
}

template <typename Visit>
constexpr void ForEachField(
    const ElaboratedScopeRecord& record, const Visit& visit) {
  const auto& [name, kind, implicitly_named] = record;
  visit(name);
  visit(kind);
  visit(implicitly_named);
}

template <typename Visit>
constexpr void ForEachField(
    const LexicalScopeRecord& record, const Visit& visit) {
  const auto& [name, enclosing, position, kind, has_target, target] = record;
  visit(name);
  visit(enclosing);
  visit(position);
  visit(kind);
  visit(has_target);
  visit(target);
}

template <typename Visit>
constexpr void ForEachField(const StorageLocation& record, const Visit& visit) {
  const auto& [address, offset] = record;
  visit(address);
  visit(offset);
}

template <typename Visit>
constexpr void ForEachField(
    const ScopeDeclarations& record, const Visit& visit) {
  const auto& [definition, elaborated, lexical, data_objects, ports, may_be_taken_over, type_parameters, def_params, param_assigns, exports] =
      record;
  visit(definition);
  visit(elaborated);
  visit(lexical);
  visit(data_objects);
  visit(ports);
  visit(may_be_taken_over);
  visit(type_parameters);
  visit(def_params);
  visit(param_assigns);
  visit(exports);
}

template <typename Visit>
constexpr void ForEachField(const Typespec& record, const Visit& visit) {
  const auto& [name, alias, base, element, index, enumeration, members, left, right, width, kind, has_range, is_signed, tagged, soft] =
      record;
  visit(name);
  visit(alias);
  visit(base);
  visit(element);
  visit(index);
  visit(enumeration);
  visit(members);
  visit(left);
  visit(right);
  visit(width);
  visit(kind);
  visit(has_range);
  visit(is_signed);
  visit(tagged);
  visit(soft);
}

template <typename Visit>
constexpr void ForEachField(const TypespecMember& record, const Visit& visit) {
  const auto& [name, typespec, random] = record;
  visit(name);
  visit(typespec);
  visit(random);
}

template <typename Visit>
constexpr void ForEachField(
    const DataObjectRecord& record, const Visit& visit) {
  const auto& [name, enclosing, typespec, net_type, has_net_type, parameter, has_parameter, range_from_value, constant, reference, value, operations, location, fixed_text, fixed_real] =
      record;
  visit(name);
  visit(enclosing);
  visit(typespec);
  visit(net_type);
  visit(has_net_type);
  visit(parameter);
  visit(has_parameter);
  visit(range_from_value);
  visit(constant);
  visit(reference);
  visit(value);
  visit(operations);
  visit(location);
  visit(fixed_text);
  visit(fixed_real);
}

template <typename Visit>
constexpr void ForEachField(
    const TypeParameterRecord& record, const Visit& visit) {
  const auto& [name, enclosing, typespec, default_typespec, local] = record;
  visit(name);
  visit(enclosing);
  visit(typespec);
  visit(default_typespec);
  visit(local);
}

template <typename Visit>
constexpr void ForEachField(const DefParamRecord& record, const Visit& visit) {
  const auto& [target, from_declaring] = record;
  visit(target);
  visit(from_declaring);
}

template <typename Visit>
constexpr void ForEachField(
    const ParamAssignRecord& record, const Visit& visit) {
  const auto& [instance, parameter, type, by_name, assigns_type] = record;
  visit(instance);
  visit(parameter);
  visit(type);
  visit(by_name);
  visit(assigns_type);
}

template <typename Visit>
constexpr void ForEachField(
    const DataObjectOperations& record, const Visit& visit) {
  const auto& [settle, read, write, force, release, subscribe] = record;
  visit(settle);
  visit(read);
  visit(write);
  visit(force);
  visit(release);
  visit(subscribe);
}

template <typename Visit>
constexpr void ForEachField(const DescribedPort& record, const Visit& visit) {
  const auto& [name, connects, direction] = record;
  visit(name);
  visit(connects);
  visit(direction);
}

template <typename Visit>
constexpr void ForEachField(const ScopeCallable& record, const Visit& visit) {
  const auto& [name, entry] = record;
  visit(name);
  visit(entry);
}

template <typename Visit>
constexpr void ForEachField(const LocationOp& record, const Visit& visit) {
  const auto& [kind, value] = record;
  visit(kind);
  visit(value);
}

template <typename Visit>
constexpr void ForEachField(const Location& record, const Visit& visit) {
  const auto& [base, address, ops] = record;
  visit(base);
  visit(address);
  visit(ops);
}

template <typename Visit>
constexpr void ForEachField(const Position& record, const Visit& visit) {
  const auto& [kind, value, field] = record;
  visit(kind);
  visit(value);
  visit(field);
}

template <typename Visit>
constexpr void ForEachField(const StaticPrefix& record, const Visit& visit) {
  const auto& [storage, reports_to, steps, first, count] = record;
  visit(storage);
  visit(reports_to);
  visit(steps);
  visit(first);
  visit(count);
}

template <typename Visit>
constexpr void ForEachField(const WrittenPart& record, const Visit& visit) {
  const auto& [prefix, lands, reach] = record;
  visit(prefix);
  visit(lands);
  visit(reach);
}

template <typename Visit>
constexpr void ForEachField(const CallSite& record, const Visit& visit) {
  const auto& [on, kind, in_action, named, interface, position] = record;
  visit(on);
  visit(kind);
  visit(in_action);
  visit(named);
  visit(interface);
  visit(position);
}

template <typename Visit>
constexpr void ForEachField(const Trampoline& record, const Visit& visit) {
  const auto& [receiver, position] = record;
  visit(receiver);
  visit(position);
}

template <typename Visit>
constexpr void ForEachField(const Refusal& record, const Visit& visit) {
  const auto& [why, at] = record;
  visit(why);
  visit(at);
}

template <typename Visit>
constexpr void ForEachField(const AccessSummary& record, const Visit& visit) {
  const auto& [reads, compared_reads, declared_statics, writes, calls, observe, unreportable, trampoline, only_accesses_storage] =
      record;
  visit(reads);
  visit(compared_reads);
  visit(declared_statics);
  visit(writes);
  visit(calls);
  visit(observe);
  visit(unreportable);
  visit(trampoline);
  visit(only_accesses_storage);
}

template <typename Visit>
constexpr void ForEachField(
    const ProcedureDescription& record, const Visit& visit) {
  const auto& [construct, name, for_assertions] = record;
  visit(construct);
  visit(name);
  visit(for_assertions);
}

template <typename Visit>
constexpr void ForEachField(
    const ProcessDefinition& record, const Visit& visit) {
  const auto& [kind, has_activation, waits_on_every_input, summary, demanded, written_at, description, activation_offset] =
      record;
  visit(kind);
  visit(has_activation);
  visit(waits_on_every_input);
  visit(summary);
  visit(demanded);
  visit(written_at);
  visit(description);
  visit(activation_offset);
}

template <typename Visit>
constexpr void ForEachField(
    const ReactionDefinition& record, const Visit& visit) {
  const auto& [setup, pass, form, wait, waits_on, process, joined] = record;
  visit(setup);
  visit(pass);
  visit(form);
  visit(wait);
  visit(waits_on);
  visit(process);
  visit(joined);
}

template <typename Visit>
constexpr void ForEachField(const JoinedProcess& record, const Visit& visit) {
  const auto& [alone, reads_of_the_one] = record;
  visit(alone);
  visit(reads_of_the_one);
}

template <typename Visit>
constexpr void ForEachField(const ScopeInfo& record, const Visit& visit) {
  const auto& [scope_declarations, bind_child_ports, resolve, initialize, create_processes] =
      record;
  visit(scope_declarations);
  visit(bind_child_ports);
  visit(resolve);
  visit(initialize);
  visit(create_processes);
}

template <typename Visit>
constexpr void ForEachField(const InterfaceRow& record, const Visit& visit) {
  const auto& [of, table, summaries] = record;
  visit(of);
  visit(table);
  visit(summaries);
}

template <typename Visit>
constexpr void ForEachField(const ClassObjectInfo& record, const Visit& visit) {
  const auto& [rand_variables, constrain, rand_objects, pre_randomize, post_randomize, clone, keep_sampled] =
      record;
  visit(rand_variables);
  visit(constrain);
  visit(rand_objects);
  visit(pre_randomize);
  visit(post_randomize);
  visit(clone);
  visit(keep_sampled);
}

template <typename Visit>
constexpr void ForEachField(
    const ObjectDefinition& record, const Visit& visit) {
  const auto& [base, scope, class_object, create, end, interfaces, methods, summaries, run_time_class_offset, static_property_offsets, link, prepare, initialize, activate] =
      record;
  visit(base);
  visit(scope);
  visit(class_object);
  visit(create);
  visit(end);
  visit(interfaces);
  visit(methods);
  visit(summaries);
  visit(run_time_class_offset);
  visit(static_property_offsets);
  visit(link);
  visit(prepare);
  visit(initialize);
  visit(activate);
}

template <typename Visit>
constexpr void ForEachField(
    const ResolvedDefinition& record, const Visit& visit) {
  const auto& [definition, run_time_class] = record;
  visit(definition);
  visit(run_time_class);
}

template <typename Visit>
constexpr void ForEachField(const ResolvedMethod& record, const Visit& visit) {
  const auto& [code, accesses, run_time_class] = record;
  visit(code);
  visit(accesses);
  visit(run_time_class);
}

template <typename Visit>
constexpr void ForEachField(const ResolvedStatic& record, const Visit& visit) {
  const auto& [cell, initialize, run_time_class, position] = record;
  visit(cell);
  visit(initialize);
  visit(run_time_class);
  visit(position);
}

template <typename Visit>
constexpr void ForEachField(const RunTimeClass& record, const Visit& visit) {
  const auto& [name, definition, instances, primary_supers, transitive_interfaces, resolved_classes, resolved_definitions, resolved_methods, resolved_statics, resolved_values, prepare, statics, loaded] =
      record;
  visit(name);
  visit(definition);
  visit(instances);
  visit(primary_supers);
  visit(transitive_interfaces);
  visit(resolved_classes);
  visit(resolved_definitions);
  visit(resolved_methods);
  visit(resolved_statics);
  visit(resolved_values);
  visit(prepare);
  visit(statics);
  visit(loaded);
}

template <typename Visit>
constexpr void ForEachField(
    const RunTimeClassReference& record, const Visit& visit) {
  const auto& [stated, definition, pattern, positions] = record;
  visit(stated);
  visit(definition);
  visit(pattern);
  visit(positions);
}

template <typename Visit>
constexpr void ForEachField(
    const RunTimeClassPattern& record, const Visit& visit) {
  const auto& [name, base, local_interfaces, declared, resolved_classes, resolved_definitions, definition_classes, resolved_methods, method_classes, resolved_statics, static_classes, resolved_values, prepare] =
      record;
  visit(name);
  visit(base);
  visit(local_interfaces);
  visit(declared);
  visit(resolved_classes);
  visit(resolved_definitions);
  visit(definition_classes);
  visit(resolved_methods);
  visit(method_classes);
  visit(resolved_statics);
  visit(static_classes);
  visit(resolved_values);
  visit(prepare);
}

template <typename Visit>
constexpr void ForEachField(const Instantiation& record, const Visit& visit) {
  const auto& [entry, table] = record;
  visit(entry);
  visit(table);
}

template <typename Visit>
constexpr void ForEachField(const GeneratePlaces& record, const Visit& visit) {
  const auto& [places] = record;
  visit(places);
}

template <typename Visit>
constexpr void ForEachField(
    const ConstructionTable& record, const Visit& visit) {
  const auto& [instantiations, generates, elaboration_constants, supplied_positions] =
      record;
  visit(instantiations);
  visit(generates);
  visit(elaboration_constants);
  visit(supplied_positions);
}

template <typename Visit>
constexpr void ForEachField(
    const base::SourceLocation::Impl& record, const Visit& visit) {
  const auto& [file, line, column] = record;
  visit(file);
  visit(line);
  visit(column);
}

template <typename Visit>
constexpr void ForEachField(
    const value::Enumeration& record, const Visit& visit) {
  const auto& [planes, names, width, four_state] = record;
  visit(planes);
  visit(names);
  visit(width);
  visit(four_state);
}

// A structure the library states its members' order of itself.
template <typename Record, typename Visit>
  requires requires(const Record& record) { Record::Tie(record); }
constexpr void ForEachField(const Record& record, const Visit& visit) {
  std::apply(
      [&](const auto&... field) { (visit(field), ...); }, Record::Tie(record));
}

// Where `member` stands among the members of `Record`: the one `ForEachField`
// hands over at the member's own address, which a member of the record always
// is. Members are told apart by where they lie rather than by their types,
// which several share, and only among one record's own members, since a nested
// record lies where its first member does.
template <typename Record, typename Member>
[[nodiscard]] auto PositionOf(Member Record::* member) -> std::size_t {
  static const Record kProbe{};
  const auto* const wanted = static_cast<const void*>(&(kProbe.*member));
  std::size_t at = 0;
  std::size_t found = 0;
  ForEachField(kProbe, [&](const auto& field) {
    if (static_cast<const void*>(&field) == wanted) {
      found = at;
    }
    ++at;
  });
  return found;
}

}  // namespace lyra::abi
