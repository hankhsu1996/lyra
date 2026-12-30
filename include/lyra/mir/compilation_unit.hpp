#pragma once

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <format>
#include <map>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <unordered_map>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/component_index.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/interner.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/mir/bring_up_entry.hpp"
#include "lyra/mir/callable.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/callable_ordinal.hpp"
#include "lyra/mir/callable_table.hpp"
#include "lyra/mir/class.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/class_ref.hpp"
#include "lyra/mir/closure_decl.hpp"
#include "lyra/mir/closure_id.hpp"
#include "lyra/mir/constant_value.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/foreign_linkage.hpp"
#include "lyra/mir/library_records.hpp"
#include "lyra/mir/object_of_body.hpp"
#include "lyra/mir/phase.hpp"
#include "lyra/mir/position_layout.hpp"
#include "lyra/mir/record_decl.hpp"
#include "lyra/mir/record_id.hpp"
#include "lyra/mir/static_data_id.hpp"
#include "lyra/mir/static_data_key.hpp"
#include "lyra/mir/static_variable_id.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_declaration_ref.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/class_name.hpp"
#include "lyra/support/def_path.hpp"
#include "lyra/support/float_width.hpp"
#include "lyra/support/layout.hpp"
#include "lyra/support/library_callback.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/value_operation.hpp"

namespace lyra::mir {

// A unit-level static variable: a mutable value the unit's namespace owns with
// static storage -- one program-global cell, shared across the whole
// simulation, not a member of any instance (LRM 26.2 package variables, LRM
// 6.21 static lifetime). A backend emits it as a namespace-scope observable
// cell, the storage dual of the unit's receiver-less callables. A body of a
// unit reaches the cell by its position, the unit owning it and one declaring
// it from what that unit published alike. `type` is the observable-cell type;
// the declared value type is its inner value. The initializer is not here: it
// runs in the unit's synthesized initializer at time zero (LRM 10.5), the way a
// class member's initializer runs in its Initialize phase, never as a field on
// the declaration.
// It carries no name, for the reason a field carries none: the arena also takes
// the cells the compiler adds for a body the unit's namespace declares -- a
// statement's assertion control, a block's disable state -- which the source
// never wrote. `defining_unit`, where present, names the unit whose namespace
// holds the cell, which this unit only declares (LRM 26.3).
struct StaticVariableDecl {
  TypeId type;
  std::optional<std::string> defining_unit;
};

// The value each defined static datum holds, by the entry naming it.
using StaticDataDefinitions = std::map<StaticDataId, ConstantValue>;

// The pieces of text supplied to a body's definition from outside it, in the
// order each object is handed where they lie, and the member of the unit's own
// scope holding where they lie for the object, which its constructor fills
// from what it is handed: the address of the first, the rest following it.
struct SuppliedPositions {
  std::vector<source::SpanId> pieces;
  ClassFieldTarget member;

  // Where `piece` stands among `pieces`, or nothing where the definition's
  // own text holds it.
  [[nodiscard]] auto IndexOf(source::SpanId piece) const
      -> std::optional<std::size_t> {
    const auto found = std::ranges::find(pieces, piece);
    if (found == pieces.end()) return std::nullopt;
    return static_cast<std::size_t>(found - pieces.begin());
  }

  auto operator==(const SuppliedPositions&) const -> bool = default;
};

// One entry of the relation between a unit's namespace and the storage it
// answers by name: the name the source reaches the variable by within the
// namespace -- a variable of the package itself, or a static variable one of
// its subroutines declares (LRM 6.21) -- and the cell it reaches. This is also
// the unit's published surface for it -- what another unit has instead of the
// arena.
struct NamedStaticVariable {
  support::QualifiedName name;
  StaticVariableId variable;
};

// The name `variable` answers to among `named`, or nothing where nothing names
// it.
[[nodiscard]] inline auto NameOf(
    std::span<const NamedStaticVariable> named, StaticVariableId variable)
    -> const support::QualifiedName* {
  for (const NamedStaticVariable& entry : named) {
    if (entry.variable == variable) {
      return &entry.name;
    }
  }
  return nullptr;
}

// A declaration of another unit that one unit's code names. A unit publishes
// its namespace -- the cells and bodies it declares outside any class of it
// (LRM 26.2) -- each class it published, and for each body it is compiled to
// the entry that makes an object of that body, and code names one of those
// rather than the whole, so a target writing it brings that much into view and
// no more.
struct ReferencedNamespace {
  std::string unit_name;

  auto operator==(const ReferencedNamespace&) const -> bool = default;
};

struct ReferencedClass {
  std::string unit_name;
  support::DefPath class_path;

  auto operator==(const ReferencedClass&) const -> bool = default;
};

struct ReferencedObjectEntry {
  std::string unit_name;
  std::string body_name;

  auto operator==(const ReferencedObjectEntry&) const -> bool = default;
};

using ReferencedDeclaration =
    std::variant<ReferencedNamespace, ReferencedClass, ReferencedObjectEntry>;

// A unit whose instances are a tree of objects the runtime drives (LRM 23.3):
// the class at the root of the tree.
struct RootedTree {
  ClassId root;
};

// A unit that is a namespace rather than a hierarchy -- a package (LRM 26.2) or
// the compilation-unit scope (LRM 3.12.1). Such a namespace owns every cell of
// the program no instance holds: its own variables (LRM 26.2), the static
// variables of its subroutines (LRM 6.21), and the type-associated cells of
// the classes it declares (LRM 8.9). These are the three bodies the design
// root calls at time zero to bring all of them up.
//
// `install_storage` gives every cell its declared representation and language
// default and fires nothing; `initialize_storage` then runs each value
// initializer through its cell (LRM 10.5). The design root runs the first for
// every unit of the design before the second for any, so an initializer that
// reads another unit's cell always reaches installed storage -- at worst a
// default. `activate` runs once every initializer of the design has: it arms
// each cell the namespace's code reads a sampled value of and starts what
// keeps each history that code reads (LRM 16.5.1, 16.9.3), on the design
// root, since a namespace has no instance (LRM 26.2). Every such unit
// publishes all three -- one that owns no cell runs a body that brings up none
// -- so the design root calls each without first asking what this one
// supplied.
//
// Neither answers to a name, which is why the unit holds each as the body it is
// rather than among the bodies an identifier reaches.
//
// A package and the compilation unit's scope are each also one object of the
// run beside the instance tree (LRM 37.10), and state of themselves what a
// class of the design hierarchy states of its instances: the definition they
// are, the scopes they declare, the data objects they declare, with the bodies
// of the namespace reading, writing, forcing, releasing and subscribing to
// them, and the entries of the DPI-C exports they declare (LRM 35.5.3), which
// the install body hands the library. Absent for a unit that is no such object:
// a class lowered alone, or a text of the tool's.
struct BroughtUpNamespace {
  CallableId install_storage;
  CallableId initialize_storage;
  CallableId activate;
  std::optional<ScopeDeclarations> scope_declarations;
};

// A unit of a design element that no instance is of, which a virtual
// interface's type still names (LRM 25.9). Nothing builds an object of it, so
// it contributes the classes it publishes of its scopes, which code reaching
// through a value of the type compiles against, and nothing that runs.
struct UninstantiatedScope {};

// A unit of the specializations of a generic class that publish alike (LRM
// 8.25). Each keeps what it keeps in its run-time class, which whoever
// assembles the program states and brings up, so the unit contributes the code
// those run and brings up nothing.
struct SpecializationCode {};

// What a unit contributes to the program it links into. A hierarchy's storage
// comes up with the instances that hold it, a namespace has no instances, and a
// specialization keeps its own with its run-time class, so a unit is one of
// these, or a hierarchy with no instance at all, and none can be asked of a
// unit that is not it.
using UnitContent = std::variant<
    RootedTree, BroughtUpNamespace, UninstantiatedScope, SpecializationCode>;

// Named TypeIds the lowering and rendering reuse. Most are language or runtime
// atomic types (the literal `int` type, the 1-bit selector type, the `void`
// result of system tasks). `scope_ptr` and `coroutine_void` are not atomic:
// they are convenience aliases for canonical instances of composite types
// (`Pointer<Scope>`, `Coroutine<void>`) that nearly every scope and process
// materializes -- the interner gives them their identity, these fields only
// name them. Populated by `CompilationUnit`'s constructor; consumers read them
// off the unit.
struct BuiltinMirTypes {
  TypeId int_type;
  TypeId int_unsigned;
  TypeId longint_type;
  TypeId integer;
  TypeId bit1;
  TypeId machine_bool;
  // The machine integer a runtime entry hands back as a plain value. It is the
  // widest one, so a narrower machine integer is reached by reading this as
  // that narrower type rather than by an entry of its own.
  TypeId machine_int64;
  // An unsigned 64-bit machine word, for a quantity no value of the design
  // holds: bits read one by one, a count, or a number naming something the
  // runtime keeps, such as the context an attempt's closure is asked to act
  // on.
  TypeId machine_word;
  // A borrowed C string, the text a runtime entry is handed as plain
  // characters.
  TypeId machine_c_string;
  TypeId string;
  // Text of any byte, a zero one included: what a format writes and a scan
  // reads, before a destination takes what it keeps of it (LRM 5.9).
  TypeId byte_string;
  // The run of bits a stream is where some part's width is the running
  // program's (LRM 6.24.3, 11.4.14).
  TypeId bit_vec;
  TypeId void_type;
  // A `real`, which a `realtime` is as well (LRM 6.12).
  TypeId real;
  TypeId time;
  TypeId effects;
  TypeId scope_ptr;
  // The object type an imported library class handle (LRM 9.7
  // `process`) references, one of the classes the runtime library defines, as
  // the scope class is.
  TypeId process_object;
  // What a source event is: a managed reference to the synchronization object
  // the runtime library defines (LRM 6.17), or to none.
  TypeId event;
  // The call of `randomize()` a constraint describes its problem to (LRM 18.6):
  // a managed reference to the object the runtime library defines for one.
  TypeId constraint_problem;
  TypeId files;
  TypeId diagnostic;
  // An enumeration's member table: its members in declared order, which the
  // questions LRM 6.19.5 and 6.24.2 ask about a value are answered against.
  TypeId enumeration;
  TypeId channel_cancellation;
  TypeId no_thread_context;
  TypeId string_view;
  TypeId print_item;
  TypeId format_spec;
  TypeId format_arg;
  TypeId time_format;
  TypeId hierarchy_segment;
  TypeId trigger;
  TypeId observation;
  TypeId access_report;
  // What a function is handed where a call of it is to report what it reads
  // (LRM 9.4.2), and null where it only runs.
  TypeId access_report_ptr;
  // The library's value naming where an operation was written, which a call
  // hands a callee that reports a failure of the design where the call was
  // written, and the record that value holds the address of.
  TypeId source_location;
  TypeId source_location_record;
  // The keeper a region's deferred closure is emplaced in.
  TypeId deferred_effects_ptr;
  TypeId coroutine_void;
  TypeId wildcard_index;
};

struct CompilationUnit {
  // The unit's own name -- the name its definition declares, with the digest
  // of what this unit publishes wherever one definition may compile to more
  // than one unit. Every declaration another unit may name is named under it,
  // so a unit whose root is a namespace rather than a class (a package) still
  // has a stable identity independent of any member.
  std::string name;
  // Which body of the unit this is: the unit's name with the digest of the
  // code the body states. Its bodies each state the declarations the unit
  // names, alike, and what only one body holds -- the classes realizing its
  // scopes, their entries, the artifact it is emitted as -- is named under
  // this.
  std::string body_name;
  // The identifier the source declares the unit under, which several units
  // share where one definition compiles to more than one unit. It is what a
  // person is told the compiler is working on, the design element name
  // `$printtimescale` prints (LRM 20.4.2), and the name its definition's record
  // answers (LRM 37.10); no symbol is named from it.
  std::string source_name;
  TypePool types;
  // The values this unit settles before the program runs, each held once and
  // named by every occurrence: the integral values its bodies were built with,
  // the member tables of the enumerations they ask about, and every table a
  // class's definition points at. Each fills as it is built.
  ConstantPool constants;
  BuiltinMirTypes builtins;
  // Every structure of the runtime library a constant may be stated as, with
  // the type of each member, read off the library's own declarations when the
  // unit is made; nothing else declares one.
  std::vector<LibraryRecordDecl> library_records;
  // Every class this unit names, owned here exactly once and reached by its
  // identity, with a declare-then-define lifecycle so a class can be named
  // before its body is built: the classes it defines, and those of another
  // unit it reaches -- including the class another unit's instances are --
  // each declared with what that unit published (`Class::defining_unit`).
  base::Registry<Class, ClassId> classes;
  UnitContent content;
  // Each callable of the unit's namespace that makes an object of this body for
  // whoever assembles the program, with which object it makes. What a unit
  // publishes of an object states what may be reached and never how much
  // storage it takes, so an instantiator, and the party that builds the
  // design's tops, asks for one instead of making it. Which body stands at a
  // place of a generate (LRM 27) is the object's, and which body's code a
  // specialization runs is its run-time class's (LRM 8.25), so neither the
  // scope building the block nor the class names one, and each entry is held
  // by a table of the program's. None answers to a name, which is why each is
  // here rather than among the bodies an identifier reaches.
  std::map<CallableId, ObjectOfBody> object_entries;
  // Every callable this unit names, declared once and reached by its identity,
  // whoever declares it: the callables of its classes, their constructions,
  // its closures' bodies, its records' methods and those of its namespace, and
  // those of another unit it reaches, each declared with what that unit
  // published. Every identity is taken through the functions below, which
  // stamp its owner.
  CallableTable callables;
  // The name each body a subroutine the source declared is reached by (LRM
  // 26.3): one of this unit's namespace, or one of another unit's this unit
  // declares, under the name that unit published it. A body the compiler
  // synthesized is not here.
  std::vector<NamedCallable> named_callables;
  // Static variables the unit's namespace owns directly rather than through one
  // of its classes -- a package's variables (LRM 26.2), one program-global cell
  // each, shared and reached by name. A class's own static storage lives on
  // that class; these are the unit-level namespace's, one scope up. Their
  // initializers run in the unit's synthesized initializer at time zero.
  base::Arena<StaticVariableDecl, StaticVariableId> static_variables;
  // The identifiers the source declared for the cells among
  // `static_variables`: a package variable of this unit's namespace, or of
  // another unit's this unit declares, under the name that unit published it.
  // A cell the compiler adds takes no part.
  std::vector<NamedStaticVariable> named_static_variables;
  // The static data this unit's code names or this unit defines, each held once
  // and named by every occurrence, in the order the lowering first asked for
  // it. Its lowering asks through a unit it holds `const`, as it does for a
  // constant, so the table fills behind it.
  base::Interner<StaticDataKey, StaticDataId, StaticDataKeyHash> static_data;
  // The value of each static datum this unit defines: the record of what each
  // function it defines accesses, the definition of each class it defines, the
  // typespec of each typedef it declares, and, where it is a package or the
  // compilation unit's scope, what that states of itself.
  // A record of where a piece of source lies is defined by a unit of its own,
  // made beside the code naming it, never by the unit holding that code.
  StaticDataDefinitions static_data_definitions;
  // Where the text supplied to the definition from outside it lies -- what a
  // bind directive connects, which it may write apart for each object (LRM
  // 23.11) -- so it is no static datum of the body but a member of the object.
  // Absent where the body names no such text.
  std::optional<SuppliedPositions> supplied_positions;
  // The foreign names the exports of this unit's scopes are called by (LRM
  // 35.5.3), each named once and in declaration order: the prototype a foreign
  // source compiles against and the definition it links to. A name is
  // program-global and lives in its own name space, and any number of scopes
  // may export under it (LRM 35.4), so no scope's entry is the symbol. A
  // definition here names only the name and the prototype, so every unit
  // declaring such a scope writes the same one and the party assembling the
  // program keeps one.
  std::vector<ForeignScopeEntry> foreign_scope_entries;
  // Every structure and union this unit names, declared where its type is
  // translated and defined once every type is, since its members' types may
  // be translated after it: the ones its source declares, and those of
  // another unit it holds a value of, defined with what that unit published.
  // A record type names one of these by where it sits.
  base::Registry<RecordDecl, RecordId> records;
  // Every closure of this unit, one per closure site -- an anonymous concrete
  // callable value (capture fields plus one invoke, a callable of the table
  // above). Its `ClosureId` is the
  // closure's type identity, in a separate registry from `records`: a
  // closure is its own callable-value category, not a record.
  base::Registry<ClosureDecl, ClosureId> closures;
  // How large a value of each type asked about is, worked out once per type and
  // kept, as clang keeps a record's layout beside the declarations it follows.
  // A structure's layout follows every member and is asked at every value of
  // it, so working it out each time costs a design's member count at each
  // value. A layout follows only what the type's declaration states, a
  // capture counting as it is held, so no rewrite changes one; a unit is
  // lowered by one thread, so the answers are kept wherever the unit is read.
  mutable std::unordered_map<TypeId, support::Layout> layouts;
  // How a value of each type asked about numbers its positions, worked out
  // once per type and kept for the same reasons as its layout: a structure's
  // follows every member and is asked at each member, so working it out each
  // time costs the square of the member count.
  mutable std::unordered_map<TypeId, PositionLayout> position_layouts;
  // Which phase the unit is in, which only the conversions between them move.
  Phase phase = Phase::kBuilt;

  CompilationUnit()
      : builtins{
            .int_type = types.Intern(
                Type{IntegralType{
                    .bit_width = 32,
                    .signedness = Signedness::kSigned,
                    .state_kind = IntegralStateKind::kTwoState}}),
            .int_unsigned = types.Intern(
                Type{IntegralType{
                    .bit_width = 32,
                    .signedness = Signedness::kUnsigned,
                    .state_kind = IntegralStateKind::kTwoState}}),
            .longint_type = types.Intern(
                Type{IntegralType{
                    .bit_width = 64,
                    .signedness = Signedness::kSigned,
                    .state_kind = IntegralStateKind::kTwoState}}),
            .integer = types.Intern(
                Type{IntegralType{
                    .bit_width = 32,
                    .signedness = Signedness::kSigned,
                    .state_kind = IntegralStateKind::kFourState}}),
            .bit1 = types.Intern(
                Type{IntegralType{
                    .bit_width = 1,
                    .signedness = Signedness::kUnsigned,
                    .state_kind = IntegralStateKind::kTwoState}}),
            .machine_bool = types.Intern(Type{MachineBoolType{}}),
            .machine_int64 = types.Intern(
                Type{MachineIntType{
                    .width = MachineIntWidth::k64,
                    .signedness = Signedness::kSigned}}),
            .machine_word = types.Intern(
                Type{MachineIntType{
                    .width = MachineIntWidth::k64,
                    .signedness = Signedness::kUnsigned}}),
            .machine_c_string = types.Intern(Type{MachineCStringType{}}),
            .string = LibraryTypeOf(types, support::LibraryDecl::kString),
            .byte_string =
                LibraryTypeOf(types, support::LibraryDecl::kByteString),
            .bit_vec = LibraryTypeOf(types, support::LibraryDecl::kBitVec),
            .void_type = types.Intern(Type{VoidType{}}),
            .real = types.Intern(Type{RealType{.width = support::FloatWidth::k64}}),
            .time = types.Intern(
                Type{IntegralType{
                    .bit_width = 64,
                    .signedness = Signedness::kUnsigned,
                    .state_kind = IntegralStateKind::kFourState}}),
            .effects = LibraryTypeOf(types, support::LibraryDecl::kRuntimeEffects),
            .scope_ptr = ScopePointer(types),
            .process_object = LibraryTypeOf(types, support::LibraryDecl::kProcess),
            .event = types.Intern(
                Type{ManagedRefType{
                    .pointee = LibraryTypeOf(types, support::LibraryDecl::kSynchronizationObject)}}),
            .constraint_problem = types.Intern(
                Type{ManagedRefType{
                    .pointee = LibraryTypeOf(types, support::LibraryDecl::kRandomizeCall)}}),
            .files = LibraryTypeOf(types, support::LibraryDecl::kFileTable),
            .diagnostic = LibraryTypeOf(types, support::LibraryDecl::kDiagnosticDispatcher),
            .enumeration = LibraryTypeOf(types, support::LibraryDecl::kEnumeration),
            .channel_cancellation = LibraryTypeOf(types, support::LibraryDecl::kChannelCancellation),
            .no_thread_context = LibraryTypeOf(types, support::LibraryDecl::kNoThreadContext),
            .string_view = LibraryTypeOf(types, support::LibraryDecl::kStringView),
            .print_item = LibraryTypeOf(types, support::LibraryDecl::kPrintItem),
            .format_spec = LibraryTypeOf(types, support::LibraryDecl::kFormatSpec),
            .format_arg = LibraryTypeOf(types, support::LibraryDecl::kFormatArg),
            .time_format = LibraryTypeOf(types, support::LibraryDecl::kTimeFormat),
            .hierarchy_segment = LibraryTypeOf(types, support::LibraryDecl::kHierarchySegment),
            .trigger = LibraryTypeOf(types, support::LibraryDecl::kTrigger),
            .observation = LibraryTypeOf(types, support::LibraryDecl::kObservation),
            .access_report = LibraryTypeOf(types, support::LibraryDecl::kAccessReport),
            .access_report_ptr = TypeId{},
            .source_location =
                LibraryTypeOf(types, support::LibraryDecl::kSourceLocation),
            .source_location_record = LibraryTypeOf(
                types, support::LibraryDecl::kSourceLocationRecord),
            .deferred_effects_ptr = types.Intern(
                Type{PointerType{
                    .pointee = LibraryTypeOf(types, support::LibraryDecl::kDeferredEffects),
                    .ownership = PointerOwnership::kBorrowed}}),
            .coroutine_void = TypeId{},
            .wildcard_index = LibraryTypeOf(types, support::LibraryDecl::kWildcardIndex),
        },
        library_records(DeclareLibraryRecords(types)) {
    // `Coroutine<void>` is the completion type of a process or fork branch, and
    // a pointer to an access report is what a function is handed. Each is built
    // in the constructor body because each reads back an already-interned
    // type; their member-list entries above are unused placeholders
    // overwritten here.
    // The field is a convenience alias for the canonical instance, not a
    // deduplication mechanism -- interning `Coroutine<void>` anywhere returns
    // this same id.
    builtins.coroutine_void = types.Intern(
        mir::Type{mir::CoroutineType{.payload = builtins.void_type}});
    builtins.access_report_ptr = types.Intern(
        mir::Type{mir::PointerType{
            .pointee = builtins.access_report,
            .ownership = mir::PointerOwnership::kBorrowed}});
  }

  // The types of the members of the library's structure `decl` declares, in
  // the order the library declares them; none for a type of the library no
  // constant is stated as.
  [[nodiscard]] auto LibraryRecordMembers(support::LibraryDecl decl) const
      -> std::optional<std::span<const TypeId>> {
    for (const LibraryRecordDecl& record : library_records) {
      if (record.decl == decl) {
        return record.members;
      }
    }
    return std::nullopt;
  }

  [[nodiscard]] auto GetClass(ClassId id) const -> const Class& {
    return classes.Get(id);
  }

  auto DeclareClass() -> ClassId {
    return classes.Declare();
  }

  void DefineClass(ClassId id, Class value) {
    classes.Define(id, std::move(value));
  }

  [[nodiscard]] auto GetRecord(RecordId id) const -> const RecordDecl& {
    return records.Get(id);
  }

  [[nodiscard]] auto GetClosure(ClosureId id) const -> const ClosureDecl& {
    return closures.Get(id);
  }

  // Mint a closure id before its declaration is built, so the closure's
  // receiver type can name it while the invoke body captures into its fields.
  auto DeclareClosure() -> ClosureId {
    return closures.Declare();
  }

  void DefineClosure(ClosureId id, ClosureDecl value) {
    closures.Define(id, std::move(value));
  }

  // A subroutine of the unit's own namespace, standing after those it already
  // declares: its identity alone, for one named before it exists, or with its
  // code.
  auto TakeNamespaceCallable() -> CallableId {
    return TakeOfNamespace(std::nullopt, std::nullopt);
  }
  auto AddNamespaceCallable(CallableCode code) -> CallableId {
    const CallableId id = TakeNamespaceCallable();
    StateCallable(id, std::move(code));
    return id;
  }

  // The function a DPI-C import declares (LRM 35.4), which the unit's namespace
  // holds and foreign code defines under the C linkage `linkage`, so all the
  // unit states of it is its prototype.
  auto AddForeignCallable(ForeignLinkage linkage, CallableCode prototype)
      -> CallableId {
    const CallableId id = TakeOfNamespace(std::move(linkage), std::nullopt);
    StateCallable(id, std::move(prototype));
    return id;
  }

  // A subroutine the namespace of the unit `defining_unit` defines, which this
  // unit declares with the signature that unit published.
  auto AddSubroutineOfUnit(std::string defining_unit, CallableCode prototype)
      -> CallableId {
    const CallableId id =
        TakeOfNamespace(std::nullopt, std::move(defining_unit));
    StateCallable(id, std::move(prototype));
    return id;
  }

  // A callable the class `cls` declares, standing after those it already
  // declares: its identity alone, for one named before it exists and before
  // its class settles the part it takes in dispatch, or with that part and its
  // code. Only a class the unit has an identity for declares one.
  auto TakeClassCallable(ClassId cls) -> CallableId {
    std::vector<CallableId>& taken = ClassCallables(cls).callables;
    const CallableId id = Take(
        DeclaredByClass{
            .cls = cls,
            .ordinal = OrdinalAfter(taken),
            .virtual_dispatch = std::nullopt});
    taken.push_back(id);
    return id;
  }
  auto AddClassCallable(
      ClassId cls, std::optional<VirtualDispatchRole> virtual_dispatch,
      CallableCode code) -> CallableId {
    const CallableId id = TakeClassCallable(cls);
    StateClassCallable(id, std::move(virtual_dispatch), std::move(code));
    return id;
  }

  // The code of the class callable `id`, taken and not yet stated, with the
  // part it takes in its class's dispatch where it takes one.
  void StateClassCallable(
      CallableId id, std::optional<VirtualDispatchRole> virtual_dispatch,
      CallableCode code) {
    if (virtual_dispatch.has_value()) {
      StateDispatchRole(id, *std::move(virtual_dispatch));
    }
    StateCallable(id, std::move(code));
  }

  // The part the class callable `id`, taken and not yet stated, takes in its
  // class's dispatch, which its class settles before any body lowers. Its code
  // may arrive with the part stated again, which has to be the same one.
  void StateDispatchRole(CallableId id, VirtualDispatchRole role) {
    auto* of_class = std::get_if<DeclaredByClass>(&UnstatedOwner(id));
    if (of_class == nullptr) {
      throw InternalError(
          std::format(
              "mir: callable {} is given a part in dispatch, and no class "
              "declares it -- please report this as a bug",
              id.value));
    }
    if (of_class->virtual_dispatch.has_value()) {
      if (*of_class->virtual_dispatch != role) {
        throw InternalError(
            std::format(
                "mir: callable {} is given two different parts in its class's "
                "dispatch -- please report this as a bug",
                id.value));
      }
      return;
    }
    of_class->virtual_dispatch = std::move(role);
    if (IntroducesSlot(of_class->virtual_dispatch)) {
      std::vector<CallableId>& introduced =
          ClassCallables(of_class->cls).introduced;
      introduced.insert(std::ranges::upper_bound(introduced, id), id);
    }
  }

  // The construction of the class `cls`: its identity alone, for one named
  // before it exists, or with its code. A class has one at most, which the
  // verifier holds it to.
  auto TakeClassConstructor(ClassId cls) -> CallableId {
    const CallableId id = Take(ConstructsClass{.cls = cls});
    ClassCallables(cls).constructor = id;
    return id;
  }
  auto AddClassConstructor(ClassId cls, CallableCode code) -> CallableId {
    const CallableId id = TakeClassConstructor(cls);
    StateCallable(id, std::move(code));
    return id;
  }

  // The body the closure `closure` is invoked through. Only a closure the unit
  // has an identity for has one.
  auto AddClosureBody(ClosureId closure, CallableCode code) -> CallableId {
    if (closure.value >= closures.size()) {
      throw InternalError(
          std::format(
              "mir: a body is declared for closure {}, which the unit has no "
              "identity for -- please report this as a bug",
              closure.value));
    }
    const CallableId id = Take(DeclaredByClosure{.closure = closure});
    std::vector<std::optional<CallableId>>& of_closures =
        callables.by_owner_.of_closures;
    if (of_closures.size() <= closure.value) {
      of_closures.resize(closures.size());
    }
    of_closures[closure.value] = id;
    StateCallable(id, std::move(code));
    return id;
  }

  // The method of the record `record` answering `answers`, declared after
  // those it already declares: its identity alone, for one whose body is built
  // once every record's methods are declared, or with its code.
  auto TakeRecordMethod(RecordId record, support::ValueOperation answers)
      -> CallableId {
    if (record.value >= records.size()) {
      throw InternalError(
          "mir: a method is declared for a record the unit has no identity "
          "for -- please report this as a bug");
    }
    const CallableId id =
        Take(DeclaredByRecord{.record = record, .answers = answers});
    std::vector<std::vector<CallableId>>& of_records =
        callables.by_owner_.of_records;
    if (of_records.size() <= record.value) {
      of_records.resize(records.size());
    }
    of_records[record.value].push_back(id);
    return id;
  }
  auto AddRecordMethod(
      RecordId record, support::ValueOperation answers, CallableCode code)
      -> CallableId {
    const CallableId id = TakeRecordMethod(record, answers);
    StateCallable(id, std::move(code));
    return id;
  }

  // The code of the callable `id`, whose identity is taken, which its
  // declaration carries with the owner it was taken with.
  void StateCallable(CallableId id, CallableCode code) {
    const auto owner = callables.unstated_.find(id);
    if (owner == callables.unstated_.end()) {
      throw InternalError(
          std::format(
              "mir: callable {} is stated twice, or was never taken -- please "
              "report this as a bug",
              id.value));
    }
    callables.decls_.Define(
        id, CallableDecl{
                .owner = std::move(owner->second), .code = std::move(code)});
    callables.unstated_.erase(owner);
  }

  // States `value` as what the static datum `key` holds, which this unit
  // defines.
  auto DefineStaticData(const StaticDataKey& key, ConstantValue value)
      -> StaticDataId {
    const StaticDataId id = static_data.Intern(key);
    if (!static_data_definitions.emplace(id, std::move(value)).second) {
      throw InternalError(
          std::format(
              "mir: static datum {} is defined twice -- please report this as "
              "a bug",
              id.value));
    }
    return id;
  }

  // The value this unit defines the static datum `key` with, or none where it
  // defines none.
  [[nodiscard]] auto StaticDataDefinitionOf(const StaticDataKey& key) const
      -> const ConstantValue* {
    const std::optional<StaticDataId> id = static_data.Find(key);
    if (!id.has_value()) return nullptr;
    const auto found = static_data_definitions.find(*id);
    return found == static_data_definitions.end() ? nullptr : &found->second;
  }

  // The owner `callable` was taken with, whether or not it is stated yet.
  [[nodiscard]] auto OwnerOf(CallableId callable) const
      -> const CallableOwner& {
    if (callables.decls_.IsDefined(callable)) {
      return callables.decls_.Get(callable).owner;
    }
    return callables.unstated_.at(callable);
  }

  [[nodiscard]] auto CallablesOf(ClassId cls) const
      -> const DeclaredCallables& {
    static const DeclaredCallables kNone;
    const std::vector<DeclaredCallables>& of_classes =
        callables.by_owner_.of_classes;
    return cls.value < of_classes.size() ? of_classes[cls.value] : kNone;
  }

  // The body the closure `closure` is invoked through. A closure exists only
  // where a body is synthesized for it, so asking it of one that has none is a
  // producer's defect.
  [[nodiscard]] auto BodyOf(ClosureId closure) const -> CallableId {
    const std::vector<std::optional<CallableId>>& of_closures =
        callables.by_owner_.of_closures;
    if (closure.value >= of_closures.size() ||
        !of_closures[closure.value].has_value()) {
      throw InternalError(
          std::format(
              "mir: closure {} is invoked and declares no body -- please "
              "report this as a bug",
              closure.value));
    }
    return *of_closures[closure.value];
  }

  // The callables the unit's namespace declares, in the order it declares
  // them -- a package's functions and tasks (LRM 26.3), both directions of the
  // DPI-C boundary (LRM 35.5) (the prototype of every import the unit takes
  // part in, and the program-global symbol of every export it defines), the
  // type-associated functions the compiler synthesizes for the readings a type
  // decides about a value of it (LRM 6.19.5, 21.2.1.6), and the subroutines of
  // another unit's namespace this unit declares.
  //
  // All are receiver-less, which is what puts them here rather than on a
  // class: a type-associated function takes the value and no object, so no
  // class owns one even where the unit has classes, and every unit has a
  // namespace whether or not it has any. A DPI-C name is program-global, in a
  // name space no compilation-unit scope contains (LRM 35.4, 35.7), so no class
  // ever owns one. Which direction a foreign callable is reads off its body: an
  // import is the declaration the user's C defines, an export symbol the
  // definition the user's C calls. Where an export's subroutine belongs to a
  // scope, the scope publishes an entry per body of the unit and the symbol
  // dispatches over those entries -- a definition naming nothing this unit
  // owns, which is why neither the entry nor the symbol is one of these. A body
  // here nothing names is spelled from where it stands among them, as a
  // class's is among its own.
  [[nodiscard]] auto NamespaceCallables() const -> std::span<const CallableId> {
    return callables.by_owner_.of_namespace;
  }

  // The methods the record `record` declares, in the order it declares them:
  // one for every operation on a whole value the record's type has, whichever
  // unit defines it -- a real or a chandle member leaves no bit stream (LRM
  // 6.24.3), a tagged union no stream at all (LRM 11.4.14.1), and a member the
  // net types' tables do not fold nothing to resolve (LRM 6.6.1). Each is
  // declared before any body naming one is built: for a record of this unit,
  // defined once every record is, since a method reaches its members' records;
  // for one another unit declares, its signature alone, since that unit defines
  // it.
  [[nodiscard]] auto RecordMethodsOf(RecordId record) const
      -> std::span<const CallableId> {
    const std::vector<std::vector<CallableId>>& of_records =
        callables.by_owner_.of_records;
    if (record.value >= of_records.size()) {
      return {};
    }
    return of_records[record.value];
  }

 private:
  // Mints the identity and keeps the owner it is taken with until its code is
  // stated.
  auto Take(CallableOwner owner) -> CallableId {
    const CallableId id = callables.decls_.Declare();
    callables.unstated_.emplace(id, std::move(owner));
    return id;
  }

  // Where the next callable an owner takes stands, after `taken`, the
  // callables it has taken in ordinal order.
  static auto OrdinalAfter(const std::vector<CallableId>& taken)
      -> CallableOrdinal {
    return CallableOrdinal{.value = static_cast<std::uint32_t>(taken.size())};
  }

  auto TakeOfNamespace(
      std::optional<ForeignLinkage> foreign,
      std::optional<std::string> defining_unit) -> CallableId {
    std::vector<CallableId>& taken = callables.by_owner_.of_namespace;
    const CallableId id = Take(
        DeclaredByNamespace{
            .ordinal = OrdinalAfter(taken),
            .foreign = std::move(foreign),
            .defining_unit = std::move(defining_unit)});
    taken.push_back(id);
    return id;
  }

  // What the class `cls` declares, which only a class the unit has an
  // identity for does.
  auto ClassCallables(ClassId cls) -> DeclaredCallables& {
    if (cls.value >= classes.size()) {
      throw InternalError(
          std::format(
              "mir: a callable is declared by class {}, which the unit has no "
              "identity for -- please report this as a bug",
              cls.value));
    }
    std::vector<DeclaredCallables>& of_classes = callables.by_owner_.of_classes;
    if (of_classes.size() <= cls.value) {
      of_classes.resize(classes.size());
    }
    return of_classes[cls.value];
  }

  // The owner the taken, not yet stated `id` was taken with, which is still
  // the unit's to complete.
  auto UnstatedOwner(CallableId id) -> CallableOwner& {
    const auto owner = callables.unstated_.find(id);
    if (owner == callables.unstated_.end()) {
      throw InternalError(
          std::format(
              "mir: callable {} is completed after it is stated, or was never "
              "taken -- please report this as a bug",
              id.value));
    }
    return owner->second;
  }
};

// The tree this unit's instances are, or the namespace it brings up, and
// nothing for a unit of another kind, of which neither can be asked.
[[nodiscard]] inline auto RootedTreeOf(const CompilationUnit& unit)
    -> const RootedTree* {
  return std::get_if<RootedTree>(&unit.content);
}

[[nodiscard]] inline auto BroughtUpNamespaceOf(const CompilationUnit& unit)
    -> const BroughtUpNamespace* {
  return std::get_if<BroughtUpNamespace>(&unit.content);
}

// Whether another unit can name this class, which is what a unit contributes to
// the program deciding. Every class another unit names carries the path it is
// named by: what a design element published of its scopes, the classes it and
// a namespace unit declare (LRM 23.6, 26.2). A class the lowering builds for
// its own use answers to none. Every consumer deciding which artifact a
// declaration belongs in asks here, so none of them answers it a second way.
[[nodiscard]] inline auto IsPublished(const CompilationUnit& unit, ClassId id)
    -> bool {
  return support::PathOf(unit.GetClass(id).identity) != nullptr;
}

// Whether another unit defines this class, which this unit only declares. A
// declaration of another unit's class is complete from the moment it is taken,
// before any body lowers, while a class this unit defines is filled in as its
// bodies lower, so this can be asked of either at any point.
[[nodiscard]] inline auto IsDefinedElsewhere(
    const CompilationUnit& unit, ClassId id) -> bool {
  return unit.classes.IsDefined(id) &&
         unit.GetClass(id).defining_unit.has_value();
}

// Whether another unit declares this typedef, and so defines its typespec,
// which this unit only names.
[[nodiscard]] inline auto IsDefinedElsewhere(
    const CompilationUnit& unit, const TypedefTypespec& of) -> bool {
  return of.declaration.unit_name != unit.name;
}

// Whether another unit is this namespace, and so defines what the namespace
// states of itself, which this unit only names.
[[nodiscard]] inline auto IsDefinedElsewhere(
    const CompilationUnit& unit, const NamespaceDeclarations& of) -> bool {
  return of.unit_name != unit.name;
}

// The part `callable` takes in its class's dispatch, whether or not its code is
// stated yet: what its class states of it, and none for a callable no class
// declares, since only a class dispatches.
[[nodiscard]] inline auto VirtualDispatchOf(
    const CompilationUnit& unit, CallableId callable)
    -> const std::optional<VirtualDispatchRole>& {
  static const std::optional<VirtualDispatchRole> kNone;
  const auto* of_class = std::get_if<DeclaredByClass>(&unit.OwnerOf(callable));
  return of_class != nullptr ? of_class->virtual_dispatch : kNone;
}

// Whether another unit holds the code of `callable`: a callable of a class or
// a record another unit defines, or a subroutine of another unit's namespace.
// A closure is always this unit's.
[[nodiscard]] inline auto IsDefinedElsewhere(
    const CompilationUnit& unit, CallableId callable) -> bool {
  return std::visit(
      Overloaded{
          [&](const DeclaredByClass& owner) {
            return IsDefinedElsewhere(unit, owner.cls);
          },
          [&](const ConstructsClass& owner) {
            return IsDefinedElsewhere(unit, owner.cls);
          },
          [](const DeclaredByNamespace& owner) {
            return owner.defining_unit.has_value();
          },
          [&](const DeclaredByRecord& owner) {
            return unit.GetRecord(owner.record).defining_unit.has_value();
          },
          [](const DeclaredByClosure&) { return false; }},
      unit.OwnerOf(callable));
}

// Whether this class is one definition however many bodies of the unit state
// it, as C++ lets every translation unit using an inline definition hold it,
// so a program holds one of them whichever of the bodies it links: what the
// unit's declarations alone build, rather than what one body's code adds, so
// every body stating it states it alike.
//
// That is every class another unit can name of a unit compiled to several
// bodies. Of a design element it is what the unit published of its scopes -- an
// instance's class, a generate block's -- and each class and covergroup it
// declares, whose operations enter the code of the body the object's instance
// is; each body states those its own construction reaches. Of a unit of
// specializations it is every class it declares, whose operations enter the
// code of the body the object's run-time class names. Any other namespace unit
// is compiled to one body, so nothing of it is stated by another.
[[nodiscard]] inline auto IsOneDefinitionAmongBodies(
    const CompilationUnit& unit, ClassId id) -> bool {
  return IsPublished(unit, id) &&
         std::visit(
             Overloaded{
                 [](const RootedTree&) { return true; },
                 [](const UninstantiatedScope&) { return true; },
                 [](const SpecializationCode&) { return true; },
                 [](const BroughtUpNamespace&) { return false; }},
             unit.content);
}

// The class some unit declares that `cls` extends, where it extends one -- the
// class an object of it is also an object of (LRM 8.13). Neither root is
// declared by any unit -- the design hierarchy's, nor the one every object the
// program builds extends: both are there before any unit is, declare no member
// of the source language, and hold no definition a class could step to.
[[nodiscard]] inline auto DeclaredBase(const Class& cls)
    -> std::optional<ClassId> {
  if (!cls.base.has_value()) {
    return std::nullopt;
  }
  return std::visit(
      Overloaded{
          [](const ClassId& declared) -> std::optional<ClassId> {
            return declared;
          },
          [](const ObjectTreeRootRef&) -> std::optional<ClassId> {
            return std::nullopt;
          },
          [](const ClassObjectRootRef&) -> std::optional<ClassId> {
            return std::nullopt;
          },
          [](const ObjectRootRef&) -> std::optional<ClassId> {
            return std::nullopt;
          }},
      *cls.base);
}

// The classes of the program this one's declaration rests on: the class it
// extends (LRM 8.13), where some unit declares it, and each interface it
// commits to (LRM 8.26).
//
// This is the whole of what a declaration has to have behind it. Everything
// else a class names -- the type of a property, of an argument, of a result --
// is reached through a reference, so the named class may still be nothing but a
// name when this one is written. A consumer that has to put declarations in an
// order reads this and needs nothing else.
[[nodiscard]] inline auto RestsOnDeclaredClasses(const Class& cls)
    -> std::vector<ClassId> {
  std::vector<ClassId> resting;
  if (const std::optional<ClassId> base = DeclaredBase(cls)) {
    resting.push_back(*base);
  }
  resting.insert(resting.end(), cls.implements.begin(), cls.implements.end());
  return resting;
}

// The unit an entry is defined by: the one its `defining_unit` names, or `unit`
// itself where it names none. A reference, so a name built over it outlives
// the call.
[[nodiscard]] inline auto DefiningUnitOf(
    const CompilationUnit& unit,
    const std::optional<std::string>& defining_unit) -> const std::string& {
  return defining_unit.has_value() ? *defining_unit : unit.name;
}

// The class declaring `callable`, one of its callables or its construction.
// Asking it of a callable no class declares is a producer's defect.
[[nodiscard]] inline auto DeclaringClassOf(
    const CompilationUnit& unit, CallableId callable) -> ClassId {
  const auto refuse = [](std::string_view declarer) -> ClassId {
    throw InternalError(
        std::format(
            "mir: a callable {} declares is asked for the class declaring it "
            "-- please report this as a bug",
            declarer));
  };
  return std::visit(
      Overloaded{
          [](const DeclaredByClass& owner) { return owner.cls; },
          [](const ConstructsClass& owner) { return owner.cls; },
          [&](const DeclaredByNamespace&) {
            return refuse("the unit's namespace");
          },
          [&](const DeclaredByClosure&) { return refuse("a closure"); },
          [&](const DeclaredByRecord&) { return refuse("a record"); }},
      unit.OwnerOf(callable));
}

// What spells one body of a unit's namespace: the linkage name the source wrote
// in the DPI-C name space, which is program-global and belongs to no unit (LRM
// 35.4); the identifier the unit's own namespace answers (LRM 26.3); which of
// the two bring-up entries it is; being the entry that makes an object of the
// body this unit is compiled to, or a block of one of its block bodies; the
// unit and identifier another unit's namespace publishes it under, for one
// this unit only declares; or, where nothing names it, where it stands among
// the namespace's callables.
//
// The position is the general case and the others are the special ones. A
// namespace holds what the source declared and what the compiler
// synthesized alike, in one list of bodies and one pool of cells; the position
// is what every entry of either has, and an identifier is a relation over that
// position, stated only where the source wrote one. So an entry answering to
// nothing is an answer rather than a case to work around.
struct ReachedByLinkageName {
  std::string_view name;
};
struct ReachedByName {
  std::string_view name;
};
struct ReachedByBringUpEntry {
  BringUpEntry entry;
};
// Each body a unit is compiled to has its own entries, so one is spelled from
// the unit, the body and which of the body's objects it makes.
struct ReachedAsObjectEntry {
  const ObjectOfBody* object;
};
// A subroutine another unit's namespace defines, spelled as that unit spells
// it (LRM 26.3).
struct ReachedInAnotherUnit {
  std::string_view unit_name;
  std::string_view name;
};
// A body nothing names, spelled from where it stands among the callables of the
// namespace or the class declaring it. A target mints the spelling into a range
// no source name reaches; nothing outside this unit can ask for it, which is
// why a position suffices.
struct ReachedByPosition {
  CallableOrdinal position;
};
using NamespaceReach = std::variant<
    ReachedByLinkageName, ReachedByName, ReachedByBringUpEntry,
    ReachedAsObjectEntry, ReachedInAnotherUnit, ReachedByPosition>;

// How `id` is spelled. Every target names it from this one answer, so no two
// arrive at different names for one body and none works out for itself which
// kind of body it is looking at.
[[nodiscard]] inline auto NamespaceReachOf(
    const CompilationUnit& unit, CallableId id) -> NamespaceReach {
  const auto* owner = std::get_if<DeclaredByNamespace>(&unit.OwnerOf(id));
  if (owner == nullptr) {
    throw InternalError(
        std::format(
            "mir: callable {} is spelled as a body of the unit's namespace, "
            "which does not declare it -- please report this as a bug",
            id.value));
  }
  if (owner->defining_unit.has_value()) {
    const std::optional<std::string_view> name =
        NameOf(unit.named_callables, id);
    if (!name.has_value()) {
      throw InternalError(
          "mir: a subroutine of another unit's namespace is declared with no "
          "name to reach it by -- please report this as a bug");
    }
    return ReachedInAnotherUnit{
        .unit_name = *owner->defining_unit, .name = *name};
  }
  if (owner->foreign.has_value()) {
    return ReachedByLinkageName{owner->foreign->foreign_name};
  }
  if (const BroughtUpNamespace* ns = BroughtUpNamespaceOf(unit)) {
    if (id == ns->install_storage) {
      return ReachedByBringUpEntry{BringUpEntry::kInstallStorage};
    }
    if (id == ns->initialize_storage) {
      return ReachedByBringUpEntry{BringUpEntry::kInitializeStorage};
    }
    if (id == ns->activate) {
      return ReachedByBringUpEntry{BringUpEntry::kActivate};
    }
  }
  if (const auto entry = unit.object_entries.find(id);
      entry != unit.object_entries.end()) {
    return ReachedAsObjectEntry{.object = &entry->second};
  }
  if (const std::optional<std::string_view> name =
          NameOf(unit.named_callables, id)) {
    return ReachedByName{*name};
  }
  return ReachedByPosition{owner->ordinal};
}

// What spells one body a class declares: being the entry of a method, which
// every unit names by the method it enters; the callback of the runtime library
// it answers; being the body that records, in an object being created of a
// covergroup's class, what declares the covergroup (LRM 19.3, 19.4); being the
// class's copy assignment (LRM 8.12); the identifier the class answers for it
// (LRM 8.3); or, where nothing names it, where it stands among the class's
// callables. Each but the position is what the body is, so every unit reaching
// the class spells it alike. The position is only where this unit holds it,
// which another unit has no reason to count alike, so no body of a class
// another unit defines is spelled by one, as an Itanium symbol is composed from
// what it names and never from where a compiler kept it.
struct ReachedAsMethodEntry {
  CallableId method;
};
struct ReachedByCallback {
  support::LibraryCallback callback;
};
struct ReachedAsDeclarerRecorder {};
struct ReachedAsCopyAssignment {};
using ClassBodyReach = std::variant<
    ReachedAsMethodEntry, ReachedByCallback, ReachedAsDeclarerRecorder,
    ReachedAsCopyAssignment, ReachedByName, ReachedByPosition>;

// How `id`, a body some class declares, is spelled. Every target names it from
// this one answer, so no two arrive at different names for one body.
[[nodiscard]] inline auto ClassBodyReachOf(
    const CompilationUnit& unit, CallableId id) -> ClassBodyReach {
  const auto* owner = std::get_if<DeclaredByClass>(&unit.OwnerOf(id));
  if (owner == nullptr) {
    throw InternalError(
        std::format(
            "mir: callable {} is spelled as a body of a class, which no class "
            "declares -- please report this as a bug",
            id.value));
  }
  const Class& cls = unit.GetClass(owner->cls);
  for (const MethodEntry& entry : cls.entries) {
    if (entry.entry == id) {
      return ReachedAsMethodEntry{.method = entry.method};
    }
  }
  if (const std::optional<support::LibraryCallback> callback =
          cls.CallbackAnsweredBy(id)) {
    return ReachedByCallback{.callback = *callback};
  }
  if (cls.declarer_recorder == id) {
    return ReachedAsDeclarerRecorder{};
  }
  if (cls.copy_assignment == id) {
    return ReachedAsCopyAssignment{};
  }
  if (const std::optional<std::string_view> name =
          NameOf(cls.named_callables, id)) {
    return ReachedByName{*name};
  }
  if (cls.defining_unit.has_value()) {
    throw InternalError(
        "mir: a body of a class another unit defines is spelled by where this "
        "unit holds it, which that unit need not count alike -- please report "
        "this as a bug");
  }
  return ReachedByPosition{owner->ordinal};
}

// The components a field step on a value of the record `record` reaches,
// wherever it was declared, by position: a structure's members, an untagged
// union's one storage, a tagged union's members.
[[nodiscard]] inline auto RecordElements(
    const CompilationUnit& unit, RecordId record) -> std::span<const TypeId> {
  return ComponentsOf(unit.GetRecord(record));
}

// Which aggregate the record `record` is, wherever it was declared.
[[nodiscard]] inline auto RecordKindOf(
    const CompilationUnit& unit, RecordId record) -> RecordKind {
  return KindOf(unit.GetRecord(record));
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

// The members of the union or the tagged union `type` is, which are read and
// written through one storage (LRM 7.3), and nothing for any other type.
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
    case RecordKind::kUnion:
    case RecordKind::kTaggedUnion:
      return MembersOf(unit.GetRecord(*record));
  }
  throw InternalError("mir: unknown record kind");
}

// The structure record `type` is, and nothing for any other type.
[[nodiscard]] inline auto StructRecordOf(
    const CompilationUnit& unit, TypeId type) -> const StructRecord* {
  const RecordId* record = RecordOf(unit.types.Get(type));
  if (record == nullptr) {
    return nullptr;
  }
  return std::get_if<StructRecord>(&unit.GetRecord(*record).shape);
}

// The members the type of the structure `type` declares random (LRM 18.4),
// and none for any other type, a union never being random.
[[nodiscard]] inline auto RandomMembersOf(
    const CompilationUnit& unit, TypeId type) -> std::span<const RandomMember> {
  const StructRecord* structure = StructRecordOf(unit, type);
  if (structure == nullptr) {
    return {};
  }
  return structure->random;
}

// The storage of the untagged union `type` is -- the integral value its
// members are views of (LRM 7.3) -- and nothing for any other type.
[[nodiscard]] inline auto UnionStorageOf(
    const CompilationUnit& unit, TypeId type) -> std::optional<TypeId> {
  const RecordId* record = RecordOf(unit.types.Get(type));
  if (record == nullptr) {
    return std::nullopt;
  }
  const auto* untagged =
      std::get_if<UnionRecord>(&unit.GetRecord(*record).shape);
  if (untagged == nullptr) {
    return std::nullopt;
  }
  return untagged->storage;
}

// Whether `type` is a tagged union, whose member is chosen by its tag (LRM
// 7.3.2).
[[nodiscard]] inline auto IsTaggedUnion(
    const CompilationUnit& unit, TypeId type) -> bool {
  const std::optional<RecordKind> kind = RecordKindOf(unit, type);
  if (!kind.has_value()) {
    return false;
  }
  switch (*kind) {
    case RecordKind::kStruct:
    case RecordKind::kUnion:
      return false;
    case RecordKind::kTaggedUnion:
      return true;
  }
  throw InternalError("mir: unknown record kind");
}

// The operation the record method `method` answers, which its owner names.
// Asking it of a callable no record declares is a producer's defect.
[[nodiscard]] inline auto AnsweredOperationOf(
    const CompilationUnit& unit, CallableId method) -> support::ValueOperation {
  const auto* owner = std::get_if<DeclaredByRecord>(&unit.OwnerOf(method));
  if (owner == nullptr) {
    throw InternalError(
        std::format(
            "mir: callable {} is asked which operation of a record it "
            "answers, and no record declares it -- please report this as a "
            "bug",
            method.value));
  }
  return owner->answers;
}

// The method of the record `record` answering `answers`, as a call names it,
// wherever the record was declared: every method its declaration states is
// declared in the unit before any body naming one is built. A call naming an
// operation the record does not answer states nothing the program has, so it
// is the producer's defect.
[[nodiscard]] inline auto RecordMethodOf(
    const CompilationUnit& unit, RecordId record,
    support::ValueOperation answers) -> CallableId {
  for (const CallableId method : unit.RecordMethodsOf(record)) {
    if (AnsweredOperationOf(unit, method) == answers) {
      return method;
    }
  }
  throw InternalError(
      std::format(
          "mir: a call names the method \"{}\" of record '{}', which its "
          "declaration does not state -- please report this as a bug",
          support::ValueOperationName(answers),
          support::DisplayOf(unit.GetRecord(record).path)));
}

// The declaration any unit names the record `record` by.
[[nodiscard]] inline auto RecordDeclarationOf(
    const CompilationUnit& unit, RecordId record) -> TypeDeclarationRef {
  const RecordDecl& declared = unit.GetRecord(record);
  return TypeDeclarationRef{
      .unit_name = declared.defining_unit.value_or(unit.name),
      .path = declared.path};
}

// The components of a product -- a tuple or a structure, which are reached the
// same way -- or nothing for a type that is no product.
[[nodiscard]] inline auto ProductElements(
    const CompilationUnit& unit, TypeId type)
    -> std::optional<std::span<const TypeId>> {
  const Type& t = unit.types.Get(type);
  if (const auto* tuple = t.As<TupleType>()) {
    return std::span<const TypeId>{tuple->elements};
  }
  const RecordId* record = RecordOf(t);
  if (record == nullptr) {
    return std::nullopt;
  }
  switch (RecordKindOf(unit, *record)) {
    case RecordKind::kStruct:
      return RecordElements(unit, *record);
    case RecordKind::kUnion:
    case RecordKind::kTaggedUnion:
      return std::nullopt;
  }
  throw InternalError("mir: unknown record kind");
}

// The type of each part a structure constant of `type` holds, in order: the
// members a structure of the library declares, or those of a structure the
// source declares. Nothing for any other type, which no structure constant is
// a value of.
[[nodiscard]] inline auto StructurePartTypes(
    const CompilationUnit& unit, TypeId type)
    -> std::optional<std::span<const TypeId>> {
  const Type& held = unit.types.Get(type);
  if (const auto* library = held.As<LibraryType>()) {
    return unit.LibraryRecordMembers(library->decl);
  }
  if (RecordOf(held) == nullptr) {
    return std::nullopt;
  }
  return ProductElements(unit, type);
}

// Whether `code` runs as a coroutine: its call is entered and completed through
// the coroutine protocol, and its own body may suspend. A thunk of that
// protocol only hands on the execution another callable's call answers.
[[nodiscard]] inline auto IsCoroutine(
    const CompilationUnit& unit, const CallableCode& code) -> bool {
  return unit.types.Get(code.result_type).Is<CoroutineType>() && !code.is_thunk;
}

// `text` as C++ writes a string literal: the address of its characters, which
// whatever owns a text is constructed from.
[[nodiscard]] inline auto MakeStringLiteral(
    const CompilationUnit& unit, std::string text) -> Expr {
  return Expr{
      .data = StringLiteral{.value = std::move(text)},
      .type = unit.builtins.machine_c_string};
}

// The component type a tagged union carries at `tag_index` (LRM 7.3.2).
// Positions are the tag, so a component is reached by index and never by
// type -- two members may share one type.
[[nodiscard]] inline auto TaggedComponentType(
    const CompilationUnit& unit, TypeId tagged_union,
    base::ComponentIndex tag_index) -> TypeId {
  if (!IsTaggedUnion(unit, tagged_union)) {
    throw InternalError("TaggedComponentType: type is not a tagged union");
  }
  const std::span<const TypeId> members = *OverlaidMembers(unit, tagged_union);
  if (tag_index.value >= members.size()) {
    throw InternalError("TaggedComponentType: tag index out of range");
  }
  return members[tag_index.value];
}

}  // namespace lyra::mir
