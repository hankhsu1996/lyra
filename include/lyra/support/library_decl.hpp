#pragma once

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <span>
#include <string_view>
#include <type_traits>
#include <variant>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/layout.hpp"
#include "lyra/support/library_trait.hpp"
#include "lyra/support/movability.hpp"
#include "lyra/support/value_domain.hpp"

namespace lyra::support {

// A type the runtime library declares, which the IR names together with the
// arguments the language gives it, as rustc's `Adt(def, args)` names a
// definition of a library crate: nothing the IR builds makes, takes apart or
// lays out a value of one, and what a rule of the language reads of one -- a
// container's element type, its index type -- is an argument its declaration
// names. Every layer asks what it needs of one of its declaration, which states
// it once.
//
// Two sides name it: the compiler's layers, which name one and read its
// declaration, and the runtime, which defines the class each declaration
// stands for and checks the storage the declaration states against it. So the
// enumeration lives beside both rather than in either.
enum class LibraryDecl : std::uint8_t {
  // The values of the design whose representation is the library's: a string
  // (LRM 6.16), a value of any type kept with the identity it is tested by when
  // it is asked to become a value of another (LRM 15.4.9), and the containers
  // whose size changes as the program runs -- a dynamic array (LRM 7.5), a
  // queue (LRM 7.10), and an associative array and the type it is indexed by
  // (LRM 7.8).
  kString,
  kAny,
  kDynamicArray,
  kQueue,
  kAssociativeArray,
  // A run of bits whose length is part of the value rather than of the type,
  // the first most significant: the stream LRM 6.24.3 and 11.4.14.1 make of a
  // value whose bit count only the running program has. It is a value, copied
  // and handed on as any value is, as Rust's `BitVec` and LLVM's `BitVector`
  // are; how far a read of it has reached is kept by the reader, never by the
  // run.
  kBitVec,
  // LRM 7.8.1 the index of an associative array indexed by any integral value,
  // identified by magnitude whatever the width of the expression naming it,
  // and so kept with the type that expression carried.
  kWildcardIndex,
  // A weak reference to a garbage-collected object (LRM 8.30), as Rust's
  // `Weak` and C++'s `std::weak_ptr` are to their strong pointers: an edge the
  // collector does not follow, which reads no object once its target is
  // unreachable. Its argument is the class it refers to an object of.
  kWeakReference,

  // LRM 11.4.12 the characters of a string read where they lie, as Rust's
  // `&str` and C++'s `std::string_view` are: what a join takes of each string
  // it joins.
  kStringView,
  // What a print is assembled from: a value read where it lies with the
  // conversion it is printed by, and that conversion.
  kPrintItem,
  kFormatSpec,
  // LRM 21.3.3 an operand of a format string known only where the program
  // runs, which binds each operand to a conversion as it is parsed, so it is
  // the value alone.
  kFormatArg,
  // LRM 20.4.3 how `%t` prints, as `$timeformat` last set it.
  kTimeFormat,
  // Text of any byte, a zero one included, as Rust's `ByteString` is: what a
  // format writes (LRM 21.2.1) and what a scan reads (LRM 21.3.4.3). No
  // variable holds it; it reaches one by the rules for assigning a string
  // literal to a variable (LRM 5.9), and a file whole.
  kByteString,
  // LRM 23.3.3.5 / 27.6 the identity a child of the hierarchy carries from
  // its construction: the declaration it fills and its index in each
  // dimension.
  kHierarchySegment,
  // LRM 9.4.2 one leaf of a value-change wait: the cell, the bits of its
  // encoding the wait reads, and what decides whether a change there is an
  // event.
  kTrigger,
  // LRM 9.4.2 what an event control watches while a procedure waits at it:
  // the expression deciding the event and the value it had when the wait
  // began.
  kObservation,
  // LRM 9.4.2 what one evaluation a waiting process makes reached, which every
  // function it calls reports what it reads into; an `always_comb` or
  // `always_latch` collects its implicit list into one (LRM 9.2.2.2.1), and a
  // static process states into one what it writes.
  kAccessReport,
  // The wait each construct a body stops at builds, which the body holds and
  // stops at: a delay (LRM 9.4.1), a region a construct names itself, a fork's
  // join (LRM 9.3.2), `wait fork` (LRM 9.6.1), the waits woken by what happens
  // on storage (LRM 9.4.2, 9.4.3, 9.2.2.2.1, 4.9) -- an event control a change
  // decides, a `wait` whose condition's text fixes its places, the
  // per-interval observer of an implicit list, a continuous process's
  // sensitivity, an event control its process decides, and a `wait` whose
  // places each evaluation learns -- a `wait_order` (LRM 15.5.4), awaiting
  // another process (LRM 9.7), a DPI import task's foreign call (LRM 35.5.2),
  // and an expect statement's property evaluation (LRM 16.17).
  kDelayWait,
  kNamedRegionWait,
  kJoinWait,
  kWaitForkWait,
  kStandingWait,
  kStandingConditionWait,
  kPerIntervalWait,
  kContinuousWait,
  kRecollectingEventWait,
  kRecollectingConditionWait,
  kEventOrderWait,
  kProcessTerminationWait,
  kForeignTaskCallWait,
  kPropertyEvaluationWait,
  // LRM 13.5.2 / 8.29 a reference a call binds where what it names lies in
  // something the program can let go of while the call runs, with a lease
  // keeping that thing in existence until at least the call returns.
  kLeasedReference,
  // LRM 21.3.2 the token a deferred write on a channel holds, which closing
  // the channel cancels.
  kChannelCancellation,
  // What a deferred body that evaluates what the source wrote takes where it
  // is made, so that it runs on no thread once its region runs it (LRM 21.2.2,
  // 18.14).
  kNoThreadContext,
  // The storage an actual of a DPI-C open array formal is presented to C in
  // for one call (LRM 35.5.6.1, Annex H.12), sized at the call, at the C
  // representation of one of its elements.
  kDpiOpenArray,
  // LRM 21.4, 21.5 the words a memory task moves between a file and a memory,
  // which the memory type's own code reads or writes.
  kMemoryWords,
  // For as long as it lives, the place whatever is reported is reported at
  // where the code reporting it was handed none, as an assignment's operator,
  // which takes the two values and nothing more, is not.
  kSourceLocationScope,
  // For as long as it lives, that what is running is in a call of a body
  // holding disable targets (LRM 9.6.2), with where the variable is that says
  // which of them the call stands inside.
  kCancellableCall,

  // The members an enumeration declares, each its whole value at the base
  // type and its name, in declared order, a table the unit states once.
  kEnumeration,
  // One group of 32 bits of a packed value in canonical form (Annex H.7.7,
  // H.10.1.2): a value-plane word, or a two-plane `{ aval, bval }` record.
  // Never a value of the design.
  kDpiBitChunk,
  kDpiLogicChunk,
  // The handle the foreign side receives for an open array (LRM Annex H.12).
  kDpiOpenArrayHandle,
  // LRM 9.4.2 a place a wait watches, or the member a reference was bound
  // into where the place was reached through one, so a wait follows the
  // member as a force rebinds it (LRM 10.6.2). One word.
  kWatchedPlace,
  // LRM 9.6.2 the effect raised by leaving a disabled scope, which the region
  // naming that scope binds and consumes.
  kControlEffect,

  // LRM 9.6.2 what a scope is named through by `disable`, which knows where
  // the scope is written and carries the generation `disable` advances.
  kCancellationTarget,
  // The activations of one body holding such scopes, by which a `disable`
  // finds who stands inside one, and the activation of a static process's
  // body, which its instance keeps.
  kCancellableBody,
  kCancellableActivation,
  // LRM 10.3.3 the one future event a continuous assignment carrying a delay
  // propagates through, armed again whenever its right-hand side changes.
  kTimer,
  // LRM 4.4 the effects one region of one time slot holds pending; a closure
  // a region keeps is made in the storage it hands out and kept there.
  kDeferredEffects,
  // LRM 16.9.3 what the ticks of one clocking event settled for one
  // expression. Its argument is the type of the values it keeps; how far back
  // it reaches is fixed by filling it, so it is no argument.
  kSampledHistory,
  // LRM 16.9.3 what the ticks of one clocking event settled for a read whose
  // variable is chosen where the read is made: each variable it can choose,
  // whole -- a member of each instance a virtual interface can name (LRM
  // 25.9) -- which no single type states.
  kSampledHistories,
  // LRM 16.14.1 the evaluations of one assertion that have no answer yet, side
  // by side, for the code compiled from its property to take through a tick.
  kEvaluationTable,
  // LRM 16.9.6 the sets of ticks two sequences matching together can each still
  // end at, worked out where an evaluation table keeps them.
  kTickSets,
  // LRM 20.11 what the assertion control tasks set for one assertion, expect
  // statement or violation report. It is also where the statement's violation
  // reports (LRM 12.4.2.1) and a procedural concurrent assertion's pending
  // instances (LRM 16.14.6) are kept until they mature, as a region's deferred
  // effects keep theirs.
  kAssertionControl,
  // LRM 27.4 the blocks one loop generate built, each under the value its
  // index stood at, which a name reaching one asks it for (LRM 23.6).
  kLoopBlocks,
  // LRM 23.3.2 the handles a declaration standing for several objects covers,
  // in the order its coordinates count them: one type, laid down as many times
  // as the declaration covers, which a select reads by position.
  kSequence,

  // What every object of one class carries, the parts a class's definition is
  // made of, what a constructor of the design hierarchy is handed and how
  // each of its objects is made, the data objects a scope declares and their
  // types (LRM 21.7.1.2, 37.25), and where in the source an operation that can
  // fail the design was written (LRM 20.10): the structures a unit states
  // constants of, which the library reads.
  kObjectDefinition,
  kScopeInfo,
  kDefinitionRecord,
  kElaboratedScopeRecord,
  kLexicalScopeRecord,
  kScopeDeclarations,
  kScopeCallable,
  kLocationOp,
  kLocation,
  kPosition,
  kStaticPrefix,
  kWrittenPart,
  kCallSite,
  kTrampoline,
  kRefusal,
  kAccessSummary,
  kProcedureDescription,
  kProcessDefinition,
  kReactionDefinition,
  kJoinedProcess,
  kClassObjectInfo,
  kInterfaceRow,
  kResolvedDefinition,
  kResolvedMethod,
  kResolvedStatic,
  kRunTimeClassReference,
  kRunTimeClassPattern,
  kConstructionTable,
  kInstantiation,
  kGeneratePlaces,
  kTypespec,
  kTypespecMember,
  kStorageLocation,
  kDataObjectOperations,
  kDataObjectRecord,
  kDescribedPort,
  kTypeParameterRecord,
  kDefParamRecord,
  kParamAssignRecord,
  kSourceLocation,
  kSourceLocationRecord,
  // The run's recycler of storage of one size and alignment a container's
  // elements are kept in, which generated code takes storage from and gives it
  // back to.
  kRecycler,
  // How many elements a declaration lets a queue hold, at each depth its type
  // has an array (LRM 7.10.5), which an array is told where it is built.
  kQueueBounds,
  // How many calls lease the storage of a container's element, and whether
  // the container has let it go, kept beside the element in that storage.
  kLeaseCount,
  // The record the library keeps of a value's type, which a container's core
  // is told of its element type by, as Rust's `TypeId` names a type at run
  // time.
  kValueType,
  // One type among those the code of one class serves, as the run has it (LRM
  // 6.22, 8.25): what an object of such a type is of, and what keeps that
  // type's static properties, as a JVM's run-time class is a class file
  // applied to its loader.
  kRunTimeClass,

  // The facilities the runtime holds for the whole run, each reached as a
  // live reference: the effects a body runs under, the open files, and the
  // stream a diagnostic is written to.
  kRuntimeEffects,
  kFileTable,
  kDiagnosticDispatcher,

  // What a reader reaching the design by name hands the code reaching one
  // data object, each reached as a live reference: where the value read is
  // handed, what a write lands, the selection naming the part reached, where
  // what its steps come to by the types alone is handed, and where the trigger
  // a wait for a change of the object would enrol is handed (LRM 38.15, 38.34,
  // 7.8.4, 21.7.2.3).
  kValueSerializer,
  kValueDeserializer,
  kSelection,
  kSelectionSettler,
  kSubscriber,

  // Some positions of a net's value, borrowed for the one call they are handed
  // to: four-state bits read where they lie. A net resolves positions with no
  // type, and a value of an unpacked type takes some of them into its own
  // parts through this (LRM 6.7.1, 6.6.7).
  kPositionsRead,

  // The capability wrappers over storage of the design, each named with the
  // value that storage holds and reached through the accesses its declaration
  // lists. A variable's tells whatever waits on it of a write (LRM 6.5,
  // 9.4.2); a net's shows what its drivers' contributions resolve to position
  // by position (LRM 6.6) or, of a nettype with no resolution function, what
  // its one driver gives whole (LRM 6.6.7); and the driver of each gives its
  // own contribution and never the net's value (LRM 6.5): one of a net
  // resolving positions gives some of them, the whole net as a value of its
  // type, or some of them saying with each whether it drives it, as a
  // three-state driver does (LRM 28.6).
  kCell,
  kResolvedNet,
  kUnresolvedNet,
  kPartNetDriver,
  kWholeNetDriver,
  kThreeStateNetDriver,
  kUnresolvedNetDriver,
  // A reference to storage of the design, read and written through the
  // accesses that storage has: bound once as it is created, as a `ref` formal
  // is (LRM 13.5.2), or held as a member and bound after its object is built,
  // as a `ref` port is (LRM 23.3.3.2), as C++'s `std::reference_wrapper` is
  // beside its `T&`. A reference to a variable of a type known only where the
  // program runs (LRM 15.4.9) names no value type.
  kVariableReference,
  kReferenceWrapper,
  // A variable one continuous assignment gives the whole of its value (LRM
  // 10.3.2), an input port's connection among those assignments (LRM 23.3.3).
  // It has a value of its own, unlike a reference, and names that value or the
  // one place it is kept in with others holding the same value.
  kDrivenVariable,
  kAnyReference,
  // A write in progress into what one of those stands for (LRM 11.5.1), named
  // with what it reports to; a place designated within one, named with that
  // and with the value of the part designated; and a write in progress into
  // the properties of an object (LRM 8.4), named with the class they are
  // reached through.
  kOpenWrite,
  kDesignation,
  kObjectWrite,

  // The library classes, whose objects generated code reaches but never
  // lays out: the scope an instance of the design hierarchy is (LRM
  // 23.3), the root every object the program makes starts with, the part an
  // object of a class starts with beyond it, its own generator (LRM 8.3,
  // 18.14.1), a process (LRM 9.7), the object an event names (LRM 6.17), and
  // the problem a call of `randomize()` fills (LRM 18.6). A class of the
  // source extends only the first three.
  kScope,
  kObjectRoot,
  kClassObject,
  kProcess,
  kSynchronizationObject,
  kRandomizeCall,
};

// What one parameter of a declaration takes. Most take a type. A container's
// say what a rule of the language reads its argument as: the type of the
// elements it holds a sequence of, and the type an associative array is
// indexed by (LRM 7.8). Storage of the design, what stands for it and a
// history of its samples say the value it holds, a write into an object the
// class it writes, a write in progress what it reports to, and a reference
// whether it may be written through, which is a value rather than a type.
enum class LibraryParam : std::uint8_t {
  kType,
  kElement,
  kIndex,
  kValue,
  kSink,
  kMutability,
};

// How long an object lives: static, for the whole run, as an instance of the
// design hierarchy does, owned by the tree built at time zero (LRM 23.3), or
// managed, while a handle refers to it, as an object the program makes does
// (LRM 8.29). A borrow of the first is what Rust writes `&'static T`, a borrow
// that is valid at every use; a borrow of the second is valid only while
// something keeps the object, as a Java object lives while it is reachable.
enum class ObjectLifetime : std::uint8_t { kStatic, kManaged };

// How a holder holds a value of one, and the storage a holder gives it where
// it gives it storage of its own. A value of the design is an object of the
// value domain it is realized in, which the library builds there, copies and
// ends through that domain's entries, or a value laid out by its type, whose
// storage is the record a core of the library's keeps its elements in and
// whose operations are bodies built for the type, as a fixed-size array's
// are. An object of the library's own is built, copied and ended through
// entries carrying the name it states, by value in storage a holder gives it,
// or only as a member of an object holding it whole. Storage elsewhere -- a
// table the run keeps, the run's own state, storage an owner holds, a facility
// -- is held as where it lies.
struct DomainObject {
  ValueDomain domain;
  ObjectLayout storage;
};
// A value laid out by its type also implements the library's traits it
// lists, where the library's own code holds one.
struct LaidOutByType {
  ObjectLayout storage;
  std::span<const TraitImplementation> implements = {};
};
// One held by value with nothing to end is copied, moved and written over as
// its bytes, as C++ copies a trivially copyable object, so it has no entry
// doing any of those. One lives as `lifetime` says where everything that ever
// holds one does, and otherwise as long as whatever holds it.
struct OwnObject {
  std::string_view entries;
  std::optional<ObjectLayout> by_value;
  std::optional<ObjectLifetime> lifetime = std::nullopt;
};
// Storage elsewhere lives as `lifetime` says where the library itself keeps it
// -- for the whole run, for storage made once for the run -- and otherwise as
// long as whatever lent it.
struct StorageElsewhere {
  std::optional<ObjectLifetime> lifetime = std::nullopt;
};
// A value of a C type the foreign side of a DPI call defines (Annex H.10.1.2),
// held as its bytes, as a machine value is, in the storage that C type takes.
struct ForeignData {
  ObjectLayout storage;
};
using LibraryHolding = std::variant<
    DomainObject, LaidOutByType, OwnObject, StorageElsewhere, ForeignData>;

// What a member of an object holding one is. Most are no member's: a value
// built for one call, or one the run keeps. A value of the design is a member
// as every value is, in the slot its role asks for. An object of the
// declaration's own is a member as that object, built and ended by its own
// entries. A table outliving every object is a member that points at it.
// Storage the owner keeps over values -- a variable's (LRM 6.5), a net's (LRM
// 6.6), what each tick of one clocking event settled (LRM 16.9.3) -- is a
// member as that storage, laid out for the domain of the values it holds,
// whose type is its value argument.
struct NoMember {};
struct ValueMember {};
struct OwnObjectMember {};
struct BorrowedMember {};
struct StorageMember {};
using LibraryMember = std::variant<
    NoMember, ValueMember, OwnObjectMember, BorrowedMember, StorageMember>;

// The constructor a construction of one reaches, and, for one built over a
// value it is handed a reference to, the constructor it reaches instead where
// that value is integral, which reads the value as a number (LRM 21.2.1).
struct LibraryConstructor {
  BuiltinFn entry;
  std::optional<BuiltinFn> integral_entry = std::nullopt;
};

// How one keeper of deferred effects keeps: the allocation function handing
// out storage for one effect, and the entry committing the effect made in it.
struct KeeperEntries {
  BuiltinFn allocate;
  BuiltinFn commit;
};

// A library class, whose objects generated code reaches but never lays
// out, which a class of the source may extend, placing its own storage after
// it: each is an object of the root every object the library holds is, which
// starts with its class's definition and is ended through it. Which one it is
// is the whole of its identity, so its declaration names it; what the
// declaration states besides is how long an object of it lives.
struct LibraryClass {
  ObjectLifetime lifetime;
};

// What a dereference through one reaches, as rustc's `Deref::Target` names
// what a dereference through a type implementing `Deref` reaches: the storage
// it stands for, read where it keeps that storage; the part a write in
// progress lands on, which a write through it writes; or the object a write
// into its properties writes.
enum class DereferenceReaches : std::uint8_t {
  kStorage,
  kLanding,
  kWrittenObject
};

// Whether one is a pointer, as a class clang knows as `[[gsl::Pointer]]` is:
// a value of it refers into what it was built from -- a value it formats, the
// storage a write lands in, an object it observes -- and so may not outlive
// that, as a Rust type with a lifetime parameter may not outlive what the
// lifetime names. One that is not a pointer refers to nothing that can end
// before it, owning what it holds or naming only what lasts the run. It is a
// fact of the type apart from whether ending one does anything, as a Rust
// type's lifetimes are apart from whether it needs drop.
enum class LifetimeCategory : std::uint8_t {
  kPointer,
  kNotAPointer,
};

// What a drive of a net acquires (LRM 6.5). A net resolving positions (LRM
// 6.6) is driven, at the strengths its source drives a 0 and a 1 at (LRM
// 28.11), by a driver of some of them, by one of the whole net, which gives a
// value of the net's type, or by a three-state driver of some of them, for a
// gate that gives one (LRM 28.6). A net of a nettype with no resolution
// function has one driver, of the whole net, and no strength levels (LRM
// 6.6.7, 28.12).
struct ResolvedNetDriving {
  LibraryDecl part_driver;
  LibraryDecl whole_driver;
  LibraryDecl three_state_driver;
};
struct UnresolvedNetDriving {
  LibraryDecl driver;
};
using NetDriving = std::variant<ResolvedNetDriving, UnresolvedNetDriving>;

// What a call made on one of a declaration's own does with it: reads the
// storage it is or reaches, writes that storage too, or rebinds it -- as a
// C++ member function is `const` or not, a Rust method takes `&self` or
// `&mut self`, and `*r = v` writes what `r` refers to while `r = s` writes
// `r`. Only a reference held as a member and a driven variable are rebound. A
// call writing the storage a reference reaches asks that the reference may
// write, and one writing storage itself that the place it lies in may be
// written; rebinding writes neither, so a reference that may not write through
// is rebound too.
enum class ReceiverUse : std::uint8_t {
  kReadsStorage,
  kWritesStorage,
  kRebinds,
};

// An entry a call may name with one of a declaration's own as its receiver,
// and what the call does with that receiver.
struct LibraryAccess {
  BuiltinFn entry;
  ReceiverUse use;
};

// Everything any layer asks of a type the library declares, stated once, as
// rustc's `AdtDefData` is what an `AdtDef` names.
//
// The semantic part says what the IR may do with a value of one: what it is
// parameterized by, whether a variable may be declared to hold one, whether a
// temporary may stand in for it, the entry building the value one starts as,
// and the entry a construction of one reaches.
//
// The ABI part says how a target holds and spells one: how a holder holds it,
// the storage it takes where it is held by value, which the runtime checks
// against every class a backend builds there, and the name the entries over an
// object of its own carry; what a member holding one is; the C++ type a holder
// names it by and the C spelling a DPI-C prototype names it by; the class of
// the runtime's it is, where it is an object of one; and how it keeps deferred
// effects, where it is a keeper.
struct LibraryDeclData {
  // What a reader is told the type is, in a dump or a message.
  std::string_view name;
  std::span<const LibraryParam> params;

  // A data type of the program (LRM 6.2): what a variable declaration names,
  // whose value answers every operation a value of the program does.
  bool is_a_data_type;
  // The wait of a timing control (LRM 9.4), or of anything else a body stops
  // at: what a stop is handed, as a Rust `.await` is handed a type
  // implementing `Future`. Each construct's is a type of its own.
  bool is_a_wait;
  Movability movability;
  // The entry building, out of no operands, the value one starts as (LRM
  // Table 6-7, Table 7-1), where one starts as a value rather than holding
  // nothing a declaration could ask for.
  std::optional<BuiltinFn> default_value;
  // What a construction of one reaches, where something constructs one.
  std::optional<LibraryConstructor> constructor;
  // Of what stands for storage: the accesses a call may make with one as its
  // receiver, as a class's methods are what a call on one of its objects may
  // name; how a dereference through one reaches that storage; whether one is
  // a reference to storage somebody else keeps (LRM 13.5.2), reached through
  // operations of its own; and, of a net, what a drive of it acquires.
  std::span<const LibraryAccess> accesses;
  std::optional<DereferenceReaches> dereference;
  bool borrows;
  // Whether a reference built over one names the value it holds rather than
  // one itself, as a reference to a variable names its value (LRM 13.5.2) and
  // one to a net the value the net shows (LRM 23.3.3).
  bool lent_as_its_value;
  std::optional<NetDriving> driving;
  // Whether one is a pointer, a value of which refers into what it is built
  // from.
  LifetimeCategory category;

  LibraryHolding holding;
  LibraryMember member;
  // The C++ type a holder names one by: its class, which is a class template
  // its arguments are written after where the arguments make it different
  // classes, and one class whatever its arguments otherwise -- as a class
  // handle is one class whatever class it refers to; or a reference to it,
  // where every holder reaches one facility.
  std::string_view cpp_spelling;
  bool cpp_spelling_takes_args;
  // The C spelling a DPI-C prototype names it by, where one does (LRM 35.5.6,
  // Annex H).
  std::optional<std::string_view> c_spelling;
  std::optional<LibraryClass> library_class;
  std::optional<KeeperEntries> keeper;
  // Whether one was told the type of the value it holds where it was built,
  // so an entry over it laid out by that type is told nothing of it again.
  bool value_type_told_where_built;
  // The declaration one is below MIR, where that is another's: the same
  // object of the library's, read and written alike, of which MIR tells apart
  // only how it may be bound. Below MIR it defines the accesses of every
  // declaration it stands for.
  std::optional<LibraryDecl> executed_as;
};

// The declaration of `decl`, and nothing for a value of the enumeration
// naming no declaration, which only a walk over every declaration meets. It is
// a constant expression, so the runtime and every program built against it
// check at compile time that each class the library defines fits the storage
// its declaration states.
constexpr auto FindDeclaration(LibraryDecl decl) -> const LibraryDeclData*;

// The same of a value naming a declaration.
constexpr auto DeclarationOf(LibraryDecl decl) -> const LibraryDeclData& {
  const LibraryDeclData* declaration = FindDeclaration(decl);
  if (declaration == nullptr) {
    throw InternalError("support: unknown library declaration");
  }
  return *declaration;
}

// The declaration a value of `decl` is below MIR.
constexpr auto ExecutedDeclaration(LibraryDecl decl) -> LibraryDecl {
  return DeclarationOf(decl).executed_as.value_or(decl);
}

// Hands `visit` every declaration, in the order they are enumerated, as a
// constant expression where `visit` is one, so a check over every declaration
// is made where the code holding it compiles.
template <typename Visit>
constexpr void ForEachLibraryDecl(const Visit& visit) {
  for (std::underlying_type_t<LibraryDecl> position = 0;
       FindDeclaration(static_cast<LibraryDecl>(position)) != nullptr;
       ++position) {
    visit(static_cast<LibraryDecl>(position));
  }
}

// The access `decl` lists for `entry`, and nothing where it lists none.
constexpr auto FindAccess(LibraryDecl decl, BuiltinFn entry)
    -> std::optional<LibraryAccess> {
  for (const LibraryAccess& access : DeclarationOf(decl).accesses) {
    if (access.entry == entry) {
      return access;
    }
  }
  return std::nullopt;
}

// Whether some declaration lists `entry` as rebinding one of its own, which
// makes a call of it a binding whatever it is made on.
constexpr auto IsRebinding(BuiltinFn entry) -> bool {
  bool rebinding = false;
  ForEachLibraryDecl([&](LibraryDecl decl) {
    const std::optional<LibraryAccess> access = FindAccess(decl, entry);
    if (!access.has_value()) {
      return;
    }
    switch (access->use) {
      case ReceiverUse::kRebinds:
        rebinding = true;
        return;
      case ReceiverUse::kReadsStorage:
      case ReceiverUse::kWritesStorage:
        return;
    }
  });
  return rebinding;
}

// Whether a value of `decl` may be bound again after it is created.
constexpr auto MayBeRebound(LibraryDecl decl) -> bool {
  return std::ranges::any_of(
      DeclarationOf(decl).accesses, [](const LibraryAccess& access) {
        return access.use == ReceiverUse::kRebinds;
      });
}

// The accesses of `shared` followed by those of `own`, so a declaration whose
// accesses are another's and more states the shared ones once.
template <std::size_t SharedCount, std::size_t OwnCount>
constexpr auto JoinedAccesses(
    const std::array<LibraryAccess, SharedCount>& shared,
    const std::array<LibraryAccess, OwnCount>& own)
    -> std::array<LibraryAccess, SharedCount + OwnCount> {
  std::array<LibraryAccess, SharedCount + OwnCount> joined{};
  std::size_t at = 0;
  for (const LibraryAccess& access : shared) {
    joined.at(at++) = access;
  }
  for (const LibraryAccess& access : own) {
    joined.at(at++) = access;
  }
  return joined;
}

// Whether an owner keeps one as storage over values -- a variable's, a net's,
// a history's -- laid out for the domain of the values it holds rather than as
// one class.
constexpr auto IsStorageOverValues(LibraryDecl decl) -> bool {
  return std::holds_alternative<StorageMember>(DeclarationOf(decl).member);
}

// The storage a holder gives an object of the library's by value -- a value
// of the design or an object of its own -- and nothing for a type held some
// other way.
constexpr auto ObjectStorageOf(LibraryDecl decl)
    -> std::optional<ObjectLayout> {
  using Stored = std::optional<ObjectLayout>;
  return std::visit(
      Overloaded{
          [](const DomainObject& held) -> Stored { return held.storage; },
          [](const LaidOutByType& held) -> Stored { return held.storage; },
          [](const OwnObject& held) -> Stored { return held.by_value; },
          [](const StorageElsewhere&) -> Stored { return std::nullopt; },
          [](const ForeignData& held) -> Stored { return held.storage; }},
      DeclarationOf(decl).holding);
}

// What the entries over an object of the declaration's own carry in their
// names. Only a declaration holding one is asked.
constexpr auto OwnObjectEntries(LibraryDecl decl) -> std::string_view {
  const auto* own = std::get_if<OwnObject>(&DeclarationOf(decl).holding);
  if (own == nullptr) {
    throw InternalError(
        "support: the entries of an object of its own are asked of a "
        "declaration stating none -- please report this as a bug");
  }
  return own->entries;
}

// Whether a value of one lies in storage of its own its holder keeps a claim
// on -- an object of a value domain, or a value laid out by its type -- as
// opposed to a payload built for the call reading it, storage the runtime
// keeps, or a reference.
auto IsHeldValue(LibraryDecl decl) -> bool;

// Whether a value of one is laid out by its type, as a run-time-sized
// container is.
auto IsLaidOutByItsType(LibraryDecl decl) -> bool;

// The library's traits the types of `decl` implement, and when; none for
// a declaration the library reaches by its own code alone.
auto TraitsOf(LibraryDecl decl) -> std::span<const TraitImplementation>;

// Whether one is storage with no value to read, consumed only where it lies:
// held by no holder by value, and never moved.
auto IsAddressOnly(LibraryDecl decl) -> bool;

// The position of the parameter of `decl` that takes `param`, and nothing
// where none does: the element type of a container, the index type of an
// associative array.
auto ParamOf(LibraryDecl decl, LibraryParam param)
    -> std::optional<std::size_t>;

// Whether a parameter taking `param` takes a type, rather than a value.
auto TakesAType(LibraryParam param) -> bool;

constexpr auto FindDeclaration(LibraryDecl decl) -> const LibraryDeclData* {
  static constexpr std::array<LibraryParam, 1> kOneType{LibraryParam::kType};
  static constexpr std::array<LibraryParam, 1> kElements{
      LibraryParam::kElement};
  static constexpr std::array<LibraryParam, 2> kElementsByIndex{
      LibraryParam::kIndex, LibraryParam::kElement};
  static constexpr std::array<LibraryParam, 1> kOneValue{LibraryParam::kValue};
  static constexpr std::array<LibraryParam, 2> kRefersToAValue{
      LibraryParam::kValue, LibraryParam::kMutability};
  static constexpr std::array<LibraryParam, 1> kRefersToAnyValue{
      LibraryParam::kMutability};
  static constexpr std::array<LibraryParam, 1> kReportsToASink{
      LibraryParam::kSink};
  static constexpr std::array<LibraryParam, 2> kDesignatesAPart{
      LibraryParam::kSink, LibraryParam::kValue};

  // A call that only reads the storage the one it is made on is or reaches,
  // one that writes it as well, and one that rebinds the one it is made on.
  static constexpr auto kReads = [](BuiltinFn entry) -> LibraryAccess {
    return {.entry = entry, .use = ReceiverUse::kReadsStorage};
  };
  static constexpr auto kWrites = [](BuiltinFn entry) -> LibraryAccess {
    return {.entry = entry, .use = ReceiverUse::kWritesStorage};
  };
  static constexpr auto kRebinds = [](BuiltinFn entry) -> LibraryAccess {
    return {.entry = entry, .use = ReceiverUse::kRebinds};
  };

  // What reading, sampling and waiting on storage the design keeps are, and
  // putting it under a procedural continuous assignment (LRM 10.6): the
  // accesses a variable's storage, a net's and a reference to either share.
  static constexpr auto kStorageAccesses = std::to_array<LibraryAccess>({
      kReads(BuiltinFn::kGet),
      kReads(BuiltinFn::kSampledGet),
      kReads(BuiltinFn::kArmSampling),
      kReads(BuiltinFn::kReportsTo),
      kWrites(BuiltinFn::kBeginTakeover),
      kWrites(BuiltinFn::kDriveTakeover),
      kWrites(BuiltinFn::kEndTakeover),
  });
  // A variable's storage is installed and written, whole or through a write
  // opened on it.
  static constexpr auto kCellAccesses = JoinedAccesses(
      kStorageAccesses, std::to_array<LibraryAccess>({
                            kWrites(BuiltinFn::kInitialize),
                            kWrites(BuiltinFn::kSet),
                            kWrites(BuiltinFn::kOpenForWrite),
                            kWrites(BuiltinFn::kUnwatchedContents),
                            kWrites(BuiltinFn::kUnoverriddenContents),
                            kReads(BuiltinFn::kMayMergeWrites),
                            kWrites(BuiltinFn::kReplacePart),
                            kWrites(BuiltinFn::kReplaceBits),
                        }));
  // A net is never written: it is installed with what its net type states,
  // driven, given the whole of an object by a drive the run carries, and joined
  // to another (LRM 6.5, 6.6, 23.3.3.7).
  static constexpr auto kNetAccesses = JoinedAccesses(
      kStorageAccesses, std::to_array<LibraryAccess>({
                            kWrites(BuiltinFn::kDriveFrom),
                        }));
  static constexpr auto kResolvedNetAccesses = JoinedAccesses(
      kNetAccesses, std::to_array<LibraryAccess>({
                        kWrites(BuiltinFn::kNetInitializeTriState),
                        kWrites(BuiltinFn::kNetInitializeWiredAnd),
                        kWrites(BuiltinFn::kNetInitializeWiredOr),
                        kWrites(BuiltinFn::kNetInitializeRetaining),
                        kWrites(BuiltinFn::kAttachPartDriver),
                        kWrites(BuiltinFn::kAttachWholeDriver),
                        kWrites(BuiltinFn::kAttachThreeStateDriver),
                        kWrites(BuiltinFn::kNetJoin),
                        kWrites(BuiltinFn::kNetJoinWhole),
                        kReads(BuiltinFn::kNetStrengthText),
                    }));
  static constexpr auto kUnresolvedNetAccesses = JoinedAccesses(
      kNetAccesses, std::to_array<LibraryAccess>({
                        kWrites(BuiltinFn::kUnresolvedNetInitialize),
                        kWrites(BuiltinFn::kUnresolvedNetAttachDriver),
                    }));
  // A driver of a net resolving positions gives all it drives each time (LRM
  // 10.3.2), a three-state one with where it drives it; the one driver of a net
  // with no resolution function keeps its value, which a write may change in
  // part.
  static constexpr auto kPartNetDriverAccesses =
      std::to_array<LibraryAccess>({kWrites(BuiltinFn::kSet)});
  static constexpr auto kWholeNetDriverAccesses =
      std::to_array<LibraryAccess>({kWrites(BuiltinFn::kSet)});
  static constexpr auto kThreeStateNetDriverAccesses =
      std::to_array<LibraryAccess>({kWrites(BuiltinFn::kSetWithEnable)});
  static constexpr auto kUnresolvedNetDriverAccesses =
      std::to_array<LibraryAccess>({
          kReads(BuiltinFn::kGet),
          kWrites(BuiltinFn::kSet),
          kWrites(BuiltinFn::kOpenForWrite),
      });
  // A reference reaches what the storage it names has, lends a part of it
  // (LRM 13.5.2) and is told a continuous assignment drives it (LRM 10.3). A
  // part it lends is lent by a reference that may write it no more than the one
  // lending it may.
  static constexpr auto kReferenceAccesses = JoinedAccesses(
      kStorageAccesses, std::to_array<LibraryAccess>({
                            kWrites(BuiltinFn::kSet),
                            kWrites(BuiltinFn::kOpenForWrite),
                            kWrites(BuiltinFn::kUnwatchedContents),
                            kWrites(BuiltinFn::kUnoverriddenContents),
                            kWrites(BuiltinFn::kReplacePart),
                            kWrites(BuiltinFn::kReplaceBits),
                            kWrites(BuiltinFn::kDrivesContinuously),
                            kReads(BuiltinFn::kReferElement),
                            kReads(BuiltinFn::kDynamicArrayReferElement),
                            kReads(BuiltinFn::kQueueReferElement),
                            kReads(BuiltinFn::kAssocReferElement),
                            kReads(BuiltinFn::kReferComponent),
                            kReads(BuiltinFn::kReferElementLeased),
                            kReads(BuiltinFn::kQueueReferElementLeased),
                            kReads(BuiltinFn::kAssocReferElementLeased),
                        }));
  // A driven variable names another place whenever its value comes to be kept
  // there, and a reference held as a member may be bound to one, so each can be
  // readied for what must not see the value move.
  static constexpr auto kRebindableAccesses = JoinedAccesses(
      kReferenceAccesses, std::to_array<LibraryAccess>({
                              kRebinds(BuiltinFn::kUnshare),
                              kRebinds(BuiltinFn::kPin),
                          }));
  // A reference held as a member is bound to what it stands for, and has no
  // value a drive could keep elsewhere: an assignment to it is one to that
  // (LRM 23.3.3.2). A driven variable is bound to its own value and driven.
  static constexpr auto kReferenceWrapperAccesses = JoinedAccesses(
      kRebindableAccesses, std::to_array<LibraryAccess>({
                               kRebinds(BuiltinFn::kBindAlias),
                               kRebinds(BuiltinFn::kBindReference),
                           }));
  static constexpr auto kDrivenVariableAccesses = JoinedAccesses(
      kRebindableAccesses, std::to_array<LibraryAccess>({
                               kRebinds(BuiltinFn::kBindOwnValue),
                               kRebinds(BuiltinFn::kDriveFrom),
                           }));
  static constexpr auto kAnyReferenceAccesses =
      std::to_array<LibraryAccess>({kWrites(BuiltinFn::kReceiveAny)});
  // A write designates the whole it was opened on, steps from what it
  // designates into a part that is storage of its own (LRM 11.5.1), and gives
  // what it designates a value.
  static constexpr auto kOpenWriteAccesses =
      std::to_array<LibraryAccess>({kWrites(BuiltinFn::kDesignateWhole)});
  static constexpr auto kDesignationAccesses = std::to_array<LibraryAccess>({
      kWrites(BuiltinFn::kSet),
      kWrites(BuiltinFn::kDesignateElement),
      kWrites(BuiltinFn::kDynamicArrayDesignateElement),
      kWrites(BuiltinFn::kQueueDesignateElement),
      kWrites(BuiltinFn::kAssocDesignateElement),
      kWrites(BuiltinFn::kDesignateComponent),
      kWrites(BuiltinFn::kDesignateMember),
  });
  static constexpr auto kObjectWriteAccesses =
      std::to_array<LibraryAccess>({kWrites(BuiltinFn::kWrittenObject)});

  // A payload an entry builds for the one call that reads it, held by value in
  // the frame that makes it and ended there, which no member holds; it refers
  // into what it was built from as `category` says.
  static constexpr auto kPayload =
      [](std::string_view name, std::string_view entries, ObjectLayout storage,
         std::string_view cpp, LifetimeCategory category,
         LibraryMember member = NoMember{}) -> LibraryDeclData {
    return LibraryDeclData{
        .name = name,
        .params = {},
        .is_a_data_type = false,
        .is_a_wait = false,
        .movability = Movability::kCopyable,
        .default_value = std::nullopt,
        .constructor = std::nullopt,
        .accesses = {},
        .dereference = std::nullopt,
        .borrows = false,
        .lent_as_its_value = false,
        .driving = std::nullopt,
        .category = category,
        .holding = OwnObject{.entries = entries, .by_value = storage},
        .member = member,
        .cpp_spelling = cpp,
        .cpp_spelling_takes_args = false,
        .c_spelling = std::nullopt,
        .library_class = std::nullopt,
        .keeper = std::nullopt,
        .value_type_told_where_built = false,
        .executed_as = std::nullopt};
  };

  // Something named by where it lies -- a table the run keeps, a structure a
  // unit states as a constant, the run's own state, what another entry
  // answers with, a facility a reader builds for the one call it is handed to
  // -- whose address any number of holders copy, and which refers into what it
  // was built from as `category` says.
  static constexpr auto kNamedByAddress =
      [](std::string_view name, std::string_view cpp, LifetimeCategory category,
         LibraryMember member = NoMember{}) -> LibraryDeclData {
    return LibraryDeclData{
        .name = name,
        .params = {},
        .is_a_data_type = false,
        .is_a_wait = false,
        .movability = Movability::kCopyable,
        .default_value = std::nullopt,
        .constructor = std::nullopt,
        .accesses = {},
        .dereference = std::nullopt,
        .borrows = false,
        .lent_as_its_value = false,
        .driving = std::nullopt,
        .category = category,
        .holding = StorageElsewhere{},
        .member = member,
        .cpp_spelling = cpp,
        .cpp_spelling_takes_args = false,
        .c_spelling = std::nullopt,
        .library_class = std::nullopt,
        .keeper = std::nullopt,
        .value_type_told_where_built = false,
        .executed_as = std::nullopt};
  };

  // Storage an owner or the run keeps, reached only where it lies and never
  // moved, as rustc calls a value that may not be moved once made immovable.
  // It is the storage, so it refers into nothing.
  static constexpr auto kKeptStorage =
      [](std::string_view name, std::string_view cpp,
         LibraryMember member = NoMember{}) -> LibraryDeclData {
    LibraryDeclData declaration =
        kNamedByAddress(name, cpp, LifetimeCategory::kNotAPointer, member);
    declaration.movability = Movability::kImmovable;
    return declaration;
  };

  // An object of its own an object holds as a member, which the library
  // builds and ends there through entries carrying `entries`, and which no
  // holder holds by value: that object, or storage over the values it holds,
  // which it owns.
  static constexpr auto kKeptObject =
      [](std::string_view name, std::string_view entries, std::string_view cpp,
         LibraryMember member = OwnObjectMember{}) -> LibraryDeclData {
    return LibraryDeclData{
        .name = name,
        .params = {},
        .is_a_data_type = false,
        .is_a_wait = false,
        .movability = Movability::kImmovable,
        .default_value = std::nullopt,
        .constructor = std::nullopt,
        .accesses = {},
        .dereference = std::nullopt,
        .borrows = false,
        .lent_as_its_value = false,
        .driving = std::nullopt,
        .category = LifetimeCategory::kNotAPointer,
        .holding = OwnObject{.entries = entries, .by_value = std::nullopt},
        .member = member,
        .cpp_spelling = cpp,
        .cpp_spelling_takes_args = false,
        .c_spelling = std::nullopt,
        .library_class = std::nullopt,
        .keeper = std::nullopt,
        .value_type_told_where_built = false,
        .executed_as = std::nullopt};
  };

  // An object of a library class, which is an object of the root and
  // ended through its class's definition, so it is reached where it lies.
  static constexpr auto kObjectOfClass =
      [](std::string_view name, LibraryClass klass,
         std::string_view cpp) -> LibraryDeclData {
    LibraryDeclData declaration = kKeptStorage(name, cpp);
    declaration.library_class = klass;
    return declaration;
  };

  // A keeper a deferred closure is emplaced in, which the run keeps.
  static constexpr auto kKeeper = [](std::string_view name,
                                     std::string_view cpp,
                                     KeeperEntries entries) -> LibraryDeclData {
    LibraryDeclData declaration = kKeptStorage(name, cpp);
    declaration.keeper = entries;
    return declaration;
  };

  // `declaration`, which a construction of it builds by `constructor`.
  static constexpr auto kBuiltBy =
      [](LibraryDeclData declaration,
         LibraryConstructor constructor) -> LibraryDeclData {
    declaration.constructor = constructor;
    return declaration;
  };

  // What the library asks of a run-time-sized array laid out by its type,
  // wherever its own code holds one: its value's life, its change test, its
  // elements by position, where a write through an index lands, being made a
  // count long, being taken over whole, the questions asked of a whole value,
  // and, as its elements allow each, the questions about its stream, its value
  // written out as one, and its value read back out of one.
  static constexpr auto kRunTimeSizedArrayTraits =
      std::to_array<TraitImplementation>({
          {.trait = &kValueLife, .where = ImplementedWhere::kAlways},
          {.trait = &kChangeTest, .where = ImplementedWhere::kAlways},
          {.trait = &kElementAccess, .where = ImplementedWhere::kAlways},
          {.trait = &kIndexedWrite, .where = ImplementedWhere::kAlways},
          {.trait = &kResize, .where = ImplementedWhere::kAlways},
          {.trait = &kTakeover, .where = ImplementedWhere::kAlways},
          {.trait = &kWholeValueQuestions, .where = ImplementedWhere::kAlways},
          {.trait = &kStream, .where = ImplementedWhere::kItHasAStream},
          {.trait = &kStreamWrite,
           .where = ImplementedWhere::kItIsAStreamSource},
          {.trait = &kStreamRead,
           .where = ImplementedWhere::kItIsAStreamDestination},
      });

  // The same of an associative array, whose elements no position names and
  // whose size and indices nothing chooses for it (LRM 7.8, 18.4), and which
  // is never a stream's destination (LRM 11.4.14.3).
  static constexpr auto kAssociativeArrayTraits =
      std::to_array<TraitImplementation>({
          {.trait = &kValueLife, .where = ImplementedWhere::kAlways},
          {.trait = &kChangeTest, .where = ImplementedWhere::kAlways},
          {.trait = &kIndexedWrite, .where = ImplementedWhere::kAlways},
          {.trait = &kTakeover, .where = ImplementedWhere::kAlways},
          {.trait = &kWholeValueQuestions, .where = ImplementedWhere::kAlways},
          {.trait = &kStream, .where = ImplementedWhere::kItHasAStream},
          {.trait = &kStreamWrite,
           .where = ImplementedWhere::kItIsAStreamSource},
      });

  // A value of the design laid out by its type, as the record of the core
  // keeping its elements: what a variable may be declared to hold, copied
  // whole by the body its type has for that, a member holding it as the value
  // it is, and starting as its type's own default; it implements `traits`.
  // `cpp` is the core's record, one class whatever the arguments, which the
  // library's class for every such type derives from. A construction of the
  // type is its type's default, so it names no entry.
  static constexpr auto kLaidOutValue =
      [](std::string_view name, std::span<const LibraryParam> params,
         ObjectLayout storage, std::string_view cpp,
         std::span<const TraitImplementation> traits) -> LibraryDeclData {
    return LibraryDeclData{
        .name = name,
        .params = params,
        .is_a_data_type = true,
        .is_a_wait = false,
        .movability = Movability::kCopyable,
        .default_value = BuiltinFn::kDeclaredDefault,
        .constructor = std::nullopt,
        .accesses = {},
        .dereference = std::nullopt,
        .borrows = false,
        .lent_as_its_value = false,
        .driving = std::nullopt,
        .category = LifetimeCategory::kNotAPointer,
        .holding = LaidOutByType{.storage = storage, .implements = traits},
        .member = ValueMember{},
        .cpp_spelling = cpp,
        .cpp_spelling_takes_args = false,
        .c_spelling = std::nullopt,
        .library_class = std::nullopt,
        .keeper = std::nullopt,
        .value_type_told_where_built = false,
        .executed_as = std::nullopt};
  };

  // A value of the design the library holds as an object of its value domain:
  // what a variable may be declared to hold, copied whole, a member holding
  // it as the value it is, and starting as what `default_value` builds.
  static constexpr auto kDesignValue =
      [](std::string_view name, std::span<const LibraryParam> params,
         ValueDomain domain, ObjectLayout storage, std::string_view cpp,
         BuiltinFn default_value) -> LibraryDeclData {
    return LibraryDeclData{
        .name = name,
        .params = params,
        .is_a_data_type = true,
        .is_a_wait = false,
        .movability = Movability::kCopyable,
        .default_value = default_value,
        .constructor = std::nullopt,
        .accesses = {},
        .dereference = std::nullopt,
        .borrows = false,
        .lent_as_its_value = false,
        .driving = std::nullopt,
        .category = LifetimeCategory::kNotAPointer,
        .holding = DomainObject{.domain = domain, .storage = storage},
        .member = ValueMember{},
        .cpp_spelling = cpp,
        .cpp_spelling_takes_args = !params.empty(),
        .c_spelling = std::nullopt,
        .library_class = std::nullopt,
        .keeper = std::nullopt,
        .value_type_told_where_built = false,
        .executed_as = std::nullopt};
  };

  // Storage the design keeps for a variable or a net, which an owner holds as
  // a member and the library builds there told the type of the value it
  // holds, and which is reached only where it lies, its contents read where
  // it keeps them.
  static constexpr auto kStorageOfTheDesign =
      [](std::string_view name, std::string_view entries, std::string_view cpp,
         std::span<const LibraryAccess> accesses) -> LibraryDeclData {
    LibraryDeclData declaration =
        kKeptObject(name, entries, cpp, StorageMember{});
    declaration.params = kOneValue;
    declaration.accesses = accesses;
    declaration.dereference = DereferenceReaches::kStorage;
    declaration.lent_as_its_value = true;
    declaration.cpp_spelling_takes_args = true;
    declaration.value_type_told_where_built = true;
    return declaration;
  };

  // A handle on storage somebody else keeps, or on a write in progress, held
  // by value in `storage`, which its entries carrying `entries` build and end
  // and which an owner holds as a member where `member` says; it refers into
  // what it was built from as `category` says.
  static constexpr auto kHandle =
      [](std::string_view name, std::string_view entries, ObjectLayout storage,
         std::string_view cpp, std::span<const LibraryParam> params,
         std::span<const LibraryAccess> accesses, LifetimeCategory category,
         LibraryMember member) -> LibraryDeclData {
    LibraryDeclData declaration =
        kPayload(name, entries, storage, cpp, category, member);
    declaration.params = params;
    declaration.accesses = accesses;
    declaration.cpp_spelling_takes_args = !params.empty();
    return declaration;
  };

  // What the C side of a DPI call names by address, spelled as it spells it:
  // the handle of an open array, which refers into it as `category` says.
  static constexpr auto kDpiNamed =
      [](std::string_view name, std::string_view spelling,
         LifetimeCategory category) -> LibraryDeclData {
    LibraryDeclData declaration = kNamedByAddress(name, spelling, category);
    declaration.c_spelling = spelling;
    return declaration;
  };

  // A C type the foreign side defines, spelled as it spells it, copied as its
  // bytes, which takes `layout`.
  static constexpr auto kForeignData = [](std::string_view name,
                                          std::string_view spelling,
                                          Layout layout) -> LibraryDeclData {
    return LibraryDeclData{
        .name = name,
        .params = {},
        .is_a_data_type = false,
        .is_a_wait = false,
        .movability = Movability::kCopyable,
        .default_value = std::nullopt,
        .constructor = std::nullopt,
        .accesses = {},
        .dereference = std::nullopt,
        .borrows = false,
        .lent_as_its_value = false,
        .driving = std::nullopt,
        .category = LifetimeCategory::kNotAPointer,
        .holding =
            ForeignData{.storage = {.layout = layout, .needs_end = false}},
        .member = NoMember{},
        .cpp_spelling = spelling,
        .cpp_spelling_takes_args = false,
        .c_spelling = spelling,
        .library_class = std::nullopt,
        .keeper = std::nullopt,
        .value_type_told_where_built = false,
        .executed_as = std::nullopt};
  };

  // Storage of `size` bytes at the alignment of a word, which every object of
  // the library's but one takes, where ending an object does something, and
  // where it does nothing.
  static constexpr auto kWordsNeedingEnd = [](std::size_t size) {
    return ObjectLayout{
        .layout = {.size = size, .align = 8}, .needs_end = true};
  };
  static constexpr auto kWordsNeedingNoEnd = [](std::size_t size) {
    return ObjectLayout{
        .layout = {.size = size, .align = 8}, .needs_end = false};
  };

  // The wait one construct builds, `size` bytes, held by value in the body
  // that stops at it. The places it enrols on, and the execution parked on
  // it, point at it, so it is formed where it is held and never moves.
  static constexpr auto kWait = [](std::string_view name,
                                   std::string_view entries, std::size_t size,
                                   std::string_view cpp) -> LibraryDeclData {
    LibraryDeclData declaration = kPayload(
        name, entries, kWordsNeedingEnd(size), cpp,
        LifetimeCategory::kNotAPointer);
    declaration.is_a_wait = true;
    declaration.movability = Movability::kImmovable;
    return declaration;
  };

  switch (decl) {
    // LRM Table 6-7: a string starts empty, and a dynamic array, a queue and
    // an associative array start with no elements (LRM Table 7-1); a string
    // is built from its text, and a container from its elements or its
    // entries. An associative array is written over its index type first, as a
    // map is over its key.
    case LibraryDecl::kString: {
      static constexpr LibraryDeclData kString = kBuiltBy(
          kDesignValue(
              "string", {}, ValueDomain::kString, kWordsNeedingEnd(32),
              "lyra::value::String", BuiltinFn::kDefault),
          LibraryConstructor{.entry = BuiltinFn::kStringFromText});
      return &kString;
    }
    case LibraryDecl::kDynamicArray: {
      static constexpr LibraryDeclData kDynamicArray = kLaidOutValue(
          "dynamic array", kElements, kWordsNeedingEnd(32),
          "lyra::value::DynamicArrayCore", kRunTimeSizedArrayTraits);
      return &kDynamicArray;
    }
    case LibraryDecl::kQueue: {
      static constexpr LibraryDeclData kQueue = kLaidOutValue(
          "queue", kElements, kWordsNeedingEnd(48), "lyra::value::QueueCore",
          kRunTimeSizedArrayTraits);
      return &kQueue;
    }
    case LibraryDecl::kAssociativeArray: {
      static constexpr LibraryDeclData kAssociativeArray = kLaidOutValue(
          "associative array", kElementsByIndex, kWordsNeedingEnd(56),
          "lyra::value::AssociativeArrayCore", kAssociativeArrayTraits);
      return &kAssociativeArray;
    }
    // A value of any type is what a mailbox's own messages are where it
    // states none (LRM 15.4.9), so only the mailbox holds one and no
    // declaration names one. Before one is put it holds no value of any type.
    case LibraryDecl::kAny: {
      static constexpr LibraryDeclData kAny = [] {
        LibraryDeclData declaration = kDesignValue(
            "value of any type", {}, ValueDomain::kAny, kWordsNeedingEnd(24),
            "lyra::value::Any", BuiltinFn::kDefault);
        declaration.is_a_data_type = false;
        return declaration;
      }();
      return &kAny;
    }
    // A run of bits is built where a stream is made of a value, starting from
    // one of no bits, so no declaration names one.
    case LibraryDecl::kBitVec: {
      static constexpr LibraryDeclData kBitVec = [] {
        LibraryDeclData declaration = kDesignValue(
            "bit vector", {}, ValueDomain::kBitVec, kWordsNeedingEnd(32),
            "lyra::value::BitVec", BuiltinFn::kDefault);
        declaration.is_a_data_type = false;
        return declaration;
      }();
      return &kBitVec;
    }
    // An index is built where the access reading it is made, out of the
    // integral value it is, and copied into the entry an array makes for it, so
    // no declaration names one. A body keeping the index of the entry it is at
    // holds one of no value until it reaches the first.
    case LibraryDecl::kWildcardIndex: {
      static constexpr LibraryDeclData kWildcardIndex{
          .name = "wildcard index",
          .params = {},
          .is_a_data_type = false,
          .is_a_wait = false,
          .movability = Movability::kCopyable,
          .default_value = BuiltinFn::kDefault,
          .constructor =
              LibraryConstructor{.entry = BuiltinFn::kWildcardIndexMake},
          .accesses = {},
          .dereference = std::nullopt,
          .borrows = false,
          .lent_as_its_value = false,
          .driving = std::nullopt,
          .category = LifetimeCategory::kNotAPointer,
          .holding =
              DomainObject{
                  .domain = ValueDomain::kWildcardIndex,
                  .storage = kWordsNeedingEnd(16)},
          .member = NoMember{},
          .cpp_spelling = "lyra::value::AnyValue",
          .cpp_spelling_takes_args = false,
          .c_spelling = std::nullopt,
          .library_class = std::nullopt,
          .keeper = std::nullopt,
          .value_type_told_where_built = false,
          .executed_as = std::nullopt};
      return &kWildcardIndex;
    }
    // A weak reference is a hold of the library's rather than a value of the
    // design, held by whatever holds it as a counted hold is, and it starts
    // out referring to nothing (LRM 8.30).
    case LibraryDecl::kWeakReference: {
      static constexpr LibraryDeclData kWeakReference = [] {
        LibraryDeclData declaration = kPayload(
            "weak reference", "weak_reference", kWordsNeedingEnd(16),
            "lyra::runtime::WeakObjectRef", LifetimeCategory::kNotAPointer,
            OwnObjectMember{});
        declaration.params = kOneType;
        declaration.default_value = BuiltinFn::kWeakReferenceDefault;
        return declaration;
      }();
      return &kWeakReference;
    }

    // A view refers to the characters of the string it was taken of.
    case LibraryDecl::kStringView: {
      static constexpr LibraryDeclData kStringView = kPayload(
          "string view", "string_view", kWordsNeedingNoEnd(16),
          "std::string_view", LifetimeCategory::kPointer);
      return &kStringView;
    }
    // An item of a print refers to the text or the value it writes, and a
    // format argument to the value it formats; neither owns it.
    case LibraryDecl::kPrintItem: {
      static constexpr LibraryDeclData kPrintItem = kBuiltBy(
          kPayload(
              "print item", "print_item", kWordsNeedingNoEnd(80),
              "lyra::value::PrintItem", LifetimeCategory::kPointer),
          LibraryConstructor{
              .entry = BuiltinFn::kPrintItemMake,
              .integral_entry = BuiltinFn::kIntegralPrintItemMake});
      return &kPrintItem;
    }
    case LibraryDecl::kFormatSpec: {
      static constexpr LibraryDeclData kFormatSpec = kBuiltBy(
          kPayload(
              "format specification", "format_spec",
              ObjectLayout{
                  .layout = {.size = 20, .align = 4}, .needs_end = false},
              "lyra::value::FormatSpec", LifetimeCategory::kNotAPointer),
          LibraryConstructor{.entry = BuiltinFn::kFormatSpecMake});
      return &kFormatSpec;
    }
    case LibraryDecl::kFormatArg: {
      static constexpr LibraryDeclData kFormatArg = kBuiltBy(
          kPayload(
              "format argument", "format_arg", kWordsNeedingNoEnd(48),
              "lyra::value::FormatArg", LifetimeCategory::kPointer),
          LibraryConstructor{
              .entry = BuiltinFn::kFormatArgMake,
              .integral_entry = BuiltinFn::kIntegralFormatArgMake});
      return &kFormatArg;
    }
    // Text owns its bytes, and is built for the one call that reads it.
    case LibraryDecl::kByteString: {
      static constexpr LibraryDeclData kByteString = kBuiltBy(
          kPayload(
              "byte string", "byte_string", kWordsNeedingEnd(32),
              "lyra::value::ByteString", LifetimeCategory::kNotAPointer),
          LibraryConstructor{.entry = BuiltinFn::kByteStringFromText});
      return &kByteString;
    }
    // The time format is the run's own state, which a print reads where the
    // run keeps it.
    case LibraryDecl::kTimeFormat: {
      static constexpr LibraryDeclData kTimeFormat = kNamedByAddress(
          "time format", "lyra::value::TimeFormat",
          LifetimeCategory::kNotAPointer);
      return &kTimeFormat;
    }
    case LibraryDecl::kHierarchySegment: {
      static constexpr LibraryDeclData kHierarchySegment = kBuiltBy(
          kPayload(
              "hierarchy segment", "hierarchy_segment", kWordsNeedingEnd(32),
              "lyra::runtime::HierarchySegment",
              LifetimeCategory::kNotAPointer),
          LibraryConstructor{.entry = BuiltinFn::kHierarchySegmentMake});
      return &kHierarchySegment;
    }
    // A trigger refers to what it observes, which may be an object's event,
    // and holds no share of it; an observation holds a share of what it arms.
    case LibraryDecl::kTrigger: {
      static constexpr LibraryDeclData kTrigger = kBuiltBy(
          kPayload(
              "trigger", "trigger", kWordsNeedingEnd(88),
              "lyra::runtime::Trigger", LifetimeCategory::kPointer),
          LibraryConstructor{.entry = BuiltinFn::kTriggerMake});
      return &kTrigger;
    }
    case LibraryDecl::kObservation: {
      static constexpr LibraryDeclData kObservation = kPayload(
          "observation", "observation", kWordsNeedingEnd(8),
          "lyra::runtime::Observation", LifetimeCategory::kNotAPointer);
      return &kObservation;
    }
    // A report of what an evaluation reached refers to the places it was
    // handed, and keeps a share only of the objects it was handed whole. It
    // grows as the evaluation runs, so there is one of it.
    case LibraryDecl::kAccessReport: {
      static constexpr LibraryDeclData kAccessReport = [] {
        LibraryDeclData declaration = kPayload(
            "access report", "access_report", kWordsNeedingEnd(216),
            "lyra::runtime::AccessReport", LifetimeCategory::kPointer);
        declaration.movability = Movability::kMovable;
        return declaration;
      }();
      return &kAccessReport;
    }
    case LibraryDecl::kDelayWait: {
      static constexpr LibraryDeclData kDelayWait =
          kWait("delay wait", "delay_wait", 40, "lyra::runtime::DelayAwaiter");
      return &kDelayWait;
    }
    case LibraryDecl::kNamedRegionWait: {
      static constexpr LibraryDeclData kNamedRegionWait = kWait(
          "named region wait", "named_region_wait", 32,
          "lyra::runtime::NamedRegionAwaiter");
      return &kNamedRegionWait;
    }
    case LibraryDecl::kJoinWait: {
      static constexpr LibraryDeclData kJoinWait =
          kWait("join wait", "join_wait", 88, "lyra::runtime::JoinAwaiter");
      return &kJoinWait;
    }
    case LibraryDecl::kWaitForkWait: {
      static constexpr LibraryDeclData kWaitForkWait = kWait(
          "wait fork wait", "wait_fork_wait", 64,
          "lyra::runtime::WaitForkAwaiter");
      return &kWaitForkWait;
    }
    case LibraryDecl::kStandingWait: {
      static constexpr LibraryDeclData kStandingWait = kWait(
          "standing wait", "standing_wait", 64,
          "lyra::runtime::StandingAwaiter");
      return &kStandingWait;
    }
    case LibraryDecl::kStandingConditionWait: {
      static constexpr LibraryDeclData kStandingConditionWait = kWait(
          "standing condition wait", "standing_condition_wait", 64,
          "lyra::runtime::StandingConditionAwaiter");
      return &kStandingConditionWait;
    }
    case LibraryDecl::kPerIntervalWait: {
      static constexpr LibraryDeclData kPerIntervalWait = kWait(
          "per-interval wait", "per_interval_wait", 64,
          "lyra::runtime::PerIntervalAwaiter");
      return &kPerIntervalWait;
    }
    case LibraryDecl::kContinuousWait: {
      static constexpr LibraryDeclData kContinuousWait = kWait(
          "continuous wait", "continuous_wait", 72,
          "lyra::runtime::ContinuousAwaiter");
      return &kContinuousWait;
    }
    case LibraryDecl::kRecollectingEventWait: {
      static constexpr LibraryDeclData kRecollectingEventWait = kWait(
          "recollecting event wait", "recollecting_event_wait", 80,
          "lyra::runtime::RecollectingEventAwaiter");
      return &kRecollectingEventWait;
    }
    case LibraryDecl::kRecollectingConditionWait: {
      static constexpr LibraryDeclData kRecollectingConditionWait = kWait(
          "recollecting condition wait", "recollecting_condition_wait", 56,
          "lyra::runtime::RecollectingConditionAwaiter");
      return &kRecollectingConditionWait;
    }
    case LibraryDecl::kEventOrderWait: {
      static constexpr LibraryDeclData kEventOrderWait = kWait(
          "event order wait", "event_order_wait", 120,
          "lyra::runtime::EventOrderAwaiter");
      return &kEventOrderWait;
    }
    case LibraryDecl::kProcessTerminationWait: {
      static constexpr LibraryDeclData kProcessTerminationWait = kWait(
          "process termination wait", "process_termination_wait", 72,
          "lyra::runtime::ProcessTerminationAwaiter");
      return &kProcessTerminationWait;
    }
    case LibraryDecl::kForeignTaskCallWait: {
      static constexpr LibraryDeclData kForeignTaskCallWait = kWait(
          "foreign task call wait", "foreign_task_call_wait", 40,
          "lyra::runtime::ForeignTaskCallAwaiter");
      return &kForeignTaskCallWait;
    }
    case LibraryDecl::kPropertyEvaluationWait: {
      static constexpr LibraryDeclData kPropertyEvaluationWait = kWait(
          "property evaluation wait", "property_evaluation_wait", 640,
          "lyra::runtime::PropertyEvaluationAwaiter");
      return &kPropertyEvaluationWait;
    }
    // A reference a call binds is copied together with the lease keeping
    // what it names, which a local of the frame keeps as the binding would
    // (LRM 13.5.2).
    case LibraryDecl::kLeasedReference: {
      static constexpr LibraryDeclData kLeasedReference = kPayload(
          "leased reference", "leased_reference", kWordsNeedingEnd(112),
          "lyra::runtime::LeasedReference", LifetimeCategory::kNotAPointer);
      return &kLeasedReference;
    }
    // The cancel state a deferred write holds is a member of the scope owning
    // the write, as storage of its own.
    case LibraryDecl::kChannelCancellation: {
      static constexpr LibraryDeclData kChannelCancellation = kPayload(
          "channel cancellation", "channel_cancellation", kWordsNeedingEnd(24),
          "lyra::runtime::ChannelCancellation", LifetimeCategory::kNotAPointer,
          OwnObjectMember{});
      return &kChannelCancellation;
    }
    case LibraryDecl::kNoThreadContext: {
      static constexpr LibraryDeclData kNoThreadContext = kPayload(
          "no-thread context", "no_thread_context", kWordsNeedingNoEnd(72),
          "lyra::runtime::NoThreadContext", LifetimeCategory::kNotAPointer,
          OwnObjectMember{});
      return &kNoThreadContext;
    }
    // One class whatever its element, which the code filling it names it by.
    case LibraryDecl::kDpiOpenArray: {
      static constexpr LibraryDeclData kDpiOpenArray = [] {
        LibraryDeclData declaration = kBuiltBy(
            kPayload(
                "DPI open array", "dpi_open_array", kWordsNeedingEnd(64),
                "lyra::value::DpiOpenArrayOf", LifetimeCategory::kNotAPointer),
            LibraryConstructor{.entry = BuiltinFn::kDpiOpenArrayMake});
        declaration.params = kOneType;
        declaration.cpp_spelling_takes_args = true;
        return declaration;
      }();
      return &kDpiOpenArray;
    }
    // The words of one task are taken from its file one after another, so there
    // is one of it.
    case LibraryDecl::kMemoryWords: {
      static constexpr LibraryDeclData kMemoryWords = [] {
        LibraryDeclData declaration = kPayload(
            "memory task words", "memory_words", kWordsNeedingEnd(8),
            "lyra::runtime::MemoryWords", LifetimeCategory::kNotAPointer);
        declaration.movability = Movability::kMovable;
        return declaration;
      }();
      return &kMemoryWords;
    }
    case LibraryDecl::kSourceLocationScope: {
      static constexpr LibraryDeclData kSourceLocationScope = [] {
        LibraryDeclData declaration = kBuiltBy(
            kPayload(
                "source location scope", "source_location_scope",
                kWordsNeedingEnd(8), "lyra::base::SourceLocationScope",
                LifetimeCategory::kNotAPointer),
            LibraryConstructor{.entry = BuiltinFn::kSourceLocationScopeMake});
        declaration.movability = Movability::kImmovable;
        return declaration;
      }();
      return &kSourceLocationScope;
    }
    // The execution making the call and the body called point at it, so it is
    // formed where it is held and never moves.
    case LibraryDecl::kCancellableCall: {
      static constexpr LibraryDeclData kCancellableCall = [] {
        LibraryDeclData declaration = kBuiltBy(
            kPayload(
                "cancellable call", "cancellable_call", kWordsNeedingEnd(48),
                "lyra::runtime::CancellableCall",
                LifetimeCategory::kNotAPointer),
            LibraryConstructor{.entry = BuiltinFn::kCancellableCallMake});
        declaration.movability = Movability::kImmovable;
        return declaration;
      }();
      return &kCancellableCall;
    }
    // A table a unit states as a constant, which outlives every reader, so a
    // member naming one points at it rather than owning a copy.
    case LibraryDecl::kEnumeration: {
      static constexpr LibraryDeclData kEnumeration = kNamedByAddress(
          "enumeration", "lyra::value::Enumeration",
          LifetimeCategory::kNotAPointer, BorrowedMember{});
      return &kEnumeration;
    }
    case LibraryDecl::kDpiBitChunk: {
      static constexpr LibraryDeclData kDpiBitChunk =
          kForeignData("DPI bit chunk", "svBitVecVal", {.size = 4, .align = 4});
      return &kDpiBitChunk;
    }
    case LibraryDecl::kDpiLogicChunk: {
      static constexpr LibraryDeclData kDpiLogicChunk = kForeignData(
          "DPI logic chunk", "svLogicVecVal", {.size = 8, .align = 4});
      return &kDpiLogicChunk;
    }
    // LRM Annex H.8.6: an open array is passed by handle in either direction,
    // and the handle carries a `const` qualifier because the foreign side may
    // not modify it. The handle is the address of the open array the call
    // holds.
    case LibraryDecl::kDpiOpenArrayHandle: {
      static constexpr LibraryDeclData kDpiOpenArrayHandle = kDpiNamed(
          "DPI open array handle", "const svOpenArrayHandle",
          LifetimeCategory::kPointer);
      return &kDpiOpenArrayHandle;
    }
    // One word, crossing to the library as that word, which a copy holds
    // whole; it is the address of the reference or the place it watches.
    case LibraryDecl::kWatchedPlace: {
      static constexpr LibraryDeclData kWatchedPlace = kNamedByAddress(
          "watched place", "lyra::runtime::WatchedPlace",
          LifetimeCategory::kPointer);
      return &kWatchedPlace;
    }
    // A control effect names the activation it is to land in, which the code
    // raising it runs in or was called from, so it is there until the effect
    // reaches it.
    case LibraryDecl::kControlEffect: {
      static constexpr LibraryDeclData kControlEffect = kNamedByAddress(
          "control effect", "lyra::runtime::ControlEffect",
          LifetimeCategory::kNotAPointer);
      return &kControlEffect;
    }

    // A scope's target belongs to what replicates the scope: an instance, a
    // namespace or a class, each of which lives for the whole run.
    case LibraryDecl::kCancellationTarget: {
      static constexpr LibraryDeclData kCancellationTarget = [] {
        LibraryDeclData declaration = kKeptObject(
            "cancellation target", "cancellation_target",
            "lyra::runtime::CancellationTarget");
        declaration.holding = OwnObject{
            .entries = "cancellation_target",
            .by_value = std::nullopt,
            .lifetime = ObjectLifetime::kStatic};
        return declaration;
      }();
      return &kCancellationTarget;
    }
    case LibraryDecl::kCancellableBody: {
      static constexpr LibraryDeclData kCancellableBody = kKeptObject(
          "cancellable body", "cancellable_body",
          "lyra::runtime::CancellableBody");
      return &kCancellableBody;
    }
    case LibraryDecl::kCancellableActivation: {
      static constexpr LibraryDeclData kCancellableActivation = kKeptObject(
          "cancellable activation", "cancellable_activation",
          "lyra::runtime::CancellableActivation");
      return &kCancellableActivation;
    }
    case LibraryDecl::kTimer: {
      static constexpr LibraryDeclData kTimer =
          kKeptObject("timer", "timer", "lyra::runtime::Timer");
      return &kTimer;
    }
    case LibraryDecl::kDeferredEffects: {
      static constexpr LibraryDeclData kDeferredEffects = kKeeper(
          "deferred effects", "lyra::runtime::DeferredEffects",
          KeeperEntries{
              .allocate = BuiltinFn::kDeferredEffectsAllocate,
              .commit = BuiltinFn::kDeferredEffectsCommit});
      return &kDeferredEffects;
    }
    case LibraryDecl::kSampledHistory: {
      static constexpr LibraryDeclData kSampledHistory = [] {
        LibraryDeclData declaration = kKeptObject(
            "sampled value history", "sampled_history",
            "lyra::runtime::SampledHistory", StorageMember{});
        declaration.params = kOneValue;
        declaration.cpp_spelling_takes_args = true;
        return declaration;
      }();
      return &kSampledHistory;
    }
    case LibraryDecl::kSampledHistories: {
      static constexpr LibraryDeclData kSampledHistories = kKeptObject(
          "sampled value histories of the variables a read can choose",
          "sampled_histories", "lyra::runtime::SampledHistories");
      return &kSampledHistories;
    }
    case LibraryDecl::kEvaluationTable: {
      static constexpr LibraryDeclData kEvaluationTable = kKeptObject(
          "unanswered evaluations of a property", "evaluation_table",
          "lyra::runtime::EvaluationTable");
      return &kEvaluationTable;
    }
    case LibraryDecl::kTickSets: {
      static constexpr LibraryDeclData kTickSets =
          kKeptStorage("sets of ticks", "lyra::runtime::TickSets");
      return &kTickSets;
    }
    case LibraryDecl::kAssertionControl: {
      static constexpr LibraryDeclData kAssertionControl = [] {
        LibraryDeclData declaration = kKeptObject(
            "assertion control", "assertion_control",
            "lyra::runtime::AssertionControl");
        declaration.keeper = KeeperEntries{
            .allocate = BuiltinFn::kAssertionControlAllocate,
            .commit = BuiltinFn::kAssertionControlCommit};
        return declaration;
      }();
      return &kAssertionControl;
    }
    case LibraryDecl::kLoopBlocks: {
      static constexpr LibraryDeclData kLoopBlocks = kKeptObject(
          "loop generate blocks", "loop_blocks", "lyra::runtime::LoopBlocks");
      return &kLoopBlocks;
    }
    // The library's type over the one type it holds, as Rust's `Vec<T>` is.
    // It is built once where its owner is built and kept for the whole run, so
    // a member holding one points at it, and composing one starts from the
    // sequence of nothing.
    case LibraryDecl::kSequence: {
      static constexpr LibraryDeclData kSequence = [] {
        LibraryDeclData declaration = kBuiltBy(
            kNamedByAddress(
                "sequence", "lyra::runtime::Sequence",
                LifetimeCategory::kNotAPointer, BorrowedMember{}),
            LibraryConstructor{.entry = BuiltinFn::kSequenceMake});
        declaration.params = kOneType;
        declaration.default_value = BuiltinFn::kSequenceEmpty;
        declaration.cpp_spelling_takes_args = true;
        return declaration;
      }();
      return &kSequence;
    }

    // A class's definition is one per class for the whole run and every
    // object of it shares it, so a member naming one points at storage
    // outliving it.
    case LibraryDecl::kObjectDefinition: {
      static constexpr LibraryDeclData kObjectDefinition = kNamedByAddress(
          "object definition", "lyra::abi::ObjectDefinition",
          LifetimeCategory::kNotAPointer, BorrowedMember{});
      return &kObjectDefinition;
    }
    // The records the run is described by, which a unit states as constants
    // and which outlive every reader.
    case LibraryDecl::kScopeInfo: {
      static constexpr LibraryDeclData kScopeInfo = kNamedByAddress(
          "scope info", "lyra::abi::ScopeInfo", LifetimeCategory::kNotAPointer);
      return &kScopeInfo;
    }
    case LibraryDecl::kDefinitionRecord: {
      static constexpr LibraryDeclData kDefinitionRecord = kNamedByAddress(
          "definition record", "lyra::abi::DefinitionRecord",
          LifetimeCategory::kNotAPointer);
      return &kDefinitionRecord;
    }
    case LibraryDecl::kElaboratedScopeRecord: {
      static constexpr LibraryDeclData kElaboratedScopeRecord = kNamedByAddress(
          "elaborated scope record", "lyra::abi::ElaboratedScopeRecord",
          LifetimeCategory::kNotAPointer);
      return &kElaboratedScopeRecord;
    }
    case LibraryDecl::kLexicalScopeRecord: {
      static constexpr LibraryDeclData kLexicalScopeRecord = kNamedByAddress(
          "lexical scope record", "lyra::abi::LexicalScopeRecord",
          LifetimeCategory::kNotAPointer);
      return &kLexicalScopeRecord;
    }
    case LibraryDecl::kScopeDeclarations: {
      static constexpr LibraryDeclData kScopeDeclarations = kNamedByAddress(
          "scope declarations", "lyra::abi::ScopeDeclarations",
          LifetimeCategory::kNotAPointer);
      return &kScopeDeclarations;
    }
    case LibraryDecl::kScopeCallable: {
      static constexpr LibraryDeclData kScopeCallable = kNamedByAddress(
          "scope callable", "lyra::abi::ScopeCallable",
          LifetimeCategory::kNotAPointer);
      return &kScopeCallable;
    }
    case LibraryDecl::kLocationOp: {
      static constexpr LibraryDeclData kLocationOp = kNamedByAddress(
          "location op", "lyra::abi::LocationOp",
          LifetimeCategory::kNotAPointer);
      return &kLocationOp;
    }
    case LibraryDecl::kLocation: {
      static constexpr LibraryDeclData kLocation = kNamedByAddress(
          "location", "lyra::abi::Location", LifetimeCategory::kNotAPointer);
      return &kLocation;
    }
    case LibraryDecl::kPosition: {
      static constexpr LibraryDeclData kPosition = kNamedByAddress(
          "position", "lyra::abi::Position", LifetimeCategory::kNotAPointer);
      return &kPosition;
    }
    case LibraryDecl::kStaticPrefix: {
      static constexpr LibraryDeclData kStaticPrefix = kNamedByAddress(
          "static prefix", "lyra::abi::StaticPrefix",
          LifetimeCategory::kNotAPointer);
      return &kStaticPrefix;
    }
    case LibraryDecl::kWrittenPart: {
      static constexpr LibraryDeclData kWrittenPart = kNamedByAddress(
          "written part", "lyra::abi::WrittenPart",
          LifetimeCategory::kNotAPointer);
      return &kWrittenPart;
    }
    case LibraryDecl::kCallSite: {
      static constexpr LibraryDeclData kCallSite = kNamedByAddress(
          "call site", "lyra::abi::CallSite", LifetimeCategory::kNotAPointer);
      return &kCallSite;
    }
    case LibraryDecl::kTrampoline: {
      static constexpr LibraryDeclData kTrampoline = kNamedByAddress(
          "trampoline", "lyra::abi::Trampoline",
          LifetimeCategory::kNotAPointer);
      return &kTrampoline;
    }
    case LibraryDecl::kRefusal: {
      static constexpr LibraryDeclData kRefusal = kNamedByAddress(
          "refusal", "lyra::abi::Refusal", LifetimeCategory::kNotAPointer);
      return &kRefusal;
    }
    case LibraryDecl::kAccessSummary: {
      static constexpr LibraryDeclData kAccessSummary = kNamedByAddress(
          "access summary", "lyra::abi::AccessSummary",
          LifetimeCategory::kNotAPointer);
      return &kAccessSummary;
    }
    case LibraryDecl::kProcedureDescription: {
      static constexpr LibraryDeclData kProcedureDescription = kNamedByAddress(
          "procedure description", "lyra::abi::ProcedureDescription",
          LifetimeCategory::kNotAPointer);
      return &kProcedureDescription;
    }
    case LibraryDecl::kProcessDefinition: {
      static constexpr LibraryDeclData kProcessDefinition = kNamedByAddress(
          "process definition", "lyra::abi::ProcessDefinition",
          LifetimeCategory::kNotAPointer);
      return &kProcessDefinition;
    }
    case LibraryDecl::kReactionDefinition: {
      static constexpr LibraryDeclData kReactionDefinition = kNamedByAddress(
          "reaction definition", "lyra::abi::ReactionDefinition",
          LifetimeCategory::kNotAPointer);
      return &kReactionDefinition;
    }
    case LibraryDecl::kJoinedProcess: {
      static constexpr LibraryDeclData kJoinedProcess = kNamedByAddress(
          "joined process", "lyra::abi::JoinedProcess",
          LifetimeCategory::kNotAPointer);
      return &kJoinedProcess;
    }
    case LibraryDecl::kClassObjectInfo: {
      static constexpr LibraryDeclData kClassObjectInfo = kNamedByAddress(
          "class object info", "lyra::abi::ClassObjectInfo",
          LifetimeCategory::kNotAPointer);
      return &kClassObjectInfo;
    }
    case LibraryDecl::kInterfaceRow: {
      static constexpr LibraryDeclData kInterfaceRow = kNamedByAddress(
          "interface row", "lyra::abi::InterfaceRow",
          LifetimeCategory::kNotAPointer);
      return &kInterfaceRow;
    }
    case LibraryDecl::kResolvedDefinition: {
      static constexpr LibraryDeclData kResolvedDefinition = kNamedByAddress(
          "resolved definition", "lyra::abi::ResolvedDefinition",
          LifetimeCategory::kNotAPointer);
      return &kResolvedDefinition;
    }
    case LibraryDecl::kResolvedMethod: {
      static constexpr LibraryDeclData kResolvedMethod = kNamedByAddress(
          "resolved method", "lyra::abi::ResolvedMethod",
          LifetimeCategory::kNotAPointer);
      return &kResolvedMethod;
    }
    case LibraryDecl::kResolvedStatic: {
      static constexpr LibraryDeclData kResolvedStatic = kNamedByAddress(
          "resolved static", "lyra::abi::ResolvedStatic",
          LifetimeCategory::kNotAPointer);
      return &kResolvedStatic;
    }
    case LibraryDecl::kRunTimeClassReference: {
      static constexpr LibraryDeclData kRunTimeClassReference = kNamedByAddress(
          "run-time class reference", "lyra::abi::RunTimeClassReference",
          LifetimeCategory::kNotAPointer);
      return &kRunTimeClassReference;
    }
    case LibraryDecl::kRunTimeClassPattern: {
      static constexpr LibraryDeclData kRunTimeClassPattern = kNamedByAddress(
          "run-time class pattern", "lyra::abi::RunTimeClassPattern",
          LifetimeCategory::kNotAPointer);
      return &kRunTimeClassPattern;
    }
    case LibraryDecl::kConstructionTable: {
      static constexpr LibraryDeclData kConstructionTable = kNamedByAddress(
          "construction table", "lyra::abi::ConstructionTable",
          LifetimeCategory::kNotAPointer);
      return &kConstructionTable;
    }
    case LibraryDecl::kInstantiation: {
      static constexpr LibraryDeclData kInstantiation = kNamedByAddress(
          "instantiation", "lyra::abi::Instantiation",
          LifetimeCategory::kNotAPointer);
      return &kInstantiation;
    }
    case LibraryDecl::kGeneratePlaces: {
      static constexpr LibraryDeclData kGeneratePlaces = kNamedByAddress(
          "generate places", "lyra::abi::GeneratePlaces",
          LifetimeCategory::kNotAPointer);
      return &kGeneratePlaces;
    }
    case LibraryDecl::kTypespec: {
      static constexpr LibraryDeclData kTypespec = kNamedByAddress(
          "typespec", "lyra::abi::Typespec", LifetimeCategory::kNotAPointer);
      return &kTypespec;
    }
    case LibraryDecl::kTypespecMember: {
      static constexpr LibraryDeclData kTypespecMember = kNamedByAddress(
          "typespec member", "lyra::abi::TypespecMember",
          LifetimeCategory::kNotAPointer);
      return &kTypespecMember;
    }
    case LibraryDecl::kStorageLocation: {
      static constexpr LibraryDeclData kStorageLocation = kNamedByAddress(
          "storage location", "lyra::abi::StorageLocation",
          LifetimeCategory::kNotAPointer);
      return &kStorageLocation;
    }
    case LibraryDecl::kDataObjectOperations: {
      static constexpr LibraryDeclData kDataObjectOperations = kNamedByAddress(
          "data object operations", "lyra::abi::DataObjectOperations",
          LifetimeCategory::kNotAPointer);
      return &kDataObjectOperations;
    }
    case LibraryDecl::kDataObjectRecord: {
      static constexpr LibraryDeclData kDataObjectRecord = kNamedByAddress(
          "data object record", "lyra::abi::DataObjectRecord",
          LifetimeCategory::kNotAPointer);
      return &kDataObjectRecord;
    }
    case LibraryDecl::kDescribedPort: {
      static constexpr LibraryDeclData kDescribedPort = kNamedByAddress(
          "described port", "lyra::abi::DescribedPort",
          LifetimeCategory::kNotAPointer);
      return &kDescribedPort;
    }
    case LibraryDecl::kTypeParameterRecord: {
      static constexpr LibraryDeclData kTypeParameterRecord = kNamedByAddress(
          "type parameter record", "lyra::abi::TypeParameterRecord",
          LifetimeCategory::kNotAPointer);
      return &kTypeParameterRecord;
    }
    case LibraryDecl::kDefParamRecord: {
      static constexpr LibraryDeclData kDefParamRecord = kNamedByAddress(
          "defparam record", "lyra::abi::DefParamRecord",
          LifetimeCategory::kNotAPointer);
      return &kDefParamRecord;
    }
    case LibraryDecl::kParamAssignRecord: {
      static constexpr LibraryDeclData kParamAssignRecord = kNamedByAddress(
          "param assign record", "lyra::abi::ParamAssignRecord",
          LifetimeCategory::kNotAPointer);
      return &kParamAssignRecord;
    }
    case LibraryDecl::kRecycler: {
      static constexpr LibraryDeclData kRecycler = kNamedByAddress(
          "recycler", "lyra::value::Recycler", LifetimeCategory::kNotAPointer);
      return &kRecycler;
    }
    case LibraryDecl::kQueueBounds: {
      static constexpr LibraryDeclData kQueueBounds = kNamedByAddress(
          "queue bounds", "lyra::value::QueueBounds",
          LifetimeCategory::kNotAPointer);
      return &kQueueBounds;
    }
    case LibraryDecl::kLeaseCount: {
      static constexpr LibraryDeclData kLeaseCount = kNamedByAddress(
          "lease count", "lyra::value::LeaseCount",
          LifetimeCategory::kNotAPointer);
      return &kLeaseCount;
    }
    case LibraryDecl::kValueType: {
      static constexpr LibraryDeclData kValueType = kNamedByAddress(
          "value type", "lyra::value::ValueType",
          LifetimeCategory::kNotAPointer);
      return &kValueType;
    }
    // Made once for the run and kept by it, so an object or a scope naming
    // one holds the word pointing at it.
    case LibraryDecl::kRunTimeClass: {
      static constexpr LibraryDeclData kRunTimeClass = [] {
        LibraryDeclData declaration = kNamedByAddress(
            "run-time class", "lyra::abi::RunTimeClass",
            LifetimeCategory::kNotAPointer, BorrowedMember{});
        declaration.holding =
            StorageElsewhere{.lifetime = ObjectLifetime::kStatic};
        return declaration;
      }();
      return &kRunTimeClass;
    }
    // One word, the address of the record of where a piece of source lies,
    // which a copy holds whole and a member holds as that word.
    case LibraryDecl::kSourceLocation: {
      static constexpr LibraryDeclData kSourceLocation = kNamedByAddress(
          "source location", "lyra::base::SourceLocation",
          LifetimeCategory::kNotAPointer, BorrowedMember{});
      return &kSourceLocation;
    }
    // What such a value names: the file, the line and the column, which a
    // record beside the code of the body naming it states.
    case LibraryDecl::kSourceLocationRecord: {
      static constexpr LibraryDeclData kSourceLocationRecord = kNamedByAddress(
          "source location record", "lyra::base::SourceLocation::Impl",
          LifetimeCategory::kNotAPointer);
      return &kSourceLocationRecord;
    }

    case LibraryDecl::kRuntimeEffects: {
      static constexpr LibraryDeclData kRuntimeEffects = kNamedByAddress(
          "runtime effects", "lyra::runtime::RuntimeEffects&",
          LifetimeCategory::kNotAPointer);
      return &kRuntimeEffects;
    }
    case LibraryDecl::kFileTable: {
      static constexpr LibraryDeclData kFileTable = kNamedByAddress(
          "file table", "lyra::runtime::FileTable&",
          LifetimeCategory::kNotAPointer);
      return &kFileTable;
    }
    case LibraryDecl::kDiagnosticDispatcher: {
      static constexpr LibraryDeclData kDiagnosticDispatcher = kNamedByAddress(
          "diagnostic dispatcher", "lyra::runtime::DiagnosticDispatcher&",
          LifetimeCategory::kNotAPointer);
      return &kDiagnosticDispatcher;
    }
    // What a reader builds for the one call it is handed to -- a walker over
    // the value it serializes, deserializes or settles, the subscriber and
    // the positions of one read -- refers into the frame building it.
    case LibraryDecl::kValueSerializer: {
      static constexpr LibraryDeclData kValueSerializer = kNamedByAddress(
          "value serializer", "lyra::runtime::ValueSerializer&",
          LifetimeCategory::kPointer);
      return &kValueSerializer;
    }
    case LibraryDecl::kSelectionSettler: {
      static constexpr LibraryDeclData kSelectionSettler = kNamedByAddress(
          "selection settler", "lyra::runtime::SelectionSettler&",
          LifetimeCategory::kPointer);
      return &kSelectionSettler;
    }
    case LibraryDecl::kValueDeserializer: {
      static constexpr LibraryDeclData kValueDeserializer = kNamedByAddress(
          "value deserializer", "lyra::runtime::ValueDeserializer&",
          LifetimeCategory::kPointer);
      return &kValueDeserializer;
    }
    case LibraryDecl::kSelection: {
      static constexpr LibraryDeclData kSelection = kNamedByAddress(
          "selection", "const lyra::runtime::Selection&",
          LifetimeCategory::kPointer);
      return &kSelection;
    }
    case LibraryDecl::kSubscriber: {
      static constexpr LibraryDeclData kSubscriber = kNamedByAddress(
          "subscriber", "lyra::runtime::Subscriber&",
          LifetimeCategory::kPointer);
      return &kSubscriber;
    }
    case LibraryDecl::kPositionsRead: {
      static constexpr LibraryDeclData kPositionsRead = kNamedByAddress(
          "positions read", "const lyra::value::ConstIntegralView&",
          LifetimeCategory::kPointer);
      return &kPositionsRead;
    }

    // A variable's storage and a net's are kept by the scope declaring them;
    // a net resolving positions is driven by drivers of some of them or of the
    // whole net, at a drive strength (LRM 6.6, 28.11), and one of a nettype
    // with no resolution function by its one driver (LRM 6.6.7).
    case LibraryDecl::kCell: {
      static constexpr LibraryDeclData kCell = kStorageOfTheDesign(
          "observable cell", "cell", "lyra::runtime::Var", kCellAccesses);
      return &kCell;
    }
    case LibraryDecl::kResolvedNet: {
      static constexpr LibraryDeclData kResolvedNet = [] {
        LibraryDeclData declaration = kStorageOfTheDesign(
            "resolved net", "resolved_net", "lyra::runtime::ResolvedNet",
            kResolvedNetAccesses);
        declaration.driving = ResolvedNetDriving{
            .part_driver = LibraryDecl::kPartNetDriver,
            .whole_driver = LibraryDecl::kWholeNetDriver,
            .three_state_driver = LibraryDecl::kThreeStateNetDriver};
        return declaration;
      }();
      return &kResolvedNet;
    }
    case LibraryDecl::kUnresolvedNet: {
      static constexpr LibraryDeclData kUnresolvedNet = [] {
        LibraryDeclData declaration = kStorageOfTheDesign(
            "unresolved net", "unresolved_net", "lyra::runtime::UnresolvedNet",
            kUnresolvedNetAccesses);
        declaration.driving =
            UnresolvedNetDriving{.driver = LibraryDecl::kUnresolvedNetDriver};
        return declaration;
      }();
      return &kUnresolvedNet;
    }
    // A driver is its source's: the net it gives through and which of that
    // net's contributions it gives, and, of some positions, how many of the
    // lowest of the value it gives fall below the net (LRM 6.5, 10.3.2). It is
    // a handle copied as its bytes, and was told its value's type where it was
    // attached.
    case LibraryDecl::kPartNetDriver: {
      static constexpr LibraryDeclData kPartNetDriver = [] {
        LibraryDeclData declaration = kHandle(
            "part net driver", "part_net_driver", kWordsNeedingNoEnd(16),
            "lyra::runtime::PartNetDriver", kOneValue, kPartNetDriverAccesses,
            LifetimeCategory::kNotAPointer, OwnObjectMember{});
        declaration.value_type_told_where_built = true;
        return declaration;
      }();
      return &kPartNetDriver;
    }
    case LibraryDecl::kWholeNetDriver: {
      static constexpr LibraryDeclData kWholeNetDriver = [] {
        LibraryDeclData declaration = kHandle(
            "whole net driver", "whole_net_driver", kWordsNeedingNoEnd(16),
            "lyra::runtime::WholeNetDriver", kOneValue, kWholeNetDriverAccesses,
            LifetimeCategory::kNotAPointer, OwnObjectMember{});
        declaration.value_type_told_where_built = true;
        return declaration;
      }();
      return &kWholeNetDriver;
    }
    case LibraryDecl::kThreeStateNetDriver: {
      static constexpr LibraryDeclData kThreeStateNetDriver = [] {
        LibraryDeclData declaration = kHandle(
            "three-state net driver", "three_state_net_driver",
            kWordsNeedingNoEnd(16), "lyra::runtime::ThreeStateNetDriver",
            kOneValue, kThreeStateNetDriverAccesses,
            LifetimeCategory::kNotAPointer, OwnObjectMember{});
        declaration.value_type_told_where_built = true;
        return declaration;
      }();
      return &kThreeStateNetDriver;
    }
    case LibraryDecl::kUnresolvedNetDriver: {
      static constexpr LibraryDeclData kUnresolvedNetDriver = [] {
        LibraryDeclData declaration = kHandle(
            "unresolved net driver", "unresolved_net_driver",
            kWordsNeedingNoEnd(8), "lyra::runtime::UnresolvedNetDriver",
            kOneValue, kUnresolvedNetDriverAccesses,
            LifetimeCategory::kNotAPointer, OwnObjectMember{});
        declaration.dereference = DereferenceReaches::kStorage;
        declaration.value_type_told_where_built = true;
        return declaration;
      }();
      return &kUnresolvedNetDriver;
    }
    // A reference names storage somebody else keeps, so it may not outlive
    // it; one bound once is copied as freely as a C++ reference is passed,
    // and one bound later is a member its binding writes. Each reaches its
    // storage's contents where they lie, and is told nothing of their type,
    // which the storage knows.
    case LibraryDecl::kVariableReference: {
      static constexpr LibraryDeclData kVariableReference = [] {
        LibraryDeclData declaration = kHandle(
            "variable reference", "ref", kWordsNeedingNoEnd(72),
            "lyra::runtime::VariableRef", kRefersToAValue, kReferenceAccesses,
            LifetimeCategory::kPointer, OwnObjectMember{});
        declaration.dereference = DereferenceReaches::kStorage;
        declaration.borrows = true;
        declaration.constructor =
            LibraryConstructor{.entry = BuiltinFn::kVariableReferenceDefault};
        return declaration;
      }();
      return &kVariableReference;
    }
    case LibraryDecl::kReferenceWrapper: {
      static constexpr LibraryDeclData kReferenceWrapper = [] {
        LibraryDeclData declaration = kHandle(
            "reference wrapper", "ref", kWordsNeedingNoEnd(72),
            "lyra::runtime::VariableRef", kRefersToAValue,
            kReferenceWrapperAccesses, LifetimeCategory::kPointer,
            OwnObjectMember{});
        declaration.dereference = DereferenceReaches::kStorage;
        declaration.borrows = true;
        declaration.executed_as = LibraryDecl::kVariableReference;
        return declaration;
      }();
      return &kReferenceWrapper;
    }
    // It names where its value lies as a reference names what it refers to, so
    // below MIR it is one.
    case LibraryDecl::kDrivenVariable: {
      static constexpr LibraryDeclData kDrivenVariable = [] {
        LibraryDeclData declaration = kHandle(
            "driven variable", "ref", kWordsNeedingNoEnd(72),
            "lyra::runtime::VariableRef", kRefersToAValue,
            kDrivenVariableAccesses, LifetimeCategory::kPointer,
            OwnObjectMember{});
        declaration.dereference = DereferenceReaches::kStorage;
        declaration.borrows = true;
        declaration.executed_as = LibraryDecl::kVariableReference;
        return declaration;
      }();
      return &kDrivenVariable;
    }
    case LibraryDecl::kAnyReference: {
      static constexpr LibraryDeclData kAnyReference = [] {
        LibraryDeclData declaration = kHandle(
            "reference to a value of any type", "any_reference",
            kWordsNeedingNoEnd(40), "lyra::runtime::AnyReference",
            kRefersToAnyValue, kAnyReferenceAccesses,
            LifetimeCategory::kPointer, OwnObjectMember{});
        declaration.borrows = true;
        declaration.cpp_spelling_takes_args = false;
        declaration.constructor =
            LibraryConstructor{.entry = BuiltinFn::kAnyReferenceDefault};
        return declaration;
      }();
      return &kAnyReference;
    }
    // A write in progress is held by its writer until the full-expression
    // that opened it ends, which is when whoever waits is told what it did, so
    // its end does work; a place designated within it borrows it, and is given
    // a value, or dereferenced to be changed otherwise. A write into an
    // object's properties answers the object it writes.
    case LibraryDecl::kOpenWrite: {
      static constexpr LibraryDeclData kOpenWrite = [] {
        LibraryDeclData declaration = kHandle(
            "open write", "open_write", kWordsNeedingEnd(160),
            "lyra::runtime::ScopedMutation", kReportsToASink,
            kOpenWriteAccesses, LifetimeCategory::kPointer, NoMember{});
        declaration.movability = Movability::kImmovable;
        return declaration;
      }();
      return &kOpenWrite;
    }
    case LibraryDecl::kDesignation: {
      static constexpr LibraryDeclData kDesignation = [] {
        LibraryDeclData declaration = kHandle(
            "designation", "designation", kWordsNeedingNoEnd(16),
            "lyra::runtime::Designation", kDesignatesAPart,
            kDesignationAccesses, LifetimeCategory::kPointer, NoMember{});
        declaration.dereference = DereferenceReaches::kLanding;
        return declaration;
      }();
      return &kDesignation;
    }
    case LibraryDecl::kObjectWrite: {
      static constexpr LibraryDeclData kObjectWrite = [] {
        LibraryDeclData declaration = kHandle(
            "object write", "object_write", kWordsNeedingEnd(16),
            "lyra::runtime::ObjectWrite", kOneValue, kObjectWriteAccesses,
            LifetimeCategory::kPointer, NoMember{});
        declaration.movability = Movability::kImmovable;
        declaration.constructor =
            LibraryConstructor{.entry = BuiltinFn::kOpenObjectWrite};
        declaration.dereference = DereferenceReaches::kWrittenObject;
        return declaration;
      }();
      return &kObjectWrite;
    }

    case LibraryDecl::kScope: {
      static constexpr LibraryDeclData kScope = kObjectOfClass(
          "scope", LibraryClass{.lifetime = ObjectLifetime::kStatic},
          "lyra::runtime::Scope");
      return &kScope;
    }
    case LibraryDecl::kObjectRoot: {
      static constexpr LibraryDeclData kObjectRoot = kObjectOfClass(
          "object", LibraryClass{.lifetime = ObjectLifetime::kManaged},
          "lyra::runtime::GcObject");
      return &kObjectRoot;
    }
    case LibraryDecl::kClassObject: {
      static constexpr LibraryDeclData kClassObject = kObjectOfClass(
          "class object", LibraryClass{.lifetime = ObjectLifetime::kManaged},
          "lyra::runtime::ClassObject");
      return &kClassObject;
    }
    case LibraryDecl::kProcess: {
      static constexpr LibraryDeclData kProcess = kObjectOfClass(
          "process", LibraryClass{.lifetime = ObjectLifetime::kManaged},
          "lyra::runtime::RuntimeProcess");
      return &kProcess;
    }
    case LibraryDecl::kSynchronizationObject: {
      static constexpr LibraryDeclData kSynchronizationObject = kObjectOfClass(
          "synchronization object",
          LibraryClass{.lifetime = ObjectLifetime::kManaged},
          "lyra::runtime::SynchronizationObject");
      return &kSynchronizationObject;
    }
    case LibraryDecl::kRandomizeCall: {
      static constexpr LibraryDeclData kRandomizeCall = kObjectOfClass(
          "randomize call", LibraryClass{.lifetime = ObjectLifetime::kManaged},
          "lyra::runtime::RandomizeCall");
      return &kRandomizeCall;
    }
  }
  return nullptr;
}

// Whether what a member holding one is suits how a holder holds one: the value
// it is only where it is a value of a domain; its own object only where it
// states one, and every object of its own no holder keeps by value is held as
// a member, or nothing would hold it; a handle only over storage kept
// elsewhere; and storage over values only as an object of its own no holder
// keeps by value. A declaration stating another pair fails to compile.
consteval auto EveryMemberSuitsItsHolding() -> bool {
  bool suits = true;
  ForEachLibraryDecl([&](LibraryDecl decl) {
    const LibraryDeclData& declaration = DeclarationOf(decl);
    const auto* own = std::get_if<OwnObject>(&declaration.holding);
    const bool elsewhere =
        std::holds_alternative<StorageElsewhere>(declaration.holding);
    suits =
        suits && std::visit(
                     Overloaded{
                         [&](const NoMember&) {
                           return own == nullptr || own->by_value.has_value();
                         },
                         [&](const ValueMember&) {
                           return std::holds_alternative<DomainObject>(
                                      declaration.holding) ||
                                  std::holds_alternative<LaidOutByType>(
                                      declaration.holding);
                         },
                         [&](const OwnObjectMember&) { return own != nullptr; },
                         [&](const BorrowedMember&) { return elsewhere; },
                         [&](const StorageMember&) {
                           return own != nullptr && !own->by_value.has_value();
                         }},
                     declaration.member);
  });
  return suits;
}
static_assert(
    EveryMemberSuitsItsHolding(),
    "a declaration of the library's states a member its holding cannot be");

}  // namespace lyra::support
