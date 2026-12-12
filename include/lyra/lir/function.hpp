#pragma once

#include <compare>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/component_index.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/pool_id.hpp"
#include "lyra/diag/source_span.hpp"
#include "lyra/lir/constant_id.hpp"
#include "lyra/lir/function_id.hpp"
#include "lyra/lir/integral_constant.hpp"
#include "lyra/lir/operator.hpp"
#include "lyra/lir/referent.hpp"
#include "lyra/lir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/linkage.hpp"

namespace lyra::lir {

struct CompilationUnit;

// A value of a body: a parameter, a transient an assignment defines, or a
// place local naming storage. Values are numbered per function in the
// function's value arena.
struct ValueId {
  std::uint32_t value = base::kUnassignedId;

  auto operator<=>(const ValueId&) const -> std::strong_ordering = default;
};

struct BlockId {
  std::uint32_t value = base::kUnassignedId;

  auto operator<=>(const BlockId&) const -> std::strong_ordering = default;
};

// How a value is realized. A parameter arrives in the callable's signature; a
// temporary is a transient computed once and consumed. A place local is named
// storage: the frame's, or, for the answer, wherever the backend's convention
// for answering puts it. Which one a local is follows a canonical lowering
// rule, not the source notion of a variable: a local is a place exactly when
// the lowering names it as storage -- a declared local, a value a part is
// reached in, a result that control-flow paths join at, or the answer. LIR is
// not SSA, so a value produced on several paths is a place each path writes,
// not a merge of transients.
enum class LocalKind : std::uint8_t { kParam, kTemp, kPlace };

struct Local {
  std::string name;
  TypeId type;
  LocalKind kind;

  // Whether the local names storage that is written through and addressed, as
  // opposed to standing for the value it was bound to once.
  [[nodiscard]] constexpr auto NamesStorage() const -> bool {
    switch (kind) {
      case LocalKind::kPlace:
        return true;
      case LocalKind::kParam:
      case LocalKind::kTemp:
        return false;
    }
    throw InternalError("lir::Local::NamesStorage: unknown LocalKind");
  }

  // Whether the bytes the local lies in are the body's own, whose use the body
  // states the end of. A parameter's are the caller's, as rustc schedules no
  // storage end for an argument.
  [[nodiscard]] constexpr auto HasBytesOfTheBody() const -> bool {
    switch (kind) {
      case LocalKind::kTemp:
      case LocalKind::kPlace:
        return true;
      case LocalKind::kParam:
        return false;
    }
    throw InternalError("lir::Local::HasBytesOfTheBody: unknown LocalKind");
  }
};

struct Use {
  ValueId value;
};

struct IntConst {
  IntegralConstant value;
  TypeId type;
};

struct StrConst {
  std::string value;
  TypeId type;
};

struct FloatConst {
  double value;
  TypeId type;
};

// A null value, the sole literal of the types that refer: a reference owning
// nothing (a chandle, LRM 6.14; a virtual interface, LRM 25.9), a class handle
// (LRM 8.4), a pointer. It carries only its type, which decides what referring
// to nothing is.
struct NullConst {
  TypeId type;
};

struct BoolConst {
  bool value;
  TypeId type;
};

// The one value of the void type, as rustc's MIR writes `()`: what an
// evaluation yielding nothing stands as where an operand is wanted.
struct VoidConst {
  TypeId type;
};

// How large a value of `of` is, or what its address is a multiple of, as a
// number of `type`: rustc's MIR names `size_of::<T>()` and `align_of::<T>()`
// the same way, with no number in it. Laying the type out is the layer
// below's, so that layer answers it.
struct LayoutConst {
  enum class Measure : std::uint8_t { kSize, kAlignment };
  TypeId of;
  Measure measure;
  TypeId type;
};

// A constant of the unit, named by the entry holding it, read as its value.
// Its contents are data the unit states and an operand is a leaf, so what the
// operand carries is which constant it is. `type` is the constant's own, and is
// one whose value is held where its bytes lie -- an integral value, a structure
// of the library -- since a machine value a body writes is a literal of its
// own, as clang writes an integer as a literal rather than a global.
struct ConstantRef {
  ConstantId constant;
  TypeId type;
};

// The address of what `to` names, read as a value: code handed to whatever
// calls back through it, or storage a place opens at and dereferences --
// storage no instance owns, reached by it rather than by a local slot or a
// receiver chain, and data the unit emits, which is only read. `type` is
// the address's own: a pointer to what is named, or a function's machine
// function type.
struct AddressConst {
  Referent to;
  TypeId type;
};

// The address of the promise of the coroutine this body is, as
// `llvm.coro.promise` and a C++ awaiter's coroutine handle name it: what a step
// of the coroutine protocol acts on where it acts on the frame taking it. Only
// a body entered as a coroutine has one. `type` is the address's own.
struct PromiseAddress {
  TypeId type;
};

// An instruction input: a prior value, an inline constant, a constant of the
// unit, an address, or the promise of the coroutine the body is. A constant or
// an address is an operand rather than a value of its own because it has no
// dataflow origin to name -- it is materialized at the use site.
using Operand = std::variant<
    Use, IntConst, StrConst, FloatConst, NullConst, BoolConst, VoidConst,
    LayoutConst, ConstantRef, AddressConst, PromiseAddress>;

// A runtime-library entry. `position` names the part the entry acts on where
// the call itself fixes it, carried on the callee rather than among the
// arguments because the part named has a type of its own. A target whose calls
// take only values writes it as one more argument; one that resolves types
// writes it where it resolves them. `type_arguments` are the types an entry
// generic over types is called at, which are part of which code is called: a
// target calling code compiled once for every type hands that code what it
// needs of them.
struct BuiltinTarget {
  support::BuiltinFn fn;
  std::optional<base::ComponentIndex> position = std::nullopt;
  std::vector<TypeId> type_arguments = {};

  // The type an entry generic over one type is called at; none for an entry
  // generic over none or over a list.
  [[nodiscard]] auto OptionalTypeArgument() const -> std::optional<TypeId> {
    switch (support::RuntimeEntryOf(fn).type_parameters) {
      case support::TypeParameters::kOne:
        if (type_arguments.size() != 1) {
          throw InternalError(
              "lir: a call of an entry generic over one type states other "
              "than one");
        }
        return type_arguments.front();
      case support::TypeParameters::kNone:
      case support::TypeParameters::kPack:
        return std::nullopt;
    }
    std::unreachable();
  }

  // The same, of a call whose entry is known to be generic over one type.
  [[nodiscard]] auto TypeArgument() const -> TypeId {
    const std::optional<TypeId> type = OptionalTypeArgument();
    if (!type.has_value()) {
      throw InternalError(
          "lir: a type is asked of a call of an entry generic over no single "
          "type");
    }
    return *type;
  }
};

// A function of this unit, named outright. The callee is static, so it is
// reached at compile time -- there is no code value in flight and no dispatch.
// A function a class declares as a method takes its receiver as the first
// argument like any other, so naming one is no different from naming a
// function no class declares.
struct FunctionTarget {
  FunctionId function;
};

// Which of the behaviors one class introduces this is, counted in the order
// that class introduces them. Peer of `MemberSlot`: each is an ordinal within
// one declaration, and where it lands in a whole value is a layout question
// answered from the lineage rather than carried here.
struct DispatchOrdinal {
  std::uint32_t value = base::kUnassignedId;

  auto operator<=>(const DispatchOrdinal&) const
      -> std::strong_ordering = default;
};

// One behavior a value answers, named the way a member is: the declaration that
// introduced it, and which of that declaration's introductions it is. Every
// class extending the introducer answers the same behavior under the same name,
// which is what lets a call name one without knowing what the value it is made
// on turns out to be -- and lets it name one a class of another compilation
// unit introduced, since naming the introducer is all a call does.
struct StatedDispatchRef {
  TypeId introduced_by;
  DispatchOrdinal ordinal;

  auto operator==(const StatedDispatchRef&) const -> bool = default;
};

// The body the value the call is made on answers one behavior with (LRM 8.20).
// The value is the call's first argument, as it is for a function named
// outright, and which body runs is decided by what that value is rather than by
// anything written here -- which is the whole of what makes the call dynamic. A
// behavior carries one signature in every class that answers it (LRM 8.20), so
// the call states the signature and every body reachable through it answers to
// that one.
struct DispatchTarget {
  StatedDispatchRef method;
};

// The same for a method an interface declares itself (LRM 8.26.5),
// answered by the table the value's class gives that interface, found
// among those its class implements.
struct InterfaceDispatchTarget {
  StatedDispatchRef requirement;
};

// A call through a code address the program computed -- the dual of naming a
// function outright. Which body runs is not known where the call is written, so
// the callee arrives as an operand, and the signature the call is made against
// is the machine function type that operand carries.
struct IndirectTarget {
  Operand callee;
};

// The one way the value's type comes into existence, which is the whole
// identity -- and that type is what the call answers with, so the target names
// nothing further. A shared pointer begins the storage it owns along with
// itself; the owner of storage a new-expression allocated takes over that
// storage, which already holds its value.
struct ConstructTarget {};

// Creates a value of the class `cls` whole in storage of its own, which the
// call answers: the part the runtime library defines, every member of every
// class of its lineage at the value its type starts with, and its class, once
// -- as the JVM's `new` gives an object all its fields and its class before
// any constructor runs. No code of the design runs, so nothing departs from
// it. `cls` is a class of this unit or one another unit declares, and the
// unit defining it is where its size is known.
struct CreationTarget {
  TypeId cls;
};

// A body of this program reached by the symbol it is emitted under rather than
// as a function of this unit: one another compilation unit emits, or one of
// this unit's own namespace that other units reach the same way. The host
// resolves the name: a link line for an ahead-of-time image, the execution
// session for a JIT one. The signature is the call's own, so the target carries
// nothing but the name -- which the caller composes from what it already knows
// the callee by, and which is therefore the whole of what the two sides have to
// agree on. It is the design's own code, so a departure can come out of it.
struct SymbolTarget {
  std::string symbol;
};

// A DPI-C import's foreign symbol (LRM 35.4): a body another language's
// compiler emits, resolved by name the way a symbol target is. What separates
// the two is the frame the call enters, which here is one no departure crosses
// (LRM 35.9). It is still unwound through where the run ends while an exported
// task beneath it waits, because the stack it stands on is released by
// unwinding, and it runs nothing of the other language's on the way.
struct ForeignTarget {
  std::string symbol;
};

// An operation on what a write in progress designates -- the write, or a part
// designated within it. `kLand` is where the write lands: the part designated,
// whose value from before the write the write keeps where anything will ask
// whether the write changed the variable (LRM 4.3); it answers with where the
// part lies. `kDesignated` answers where the part designated lies, for an
// operation that writes a run of the part's elements itself and then tells
// the write what it changed; it is handed where that run starts and how many
// elements it writes, none where the run lies between two positions, and keeps
// first what the run may change. `kMoved`
// is that telling: the positions the operation answered it changed, from the
// first to one past the last. `value` is what the part or the container
// holds, and the domain it is realized in names the runtime entry. A LIR-only
// target with no MIR twin: MIR states the landing as a dereference and a run's
// write as the array's own run write on the designation, and a place is named
// by an address here, so each is a call on the designation.
struct OpenWriteTarget {
  enum class Op : std::uint8_t { kLand, kDesignated, kMoved };
  Op op;
  TypeId value;
};

// The end of an owned value, a second owned value equal to one the body only
// reads, and a value relocated out of one, whose storage is owed nothing
// afterwards.
// A value the body made ends where the lowering that made it says -- at the end
// of the full-expression that made it, at the end of the block a declaration
// bound it in, and on every way out of either. A copy is what a body takes
// when a value it has to own, to store in a slot or hand back to its caller, is
// one it was lent. A relocation is a step of a body carrying out its type's own
// relocation part by part. Each is carried out as the value's type says.
//
// LIR-only targets with no MIR twin: a target whose own language ends a value
// at the end of its scope states none of this.
struct EndValueTarget {};

struct CopyValueTarget {};

struct RelocateValueTarget {};

// Storage of dynamic duration for one value: allocating it, which answers a
// borrowed pointer to storage holding no value yet, and giving back storage so
// allocated while it holds none, as C++'s allocation and deallocation functions
// do ([basic.stc.dynamic]). What is allocated is the pointee of the pointer
// answered or given back. A new-expression allocates, initializes what the
// storage is to hold, and only then makes the pointer owning it; one whose
// initialization departs gives the storage back instead.
//
// A LIR-only target with no MIR twin: MIR states the new-expression whole.
struct DynamicStorageTarget {
  enum class Op : std::uint8_t { kAllocate, kDeallocate };
  Op op;
};

// An operation on the control effect that leaves an execution (LRM 9.6.2, 9.7).
// The effect crosses as the target it names, since naming one is all an effect
// does, and a departure naming none is one no region may claim.
//
// `kTakeDepartureIfDue` is where a body regains control and leaves if one is
// owed: it is a call that can be unwound out of rather than a question, so what
// a body carries at such a point is the same whether or not anything encloses
// it. `kDeclineDeparture` is the way out of a region's handler where the region
// did not claim what it received: it raises the same departure again, toward
// whatever takes it outside. A LIR-only target with no MIR twin: what a body
// states is the region and the cleanup, never how a departure travels between
// them.
struct ControlEffectTarget {
  enum class Op : std::uint8_t { kTakeDepartureIfDue, kDeclineDeparture };
  Op op;
};

// The steps of a C++ awaiter a coroutine body takes where it awaits another
// body or stops at a wait. Calling a body whose result type states the
// coroutine protocol answers its execution, which owns the frame and destroys
// it when it ends, as calling a C++ coroutine answers the object its promise
// returns; the two await steps borrow that execution.
//
// `kAwaitSuspend` hands the awaited execution the thread its awaiter is
// carrying and answers whether the awaiter must park at all, since an
// execution that consumes no time settles before it can be waited for; the
// awaiter is the body making the call, handed over by its promise.
// `kAwaitResume` gives the thread back, raises into the awaiter whatever left
// the awaited body other than its return, and answers the address of the value
// it returned (LRM 13.4, 13.5.2), which its promise holds until the awaited
// execution ends, so the awaiter takes it from there.
//
// `kPark` parks the body making the call, handed over by its promise, at a wait
// it holds, and answers whether it must give up control.
//
// A LIR-only target with no MIR twin: a target that can enter the body where
// the call sits does so with an ordinary call, and every operation here exists
// only where the runtime runs the body on the program's behalf.
struct CoroutineTarget {
  enum class Op : std::uint8_t { kAwaitSuspend, kAwaitResume, kPark };
  Op op;
};

// Builds a variable's cell -- storage holding a value, which reports each
// write to it -- in storage of dynamic duration the call is handed, which then
// holds it: the cell its operand's type points at, as a body builds one of its
// variables where its declaration is reached. A cell has no value apart from
// where it lies, so it is built there rather than made and put in.
//
// A LIR-only target with no MIR twin: MIR states the new-expression whole.
struct BuildCellTarget {};

// The operation's stable spelling. This is an interface contract, not a display
// string: it names the operation in a dump, and it is the operation half of the
// runtime-library symbol a generated module calls, so changing it renames a
// linked symbol. Change it only to correct the operation's identity, never to
// improve how a dump reads.
auto OpenWriteOpName(OpenWriteTarget::Op op) -> std::string_view;
auto ControlEffectOpName(ControlEffectTarget::Op op) -> std::string_view;
auto DynamicStorageOpName(DynamicStorageTarget::Op op) -> std::string_view;
auto CoroutineOpName(CoroutineTarget::Op op) -> std::string_view;

// The target of a call: a runtime builtin, a function of this unit, a dispatch
// slot the receiving value's own class fills, a code address the program
// computed, a value constructor named by the call's result type, the creation
// of an object, a body of this program or a foreign symbol the host resolves,
// the opening of a write, the end, copy or move of an owned value, storage of
// dynamic duration allocated or given back, a variable's cell built in such
// storage, a control-effect operation, or an operation of the coroutine
// protocol.
using CallTarget = std::variant<
    BuiltinTarget, FunctionTarget, DispatchTarget, InterfaceDispatchTarget,
    IndirectTarget, ConstructTarget, CreationTarget, SymbolTarget,
    ForeignTarget, OpenWriteTarget, EndValueTarget, CopyValueTarget,
    RelocateValueTarget, DynamicStorageTarget, BuildCellTarget,
    ControlEffectTarget, CoroutineTarget>;

// Whether a call to `target` comes back to the point after it, which is a
// property of the callee, as rustc's call terminator states where it returns
// to. One that never does is followed by nothing.
auto CallReturns(const CallTarget& target) -> bool;

// Whether a call to `target` in `unit` answering `answer` can be unwound out
// of, which is a property of the callee and never of what it happens to do, as
// rustc's call terminator states what an unwind out of it takes apart. The
// design's own code can depart, wherever it stands and whatever artifact holds
// it, because a `disable` anywhere inside it reaches every execution it
// encloses (LRM 9.6.2), unless its declaration says it cannot. Runtime code can
// be unwound out of wherever it can raise, since a run-time error is a
// departure too; a runtime entry answers for itself, and one that only moves
// memory raises nothing. Foreign code no departure comes out of is unwound
// through all the same where the stack it waits on is released. Whether a call
// that can be unwound out of names a block of its body to go to is the body's
// question, of what it owes at the call, as rustc's MIR building asks of its
// drop scopes. A construction is told apart by what it answers, which is the
// whole of its callee: a value with no copy is its operand handed on and calls
// nothing, and another construction is a library entry that may raise.
auto CallCanUnwind(
    const CompilationUnit& unit, const CallTarget& target, TypeId answer)
    -> bool;

struct CallInstr {
  CallTarget target;
  std::vector<Operand> args;
};

// How a value built from parts takes each of them, as rustc's aggregate takes
// an operand by `Operand::Copy` or `Operand::Move`. A copy builds a second
// value, equal to one the body was lent, where the part lies; a move takes one
// the body owned there, and its end goes with it. Either way the part is made
// in place, so no part passes through a value of its own on the way.
struct CopyOperand {
  Operand value;
};
struct MoveOperand {
  Operand value;
};
using AggregateOperand = std::variant<CopyOperand, MoveOperand>;

// Builds a value whose type places its parts by position -- a tuple, a
// structure, or a fixed-size unpacked array, whose elements are numbered from
// the left -- from every part in position order, each of which it owns from
// then on, as rustc's aggregate builds a tuple, a structure or an array. Its
// result is the value itself; each part is of the type its position has.
struct AggregateInstr {
  std::vector<AggregateOperand> parts;
};

// Builds a callable value from its captures, in the order its declaration lists
// them. Its result is that value, whose type names the declaration. Each
// capture is the closure's from then on -- a value, or the pointer it was
// handed -- and none of the design's code runs, so the build cannot unwind.
struct ClosureInstr {
  std::vector<AggregateOperand> captures;
};

// Collects `elements` into contiguous storage and names it by a
// {pointer, length} span. The result is that storage, not a container built
// from it: a container the span feeds is a separate construction, so this
// instruction is the same operation whichever one consumes it. A value lying
// in storage is collected as its address and lent to the entry reading the
// span, the body going on owning it; one with no copy, a pointer owning what it
// points at, was handed on, and the entry takes it over.
struct ArrayInstr {
  std::vector<Operand> elements;
};

// Builds a tagged union holding member `member` as `value`, every other byte
// of its storage zero, and the tag naming that member (LRM 7.3.2): the peer of
// an aggregate's build for a value whose type overlays its members, as rustc's
// MIR builds an enum's variant by an aggregate naming the variant. Its result
// is the tagged union.
struct TaggedUnionInstr {
  base::ComponentIndex member;
  AggregateOperand value;
};

// Where one declaration put one of its own members: the member's stable
// position in that declaration's own member list, carried over from the MIR
// field it lowers from. It is meaningless alone -- slot 0 of one declaration is
// unrelated to slot 0 of another -- which is why every use of one names the
// declaration beside it. Never a physical index or byte offset.
struct MemberSlot {
  std::uint32_t value = base::kUnassignedId;

  auto operator<=>(const MemberSlot&) const -> std::strong_ordering = default;
};

// Reaches the storage a reference-like value refers to. A projection chain may
// only cross a pointer through this step: a member step never implicitly
// dereferences, so `self.counter` -- whose receiver arrives as a pointer -- is
// the chain `deref, member`, never `member` alone.
struct DerefProjection {};

// Which member an access names: the declaration that declares it, and the slot
// that declaration gave it. Both halves are needed because a class extending
// another carries its base's members as well as its own and may declare one of
// the same name, so a slot alone does not say which storage is meant -- and
// which of the two an access means is fixed where the access is written, never
// by the object it runs on (LRM 8.14).
struct StatedMemberRef {
  TypeId declared_by;
  MemberSlot slot;

  auto operator==(const StatedMemberRef&) const -> bool = default;
};

// Selects a member of whatever the projection has reached so far -- an
// instance's own storage, or the captures a closure value holds. What the chain
// arrived at has to carry the member's declaration.
struct MemberProjection {
  StatedMemberRef member;
};

// Selects one element of whatever container the projection has reached, by the
// coordinate the program computed -- an ordinal, or the index an associative
// array is keyed by. Only a fixed-size array and an associative array are
// stepped into this way (LRM 7.4, 7.8); an element of a dynamic array or a
// queue is where its type's own body says. Which element the step reaches
// depends on how it is taken: a read of one that is not there reads the
// default, and a write to one allocates or discards it by the container's own
// rule.
struct ElementProjection {
  std::vector<Operand> coordinates;
};

// Selects one component of whatever product or tagged union the projection
// has reached, by its position. A product's component is storage of its own
// (LRM 7.2), an untagged union's one storage among them; a tagged union's
// member lies at the start of the union's storage (LRM 7.3.2).
struct ComponentProjection {
  base::ComponentIndex index;
};

// Selects the run of bits of the integral value the projection has reached that
// starts at `start`, counted from its least significant bit, and is as wide as
// `part` (LRM 7.4.1, 11.5.1). A position of the run outside the value reads x,
// or 0 where `part` has no unknown plane, and takes no write, and a start
// naming no position names no bits; a run within a run is held to both. Bits
// lie at no address of their own, so no address is taken of a place ending
// in one.
struct SliceProjection {
  Operand start;
  TypeId part;
};

// Selects the element at the machine integer `index` of the machine array the
// projection has reached, as rustc's `ProjectionElem::Index` does: the words a
// body built for a type reads a value laid out as words through, an index
// that lies within the array by that body's construction.
struct IndexProjection {
  Operand index;
};

// One step of a place's projection chain: each names storage reached from the
// storage the chain has arrived at, never a byte offset from it.
using Projection = std::variant<
    DerefProjection, MemberProjection, ElementProjection, ComponentProjection,
    SliceProjection, IndexProjection>;

// Storage named by logical identity: a base plus a projection chain. The base
// is either a place local, whose storage the chain starts at, or a
// reference-like value, which the chain must open with a dereference. A place
// is what a load, store, or address-of names; the physical address it resolves
// to is derived below LIR, never encoded here. An empty chain names the base
// local itself.
//
// A load names the value the place holds, where it lies, and a store writes
// into the storage the place names: an element or a component takes the value
// into the object already there.
struct Place {
  Operand base;
  std::vector<Projection> chain;
};

// Reads the value held at `place`. The result's type is the place's type -- the
// type the projection chain arrives at. A place whose storage is a runtime cell
// object names the cell; the value the cell holds is the place one dereference
// further, and reading that is what goes through the cell's own access.
struct LoadInstr {
  Place place;
};

// The tag of the tagged union at `place`, as a machine integer, as rustc's MIR
// reads an enum's discriminant before it projects a variant.
struct DiscriminantInstr {
  Place place;
};

// Writes `value` into the value `place` holds, which goes on being that value.
struct StoreInstr {
  Place place;
  Operand value;
};

// `operand` put where the assignment puts it, as rustc's MIR writes
// `Rvalue::Use`: an owned value moved, any other copied. Put in storage holding
// no value yet -- a frame slot, or storage of dynamic duration just allocated
// -- it initializes that storage, and is ended where that storage's value is.
struct UseInstr {
  Operand operand;
};

// Where the bytes a frame keeps for the value `of` come into use and go out of
// it, which is apart from the value they hold being made or ended: a value
// handed on leaves the bytes it was made in behind, and a slot's bytes hold
// one value after another. A slot's bytes come into use where the lowering
// says; a made value's, with the instruction that makes it, which needs no
// statement. Either goes out of use where the lowering says, on every way out
// of the extent it was introduced in but unwinding out of the body, which ends
// every byte of the frame -- and where a call that would have made the value
// is unwound out of instead, on that call's way out, ahead of what the scopes
// around it owe. A value handed on takes its bytes out of use with it, which is
// what a return does with the value it returns. How long a frame's bytes are
// needed is all this states; none of them is a value too large for a frame,
// which MIR keeps in a box.
//
// A LIR-only statement with no MIR twin: a target whose own language places
// its values states none of this. It is the pair rustc's MIR states as
// `StorageLive` and `StorageDead`, and is read as that pair is: storage that
// comes into use while in use begins afresh, and storage that goes out of use
// twice has gone out of use.
struct StorageInstr {
  enum class Op : std::uint8_t { kLive, kDead };
  Op op;
  ValueId of;
};

auto StorageOpName(StorageInstr::Op op) -> std::string_view;

// Names the address of `place`. The result is a borrowed pointer to the place's
// type. This is how storage itself -- a cell, an aggregate, a member the callee
// mutates -- is handed to a callee, as opposed to a copy of its contents.
struct AddrOfInstr {
  Place place;
};

// Applies an operator to values. The operator's semantics come from the operand
// type: the same `kAdd` is a machine add over a machine integer and an add
// that propagates X over a four-state integral value.
struct BinaryInstr {
  BinaryOp op;
  Operand lhs;
  Operand rhs;
};

struct UnaryInstr {
  UnaryOp op;
  Operand operand;
};

// The operand read as the type this instruction's result has. Both types are
// already carried -- the operand's own is what the value comes from, the
// result's is what it goes to -- so nothing beside them says which cast this
// is, and a target that emits different machine code for different pairs reads
// the pair. MIR's verification admits only pairs every target writes in its own
// conversion syntax; two types sharing a machine representation convert by
// emitting nothing.
struct CastInstr {
  Operand operand;
};

// Which of a body's declared variables: the position the body's statement of
// its variables gave it. Meaningless outside that body.
struct VariablePosition {
  std::uint32_t value = base::kUnassignedId;

  auto operator<=>(const VariablePosition&) const
      -> std::strong_ordering = default;
};

// The storage a body's declared variables live in, reserved where the body
// begins and lasting the whole body, as clang makes a local's storage in the
// entry block. Its result is the storage, which the others name.
//
// A declaration is what gives a variable storage, so none of these reads
// anything about what the body does with one. What each piece of storage is
// follows from the type the body stated at the position, the same way a
// declaration's storage follows its type everywhere else. Where the storage
// sits is the target's to choose; a target whose own language gives a
// declaration storage is handed none of this.
struct VariableStorageInstr {};

// A variable exists from its declaration to the end of the block declaring it
// (LRM 6.21), as a C automatic variable does: it is begun each time its
// declaration is reached, which yields a borrowed pointer to its storage, and
// ended on every way out of that block. Between an end and the next begin the
// position holds nothing.
struct BeginVariableInstr {
  Operand variables;
  VariablePosition position;
};

struct EndVariableInstr {
  Operand variables;
  VariablePosition position;
};

// Begins the storage at `place`, holding nothing yet, and ends it with what it
// holds, as the place's type says: a member's storage as the declaration it
// lies in gives a member of its type -- a variable's cell, a net -- the part a
// class of the library defines, and the parts an object of a class is built of,
// by that class's own beginning and end, which is what lets a class extending
// one of another unit begin and end that one's parts. The end is rustc's
// `Drop` of a place, stated where the storage, and not only a value read out
// of it, is what ends: a capture of a closure a body ends, the cell an owning
// pointer points at, a member of an object.
struct BeginStorageInstr {
  Place place;
};

struct EndStorageInstr {
  Place place;
};

// The object `object` points at is of the class `cls` from here, before any
// constructor runs on it (LRM 8.17 NOTE 2), as Swift's `alloc_ref` gives an
// object its class: what reaches the object asks it its class from here. Where
// the class is kept in the object is the layout's to say.
struct SetObjectClassInstr {
  Operand object;
  TypeId cls;
};

// Makes the storage at `place`, which holds nothing, a tagged union whose tag
// names member `member`, every other byte of its storage zero, and that
// member's storage holding nothing yet, for a statement after it to make the
// member in place through a component step (LRM 7.3.2). rustc's MIR writes a
// variant's fields where they lie and then `SetDiscriminant`, and
// `std::variant` makes its member in place and then sets its index; here the
// tag comes first, since zeroing the storage has to precede the member made in
// it.
struct SetDiscriminantInstr {
  Place place;
  base::ComponentIndex member;
};

// What computes a value, as rustc's MIR names the right-hand side of an
// assignment: every instruction that yields one, a call to a callee answering
// nothing included, whose value is the void one.
using Rvalue = std::variant<
    CallInstr, AggregateInstr, TaggedUnionInstr, ClosureInstr, ArrayInstr,
    DiscriminantInstr, LoadInstr, AddrOfInstr, BinaryInstr, UnaryInstr,
    CastInstr, VariableStorageInstr, BeginVariableInstr, UseInstr>;

// A value computed once and consumed where it is used, with a pure dataflow
// origin and no storage of its own to name.
struct Transient {
  ValueId value;
};

// Where a computed value goes, as rustc's MIR states the place an assignment
// writes and a call's `destination`: a transient it defines, or storage
// holding nothing yet that it initializes and whose holder then owns it. Which
// one is always stated, never worked out from how the value is used.
using Destination = std::variant<Transient, Place>;

// A value computed and put where `destination` says.
struct AssignInstr {
  Destination destination;
  Rvalue value;
};

// Ends the value `place` holds, as its type ends one, and makes `value` there
// in its stead, with nothing between: the storage holds nothing only for the
// span of this one statement, which is what lets a value whose new form need
// not be its old one's -- a tagged union whose live member changes -- be
// written over by ending it and building anew where it lies, as a C++ copy
// assignment may destroy what `this` holds and construct there again. rustc's
// MIR marks the drop a write is made after as a replacing one (`Drop`'s
// `replace`); here the two are one statement, since a write into storage
// holding nothing is a different statement from one into a value.
struct EndAndReplaceInstr {
  Place place;
  Rvalue value;
};

// One step of a block: an assignment, or a statement that yields nothing --
// a write into a value already there, a frame's bytes coming into or going out
// of use, a variable ending, the storage at a place beginning or ending, an
// object being given its class, a tagged union being given the member it
// holds, or a value ended and built anew where it lies.
using InstrData = std::variant<
    AssignInstr, StoreInstr, StorageInstr, EndVariableInstr, BeginStorageInstr,
    EndStorageInstr, SetObjectClassInstr, SetDiscriminantInstr,
    EndAndReplaceInstr>;

// `span` is the piece of source the instruction was lowered from, or no place
// where it was lowered from none, as rustc's MIR statements carry a span; only
// the front end opens it.
struct Instr {
  InstrData data;
  diag::SourceSpan span{};
};

// Returns from the callable, whose answer, where it has one, is already in its
// return place. Whether this is a coroutine completion or a plain return is the
// callable's result type, not a property of the terminator.
struct ReturnTerm {};

// Transfers to `target` unconditionally.
struct BranchTerm {
  BlockId target;
};

// Tests a machine boolean and transfers to one of two successors.
struct CondBranchTerm {
  Operand condition;
  BlockId if_true;
  BlockId if_false;
};

// One value a switch transfers on, and where it transfers.
struct SwitchTarget {
  std::int64_t value = 0;
  BlockId target;
};

// Transfers to the target of the value the machine integer `discriminant`
// holds, or to `otherwise` where no target names it, as rustc's `SwitchInt`
// and LLVM's `switch` do. No value appears twice.
struct SwitchTerm {
  Operand discriminant;
  std::vector<SwitchTarget> targets;
  BlockId otherwise;
};

// Hands control back to the scheduler and names both ways control can leave.
// It schedules nothing and names no wakeup source: the source is registered by
// the runtime calls that precede this terminator, so a delay, an event
// control, and a level wait differ only in those calls, never in the suspend.
//
// `resume` continues the body where it left off. `abandoned` is where control
// goes when whoever drives the execution ends it instead of running it again;
// that is a way out of every scope the body has open, so it runs what those
// scopes owe. No statement of the body runs there, because being ended is not
// something the body observes.
struct SuspendTerm {
  BlockId resume;
  BlockId abandoned;
};

// Ends a body that was left where it stood rather than run to its end. Control
// reaches it only from a suspension's abandonment edge, once what the open
// scopes owed has run. An execution ended this way settles no outcome, so it
// carries no value and is not a completion.
struct AbandonTerm {};

// Completes the execution this body is the top of with `departure`, the one its
// own handler received once what every scope owed on the way out had run: the
// other way an execution completes beside returning (LRM 9.6.2, 20.2), handed
// to the execution the way a C++ coroutine hands what escaped its body to its
// promise. It is an operand rather than whatever the unwinder brought, because
// a run-time error was received as the departure no region may claim, and that
// is the one the execution settles. Only a body entered as a coroutine is the
// top of an execution.
struct DepartTerm {
  Operand departure;
};

// Goes on unwinding out of the body, once what every scope owed on the way out
// has run and nothing in this frame took what is unwinding: the way a body is
// left by a raise it does not handle, as rustc's `UnwindResume`. What is
// unwinding is no value of the body; how a target keeps it while the cleanups
// run is the target's.
struct UnwindResumeTerm {};

// Ends a block control never reaches -- the join of a conditional whose arms
// all returned, or the tail of a value-returning body that always returns
// earlier. Reaching it is undefined, which is what lets a target drop the
// block.
struct UnreachableTerm {};

// A call that can be unwound out of (LRM 9.6.2, 9.7) at a point where the
// body owes something on the way out: the result continues at `returned`, and
// unwinding goes to `unwind`, the first cleanup block of what is owed --
// rustc's call with `UnwindAction::Cleanup`, LLVM's `invoke`. A call with no
// such block, because its callee cannot be unwound out of or because nothing
// would run, is the same call stated as an instruction, since control leaves
// its block only one way. Where its value goes is stated as an assignment's is,
// as a call in rustc's MIR names its `destination`.
struct InvokeTerm {
  Destination destination;
  CallInstr call;
  BlockId returned;
  BlockId unwind;
};

// Ends unwinding in this body, where a region of it encloses what unwound or
// the body is an execution's top: the runtime is asked what arrived, and a
// departure of the design is put in `departure` and control goes on at `then`
// (LRM 9.6.2). Anything else -- not the design's, or the raise the asking
// itself makes -- goes on unwinding as the same raise, to `otherwise`: the
// first block of what the body owes outside the region, or the body's block
// that goes on unwinding out of it. A taking point hands the departure over
// once, as a value, so nothing in the body is ever still being handled;
// declining it is a raise of that value like any other.
struct ReceiveDepartureTerm {
  Destination departure;
  BlockId then;
  BlockId otherwise;
};

// The call a taking point asks the runtime what arrived by, which every target
// makes where unwinding is taken.
auto ReceiveDepartureCall() -> CallInstr;

using TerminatorData = std::variant<
    ReturnTerm, BranchTerm, CondBranchTerm, SwitchTerm, SuspendTerm,
    AbandonTerm, DepartTerm, UnwindResumeTerm, UnreachableTerm, InvokeTerm,
    ReceiveDepartureTerm>;

// `span` is as an instruction's.
struct Terminator {
  TerminatorData data;
  diag::SourceSpan span{};
};

// The blocks control can go on to from `terminator`, the way out by unwinding
// included, as rustc's `TerminatorKind::successors` and LLVM's `successors`.
[[nodiscard]] auto SuccessorsOf(const TerminatorData& terminator)
    -> std::vector<BlockId>;

// A maximal straight-line run of instructions entered only at its first and
// left only at its last. The terminator is what makes it one: control leaves
// through it and nowhere else, so a block is never partly formed here -- a run
// of instructions with no decided exit is a thing under construction, which the
// pass building it holds in its own shape.
//
// `is_cleanup` marks a block reached only by unwinding, as rustc's MIR marks
// one: it runs what a way out owes, so it leaves only by running to its end --
// to another such block, on out of the body, or to where the body takes what
// is unwinding.
struct BasicBlock {
  std::vector<Instr> instrs;
  Terminator terminator;
  bool is_cleanup = false;
};

// A callable lowered to a CFG. `name` is unique across the unit, so it is the
// symbol the function is emitted and linked under; a consumer never composes
// one from where the function is listed. `values` holds every value of the
// body -- parameters first, then the temporaries and place locals it minted;
// `params` names the parameter subset in signature order, with the receiver
// `self` at `params[0]`. The entry block is `blocks[0]`, and a `BlockId`
// indexes `blocks`. A body whose call protocol is the coroutine one carries
// that fact in its `result_type` (a `CoroutineType`): it may hold
// `SuspendTerm`s and its completion is a coroutine completion, which a backend
// realizes through the scheduling protocol rather than a single call.
struct Function {
  std::string name;
  base::Arena<Local, ValueId> values;
  std::vector<ValueId> params;
  std::vector<TypeId> variables;
  TypeId result_type;
  // The storage the answer is put in, as rustc's return place: a place local
  // every way out initializes before it returns, whose value the caller then
  // owns. A coroutine's answer is the value it completes with rather than its
  // result type, and is taken by its awaiter. None where the callable answers
  // nothing.
  std::optional<ValueId> return_place;
  std::vector<BasicBlock> blocks;
  support::Linkage linkage = support::Linkage::kExternal;
  // The piece of source the body was declared at, or no place where it was
  // declared nowhere, as rustc's MIR body carries one: what a failure in the
  // body that no narrower piece places stands at. Only the front end opens it.
  diag::SourceSpan span{};
};

// The type of an operand: the type of the value a use names, or the `type` a
// constant or a reference states.
auto OperandType(const Function& fn, const Operand& operand) -> TypeId;

}  // namespace lyra::lir

// A `ValueId` is a value identity, so it keys hashed containers directly rather
// than being unwrapped to its raw integer at the use site.
template <>
struct std::hash<lyra::lir::ValueId> {
  auto operator()(lyra::lir::ValueId id) const noexcept -> std::size_t {
    return std::hash<std::uint32_t>{}(id.value);
  }
};
