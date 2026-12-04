#pragma once

#include <cstddef>
#include <cstdint>
#include <expected>
#include <functional>
#include <initializer_list>
#include <optional>
#include <span>
#include <variant>
#include <vector>

#include "lyra/base/component_index.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/case_keyword.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

// A tag carried in bits of a packed union's own vector, as a step into one of
// its members requires it (LRM 7.3.2, 11.9): the `tag_bits` most significant
// bits hold the declaration-order position of `member`.
//
//   typedef union tagged packed { logic [3:0] a; logic [3:0] b; } u_t;
//   u.b    a step valid only while the one tag bit of `u` is 1
struct TagInBits {
  std::uint32_t tag_bits = 0;
  base::ComponentIndex member = {};
};

// What a step into a member of an unpacked tagged union requires of the union
// (LRM 7.3.2, 11.9): the tag it holds as its own names `member`.
struct HeldTag {
  base::ComponentIndex member;
};

// The tag the value a step is taken into has to hold for the step to be valid,
// as the union carries it: bits of a packed union's vector, or held by an
// unpacked one.
using TagRequirement = std::variant<TagInBits, HeldTag>;

// Bits of an integral value (LRM 11.5.1): where they start in the value's own
// numbering, as many as the part's type is wide. `required_tag` is what the
// value has to hold for the step to be valid, where the bits are a member of a
// tagged union; a read or a write taking the step checks it first, and the step
// itself checks nothing.
struct StepToBits {
  mir::ExprId start;
  std::optional<TagInBits> required_tag = std::nullopt;
};

// Elements of a fixed-size or dynamic array in a row (LRM 7.4.6), as many as
// the part's type holds: where they start in the array's own numbering.
struct StepToWindow {
  mir::ExprId start;
};

// One element of a container that numbers its elements, at the position the
// program computes (LRM 7.4.5, 7.10.1).
struct StepToElement {
  mir::ExprId position;
};

// One element of an associative array, at the key the program computes: a
// value of the type the source wrote it in, which names no place in any order
// (LRM 7.8).
struct StepToAssocElement {
  mir::ExprId key;
};

// One character of a string, at the position the program computes (LRM 6.16).
// A character has no storage of its own: it is read by the string's `getc`
// and written by its `putc`, the operations indexing a string is defined as
// (LRM Table 6-9).
struct StepToCharacter {
  mir::ExprId position;
};

// The elements of a queue between two positions the running program can move
// (LRM 7.10.1). A read of them builds a queue of its own and a write is the
// queue's own slice write, so no step lands a write in them and no reference
// names them (LRM 13.5.2).
struct StepToQueueWindow {
  mir::ExprId lowest;
  mir::ExprId highest;
};

// A component of a product by its declaration-order position (LRM 7.2): a
// member of an unpacked structure, or a component of a tuple the lowering
// composes. Each is storage of its own, so reading it and writing it are the
// one field step on the place the product lies in.
struct StepToComponent {
  base::ComponentIndex position;
};

// A member of an untagged unpacked union, by its declaration-order position
// (LRM 7.3). It is no storage of its own but a view of the first positions of
// the union's one storage: a read of it is those positions made into a value
// of its type, and a write landing on it or below it replaces the positions
// of the storage the part it lands on takes, so the change is the union's and
// a read answers what any member last wrote there.
struct StepToUnionMember {
  base::ComponentIndex position;
};

// A member of an unpacked tagged union, by its declaration-order position, as
// rustc's downcast to a variant is a projection of its own beside a field's.
// It is taken as a field step on the union, as a structure's component is,
// and is valid only while the tag names the member (LRM 11.9), which a read or
// a write taking it checks first; so it never reads what another member wrote.
struct StepToTaggedMember {
  base::ComponentIndex position;
};

// One step of a descent into a value: which kind of part it reaches, and the
// part's type.
//
// The kind follows from the type of the value the step descends into, and this
// is the layer that holds that type, so it is settled here. Which library
// entry takes a step of a kind for each thing a path is taken for -- a read, a
// write, a reference -- is a fact of the kind, stated once where steps are
// realized.
struct DescentStep {
  std::variant<
      StepToBits, StepToWindow, StepToElement, StepToAssocElement,
      StepToCharacter, StepToQueueWindow, StepToComponent, StepToUnionMember,
      StepToTaggedMember>
      to;
  mir::TypeId part_type;
};

// The steps that reach a part from what owns it, in the two halves a part of a
// variable has: first the steps to the storage the part's value is laid out
// in, by its own type -- an element of an array, an entry of an associative
// array, a member of an unpacked structure, each of which a reference may also
// name (LRM 7.2, 7.4, 13.5.2), or a member of a tagged union, laid out at the
// union's start under its tag, which no reference names (LRM 7.3.2) -- and then
// the steps within the value that storage holds: bits of a packed value, a
// window of elements, a character of a string, a member of an untagged union
// and whatever lies below one (LRM 7.3, 7.4.1, 6.16). A part is the storage the
// first half reaches and the positions the second names in it, as clang's
// lvalue is an address and the bit-field range within what it addresses.
//
// Where the first half ends is decided once, as each step is added, by what the
// step reaches; a step within a value is never followed by one to storage,
// since nothing within a value is laid out apart from it. So a consumer reads
// the half it is about and works out neither.
class Descent {
 public:
  Descent() = default;
  // The steps in order, each added as `Append` adds it.
  Descent(std::initializer_list<DescentStep> steps);

  // The same steps one deeper.
  void Append(DescentStep step);

  // Every step, in order.
  [[nodiscard]] auto Steps() const -> std::span<const DescentStep> {
    return steps_;
  }
  // The steps to the storage the part's value is laid out in.
  [[nodiscard]] auto ToStorage() const -> std::span<const DescentStep> {
    return std::span(steps_).first(storage_steps_);
  }
  // The steps within the value that storage holds.
  [[nodiscard]] auto WithinValue() const -> std::span<const DescentStep> {
    return std::span(steps_).subspan(storage_steps_);
  }

  [[nodiscard]] auto empty() const -> bool {
    return steps_.empty();
  }
  [[nodiscard]] auto size() const -> std::size_t {
    return steps_.size();
  }
  [[nodiscard]] auto back() const -> const DescentStep& {
    return steps_.back();
  }
  [[nodiscard]] auto operator[](std::size_t at) const -> const DescentStep& {
    return steps_[at];
  }
  [[nodiscard]] auto begin() const {
    return steps_.cbegin();
  }
  [[nodiscard]] auto end() const {
    return steps_.cend();
  }

  // Each value the program computes that the steps are handed, as `visit` may
  // replace it; which half a step is in follows from what it reaches, never
  // from those values, so replacing them moves nothing between the halves.
  template <typename Visit>
  void ForEachOperand(Visit visit);

 private:
  std::vector<DescentStep> steps_;
  std::size_t storage_steps_ = 0;
};

// Each value the program computes that `step` is handed -- a start, a
// coordinate, a bound -- as `visit` may replace it. A deferred write freezes
// these where the statement is reached (LRM 10.4.2).
template <typename Visit>
void ForEachOperand(DescentStep& step, Visit visit) {
  std::visit(
      Overloaded{
          [&](StepToBits& bits) { visit(bits.start); },
          [&](StepToWindow& window) { visit(window.start); },
          [&](StepToElement& element) { visit(element.position); },
          [&](StepToAssocElement& element) { visit(element.key); },
          [&](StepToCharacter& character) { visit(character.position); },
          [&](StepToQueueWindow& window) {
            visit(window.lowest);
            visit(window.highest);
          },
          [](StepToComponent&) {}, [](StepToUnionMember&) {},
          [](StepToTaggedMember&) {}},
      step.to);
}

template <typename Visit>
void Descent::ForEachOperand(Visit visit) {
  for (DescentStep& step : steps_) {
    hir_to_mir::ForEachOperand(step, visit);
  }
}

// The tag `step` requires of the value it is taken into, where it reaches a
// member of a tagged union, packed or not, and so is valid only while the
// union's tag names that member (LRM 11.9).
[[nodiscard]] inline auto TagRequiredBy(const DescentStep& step)
    -> std::optional<TagRequirement> {
  const auto none = [] { return std::optional<TagRequirement>{}; };
  return std::visit(
      Overloaded{
          [](const StepToBits& bits) -> std::optional<TagRequirement> {
            return bits.required_tag;
          },
          [&](const StepToWindow&) { return none(); },
          [&](const StepToElement&) { return none(); },
          [&](const StepToAssocElement&) { return none(); },
          [&](const StepToCharacter&) { return none(); },
          [&](const StepToQueueWindow&) { return none(); },
          [&](const StepToComponent&) { return none(); },
          [&](const StepToUnionMember&) { return none(); },
          [](const StepToTaggedMember& member)
              -> std::optional<TagRequirement> {
            return HeldTag{.member = member.position};
          }},
      step.to);
}

// Whether the tag of the union `into` names the member `tag` requires, as a
// machine boolean, its bits compared as a case statement of `keyword` compares
// two values, so that under `case` a tag carrying x or z names no member.
[[nodiscard]] auto BuildTagMatches(
    const mir::CompilationUnit& unit, mir::Builder block,
    const TagRequirement& tag, mir::ExprId into, hir::CaseKeyword keyword)
    -> mir::ExprId;

// A property of an object as what owns a value (LRM 8.4): the object, as the
// expression the source reaches it through -- a class handle, or the running
// method's own object -- and which of its properties. The object is kept apart
// from the storage the property occupies because what a path is taken for
// decides how the object is reached: a write opens a write on the object and
// reaches the property through it, a reference is a step taken on the object,
// and a read reads the member. Either way the object is what is told that it
// was written (LRM 9.4.2).
struct ObjectProperty {
  mir::ExprId object;
  mir::ClassFieldTarget property;
  mir::TypeId type;
};

// What owns the value a path descends into: a place -- a variable, a cell, a
// reference, a field of the running scope -- or a property of an object.
using PathOwner = std::variant<mir::ExprId, ObjectProperty>;

// A part of a value named from its owner: what owns the whole value, and the
// descent that reaches the part. A write lands in it, a reference is formed
// over it, a wait watches it and a join of nets covers it, and each is handed
// this one statement of which part it is. A path that names no part descends
// nowhere and is its owner's own place.
//
// Taking a path for a read or a write checks each step into a member of a
// tagged union first (LRM 11.9), by a statement appended to the block that
// names the steps before it again, so what those compute is settled before the
// path is taken.
//
// This is the lowering's own shape and reaches no layer below. What MIR carries
// is what the descent lowers to -- for each step a field step, the dereference
// of a call answering a reference to the part, or an ordinary call naming its
// own entry, composed through the receiver -- because a consumer that met the
// descent itself would have to decide which operation each step is, which is
// the decision this layer is here to make.
struct AccessPath {
  PathOwner owner;
  Descent descent;
};

// The place a path's owner is, for a construct whose owner is never a property
// of an object: the nets a join covers.
[[nodiscard]] auto OwnerPlace(const AccessPath& path) -> mir::ExprId;

// The type of the value `owner` holds: what a capability wrapper stands for,
// the type of any other place, or the property's own type.
[[nodiscard]] auto OwnerValueType(
    const mir::CompilationUnit& unit, const mir::Block& block,
    const PathOwner& owner) -> mir::TypeId;

// The same path one step deeper, the step joining the half of the descent it
// belongs to. The source's selects reach a path only through this, so the path
// gains exactly one step per level of the source's own nesting and the owner
// is whatever the peel reached that was not a descent.
[[nodiscard]] auto DescendInto(AccessPath base, DescentStep step) -> AccessPath;

// The type of the value a further step would descend into: the part the descent
// has reached so far, or what the owner's place holds where it has reached
// none.
[[nodiscard]] auto PathValueType(
    const mir::CompilationUnit& unit, const mir::Block& block,
    const AccessPath& path) -> mir::TypeId;

// The place the path designates: the owner's own storage, then one step per
// part. Storing into the result writes the part, and applying a method
// that changes its receiver to it changes the part, because a place is what
// both take.
//
// An owner that is a capability wrapper is opened for a write, since asking one
// which storage it stands for is an operation on it. The steps into parts that
// are storage of their own are then taken within the write in progress,
// starting from the whole of what it designates, which is how it learns what
// forming each did, and the place is where the last of them is dereferenced.
// An owner that is a property of an object is reached through a write opened on
// the object alone, as the member of the object the write answers.
[[nodiscard]] auto PathPlace(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path) -> mir::ExprId;

// The path as a reference (LRM 13.5.2): a reference to the whole of what the
// owner holds -- for a property of an object, a step taken on the object --
// then one step per part, each taken on the reference before it. What a
// reference to a part belongs to travels with it, so a write through it is a
// write of the owner at the moment it lands, however long the reference is
// held. Only a part with storage identity is lent (LRM 13.5.2), so the path
// takes no step within the value its storage holds and none to a tagged
// union's member.
[[nodiscard]] auto PathReference(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path) -> mir::ExprId;

// The storage the value of `path`'s part is laid out in: its owner and its
// steps to storage.
[[nodiscard]] auto StorageOf(const AccessPath& path) -> AccessPath;

// Holds a leased reference for as long as the call it is bound for runs, and
// answers what reads it there.
using HoldLease = std::function<mir::ExprId(mir::ExprId leased)>;

// The path as a reference a call binds (LRM 13.5.2): the reference the path
// names, with a lease taken on each thing it reaches through that the program
// can let go of while the call runs -- the object a property lies in, an
// element of a queue or an associative array, a dynamic array's elements -- so
// each goes on existing until the call returns (LRM 8.29, 13.5.2). `hold`
// answers what each lease is read from: the lease itself where the binding is
// written in the call's full-expression, which then holds it to that
// full-expression's end, or a local holding it where the call runs after that
// full-expression has ended.
[[nodiscard]] auto PathBoundReference(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path, const HoldLease& hold) -> mir::ExprId;

// What the read form of an element step answers on `receiver`, whose
// dereference is the element -- where the array's own body says it lies, or
// a reference to it: what a block of steps yields where the element is reached
// after the block, the receiver outliving it.
[[nodiscard]] auto ElementReference(
    const mir::CompilationUnit& unit, mir::Builder block,
    const DescentStep& step, mir::ExprId receiver) -> mir::Expr;

// A reference to the part `step` reaches in what the reference `reference`
// names, formed as a reference to a part of a variable is (LRM 13.5.2): the
// part's storage, written through the whole's holder.
[[nodiscard]] auto LentStep(
    const mir::CompilationUnit& unit, mir::Builder block,
    const DescentStep& step, mir::ExprId reference) -> mir::ExprId;

// The part `step` reaches in what `receiver` names, taken for a read, at the
// part's type: the part itself where it is storage of its own -- a field, or
// what the reference an element's read form answers refers to -- and otherwise
// what the entry reading the part answers, bits of a packed value included.
[[nodiscard]] auto StepForRead(
    const mir::CompilationUnit& unit, mir::Builder block,
    const DescentStep& step, mir::ExprId receiver) -> mir::Expr;

// The value of that part.
[[nodiscard]] auto StepRead(
    const mir::CompilationUnit& unit, mir::Builder block,
    const DescentStep& step, mir::ExprId receiver) -> mir::Expr;

// The type a read of a part of `source_type` answers at, where the part is
// declared `part_type`. LRM 11.8.1: a part-select is unsigned regardless of the
// operands, and its state domain follows the value it selects from, so a member
// of a packed aggregate (LRM 7.2.1, selected as a part-select of the
// aggregate's vector) is produced at the member's width, unsigned, in the
// aggregate's state domain. The member's declared signedness and, for a
// 2-state member of a 4-state aggregate, its narrower state domain are reached
// by an explicit conversion of what was read. A part of a value that is not
// packed is read at its declared type.
[[nodiscard]] auto PartSelectNaturalType(
    const mir::CompilationUnit& unit, mir::TypeId source_type,
    mir::TypeId part_type) -> mir::TypeId;

// The checks a read along `path` owes before it is made, one for each step into
// a member of a tagged union, appended to `block`: for a construct that takes
// the steps itself after the checks, where it lies.
void AppendReadChecks(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path);

// The same checks a write along `path` owes before it lands.
void AppendWriteChecks(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path);

// The part the path names, as the place it lies in where it is one: what the
// owner holds, then each step as a read takes it, so nothing on the way to the
// part is read whole.
[[nodiscard]] auto PathAsPlace(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path) -> mir::ExprId;

// The same place as an expression not yet added, for a lowering that answers
// with the storage an expression names: everything on the way to the part is
// added to `block`, and the part itself is what comes back. A path whose owner
// is a place already built and that takes no step has no such expression.
[[nodiscard]] auto PathAsPlaceExpr(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path) -> mir::Expr;

// The path as an expression yielding the part's value, for a caller that reads
// it and writes nothing.
[[nodiscard]] auto PathValue(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path) -> mir::ExprId;

// The path's value at the type the part is declared with: a packed part is
// read at the type the read answers at and brought to its declared type.
[[nodiscard]] auto PathValueAsDeclared(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path) -> mir::ExprId;

// The place `place` names, with whatever is computed on the way to it evaluated
// here, once: a pointer or a handle the place is reached through is bound to a
// local of the enclosing body, and the place is formed over that, so it may
// stand at several places. A place is a name, or a field or a dereference over
// what it is reached through; a value a computation yields is no place and is
// refused.
[[nodiscard]] auto SettledPlace(
    const mir::CompilationUnit& unit, const WalkFrame& frame, mir::ExprId place)
    -> mir::ExprId;

// `owner` with whatever is computed on the way to it evaluated here, once: the
// way to a place, or the object a property belongs to.
[[nodiscard]] auto SettledOwner(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const PathOwner& owner) -> PathOwner;

// The same path with everything it computes evaluated here, once: the way to
// its owner and every operand of its steps. A path describes nodes that are
// evaluated wherever it is taken, so one taken at more than one place is
// settled first.
[[nodiscard]] auto Settled(
    const mir::CompilationUnit& unit, const WalkFrame& frame, AccessPath path)
    -> AccessPath;

// `target`, the target of a write, with what its steps compute up to its last
// step into a member of a tagged union evaluated here, once (LRM 11.4.1): the
// check of that member's tag and the write both name those steps, and the
// check stands where the write lands (LRM 11.9). A target owing no check is
// left as it is.
void SettleForTagChecks(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    AccessPath& target);

// A part a construct reads at several places: its owner and the descent to it,
// neither evaluating anything, and the block their nodes are named in. Every
// read of it reaches the same part.
struct SettledPath {
  const mir::Block* named_in = nullptr;
  PathOwner owner;
  Descent descent;
};

// `path` settled in the frame's block, for a construct that reads through it
// and writes nothing.
[[nodiscard]] auto SettledForRead(
    const mir::CompilationUnit& unit, const WalkFrame& frame, AccessPath path)
    -> SettledPath;

// `settled` as a path whose nodes are named in `to`. A node belongs to the
// block it was added to, so a block nested under the one a path was settled in
// -- a loop's body, a sequence of steps -- names the path's nodes afresh to
// read through it; they evaluate nothing, so the path named again reaches the
// same part.
[[nodiscard]] auto NamedIn(
    const mir::CompilationUnit& unit, const SettledPath& settled,
    mir::Builder to) -> AccessPath;

// Whether `path` reaches its part through a member of an untagged union, which
// is a view of the union's storage rather than storage of its own (LRM 7.3):
// a write below it lands on the storage's positions, found by arithmetic on
// the operands of the steps after the member.
[[nodiscard]] auto ReachesUnionMember(const AccessPath& path) -> bool;

// How many of `path`'s steps, from its owner, a reference a call binds may
// take: its steps to storage before the first into a member of a tagged union,
// which LRM 13.5.2 does not list among what may be passed by reference.
[[nodiscard]] auto LendableSteps(const AccessPath& path) -> std::size_t;

// Whether an operation may change the part `path` names where it lies: it
// takes no step within the value its storage holds -- a window of elements, a
// member of an untagged union -- each a view a write of positions changes
// (LRM 7.3, 7.4.6).
[[nodiscard]] auto ChangedInPlace(const AccessPath& path) -> bool;

// The storage of the untagged union `receiver` is, or names: the one component
// of the union (LRM 7.3).
[[nodiscard]] auto UnionStorage(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId receiver)
    -> mir::ExprId;

// The packed type of as many positions as a value of `part` has, in the state
// of the union storage `storage`: the bits of the storage a part lying in it
// takes.
[[nodiscard]] auto StorageBitsFor(
    const mir::CompilationUnit& unit, mir::TypeId storage, mir::TypeId part)
    -> mir::TypeId;

// An operand a construct reads and then writes: the place the write lands in,
// and the value it holds going in.
struct ReadThenWritten {
  AccessPath place;
  mir::ExprId incoming;
};

// `place` as an operand that is read now and written later, two accesses with
// the construct's own work between them (LRM 13.5 `inout`): the path is
// settled here, and the value going in is read through it at the type the
// part is declared with, so the source's one operand is evaluated once however
// far apart the read and the write stand.
[[nodiscard]] auto ReadThenWrite(
    const mir::CompilationUnit& unit, const WalkFrame& frame, AccessPath place)
    -> ReadThenWritten;

// `place` as the target of an assignment operator or an increment, one access
// that reads the part and writes it back (LRM 11.4.1, 11.4.2), begun only
// once whatever the operator applies has run: the part is reached as a
// write reaches it, so an entry it names is made before it is read (LRM
// 7.8.7), and what reached it is held for the rest of the evaluation `frame`
// lowers, whose end ends the access and is where a write it opened reports.
// The value going in is read where the part lies, and the write lands through
// what is held.
[[nodiscard]] auto ReadModifyWrite(
    const mir::CompilationUnit& unit, const WalkFrame& frame, AccessPath place)
    -> ReadThenWritten;

// Positions in a row within a value, in the position type: where they start
// and how many there are. They are bits of a packed value, counted from its
// least significant bit, or elements of an array, counted from its first.
struct PositionRun {
  mir::ExprId first;
  std::uint64_t count = 0;
};

// Positions of a value in a row, numbered as a net and a procedural continuous
// assignment number them (LRM 6.6.7, 10.6.2): the first, a machine integer
// because a step's position may be a value a construction supplies, and how
// many there are; and of those the run the value actually has, which is all of
// them but where a select's position names a part that is not there -- an
// index naming no element names none (LRM 7.4.5), and bits partly outside
// what they select within name only those inside (LRM 11.5.1).
struct PositionsOfPart {
  mir::ExprId first;
  std::uint64_t count = 0;
  mir::ExprId reached_first;
  mir::ExprId reached_count;
};

// What a path may reach that lies at no position of a fixed numbering: a part
// of a value of a dynamic type, whose size the program changes, and a member
// of a tagged union, which only the whole value's tag decides is there (LRM
// 7.3.2).
enum class UnnumberedPart : std::uint8_t {
  kOfDynamicValue,
  kTaggedMember,
};

// How far one step moves the first position of what it reaches, counted in the
// positions of the part `within` it is taken on, which that part's type
// numbers part by part (LRM 6.7.1); and, where the step's position is one the
// program computes, whether it names a part at all -- an index naming no
// element names none (LRM 7.4.5), and neither does a position with an unknown
// bit (LRM 11.5.1). Each is built once, for one place to read it.
struct StepPosition {
  mir::ExprId offset;
  std::optional<mir::ExprId> names_a_part;
};

// Where `step`, taken on a part of type `within`, moves the first position,
// built in `block`, or why it lies at no position of a fixed numbering. A
// position it selects by is read more than once, so it is a settled one.
[[nodiscard]] auto PositionOfStep(
    const mir::CompilationUnit& unit, mir::Builder block, mir::TypeId within,
    const DescentStep& step) -> std::expected<StepPosition, UnnumberedPart>;

// The positions of its owner a path names. A value's type numbers its
// positions part by part, the first part's first, so each step moves the first
// position on by what lies before the part it reaches -- the elements before
// it, the members before it, the bits below it -- and the part it ends on holds
// as many as its type has. Each select's position is read more than once, so
// `path` is one that was settled where it was named.
[[nodiscard]] auto PositionsNamedBy(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const AccessPath& path) -> std::expected<PositionsOfPart, UnnumberedPart>;

// The positions a path names within the value its storage holds,
// numbered as `PositionsNamedBy` numbers its owner's: the part its steps
// within that value reach.
[[nodiscard]] auto PositionsWithinStorage(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const AccessPath& path) -> std::expected<PositionsOfPart, UnnumberedPart>;

// The same of a path into a net, every part of which a net's type numbers.
[[nodiscard]] auto PositionsWithinNet(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const AccessPath& path) -> PositionsOfPart;

// Which part of its owner a path names, as a wait or a report is told of it,
// the form `hir::WatchedPart` takes once its select is lowered. A part of an
// unpacked value is named by the steps that reach it: an element or a
// character of a string by its ordinal and a component by its index (LRM 7.4,
// 6.16, 7.2). Where the path goes on into a packed value, the part is bits of
// the value those steps reach; where it ends in a window of elements (LRM
// 7.4.6), it is those elements of the array they reach.
struct WatchedPart {
  // One machine integer for each step to an element, a character or a
  // component, in order.
  std::vector<mir::ExprId> steps;
  // The bits or the elements named within the value the steps reach, none
  // where the part is the whole of it.
  std::optional<PositionRun> run;
  // Whether it is a larger part than the path names: where the path goes on
  // in a way no step stands for, as by an associative index, it is the last
  // part the steps name, which holds the path's part and more.
  bool inexact = false;
  // Whether a write reaching the part says whether the part changed. It does
  // where every step selects a part its value's type states -- an element of a
  // fixed-size array, a component of a struct, bits of a packed value -- and
  // the part is the one the path names; a write inside a value whose parts
  // move or are not stated (a queue, a dynamic or an associative array, a
  // string, a union) says only that the whole of that value may have changed,
  // so a wait whose event is a change in the part's value compares it itself.
  bool change_told = true;
};

// The part `path` names as a wait watches it. Its steps to storage are named
// by the number each has in the path a wait watches, and the steps within the
// value that storage holds by the positions they reach; the two differ from
// the path's own halves only where a wait's path does -- an entry of an
// associative array, which no such path names, and a character of a string,
// which one does.
[[nodiscard]] auto WatchedPartOf(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path) -> WatchedPart;

// The number one step of a path is named by in the path a wait watches, none
// where the step selects a part no such path names -- an entry of an
// associative array, a member of an untagged union, bits of a packed value --
// where that path stops.
[[nodiscard]] auto WatchedStepOf(
    const mir::CompilationUnit& unit, mir::Builder block,
    const DescentStep& step) -> std::optional<mir::ExprId>;

// Whether a write to the part `path` names lands on bits of a character of a
// string, and so reads the character before putting it back.
[[nodiscard]] auto WritesBitsOfACharacter(const AccessPath& path) -> bool;

// Builds `lhs = rhs` against the part `path` names, as an ordinary MIR node
// with nothing left to decide that yields nothing: replacing the whole of what
// a capability wrapper holds acts on the wrapper, a call taking the wrapper as
// its destination; a write through a character of a string is the string's
// own put; a window of elements is written by its container's own window write,
// taken on the place the array lies in or on its designation within a write;
// every other write, bits of a value included, is a store into the place the
// path designates.
[[nodiscard]] auto BuildStoreExpr(
    const mir::CompilationUnit& unit, mir::Builder block,
    const AccessPath& path, mir::ExprId rhs_id) -> mir::Expr;

}  // namespace lyra::lowering::hir_to_mir
