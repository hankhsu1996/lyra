#pragma once

#include <cstddef>
#include <cstdint>
#include <functional>
#include <map>
#include <optional>
#include <span>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/runtime/constraint_cycle.hpp"
#include "lyra/runtime/constraint_problem.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/object_change.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/randomization.hpp"
#include "lyra/runtime/randomize_descriptions.hpp"
#include "lyra/runtime/randomize_text.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/run_work.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/support/random_qualifier.hpp"
#include "lyra/value/enumeration.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/object_ref.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::runtime {

class RuntimeEffects;

// What a part of a random variable takes from the parts around it, as its
// type's code walks it: the path its owner keeps its mode and its cycle under,
// how it is declared random, which an array passes to its elements and a
// structure decides member by member (LRM 18.4), the members of the
// enumeration it is where it is one, the innermost array around it whose size
// the program chooses, and whether it lies within a part the call lists (LRM
// 18.11).
struct DeclaredPart {
  RandomVariablePath path;
  support::RandomQualifier qualifier = support::RandomQualifier::kNone;
  const value::Enumeration* members = nullptr;
  std::optional<std::int64_t> within;
  bool listed = false;
};

// A declaring walk declares each value it reaches, chosen where the call
// chooses it (LRM 18.4, 18.8, 18.11), cyclically where it is declared `randc`;
// of an integral variable whose bits the call names, only those bits.
struct DeclaringWalk {
  std::optional<value::BitPositions> chosen_bits;
};
// A nesting walk joins the object each handle it reaches names, where the
// call chooses the handle (LRM 18.4, 18.11).
struct NestingWalk {};
// A mode walk reaches one part and chooses nothing: the part a `rand_mode()`
// call names, to switch its mode or answer it (LRM 18.8), or one a call lists
// (LRM 18.11).
struct ModeWalk {};
// What a walk of a random variable is for (LRM 18.4, 18.8, 18.11).
using WalkPurpose = std::variant<DeclaringWalk, NestingWalk, ModeWalk>;

// One part of a walk: what it takes from the parts around it, and, once it is
// an array, the array around its elements whose size the program chooses.
struct WalkedPart {
  DeclaredPart part;
  std::optional<std::int64_t> elements_within;
};

// The walk in progress: what it is for, the whole variable it began on, the
// owner that keeps the mode of every part of it, and the parts it is inside.
struct RandomWalk {
  WalkPurpose purpose;
  ErasedReference whole;
  RandomizationModes* modes = nullptr;
  std::vector<WalkedPart> parts;
};

// One call of `randomize()` (LRM 18.6.1, 18.12). Code the compiler generated
// describes by calls what the call asks -- each variable the constraints read,
// each operation over them, each constraint -- and then asks for an answer and
// lands it, as a program using a constraint library would.
//
// What the call asks follows from what it is told and from the values the
// program holds, and is kept by the run for every call that asks the same. The
// call itself owns what is only its own: which storage each variable told is,
// the generator it draws from, the cycles its `randc` variables run through,
// and what it wrote and must put back.
//
// Every value of the description is named by a number, the place it was told
// at. A variable is named by a reference to its storage, so two names of one
// storage are one variable. Whether it is chosen or held at what it holds is
// the call's to say: for the variables of the object the call is made on, or of
// the scope `std::randomize()` is called in, by the variables the call lists
// (LRM 18.11, 18.12), and otherwise by how the variable is declared and whether
// its mode is on (LRM 18.8), which is all the call asks of every other object
// it reaches. Constraints are two-state (LRM 18.3), so an unknown bit a
// variable holds reads as zero.
//
// A call is answered in steps, the description stated again after each: an
// array is grown to the largest size its constraints allow (LRM 18.4), or
// values the rest waits for are chosen and held (LRM 18.5.7.1, 18.5.11), or an
// answer whose size passes what an array holds holds what it drew while the
// array is grown to it and its new elements are chosen. A step holds what the
// rest waits for, so no later one draws it again, but for what only an order
// put before that, which is opened again where a later statement finds no
// answer beside it (LRM 18.5.9). The call fails at the first error the last
// statement meets, reported, or where a step finds no answer with nothing left
// to open again. What a step writes is put back where the call finds no answer,
// which leaves every variable as it was (LRM 18.6.3).
class RandomizeCall final : public GcObject {
 public:
  // A call made in `runtime` drawing from `generator`, of `randomize()` on
  // `object`, or of `std::randomize()` where it holds none. Where `listed` is
  // set, the variables the call lists are the ones it chooses of that object or
  // that scope, and it chooses no other of them. `at` is where the design wrote
  // the call.
  RandomizeCall(
      RuntimeEffects& runtime, DrawRng& generator, value::ObjectRef object,
      bool listed, base::SourceLocation at);
  // What a `rand_mode()` written at `at` walks to the random variable it names
  // with, which draws nothing (LRM 18.8).
  RandomizeCall(
      RuntimeEffects& runtime, DrawRng& generator, base::SourceLocation at);
  RandomizeCall(const RandomizeCall&) = delete;
  auto operator=(const RandomizeCall&) -> RandomizeCall& = delete;
  RandomizeCall(RandomizeCall&&) = delete;
  auto operator=(RandomizeCall&&) -> RandomizeCall& = delete;
  ~RandomizeCall();

  // The definition every object of this class is created with.
  static const abi::ObjectDefinition kDefinition;

  // Where the design wrote the call, which is where whatever goes wrong while
  // it is stated and solved is reported. A call is several entries of the
  // library, so it is kept past the entry that began the call, and what goes on
  // to fail binds it.
  [[nodiscard]] auto WrittenAt() const -> base::SourceLocation {
    return written_at_;
  }

  // The variable `lent` names is of an enumerated type, or is an array of
  // one, declaring `members`: what it takes where the call chooses it, and
  // what a `randc` one runs through (LRM 18.4.2, 18.5). Stated before it is
  // declared or listed, and answered by the storage the reference names.
  void Members(const ErasedReference& lent, const value::Enumeration& members);
  [[nodiscard]] auto MembersOf(const ErasedReference& lent) const
      -> const value::Enumeration*;

  // The part `part` is one the call lists of the object or the scope it is
  // made on (LRM 18.11, 18.12), stated before any walk reaches it, so every
  // part within it is chosen whichever walk reaches it first. Whether the
  // call lists the part the owner `owner` names by `path`, itself.
  void ListPart(const RandomPart& part);
  [[nodiscard]] auto ListsPart(
      const RandomizationModes* owner, const RandomVariablePath& path) const
      -> bool;
  // Once every variable the call lists is declared, and before any constraint
  // reads one, each bit of one the call names only some bits of, and did not
  // choose, holds what it holds now (LRM 18.3: as two-state), a constant to
  // whatever reads it.
  void HoldWhatIsNotChosen();

  // The storage `lent` names, the part `part`, holding `value` now, of the
  // integral type `type`, which the call chooses where `chosen` is set;
  // `cycle` is the order a `randc` variable runs through, which its owner
  // keeps; `members`, where the variable's type is an enumeration, the
  // members it declares. Every random variable is declared before any
  // constraint names one, so a constraint never reads one as the value it
  // holds. Where the call names bits of it, only `chosen_bits` of it are
  // chosen, the rest held as they are (LRM 18.11); storage declared already
  // is chosen as each declaration choosing it says. `within` is the array the
  // storage is an element of, where it is an element of one declared as an
  // array is below.
  void Declare(
      const ErasedReference& lent, const RandomPart& part, const void* value,
      const value::ValueType& type, bool chosen, ConstraintCycle* cycle,
      const value::Enumeration* members,
      std::optional<std::int64_t> within = std::nullopt,
      std::optional<value::BitPositions> chosen_bits = std::nullopt);
  // Whether the call chooses a part declared random as `declared` says, its
  // mode `enabled`: a part of the object the call is made on, or of the scope
  // `std::randomize()` is called in, where it lies within a part the call
  // lists, as `listed` says, if the call lists any (LRM 18.11, 18.12); and
  // any other part as its declaration and its mode say (LRM 18.8). A step may
  // hold it all the same.
  [[nodiscard]] auto Chosen(
      support::RandomQualifier declared, bool enabled, bool listed) const
      -> bool;

  // A dynamic array or a queue declared random (LRM 18.4), the part `part`,
  // answered as which array it is; its elements are declared after it, within
  // it. Its size is chosen where the call chooses the array, as `chosen`
  // says, and a constraint names it. `within` is the array it is an element
  // of, where it lies in one whose size the program chooses.
  [[nodiscard]] auto DeclareArray(
      const ErasedReference& whole, const RandomPart& part, ArrayResizer resize,
      bool chosen, std::optional<std::int64_t> within) -> std::int64_t;
  // The term for the size of the array the storage `whole` names, holding
  // `count` elements now: a variable where the call may choose it, and the
  // size it has otherwise. A size is chosen only where some constraint reads
  // it, so its variable is made here.
  [[nodiscard]] auto ArraySize(const ErasedReference& whole, std::size_t count)
      -> std::int64_t;
  // Whether the size of the array the storage `array` names is a variable of
  // this statement, so what the array holds now is not what the answer gives
  // it: an element is read where the size holds its position, and a position
  // past what it holds now reads a value nothing constrains (LRM 18.4). A
  // size found open only once something read the array as closed has the
  // description stated again, the size open from its start.
  [[nodiscard]] auto SizeOpen(const ErasedReference& array) -> bool;
  // One bit: whether the size the answer gives the array `array` names holds
  // `position`, one the array holds now -- true where the size is closed.
  [[nodiscard]] auto Holds(const ErasedReference& array, std::int64_t position)
      -> std::int64_t;
  // One bit: whether the size the answer gives the array `array` names passes
  // what the array holds now, past which a position reads a value nothing
  // constrains until the array is grown -- false where the size is closed.
  [[nodiscard]] auto PastStorage(const ErasedReference& array) -> std::int64_t;
  // A value as wide as `like` that no variable is and no answer draws: what a
  // position past the array's storage reads, and what a reduction over an
  // array whose size is open gives, until a later statement knows it.
  [[nodiscard]] auto Unknown(std::int64_t like) -> std::int64_t;
  // A `foreach` or a reduction over the array `array` names, whose size is
  // open, is stated once that size is chosen and held (LRM 18.5.7.1).
  void Iterate(const ErasedReference& array);
  // The array the storage `array` names is walked as a part of a random
  // variable, its elements chosen where `chosen` is set; whether the call
  // chooses its elements decides what reading one it does not hold is (LRM
  // 18.5.12).
  void DeclareElementsOf(const ErasedReference& array, bool chosen);
  // The constraints stated between these two are within a `foreach` over the
  // array `array` names.
  void EnterIteration(const ErasedReference& array);
  void LeaveIteration();
  // The constraints stated between these two are of the answers that give
  // `term` the value of `value`, a term reading nothing the call chooses, so
  // a comparison of `term` among them is one of that value. What such a
  // constraint reads at a position no such answer takes is then none of what it
  // evaluates (LRM 18.5.12).
  void EnterAssumption(std::int64_t term, std::int64_t value);
  void LeaveAssumption();
  // Whether reading an element the array `array` names does not hold is an
  // evaluation error (LRM 18.5.12): where the call chooses its elements,
  // unless the call chooses its size too, past which an element reads as its
  // type's default, as at a position the call chooses -- except within a
  // `foreach` over the array, where the size is a state variable (LRM
  // 18.5.7.1).
  [[nodiscard]] auto PastEndFails(const ErasedReference& array) const -> bool;
  // A value the program computes from random variables where a constraint is
  // evaluated -- the answer of a function the program declares, or a handle
  // through which a constraint names a variable -- is begun, and each term it
  // is computed from is named to it: it reads the random variables the term
  // does, the size of an array whose elements the term reads where that is
  // open, and, where the term reads another such value not known yet, what that
  // one waits for. Such a function is called before constraints are solved, its
  // answer a state variable (LRM 18.5.11): the variables a computation reads
  // are chosen and held first, and it is ready once they are. Until then
  // nothing that follows from its value is stated, and where a constraint reads
  // it, an unknown value `width` bits wide stands for it, each other random
  // variable of that constraint ordered after them.
  [[nodiscard]] auto Computation() -> std::int64_t;
  void ComputationReads(std::int64_t computation, std::int64_t term);
  [[nodiscard]] auto ComputationReady(std::int64_t computation) -> bool;
  [[nodiscard]] auto ComputationUnknown(
      std::int64_t computation, std::int64_t width) -> std::int64_t;
  // Whether `term` has a value that reads none not known yet.
  [[nodiscard]] auto Known(std::int64_t term) -> bool;
  // What a name gives where which part it names follows from `why`, a term
  // that is not known: the error `why` is, or, where it waits for a value, an
  // unknown one `width` bits wide waiting for the same. Until then the name may
  // turn out to be any random variable's.
  [[nodiscard]] auto UnnamedPart(std::int64_t why, std::int64_t width)
      -> std::int64_t;
  // Ends a statement of the description: whether the call takes a step and
  // states the description again, or has its answer, or has failed. The
  // answer, where there is one, is drawn and kept for landing.
  [[nodiscard]] auto NextStep() -> bool;
  [[nodiscard]] auto Failed() const -> bool {
    return failed_;
  }
  // Puts back what the steps changed, for a call that fails (LRM 18.6.3), but
  // for how far the cycles of `randc` variables have run.
  void Abandon();
  // Writes the drawn answer into every chosen variable, each as an assignment
  // to it is written (LRM 18.6.1).
  void Commit();
  // The term for the storage `lent` names, holding `value` now: the variable
  // declared there, or, where none was, a variable not declared random (LRM
  // 18.3).
  [[nodiscard]] auto Named(
      const ErasedReference& lent, const void* value,
      const value::ValueType& type) -> std::int64_t;
  // The term for a value the description reads and does not choose.
  [[nodiscard]] auto Constant(const void* value, const value::ValueType& type)
      -> std::int64_t;
  // A term with no value: a member or a method reached through a handle that
  // is null, a component reached through a virtual interface that is null, an
  // element of an array the call chooses the elements of that the array does
  // not hold, or a member of a tagged union its tag does not name (LRM 11.9),
  // each an evaluation error at `at` (LRM 18.5.12).
  [[nodiscard]] auto NoObject(base::SourceLocation at) -> std::int64_t;
  [[nodiscard]] auto NoInterface(base::SourceLocation at) -> std::int64_t;
  [[nodiscard]] auto NoElement(base::SourceLocation at) -> std::int64_t;
  [[nodiscard]] auto WrongTag(base::SourceLocation at) -> std::int64_t;

  // Operations over terms (LRM 11.4), each as wide as its operands, which the
  // description has brought to one width; a comparison and a logical
  // operation answer one bit.
  [[nodiscard]] auto Negate(std::int64_t a) -> std::int64_t;
  [[nodiscard]] auto BitwiseNot(std::int64_t a) -> std::int64_t;
  [[nodiscard]] auto ReduceAnd(std::int64_t a) -> std::int64_t;
  [[nodiscard]] auto ReduceOr(std::int64_t a) -> std::int64_t;
  [[nodiscard]] auto ReduceXor(std::int64_t a) -> std::int64_t;
  [[nodiscard]] auto LogicalNot(std::int64_t a) -> std::int64_t;
  // How many bits of `a` are ones (LRM 20.9), and the ceiling of the base 2
  // logarithm of `a` read as unsigned, 0 for 0 (LRM 20.8.1), each an `int`.
  [[nodiscard]] auto CountOnes(std::int64_t a) -> std::int64_t;
  [[nodiscard]] auto CeilingLog2(std::int64_t a) -> std::int64_t;
  [[nodiscard]] auto Add(std::int64_t a, std::int64_t b) -> std::int64_t;
  [[nodiscard]] auto Subtract(std::int64_t a, std::int64_t b) -> std::int64_t;
  [[nodiscard]] auto Multiply(std::int64_t a, std::int64_t b) -> std::int64_t;
  [[nodiscard]] auto Divide(std::int64_t a, std::int64_t b, bool is_signed)
      -> std::int64_t;
  [[nodiscard]] auto Remainder(std::int64_t a, std::int64_t b, bool is_signed)
      -> std::int64_t;
  [[nodiscard]] auto BitwiseAnd(std::int64_t a, std::int64_t b) -> std::int64_t;
  [[nodiscard]] auto BitwiseOr(std::int64_t a, std::int64_t b) -> std::int64_t;
  [[nodiscard]] auto BitwiseXor(std::int64_t a, std::int64_t b) -> std::int64_t;
  [[nodiscard]] auto ShiftLeft(std::int64_t a, std::int64_t amount)
      -> std::int64_t;
  [[nodiscard]] auto ShiftRight(
      std::int64_t a, std::int64_t amount, bool arithmetic) -> std::int64_t;
  [[nodiscard]] auto Equal(std::int64_t a, std::int64_t b) -> std::int64_t;
  [[nodiscard]] auto Less(std::int64_t a, std::int64_t b, bool is_signed)
      -> std::int64_t;
  [[nodiscard]] auto LogicalAnd(std::int64_t a, std::int64_t b) -> std::int64_t;
  [[nodiscard]] auto LogicalOr(std::int64_t a, std::int64_t b) -> std::int64_t;
  // `high`'s bits above `low`'s, as a concatenation writes them (LRM 11.4.12).
  [[nodiscard]] auto Concatenate(std::int64_t high, std::int64_t low)
      -> std::int64_t;
  [[nodiscard]] auto Select(
      std::int64_t condition, std::int64_t then_term, std::int64_t else_term)
      -> std::int64_t;
  // Whether `of` is one of some values (LRM 11.4.13), answered as which
  // membership it is; the values follow, each as wide as `of` and one of them
  // where `present` holds, and once they are all named, the bit saying whether
  // it is one. However many of them are numbers, that they are is one term.
  [[nodiscard]] auto Membership(std::int64_t of) -> std::int64_t;
  void MembershipValue(
      std::int64_t membership, std::int64_t value, std::int64_t present);
  [[nodiscard]] auto MembershipHolds(std::int64_t membership) -> std::int64_t;
  // A term at another width, extended by its sign or by zeros where wider.
  [[nodiscard]] auto Resize(
      std::int64_t a, std::int64_t width, bool sign_extend) -> std::int64_t;
  // `width` bits of a term from the bit the term `position` gives, a 64-bit
  // signed number, up; a bit outside the term reads as zero (LRM 11.5.1, in two
  // states). At a held position it is those bits alone, so it is held where
  // they are.
  [[nodiscard]] auto Slice(
      std::int64_t a, std::int64_t position, std::int64_t width)
      -> std::int64_t;
  // A term's bits cut into blocks of `block` from bit 0 up, the last short
  // where the width is no multiple of it, and the blocks put in reverse order,
  // each keeping its bits: the stream `{<<block{a}}` makes. A slice size of
  // zero or below is an error (LRM 11.4.14.2), so `block` is at least 1.
  [[nodiscard]] auto ReverseBlocks(std::int64_t a, std::int64_t block)
      -> std::int64_t;

  // Whether the text of `term` reads what the call chooses (LRM 18.5.12), and
  // the value of a term that reads none, its bits above 64 dropped. A select at
  // a position such a term gives names the one part at that value, and one at a
  // position the call chooses stands for whichever part the answer reaches; so
  // does one at a position with no value, where each part is then that
  // position's outcome.
  [[nodiscard]] auto Chooses(std::int64_t term) -> bool;
  [[nodiscard]] auto HeldValue(std::int64_t term) -> std::int64_t;

  // A primary, answered as which one it is: the `count` bits from bit `first`
  // of the storage `storage` names, lying in the variable `declared` names;
  // the size of the array `array` names, or each element it holds; every part
  // of the variable `declared` names; or no part. Naming a part chooses
  // nothing of it: what the call chooses is what the variables' declarations
  // and the constraints say.
  [[nodiscard]] auto PrimaryBits(
      std::int64_t first, std::int64_t count, const ErasedReference& declared,
      const ErasedReference& storage) -> std::int64_t;
  [[nodiscard]] auto PrimarySize(
      const ErasedReference& declared, const ErasedReference& array)
      -> std::int64_t;
  [[nodiscard]] auto PrimaryElements(
      const ErasedReference& declared, const ErasedReference& array)
      -> std::int64_t;
  [[nodiscard]] auto PrimaryEveryPart(const ErasedReference& declared)
      -> std::int64_t;
  [[nodiscard]] auto PrimaryNoPart() -> std::int64_t;
  // The primary reached at `position`, a term the call chooses, so that which
  // part it is is not settled until the answer is; and `part`, one a position
  // reaches, which the primary `placed` may turn out to be.
  [[nodiscard]] auto PrimaryPlacedBy(std::int64_t position) -> std::int64_t;
  void PrimaryMayBe(std::int64_t placed, std::int64_t part);

  // Whether the constraints under the guard `guard` are stated (LRM 18.5.12):
  // not where it is false, nor where it has no value, which fails the call;
  // where it reads a random variable they hold where it does.
  [[nodiscard]] auto Admits(std::int64_t guard) -> bool;
  // Whether the description holds `term` at the truth `truth`, a value the
  // call does not choose (LRM 18.5.12).
  [[nodiscard]] auto HeldAs(std::int64_t term, bool truth) -> bool;
  // Whether the condition `condition` leaves out what it selects where it
  // holds `truth`: where the description holds it at the other truth, or
  // where it has no value, which selects nothing (LRM 11.4.11, 18.5.12).
  [[nodiscard]] auto Unselected(std::int64_t condition, bool truth) -> bool;
  // A constraint every answer meets (LRM 18.5), and one an answer meets where
  // it can (LRM 18.5.13); each holds where its term is nonzero, and is not
  // stated where the term has no value. A soft one names the primaries `named`
  // directly in its own text, apart from any condition it is under.
  void Require(std::int64_t condition);
  void Prefer(std::int64_t condition, std::span<const std::int64_t> named);
  // Drops every soft constraint stated so far, a soft distribution included,
  // whose own text names a part the primary `target` names (LRM 18.5.13.2),
  // wherever `guard` holds.
  void DisableSoft(std::int64_t target, std::int64_t guard);
  // The bits the primary `before` names are chosen before those `after`
  // names (LRM 18.5.9).
  void SolveBefore(std::int64_t before, std::int64_t after);

  // A distribution of the value of `subject` (LRM 18.5.3), whose ranges compare
  // as `is_signed` says, answered as which distribution it is; its items
  // follow, and it is required or preferred once they are all named.
  [[nodiscard]] auto Distribution(std::int64_t subject, bool is_signed)
      -> std::int64_t;
  // An item of the distribution `distribution`: the values from `low` to
  // `high`, weighing `weight` each where `per_value` is set (`:=`) and
  // `weight` together otherwise (`:/`).
  void DistributionItem(
      std::int64_t distribution, std::int64_t low, std::int64_t high,
      std::int64_t weight, bool per_value);
  // `default :/ weight`: every value no item names, weighing `weight`
  // together.
  void DistributionDefault(std::int64_t distribution, std::int64_t weight);
  // Where `guard` holds, the subject is a value something of nonzero weight
  // names, in every answer or, preferred, in one that can meet it (LRM
  // 18.5.13); and which item's values it takes is picked by weight among those
  // the constraints leave some value of, every value of the item they allow
  // being equally likely. Its bounds, weights and guard may read what the call
  // chooses. A preferred one's own text names the primaries `named`.
  void DistributionRequire(std::int64_t distribution, std::int64_t guard);
  void DistributionPrefer(
      std::int64_t distribution, std::int64_t guard,
      std::span<const std::int64_t> named);

  // A set of values that differ pairwise (LRM 18.5.4), answered as which set
  // it is; its members follow, each a member where `present` holds -- an
  // element of an array whose size is open, where the size holds it -- and
  // it is required, where `guard` holds, once they are all named.
  [[nodiscard]] auto UniqueSet() -> std::int64_t;
  void UniqueMember(std::int64_t set, std::int64_t term, std::int64_t present);
  void UniqueRequire(std::int64_t set, std::int64_t guard);

  // The object a class's `randomize()` was called on, none for
  // `std::randomize()`, and every other object the call has joined, each once
  // (LRM 18.4, 18.6.2, 18.11).
  [[nodiscard]] auto Object() const -> const value::ObjectRef& {
    return object_;
  }
  [[nodiscard]] auto Nested() const -> const std::vector<value::ObjectRef>& {
    return nested_;
  }
  // While one lives, the random variables and handles stated are those of the
  // object `object` rather than of the object the call is made on: the
  // objects a handle names are ones it reaches, and its variables are chosen
  // by their own declarations and modes, whatever the call lists (LRM 18.11).
  // Without one, they are the calling object's, or the scope's of
  // `std::randomize()`, the call's list included.
  class StatingScope {
   public:
    StatingScope(RandomizeCall& call, const value::ObjectRef& object)
        : call_(&call), before_(call.stating_) {
      call.stating_ = ObjectRootOf(object);
    }
    StatingScope(const StatingScope&) = delete;
    auto operator=(const StatingScope&) -> StatingScope& = delete;
    StatingScope(StatingScope&&) = delete;
    auto operator=(StatingScope&&) -> StatingScope& = delete;
    ~StatingScope() {
      call_->stating_ = before_;
    }

   private:
    RandomizeCall* call_;
    GcObject* before_;
  };
  // `nested` is named by a handle of the object whose code is stated, and
  // joins the call's objects unless it is one already.
  void AddNested(const value::ObjectRef& nested);
  // How many of the call's other objects have run `pre_randomize()`, which
  // each runs once, before the objects its handles reach are asked for, however
  // many statements the call makes (LRM 18.6.2).
  [[nodiscard]] auto PreRandomized() const -> std::size_t {
    return pre_randomized_;
  }
  void MarkPreRandomized() {
    ++pre_randomized_;
  }
  // The array of handles the storage `array` names, the part `part`, chosen
  // where `chosen` is set, lying within the array `within` where it lies
  // within one, walked to join the objects its elements name (LRM 18.4),
  // answered as which array it is: where the call may choose its size, the
  // objects join once the size is chosen and held, since which objects join
  // is settled before any constraint of theirs is solved (LRM 18.6.2). It is
  // walked so before it is declared.
  [[nodiscard]] auto JoinsElementsOf(
      const ErasedReference& array, const RandomPart& part, ArrayResizer resize,
      bool chosen, std::optional<std::int64_t> within) -> std::int64_t;
  // Whether the objects named by elements lying within the array `array` join
  // once the size of it, or of an array around it, is held, rather than now.
  [[nodiscard]] auto JoinsLater(std::int64_t array) const -> bool;
  // Whether the call lists what it chooses of the object or scope it is made
  // on (LRM 18.11, 18.12).
  [[nodiscard]] auto Lists() const -> bool {
    return listed_.has_value();
  }
  // The call's objects in the order their constraints are stated, the lowest
  // ranked first, since one stated later outranks one stated earlier: below
  // each object, the objects its handles reach, those of a later handle
  // ranked higher, and an object two handles reach ranked with the higher
  // (LRM 18.5.13.1).
  [[nodiscard]] auto ConstrainingOrder() const -> std::vector<GcObject*>;
  // The walk of a random variable its type's code is making.
  [[nodiscard]] auto Walk() -> RandomWalk& {
    return walk_;
  }

 private:
  // An integral random variable told at `place`.
  struct Variable {
    Place place;
    ErasedReference lent;
    const value::ValueType* type = nullptr;
    RandomPart part;
    // None where the call does not choose it.
    ConstraintCycle* cycle = nullptr;
    bool chosen = false;
    // The array it is an element of, where the program chooses that one's size.
    std::optional<std::size_t> within;
  };
  // An array whose size the program chooses, told at `place`. A read of it as
  // closed, before its size was found open in this statement, has the
  // description stated again.
  struct RandomArray {
    Place place;
    ErasedReference whole;
    RandomPart part;
    ArrayResizer resize;
    // Whether the call may choose its size.
    bool open = false;
    // The array it lies within, where it lies within one whose size the
    // program chooses.
    std::optional<std::size_t> within;
    // Where its size was told, once a constraint read it.
    std::optional<Place> size;
    bool read_closed = false;
    // Whether the objects its elements name wait for its size to join.
    bool joins_later = false;
  };

  // The values the program holds, as inputs of what is told: `type`'s value at
  // `value`, an unknown bit read as zero.
  template <class T>
  auto TellHolding(
      const T& told, const void* value, const value::ValueType& type) -> Place;
  [[nodiscard]] auto Ask(Question question, std::int64_t of) -> std::int64_t;
  [[nodiscard]] auto Unary(StatedUnary op, std::int64_t a) -> std::int64_t;
  [[nodiscard]] auto Binary(BinaryOperator op, std::int64_t a, std::int64_t b)
      -> std::int64_t;
  [[nodiscard]] auto TellArray(
      const ErasedReference& whole, const RandomPart& part, ArrayResizer resize,
      bool chosen, std::optional<std::int64_t> within, bool joins)
      -> std::int64_t;
  // The size of `array`, which is open, told where nothing has read it yet.
  auto SizeOf(RandomArray& array) -> Place;
  // The place standing for storage a primary names: of the variable the source
  // declares, of the integral storage it reaches, and of the array it reaches,
  // which are told apart, since the same storage may be each.
  [[nodiscard]] auto DeclaredAt(const ErasedReference& declared) -> Place;
  [[nodiscard]] auto StorageAt(const ErasedReference& storage) -> Place;
  [[nodiscard]] auto ArrayAt(const ErasedReference& array) -> Place;

  // The variable told at `place`, and the array told there, where one was: an
  // answer names a size it chose by the place of its array.
  [[nodiscard]] auto VariableToldAt(Place place) const -> const Variable&;
  [[nodiscard]] auto ArrayToldAt(Place place) const
      -> std::optional<std::size_t>;

  // Forgets the statement, to make the next.
  void Restart();
  // What this statement comes to, drawing where something is left to draw.
  [[nodiscard]] auto Outcome() -> StatementOutcome;
  // Begins again the cycle of each `randc` variable whose constraints are not
  // the last call's (LRM 18.4.2), and the cycle of each this statement chooses.
  [[nodiscard]] auto CyclesOf(const PreparedStatement& prepared)
      -> CyclesByPlace;
  // Opens again what was drawn ahead of what a step waited for, and whether
  // there was any.
  [[nodiscard]] auto ReopenDrawnAhead() -> bool;
  void Fail(const EvaluationError& error);

  // Writes the bits drawn of each variable, in the order they were declared,
  // each variable as one assignment to it is written.
  void Write(std::span<const ChosenBits> drawn);
  // The count drawn for each array whose size is among `drawn`.
  [[nodiscard]] auto CountsOf(std::span<const ChosenBits> drawn) const
      -> std::vector<std::pair<std::size_t, std::uint64_t>>;
  // Writes what a step drew and holds it, so that it can be put back.
  void Hold(const ChosenValues& drawn);
  // Keeps how to put back the outermost array around the array `array`.
  void SnapshotOutermost(std::size_t array);
  void ResizeArrays(std::vector<std::pair<std::size_t, std::uint64_t>> counts);

  // What a counting run keeps of the call, which lasts as long as the call
  // does: made before everything else the call holds and ended after it, so
  // that making and ending them is the call's work too. None for a
  // `rand_mode()`, which is no call of `randomize()`.
  std::optional<RandomizeCallUnderWay> under_way_;
  // The run the call is made in, to which its warnings are reported.
  RuntimeEffects* runtime_;
  CallDraws draws_;
  base::SourceLocation written_at_;
  value::ObjectRef object_;
  std::vector<value::ObjectRef> nested_;
  // The objects each of the call's objects reaches by its handles, the
  // highest ranked last (LRM 18.5.13.1); those `std::randomize()` reaches,
  // which is no object, are kept under none.
  std::unordered_map<GcObject*, std::vector<GcObject*>> reaches_;
  // The object whose random variables and handles are being stated.
  GcObject* stating_ = nullptr;
  // The parts the call lists of the calling object or scope, where it lists
  // any: one for each variable it names, few enough to be looked through one
  // by one.
  std::optional<std::vector<RandomPart>> listed_;

  RandomizeStatement statement_;
  // The variables and arrays told, in the order of their places, and which is
  // each storage's.
  std::vector<Variable> variables_;
  std::unordered_map<const void*, std::size_t> variable_at_;
  std::vector<RandomArray> arrays_;
  std::unordered_map<const void*, std::size_t> array_at_;
  // The storage primaries name that is no variable told, and no array.
  std::unordered_map<const void*, Place> declared_at_;
  std::unordered_map<const void*, Place> storage_at_;
  std::unordered_map<const void*, Place> other_array_at_;
  // Which bits the call names of each variable it names only some of, by the
  // variable's index, until the others are held.
  std::map<std::size_t, std::vector<bool>> named_bits_;
  std::unordered_map<const void*, value::Enumeration> members_;
  // The arrays whose elements the call chooses.
  std::unordered_set<const void*> chosen_elements_;
  // The arrays the `foreach` constraints being stated iterate over.
  std::vector<const void*> iterating_;
  // The terms the constraints being stated assume the values of.
  std::vector<Assumed> assumed_;
  // Whether this statement found a size open after reading its array as
  // closed.
  bool restate_ = false;

  // What the call's steps hold, from one statement to the next: values, and
  // the sizes of arrays; and the sizes found open in an earlier statement.
  std::unordered_set<RandomPart, RandomPart::Hash> held_;
  // The held parts that nothing waited for, drawn ahead of what was.
  std::vector<RandomPart> drawn_ahead_;
  std::unordered_set<RandomPart, RandomPart::Hash> opened_;
  // How many elements each array whose size the call may choose held before
  // the call grew it, which a size no constraint reads keeps (LRM 18.4).
  std::unordered_map<RandomPart, std::size_t, RandomPart::Hash> length_before_;
  // How to put back each change a step made, in the order made.
  std::vector<std::function<void()>> undo_;
  // The outermost arrays whose snapshot from before the call `undo_` holds, by
  // their storage.
  std::unordered_set<const void*> snapshotted_;
  // The positions `randc` variables a step held took, which the call takes from
  // their cycles as it ends, whether it lands or fails.
  std::vector<std::pair<ConstraintCycle*, std::uint64_t>> held_cycles_;
  // The cycles whose constraints this call has compared with the last call's.
  std::unordered_set<const ConstraintCycle*> compared_cycles_;
  std::size_t pre_randomized_ = 0;
  bool failed_ = false;
  // The answer, once drawn.
  ChosenValues answer_;
  RandomWalk walk_;
};

}  // namespace lyra::runtime
