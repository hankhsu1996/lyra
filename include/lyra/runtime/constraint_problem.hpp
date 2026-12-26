#pragma once

#include <cstddef>
#include <cstdint>
#include <functional>
#include <initializer_list>
#include <map>
#include <optional>
#include <span>
#include <string_view>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/source_location.hpp"
#include "lyra/runtime/constraint_cycle.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/randomization.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/run_work.hpp"
#include "lyra/runtime/value_set.hpp"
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

// A primary an ordering or a `disable soft` names, and one a soft constraint's
// own text names directly (LRM 18.5.9, 18.5.13.2): bits of the storage of its
// own a name reaches, lying in the variable the source declares; the size of
// an array; each element an array holds, however many the call makes it hold;
// every part of a declared variable, where the text names it whole; a part at a
// position the call chooses, which stands for every part of each declared
// variable some position reaches, past a handle an element is among them, until
// the answer places it; or no part, for a name reached through a handle that
// is null, which names no object (LRM 8.4). Each is identified by storage,
// never by what the call chooses of it, so it names the same thing whether the
// variable is chosen or held.
struct BitsOfStorage {
  const void* declared = nullptr;
  const void* storage = nullptr;
  value::BitPositions bits;
};
struct SizeOfArray {
  const void* declared = nullptr;
  const void* array = nullptr;
};
struct ElementsOfArray {
  const void* declared = nullptr;
  const void* array = nullptr;
};
struct EveryPartOfVariable {
  const void* declared = nullptr;
};
struct PartPlacedByCall {
  std::vector<const void*> declared;
};
struct NoPart {};
using ConstraintPrimary = std::variant<
    BitsOfStorage, SizeOfArray, ElementsOfArray, EveryPartOfVariable,
    PartPlacedByCall, NoPart>;

// Why a value a constraint reads has none (LRM 18.5.12): it is reached through
// a null object handle (LRM 8.4), it is an element its random array does not
// hold, or it is a member of a tagged union the tag does not name (LRM 7.3.2).
enum class EvaluationErrorKind : std::uint8_t {
  kNullObject,
  kNoElement,
  kWrongTag,
};
// An evaluation error, and where the design wrote what failed.
struct EvaluationError {
  EvaluationErrorKind kind;
  base::SourceLocation at;
};
// What a variable the call does not choose holds, of at most a word. Of the
// elements of a list most are only gathered into a set of numbers, so one is a
// term only once some operation reads it.
struct HeldNumber {
  std::uint64_t number = 0;
  std::uint32_t width = 0;
};
// What stating one value of the description gave (LRM 18.5.12): the operation
// it is over what the call chooses, a constant where it chooses none of it, or
// an evaluation error.
using StatedTerm = std::variant<TermId, HeldNumber, EvaluationError>;

// One question a `randomize()` asks (LRM 18.6.1, 18.12): which values the
// variables it may choose take so that every constraint in force holds. Code
// the compiler generated describes the question by calls -- each variable the
// constraints read, each operation over them, each constraint -- and then asks
// for an answer and lands it, as a program using a constraint library would.
//
// Every value of the description is a term: a variable, a constant, or an
// operation over terms, numbered in the order made. Stating is the
// evaluation, before anything is solved, of every value the call does not
// choose (LRM 18.5.12), so a term may instead be an evaluation error; an
// operation over one is that error, except where Figure 18-3 lets a logical
// operation's other operand decide it, and a constraint reading one is not
// stated. A variable is named by a reference to its storage, so two names of
// one storage are one variable. Whether it is chosen or held at what it holds
// is the call's to say: for the variables of the object the call is made on,
// or of the scope `std::randomize()` is called in, by the variables the call
// lists (LRM 18.11, 18.12), and otherwise by how the variable is declared and
// whether its mode is on (LRM 18.8), which is all the call asks of every other
// object it reaches. A variable held is a constant. Constraints are two-state
// (LRM 18.3), so an unknown bit a variable holds reads as zero.
//
// The size of a random array is chosen where a constraint reads it (LRM
// 18.4), together with what the constraints ask of the elements: an element
// is read where the size holds its position and reads as its type's default
// where it does not (LRM 7.4.5), and a position past what the array holds now
// reads a value nothing constrains until the array is grown to the largest
// size the constraints allow. A call is answered in steps, the description
// stated again after each: the array is grown so; what a function is handed
// is chosen ahead of the constraints its answer enters (LRM 18.5.11); a size
// a `foreach` or a reduction iterates over is chosen, and held, before the
// iteration is stated (LRM 18.5.7.1); and an answer whose size passes what an
// array holds holds what it drew while the array is grown to it and its new
// elements are chosen. A step holds what the rest waits for, so no later one
// draws it again, but for what only an order put before that, which is opened
// again where a later statement finds no answer beside it (LRM 18.5.9); and it
// holds nothing that a part of the description not stated yet could still
// constrain. The call fails at the first error the last statement meets,
// reported, or where a step finds no answer with nothing left to open again.
//
// An answer is drawn from a generator split from the one the problem is
// handed -- the object's own for a class's `randomize()` (LRM 18.14.3), the
// running thread's for `std::randomize()` (LRM 18.14.2) -- uniformly among the
// assignments making every hard constraint true (LRM 18.5.9), or, where that
// takes more work than a call may do, as any one of them with a warning that
// says so, after keeping each soft constraint that can still hold, the latest
// stated first (LRM 18.5.13.1), and choosing the bits an ordering names before
// those it names after them, each set as late as the orderings let it be and
// among the values the later sets can complete (LRM 18.5.9), a size in a set
// above the elements it holds (LRM 18.4). A distribution is one of those
// constraints, and weighs its subject once the last of it is about to be drawn
// (LRM 18.5.3).
// What a step writes is put back where the call finds no answer, which leaves
// every variable as it was (LRM 18.6.3).
class ConstraintProblem final : public GcObject {
 public:
  // A problem of a call made in `runtime` drawing from `generator`, for a call
  // of `randomize()` on `object`, or of `std::randomize()` where it holds none.
  // Where `listed` is set, the variables the call lists are the ones it
  // chooses of that object or that scope, and it chooses no other of them.
  // `at` is where the design wrote the call.
  ConstraintProblem(
      RuntimeEffects& runtime, DrawRng& generator, value::ObjectRef object,
      bool listed, base::SourceLocation at);
  // A problem of a `rand_mode()` written at `at`, which only names a random
  // variable, by a mode walk, and draws nothing (LRM 18.8).
  ConstraintProblem(
      RuntimeEffects& runtime, DrawRng& generator, base::SourceLocation at);
  ConstraintProblem(const ConstraintProblem&) = delete;
  auto operator=(const ConstraintProblem&) -> ConstraintProblem& = delete;
  ConstraintProblem(ConstraintProblem&&) = delete;
  auto operator=(ConstraintProblem&&) -> ConstraintProblem& = delete;
  ~ConstraintProblem();

  // The definition every object of this class is created with.
  static const abi::ObjectDefinition kDefinition;

  // Where the design wrote the call, which is where whatever goes wrong while
  // it is stated and solved is reported. A call is several entries of the
  // library, so the problem keeps it past the entry that made it, and what goes
  // on to fail binds it.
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
  [[nodiscard]] auto PastEndFails(const ErasedReference& array) -> bool;
  // A value the program computes from random variables where a constraint is
  // evaluated -- a function's answer, or a handle through which a constraint
  // names a variable -- is begun, and each term it is computed from is named to
  // it: it reads the random variables the term does, the size of an array whose
  // elements the term reads where that is open, and, where the term reads
  // another such value not known yet, what that one waits for. Functions are
  // called before constraints are solved, their answers state variables (LRM
  // 18.5.11): the variables a computation reads are chosen and held first, and
  // it is ready once they are. Until then nothing that follows from its value
  // is stated, and where a constraint reads it, an unknown value `width` bits
  // wide stands for it, each other random variable of that constraint ordered
  // after them.
  [[nodiscard]] auto Computation() -> std::int64_t;
  void ComputationReads(std::int64_t computation, std::int64_t term);
  [[nodiscard]] auto ComputationReady(std::int64_t computation) const -> bool;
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
  // is null, an element of an array the call chooses the elements of that
  // the array does not hold, or a member of a tagged union its tag does not
  // name (LRM 11.9), each an evaluation error at `at` (LRM 18.5.12).
  [[nodiscard]] auto NoObject(base::SourceLocation at) -> std::int64_t;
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
  [[nodiscard]] auto Chooses(std::int64_t term) const -> bool;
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
    StatingScope(ConstraintProblem& problem, const value::ObjectRef& object)
        : problem_(&problem), before_(problem.stating_) {
      problem.stating_ = ObjectRootOf(object);
    }
    StatingScope(const StatingScope&) = delete;
    auto operator=(const StatingScope&) -> StatingScope& = delete;
    StatingScope(StatingScope&&) = delete;
    auto operator=(StatingScope&&) -> StatingScope& = delete;
    ~StatingScope() {
      problem_->stating_ = before_;
    }

   private:
    ConstraintProblem* problem_;
    GcObject* before_;
  };
  // `nested` is named by a handle of the object whose code is stated, and
  // joins the call's objects unless it is one already.
  void AddNested(const value::ObjectRef& nested);
  // How many of the call's other objects have run `pre_randomize()`, which
  // each runs once, before the objects its handles reach are asked for, however
  // many statements the call makes (LRM 18.6.2).
  [[nodiscard]] auto Prepared() const -> std::size_t {
    return prepared_;
  }
  void MarkPrepared() {
    ++prepared_;
  }
  // The array of handles the storage `array` names, the part `part`, chosen
  // where `chosen` is set, lying within the array `within` where it lies
  // within one, walked to join the objects its elements name (LRM 18.4),
  // answered as which array it is: where the call may choose its size, the
  // objects join once the size is chosen and held, since which objects join
  // is settled before any constraint of theirs is solved (LRM 18.6.2).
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

  // Whether an answer exists; where one does it is drawn and kept for landing.
  // A call whose orderings or disables in force still name a part it places
  // fails here, where nothing is left to place it.
  [[nodiscard]] auto Solve() -> bool;
  // Writes the drawn answer into every chosen variable, each as an assignment
  // to it is written (LRM 18.6.1).
  void Commit();

 private:
  // Bits of a variable that are chosen together: `width` of them from bit
  // `first` up, whose value is `leaf`.
  struct ChosenPart {
    LeafId leaf;
    std::uint32_t first = 0;
    std::uint32_t width = 0;
  };
  struct Variable {
    ErasedReference lent;
    const value::ValueType* type;
    // What a constraint naming it reads.
    std::int64_t term;
    // What the call chooses of it, the least significant first: nothing where
    // it is held. A bit in none of them holds what it holds now and is not
    // written.
    std::vector<ChosenPart> parts;
    ConstraintCycle* cycle;
    // The values a cycle over an enumeration's members runs through, in
    // declared order. A member holding x or z, which no constraint gives a
    // variable (LRM 18.3), is none.
    std::optional<std::vector<std::optional<TermValue>>> members;
    // The array whose size this variable is, which is resized rather than
    // written; none for a variable that is storage.
    std::optional<std::size_t> size_of;
    // The part of a random variable it is, or whose size it is, which a step
    // holds it by.
    RandomPart part;
  };
  // An array whose size the program chooses: its elements, and the variable
  // its size is where a constraint reads it while the call may choose it. A
  // read of the array as closed before that, in this statement, has the
  // description stated again.
  struct RandomArray {
    ErasedReference whole;
    RandomPart part;
    ArrayResizer resize;
    bool enabled;
    // The array it lies within, where it lies within one whose size the
    // program chooses.
    std::optional<std::size_t> within;
    std::vector<std::size_t> elements;
    std::optional<std::size_t> size;
    bool read_closed = false;
    // Whether the description reads a position past what the array holds.
    bool read_past_storage = false;
    // Whether what is stated waits for its size to be chosen: a `foreach` or a
    // reduction over it, a position given by it, or a guard only its elements
    // may decide.
    bool awaited = false;
    // Whether the objects its elements name wait for its size to join.
    bool joins_later = false;
  };
  // A distribution's terms as the description states them (LRM 18.5.3): the
  // value it is of, whether its ranges compare as signed, each item's bounds
  // and weight, and the weight of every value no item names, where it gives
  // one.
  struct StatedItem {
    std::int64_t low;
    std::int64_t high;
    std::int64_t weight;
    bool per_value;
  };
  struct StatedDistribution {
    std::int64_t subject;
    bool is_signed;
    std::vector<StatedItem> items;
    std::optional<std::int64_t> default_weight;
  };
  // The bounds of the values an item names, and whether its weight is each
  // one's rather than all of theirs together.
  struct WeighedRange {
    TermId low;
    TermId high;
    bool per_value;
  };
  // Values of a distribution's subject weighed together: where the subject is
  // one of them, what they weigh, and the range they are, but for those no item
  // names.
  struct WeighedItem {
    TermId member;
    TermId weight;
    std::optional<WeighedRange> range;
  };
  // That a constraint is a distribution, the one of this place in the order
  // stated, whose item is picked by weight where `guard` holds.
  struct Weighing {
    std::size_t distribution;
    TermId subject;
    bool is_signed;
    TermId guard;
    std::vector<WeighedItem> items;
  };
  // What a constraint asks of an answer: a condition it meets, and, of a
  // distribution, how its subject is weighed.
  struct Constraint {
    TermId condition;
    std::optional<Weighing> weighing = std::nullopt;
  };
  // What an answer meets where it can, what its own text names, and where a
  // disable drops it: wherever the condition of some disable naming it holds
  // (LRM 18.5.13.2).
  struct Soft {
    Constraint asks;
    std::vector<ConstraintPrimary> named;
    TermId dropped;
  };
  // What every answer meets, and whether the program's constraints state it,
  // rather than the problem keeping a variable to what it may take: an
  // enumeration's members, a size's bound. Only a size one the program states
  // names is constrained (LRM 18.4).
  struct Hard {
    Constraint asks;
    bool from_program = false;
  };

  // What the soft constraint `soft` asks of an answer once its disables are
  // taken in: where one drops it, it asks nothing and weighs nothing.
  [[nodiscard]] auto Asked(const Soft& soft) -> Constraint;

  // What a value nothing holds stands for: a part of the variable at an index;
  // a value not known until the variables `awaits` are held, which `unnamed`
  // says is what a name gives whose part is not known yet; or one nothing
  // constrains.
  struct PartOfVariable {
    std::size_t variable;
  };
  struct AwaitedValue {
    std::unordered_set<std::size_t> awaits;
    bool unnamed;
  };
  struct UnconstrainedValue {};
  using LeafMeaning =
      std::variant<PartOfVariable, AwaitedValue, UnconstrainedValue>;
  [[nodiscard]] auto MakeLeaf(std::uint32_t width, LeafMeaning meaning)
      -> LeafId;
  // What `leaf` awaits, or none where it is no value awaited.
  [[nodiscard]] auto AwaitedAt(LeafId leaf) const -> const AwaitedValue*;

  // The random variables, by their index, that `term` reads, and those that
  // each value it reads that is not known yet waits for.
  [[nodiscard]] auto RandomVariablesRead(std::int64_t term)
      -> std::unordered_set<std::size_t>;
  [[nodiscard]] auto AwaitedBy(std::int64_t term)
      -> std::unordered_set<std::size_t>;
  // What the distribution `distribution` asks of an answer under `guard`: that
  // its subject be a value something of nonzero weight names (LRM 18.5.3).
  // None where something it reads has no value, and it is not stated.
  [[nodiscard]] auto ConstraintOf(std::int64_t distribution, std::int64_t guard)
      -> std::optional<Constraint>;
  // The numbers `weighing` weighs by, in the order of its items: the bounds of
  // each, where it has some, and its weight.
  [[nodiscard]] static auto NumbersOf(const Weighing& weighing)
      -> std::vector<TermId>;
  // Every term `constraint` states: its condition, and, of a distribution, its
  // subject and all that weighing it reads.
  [[nodiscard]] static auto TermsOf(const Constraint& constraint)
      -> std::vector<TermId>;
  // Replaces every value `by` names in every term of the description.
  void Substitute(const LeafTerms& by);

  // Random variables that constraints tie together, by their index, which are
  // drawn apart from every other: what every answer meets, the distributions
  // among that, and the soft constraints on them, the highest ranked first.
  // What is chosen of them is a constant to all of it.
  struct TiedVariables {
    std::vector<TermId> conditions;
    std::vector<Weighing> weighings;
    std::vector<Constraint> soft;
    std::vector<std::size_t> variables;
  };
  // Draws `tied`, whose parts are chosen in the order `height` gives; false
  // where nothing meets its constraints. `named` says which values the
  // constraints of the program name, a soft one's only where it is kept.
  [[nodiscard]] auto SolveTied(
      TiedVariables tied, std::span<const std::size_t> height,
      std::vector<bool>& named) -> bool;
  // Takes `chosen` as part of the answer, a constant to what is asked next.
  void Choose(TiedVariables& tied, const LeafTerms& chosen);
  // Picks an item of each of `due`, the distributions of what is drawn with the
  // values `set`. Whether one is asked for, its bounds and its weights are
  // known before its item is picked; where they differ among the answers left,
  // they are held to what a uniform draw of the set gives them, and what they
  // are computed from is left to be drawn. What is picked and held is added to
  // `conditions`. False where nothing meets the constraints.
  [[nodiscard]] auto WeighAll(
      std::vector<TermId>& conditions, std::vector<Weighing> due,
      std::span<const LeafId> set) -> bool;
  // Whether the numbers of `due[at]` -- whether it is asked for, its bounds,
  // its weights -- can come to something that leaves another of `due` asked for
  // and without an item it could otherwise pick, one its weights then no longer
  // speak of.
  [[nodiscard]] auto TakesAnItem(
      std::span<const TermId> conditions, std::span<const Weighing> due,
      std::size_t at) -> bool;
  // Where `weighing` is asked for and its subject is a value an item of nonzero
  // weight names, a condition for each item `conditions` leave possible.
  [[nodiscard]] auto ItemsLeft(
      std::span<const TermId> conditions, const Weighing& weighing)
      -> std::vector<TermId>;
  // What the numbers of `weighing` can come to among the answers left, a
  // condition for each: that it is not asked for, and each value its bounds and
  // weights take together where it is. None where those values are too many to
  // ask about one at a time.
  [[nodiscard]] auto WaysToSettle(
      std::span<const TermId> conditions, const Weighing& weighing)
      -> std::optional<std::vector<TermId>>;
  // The same question as whether an item is taken, answered by counting rather
  // than by listing: whether the numbers of `due[at]` can come to fewer things
  // beside some item of another of `due`, of those `items` leaves each, than
  // beside that one being asked for. True too where a count does not fit the
  // budget, so one that cannot be told is settled after those that take none.
  [[nodiscard]] auto LeavesFewerValues(
      std::span<const TermId> conditions, std::span<const Weighing> due,
      std::span<const std::vector<TermId>> items, std::size_t at) -> bool;
  // What each of `numbers` is where every answer left gives it one value, or
  // none where they differ. Where no answer is left, any value is one.
  [[nodiscard]] auto KnownValues(
      std::span<const TermId> conditions, std::span<const TermId> numbers)
      -> std::optional<std::vector<TermValue>>;
  // Where the subject of a distribution is a value one of its items names, or
  // one no item names, and how much that weighs.
  struct WeightedValues {
    TermId member;
    Natural weight;
  };
  // What `weighing` picks among: what has a weight, and nothing where the
  // distribution is not asked for. None while any of that differs among the
  // answers left.
  [[nodiscard]] auto Candidates(
      std::span<const TermId> conditions, const Weighing& weighing)
      -> std::optional<std::vector<WeightedValues>>;
  // Picks one of `candidates` by weight among those the constraints leave some
  // value of, and holds the subject to its values (LRM 18.5.3).
  void Pick(
      std::vector<TermId>& conditions, std::vector<WeightedValues> candidates);
  // A draw of the values `leaves` take together where `conditions` hold,
  // uniform or reported as not; none where nothing makes them hold.
  [[nodiscard]] auto Draw(
      std::span<const TermId> conditions, std::span<const LeafId> leaves)
      -> std::optional<LeafTerms>;
  // Says, once for the place the call is written at, that some solutions are
  // likelier than others, or stops the call where the run allows none such.
  void ReportUnequalChances();
  // The words of `term` where what it reads is what `chosen` says.
  [[nodiscard]] auto ValueWith(TermId term, const LeafTerms& chosen)
      -> TermValue;

  // How many bits this statement leaves for the call to choose.
  [[nodiscard]] auto BitsLeftOpen() const -> std::uint64_t;

  // What the storage `value`, of the integral type `type`, holds now, an
  // unknown bit read as zero (LRM 18.3: constraints are two-state).
  [[nodiscard]] auto HeldNow(const void* value, const value::ValueType& type)
      -> TermId;
  [[nodiscard]] auto HeldAt(const value::ConstIntegralView& view) -> TermId;
  // Whether `of` is a value one of `members` names. A member holding x or z,
  // which no constraint gives a variable (LRM 18.3), names none.
  [[nodiscard]] auto IsMember(TermId of, const value::Enumeration& members)
      -> TermId;
  // A new variable, which the call chooses where `random` is set.
  void AddVariable(
      const ErasedReference& lent, const RandomPart& part, const void* value,
      const value::ValueType& type, bool random, ConstraintCycle* cycle,
      const value::Enumeration* members);
  // Makes the size of the array `a`, which the storage `whole` names and whose
  // size is no variable yet, one of this statement's.
  void MakeSizeVariable(const ErasedReference& whole, std::size_t a);
  // The generator every draw of the call takes from.
  [[nodiscard]] auto CallGenerator() -> DrawRng&;
  // What is chosen of `variable`, the least significant first.
  [[nodiscard]] static auto LeavesOf(const Variable& variable)
      -> std::vector<LeafId>;
  // Parts each variable an ordering names bits of where those bits end, so that
  // what an ordering names is whole parts (LRM 18.5.9).
  void PartAtOrderings();
  // Forgets everything stated, keeping which objects the call has joined and
  // what its steps hold.
  void Restart();
  // The steps a call takes before its last statement, each answering whether
  // it was taken, or, for one that had to be taken, whether it found an
  // answer, which fails the call where it did not. An array whose size may
  // pass what it holds is grown to the largest size the hard constraints
  // allow, once no value not known yet bears on that size. What the rest of
  // the description waits for -- the variables a computation reads (LRM
  // 18.5.11), a size an iteration waits for (LRM 18.5.7.1) -- is chosen where
  // no other variable it waits for is ordered before it, and held with whatever
  // is chosen before it (LRM 18.5.9). It is chosen against every constraint but
  // those split off from it: one reading a value not yet known, or a variable
  // ordered a step after it (LRM 18.5.11).
  [[nodiscard]] auto Grow() -> bool;
  [[nodiscard]] auto ChooseAwaited() -> bool;
  // What the steps drew only because an ordering puts it before what the
  // description waited for is state to no constraint, and an ordering leaves
  // the solution space as it is (LRM 18.5.9). So where a statement finds no
  // answer beside such values, they are open again and what was waited for
  // stays held. Whether there were any.
  [[nodiscard]] auto ReopenDrawnAhead() -> bool;
  // The variables the rest of the description waits for, by their index: every
  // one, and those that a part of it not stated yet waits for -- a name whose
  // part is not known, a `foreach` whose array's size is open. Such a part may
  // constrain any variable once it is stated, so while there is one a step
  // holds what it waits for, and what is chosen before that, and no more.
  [[nodiscard]] auto Awaited() const -> std::unordered_set<std::size_t>;
  [[nodiscard]] auto AwaitedByTheUnstated() const
      -> std::unordered_set<std::size_t>;
  // Which group each value nothing holds is in, joined wherever a hard
  // constraint reads two of them, `read` giving what each of those reads.
  [[nodiscard]] auto GroupsTiedByHard(std::span<const std::vector<LeafId>> read)
      const -> std::vector<std::uint32_t>;
  // After the last solve, an answer whose size passes what its array holds:
  // what was drawn is held, the array grown to the size, and its new
  // elements chosen in a statement of their own.
  [[nodiscard]] auto GrowToAnswer() -> bool;
  // Holds each of `held` at the value drawn for it, written now and put back
  // where the call fails; a size by resizing its array.
  void Hold(std::span<const std::size_t> held);
  // The array `array` lies within at the outermost, which is `array` itself
  // where it lies within none.
  [[nodiscard]] auto Outermost(std::size_t array) const -> std::size_t;
  // Whether the array `inner` is the array `outer` or lies within it.
  [[nodiscard]] auto LiesWithin(std::size_t inner, std::size_t outer) const
      -> bool;
  // What the call chooses of what the array `array` holds: its elements, and
  // the size and the elements of each array within it.
  [[nodiscard]] auto LeavesHeldBy(std::size_t array) const
      -> std::vector<LeafId>;
  // The size of an array at a position of an array around it whose size is
  // open is pinned to its length where the answer does not hold that
  // position: the array is then no part of the answer (LRM 18.4), so nothing
  // else bounds it.
  void PinSizesTheAnswerDrops();
  // Snapshots what the outermost array around `array` holds now, once a call,
  // so that a call that fails puts back that array with every array and
  // element within it: resizing an array moves what it holds, so nothing
  // within it is put back by where it lay.
  void SnapshotOutermost(std::size_t array);
  // Resizes each array named to the count beside it, an array within another
  // first, since resizing the other moves it; a count past what the run can
  // count fails the run, whose elements no constraint could then be stated
  // over. Resizing may end the storage of every array and element the arrays
  // held, which the description refers to, so it is the last thing a step
  // does with the description: the next step states it again from the roots
  // the call walks, or the call is over.
  void ResizeArrays(std::vector<std::pair<std::size_t, std::uint64_t>> counts);
  // What every constraint the description states reads, by its place in
  // `hard_` and `soft_`, each value once and in increasing order.
  struct LeavesOfConstraints {
    std::vector<std::vector<LeafId>> hard;
    std::vector<std::vector<LeafId>> soft;
  };
  [[nodiscard]] auto EveryLeafRead() -> LeavesOfConstraints;
  // Which group each value nothing holds is in, joined wherever a hard or
  // soft constraint or an ordering reads two of them, so that independent
  // groups are drawn apart: a uniform draw over a product is a uniform draw
  // of each factor.
  [[nodiscard]] auto Groups(const LeavesOfConstraints& read) const
      -> std::vector<std::uint32_t>;
  // How late each part is chosen (LRM 18.5.9): its height is the longest run
  // of orderings from it to one nothing is ordered after, so a part no
  // ordering names is chosen with the last set. A size is ordered before the
  // elements its array holds (LRM 18.4), and a variable a computation reads
  // before what reads its value (LRM 18.5.11), so each is chosen in a set above
  // the last whether or not what follows it is stated yet. A circle of
  // orderings is an error of the call.
  [[nodiscard]] auto Heights() const -> std::vector<std::size_t>;
  // An order between two sets of parts: `first` is chosen before `after`, and
  // at least `steps` steps before it.
  struct Precedence {
    std::vector<LeafId> first;
    std::vector<LeafId> after;
    std::size_t steps = 0;
  };
  // The orderings in force, which take no step: those the description states,
  // in the order it states them, then a size before the elements its array
  // holds.
  [[nodiscard]] auto Orderings() const -> std::vector<Precedence>;
  // The orderings in force and those a computation sets: each other random
  // variable of a constraint reading a value not known yet is chosen a step
  // after the variables the value waits for (LRM 18.5.11).
  [[nodiscard]] auto Precedences(const LeavesOfConstraints& read) const
      -> std::vector<Precedence>;
  // How many steps each part waits behind the variables chosen first. A
  // circle through a computed value is an error of the call; a circle of
  // orderings alone keeps every depth and is reported by the heights.
  [[nodiscard]] auto Depths(std::span<const Precedence> precedences) const
      -> std::vector<std::size_t>;
  // The value drawn for `variable`, what it holds among it, and the count
  // drawn for a size.
  [[nodiscard]] auto DrawnValue(const Variable& variable) -> TermValue;
  [[nodiscard]] auto DrawnCount(const Variable& variable) -> std::size_t;
  // Writes what was drawn of `variable` into its storage, as an assignment is
  // written.
  void WriteDrawn(const Variable& variable);
  // Begins a new permutation of each `randc` variable whose constraints are not
  // those of the last call (LRM 18.4.2). What a call's constraints are is asked
  // of the first statement that could choose anything, once for each variable:
  // a later one reads what the call has chosen since, which no call shares.
  void RestartChangedCycles();
  // Chooses the next value of each `randc` variable of `tied` before anything
  // else (LRM 18.4.2); false where one has none left.
  [[nodiscard]] auto ChooseCycles(TiedVariables& tied) -> bool;
  [[nodiscard]] auto Stated(std::int64_t term) const -> const StatedTerm&;
  [[nodiscard]] auto IsEvaluated(std::int64_t term) const -> bool;
  // The number `term` is, where it is one of at most a word.
  [[nodiscard]] auto NumberOf(std::int64_t term) const
      -> std::optional<std::uint64_t>;
  // What `term` is, which is no evaluation error, and one bit saying whether it
  // is not zero.
  [[nodiscard]] auto Value(std::int64_t term) -> TermId;
  [[nodiscard]] auto Truth(std::int64_t term) -> TermId;
  [[nodiscard]] auto Make(StatedTerm stated) -> std::int64_t;
  // `op` over two terms, of one width unless it is a shift.
  [[nodiscard]] auto Operation(
      BinaryOperator op, std::int64_t a, std::int64_t b) -> std::int64_t;
  // One bit: whether `a` is below `b`.
  [[nodiscard]] auto Below(TermId a, TermId b, bool is_signed) -> TermId;
  [[nodiscard]] auto SizeOf(const RandomArray& array) -> TermId;
  // The first of `terms` that is an evaluation error, which an operation over
  // them is; none where each has a value.
  [[nodiscard]] auto Unevaluated(std::initializer_list<std::int64_t> terms)
      const -> std::optional<std::int64_t>;
  [[nodiscard]] auto Unevaluated(std::span<const std::int64_t> terms) const
      -> std::optional<std::int64_t>;
  // The first of `terms` that is an evaluation error, where the value of
  // another could decide the operation over them all the same. An element has
  // its value once the size of its array is chosen (LRM 18.5.7.1), so where
  // there is an error the sizes the others read elements by are awaited, and
  // the operation is stated again with them held.
  [[nodiscard]] auto UnevaluatedUnlessDecided(
      std::initializer_list<std::int64_t> terms) -> std::optional<std::int64_t>;
  // A constraint reading `term`, which is an evaluation error, is not stated:
  // the call fails where the error stands in its last statement.
  void Unstated(std::int64_t term);
  // The call fails with `error`, reported unless an earlier one was.
  void Fail(const EvaluationError& error);
  [[nodiscard]] auto PrimaryAt(std::int64_t primary) const
      -> const ConstraintPrimary&;
  [[nodiscard]] auto PrimariesAt(std::span<const std::int64_t> primaries) const
      -> std::vector<ConstraintPrimary>;
  // Whether the primary an ordering or a disable names is a part the call
  // places, which the construct cannot act on until the answer has placed it
  // (LRM 18.5.9 orders variables, and such a part is none of them until then).
  // The first construct naming one is kept for `Solve` to fail the call by;
  // a step can still place it, and the description is then stated again.
  [[nodiscard]] auto Unplaced(std::int64_t primary, std::string_view construct)
      -> bool;
  // What the call chooses of what `primary` names.
  [[nodiscard]] auto LeavesOf(const ConstraintPrimary& primary) const
      -> std::vector<LeafId>;
  // Whether two primaries share a part: bits of one storage that meet, the
  // size of one array or the elements it holds, an element or an array's size
  // one names and the other holds, or anything of a declared variable every
  // part of which one of them stands for. No part is shared with anything.
  [[nodiscard]] auto Overlaps(
      const ConstraintPrimary& a, const ConstraintPrimary& b) const -> bool;
  // Whether the array whose storage is `outer` holds the array whose storage
  // is `inner`, at any depth below it.
  [[nodiscard]] auto HoldsArray(const void* outer, const void* inner) const
      -> bool;
  // Whether the storage `storage` is an element the array `array` holds, or
  // an array within it holds.
  [[nodiscard]] auto HoldsElement(const void* array, const void* storage) const
      -> bool;

  // What a counting run keeps of the call, which lasts as long as the problem
  // does: made before everything else the problem holds and ended after it, so
  // that making and ending them is the call's work too. None for a
  // `rand_mode()`, which is no call of `randomize()`.
  std::optional<RandomizeCallUnderWay> under_way_;
  // The run the call is made in, to which its warnings are reported.
  RuntimeEffects* runtime_;
  RandomizeWork work_;
  base::SourceLocation written_at_;
  DrawRng* generator_;
  // What the call draws from: a generator split from `generator_` at the
  // first draw, after `pre_randomize` has run and may have seeded it (LRM
  // 18.13.3), so the object's own generator advances by the same amount
  // whatever the call draws, once it chooses anything.
  std::optional<DrawRng> call_generator_;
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
  ConstraintTerms terms_;
  // What each value nothing holds stands for.
  std::vector<LeafMeaning> meanings_;
  // What the description has stated, in the order stated.
  std::vector<StatedTerm> stated_;
  std::vector<Variable> variables_;
  std::unordered_map<const void*, std::size_t> variable_at_;
  // Which bits the call names of each variable it names only some of, by the
  // variable's index, until the others are held.
  std::map<std::size_t, std::vector<bool>> named_bits_;
  std::unordered_map<const void*, value::Enumeration> members_;
  std::vector<Hard> hard_;
  // In the order stated, which is their priority, the last the highest (LRM
  // 18.5.13.1).
  std::vector<Soft> soft_;
  std::vector<ConstraintPrimary> primaries_;
  // Each ordering, as the primaries it names: what is chosen first, and what
  // after it. They are read as parts when the call solves, since a variable a
  // primary names may be declared after the ordering is stated.
  std::vector<std::pair<ConstraintPrimary, ConstraintPrimary>> order_;
  // The first ordering or disable stated that names a part the call places.
  std::optional<std::string_view> unplaced_;
  std::vector<StatedDistribution> distributions_;
  // Each uniqueness set: its members, each with the bit saying it is one.
  struct UniqueMemberTerm {
    std::int64_t term;
    std::int64_t present;
  };
  std::vector<std::vector<UniqueMemberTerm>> unique_;
  // Each membership: the term asked about, the values named so far that are
  // numbers, whether it is one of the others, and the first term among all of
  // these that has no value, which leaves the membership with none (LRM
  // 18.5.12).
  struct MembershipTerm {
    std::int64_t of;
    std::vector<ValueRange> numbers;
    TermId is_other;
    std::optional<std::int64_t> error;
  };
  std::vector<MembershipTerm> memberships_;
  std::vector<RandomArray> arrays_;
  std::unordered_map<const void*, std::size_t> array_at_;
  // The arrays whose elements the call chooses.
  std::unordered_set<const void*> chosen_elements_;
  // The arrays the `foreach` constraints being stated iterate over.
  std::vector<const void*> iterating_;
  // The terms the constraints being stated assume the values of.
  struct Assumption {
    std::int64_t term;
    std::int64_t value;
  };
  std::vector<Assumption> assumed_;
  // The term standing for `term` in what is being stated: the value assumed of
  // it, or itself where none is.
  [[nodiscard]] auto AsAssumed(std::int64_t term) -> std::int64_t;
  // The random variables each computation of this statement reads, by their
  // index.
  std::vector<std::unordered_set<std::size_t>> computations_;
  // The random variables, by their index, that the position of a name the call
  // places reads.
  std::unordered_set<std::size_t> placing_;
  // The first error this statement met.
  std::optional<EvaluationError> statement_error_;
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
  std::size_t prepared_ = 0;
  bool failed_ = false;
  // The value drawn for each part of a variable, once solved.
  LeafTerms answer_;
  // The value each `randc` variable took, which landing takes from its cycle.
  std::vector<std::pair<ConstraintCycle*, std::uint64_t>> cycled_;
  RandomWalk walk_;
};

}  // namespace lyra::runtime
