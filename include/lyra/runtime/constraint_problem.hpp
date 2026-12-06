#pragma once

#include <cstddef>
#include <cstdint>
#include <functional>
#include <optional>
#include <span>
#include <string_view>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/source_location.hpp"
#include "lyra/runtime/constraint_circuit.hpp"
#include "lyra/runtime/constraint_cycle.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/randomization.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/var.hpp"
#include "lyra/support/random_qualifier.hpp"
#include "lyra/value/enumeration.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/object_ref.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::runtime {

class RuntimeEffects;

// What a part of a random variable takes from the variable it lies in, as its
// type's code walks it: the path its owner keeps its mode and its cycle under,
// whether every array it lies in is chosen, the members of the enumeration it
// is where it is one, and the innermost array around it whose size the
// program chooses.
struct DeclaredPart {
  RandomVariablePath path;
  bool enabled = false;
  const value::Enumeration* members = nullptr;
  std::optional<std::int64_t> within;

  // The part at `position` of this one, where whether this one is chosen is
  // `chosen` and `array` is the array around that part whose size the program
  // chooses.
  [[nodiscard]] auto Into(
      std::size_t position, bool chosen,
      std::optional<std::int64_t> array) const -> DeclaredPart {
    return DeclaredPart{
        .path = path.Into(position),
        .enabled = chosen,
        .members = members,
        .within = array};
  }
};

// What a walk of a random variable is for (LRM 18.4, 18.5.4, 18.11).
struct DeclaringWalk {
  support::RandomQualifier declared;
};
// A listing walk chooses the whole of each value it reaches, or, where the
// call names bits of an integral variable, only those bits of it.
struct ListingWalk {
  std::optional<value::BitPositions> chosen_bits;
};
struct NestingWalk {};
struct UniqueWalk {
  std::int64_t set;
};
using WalkPurpose =
    std::variant<DeclaringWalk, ListingWalk, NestingWalk, UniqueWalk>;

// One part of a walk: what it takes from the parts around it, and, once it is
// an array, whether its elements are chosen and the array around them whose
// size the program chooses.
struct WalkedPart {
  DeclaredPart part;
  bool elements_chosen = false;
  std::optional<std::int64_t> elements_within;
};

// The walk in progress: what it is for, the whole variable it began on, whose
// owner keeps the mode of every part, and the parts it is inside.
struct RandomWalk {
  WalkPurpose purpose;
  ErasedReference whole;
  std::vector<WalkedPart> parts;
};

// A primary an ordering or a `disable soft` names, and one a soft constraint's
// own text names directly (LRM 18.5.9, 18.5.13.2): bits of the storage of its
// own a name reaches, lying in the variable the source declares; the size of
// an array; every part of a declared variable, where the text names it whole;
// or a part of one at a position the call chooses, which stands for every part
// of it until the answer places it. Each is identified by storage, never by
// what the call chooses of it, so it names the same thing whether the variable
// is chosen or held.
struct BitsOfStorage {
  const void* declared = nullptr;
  const void* storage = nullptr;
  value::BitPositions bits;
};
struct SizeOfArray {
  const void* declared = nullptr;
  const void* array = nullptr;
};
struct EveryPartOfVariable {
  const void* declared = nullptr;
};
struct PartPlacedByCall {
  const void* declared = nullptr;
};
using ConstraintPrimary = std::variant<
    BitsOfStorage, SizeOfArray, EveryPartOfVariable, PartPlacedByCall>;

// One question a `randomize()` asks (LRM 18.6.1, 18.12): which values the
// variables it may choose take so that every constraint in force holds. Code
// the compiler generated describes the question by calls -- each variable the
// constraints read, each operation over them, each constraint -- and then asks
// for an answer and lands it, as a program using a constraint library would.
//
// Every value of the description is a term: a variable's bits, a constant's,
// or an operation's over terms, numbered in the order made. A variable is
// named by a reference to its storage, so two names of one storage are one
// variable. Whether it is chosen or held at what it holds is the call's to
// say: by the variables the call lists (LRM 18.11, 18.12), and otherwise by
// how the variable is declared and whether its mode is on (LRM 18.8). A
// variable held is a constant. Constraints are two-state (LRM 18.3), so an
// unknown bit a variable holds reads as zero.
//
// An answer is drawn from a generator split from the one the problem is
// handed -- the object's own for a class's `randomize()` (LRM 18.14.3), the
// running thread's for `std::randomize()` (LRM 18.14.2) -- uniformly among the
// assignments making every hard constraint true (LRM 18.5.9), after keeping
// each soft constraint that can still hold, the latest stated first (LRM
// 18.5.13.1), and choosing the bits an ordering names before those it names
// after them, each set as late as the orderings let it be and among the values
// the later sets can complete (LRM 18.5.9). Nothing is written until the
// answer is landed, and where there is none nothing is (LRM 18.6.3).
class ConstraintProblem final : public GcObject {
 public:
  // A problem of a call made in `runtime` drawing from `generator`, for a call
  // of `randomize()` on `object`, or of `std::randomize()` where it holds none.
  // Where `listed` is set, the variables the call lists are the ones chosen,
  // and nothing else is. `at` is where the design wrote the call.
  ConstraintProblem(
      RuntimeEffects& runtime, DrawRng& generator, value::ObjectRef object,
      bool listed, base::SourceLocation at);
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

  // A variable the call lists, chosen whatever its declaration says (LRM
  // 18.11, 18.12), as an integral part of one, of the enumeration `members`
  // declares where it is one: an element of the array `within` answers where
  // it is one of an array whose size the program chooses. Only `chosen_bits` of
  // it are chosen where the call names bits of it, the rest held as they are.
  // And such an array, listed, answered as which array it is.
  void List(
      const ErasedReference& lent, const void* value,
      const value::ValueType& type, const value::Enumeration* members,
      std::optional<std::int64_t> within,
      std::optional<value::BitPositions> chosen_bits);
  [[nodiscard]] auto ListArray(
      const ErasedReference& whole, ArrayResizer resize) -> std::int64_t;
  // Once every variable is listed, and before any constraint reads one, each
  // bit of a listed variable the call did not choose holds what it holds now
  // (LRM 18.3: as two-state), a constant to whatever reads it.
  void HoldWhatIsNotChosen();

  // The storage `lent` names, holding `value` now, of the integral type
  // `type`, declared random as `declared` says with its mode `enabled`;
  // `cycle` is the order a `randc` variable runs through, which its owner
  // keeps; `members`, where the variable's type is an enumeration, the
  // members it declares. Every random variable is declared before any
  // constraint names one, so a constraint never reads one as the value it
  // holds. Storage declared already stays as it was. `within` is the array the
  // storage is an element of, where it is an element of one declared as an
  // array is below.
  void Declare(
      const ErasedReference& lent, const void* value,
      const value::ValueType& type, support::RandomQualifier declared,
      bool enabled, ConstraintCycle* cycle, const value::Enumeration* members,
      std::optional<std::int64_t> within = std::nullopt);

  // A dynamic array or a queue declared random (LRM 18.4), answered as which
  // array it is; its elements are declared after it, within it. Whether its
  // size is chosen is whether a constraint names it and its mode is
  // `enabled`.
  [[nodiscard]] auto DeclareArray(
      const ErasedReference& whole, ArrayResizer resize, bool enabled)
      -> std::int64_t;
  // The term for the size of the array the storage `whole` names, holding
  // `count` elements now: a variable where the array was declared random and
  // its size is not yet settled, and the size it has otherwise.
  [[nodiscard]] auto ArraySize(const ErasedReference& whole, std::size_t count)
      -> std::int64_t;
  // The variable `term` is one a function a constraint calls is handed, so
  // it is chosen before the constraints the call's answer enters (LRM
  // 18.5.11).
  void Want(std::int64_t term);
  // Settles what has to be chosen first: the size of every random array a
  // constraint sized, by the constraints that reach a size and no element of
  // an array being sized (LRM 18.5.7.1), and every variable a function is
  // handed, by the constraints reading no other random variable (LRM
  // 18.5.11). Each array is resized and each variable written, held from then
  // on, and the description is then stated again to a problem holding
  // nothing. False where nothing had to be, which leaves the problem as it
  // is, or where nothing could be, after which the call fails.
  [[nodiscard]] auto SettleFirst() -> bool;
  [[nodiscard]] auto Failed() const -> bool {
    return failed_;
  }
  // Puts back what settling changed, for a call that fails (LRM 18.6.3).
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
  // A term at another width, extended by its sign or by zeros where wider.
  [[nodiscard]] auto Resize(
      std::int64_t a, std::int64_t width, bool sign_extend) -> std::int64_t;
  // `width` bits of a term from bit `offset` up.
  [[nodiscard]] auto Slice(
      std::int64_t a, std::int64_t offset, std::int64_t width) -> std::int64_t;

  // Whether the call chooses some bit of `term`, and the value of a term it
  // chooses none of, its bits above 64 dropped. A select at a position such a
  // term gives names the one part at that value, and one at a position the
  // call chooses stands for whichever part the answer reaches.
  [[nodiscard]] auto Chooses(std::int64_t term) const -> bool;
  [[nodiscard]] auto HeldValue(std::int64_t term) const -> std::int64_t;

  // A primary, answered as which one it is: the `count` bits from bit `first`
  // of the storage `storage` names, lying in the variable `declared` names;
  // the size of the array `array` names; or every part of the variable
  // `declared` names. Naming a part chooses nothing of it: what the call
  // chooses is what the variables' declarations and the constraints say.
  [[nodiscard]] auto PrimaryBits(
      std::int64_t first, std::int64_t count, const ErasedReference& declared,
      const ErasedReference& storage) -> std::int64_t;
  [[nodiscard]] auto PrimarySize(
      const ErasedReference& declared, const ErasedReference& array)
      -> std::int64_t;
  [[nodiscard]] auto PrimaryEveryPart(const ErasedReference& declared)
      -> std::int64_t;
  // `position` is a position the primary `primary` is reached by; where the
  // call chooses it, the primary is a part the call places, since which part
  // it reaches is not settled until the answer is.
  void PrimaryPlacedBy(std::int64_t primary, std::int64_t position);

  // A constraint every answer meets (LRM 18.5), and one an answer meets where
  // it can (LRM 18.5.13); each holds where its term is nonzero. A soft one
  // names the primaries `named` directly in its own text, apart from any
  // condition it is under.
  void Require(std::int64_t condition);
  void Prefer(std::int64_t condition, std::span<const std::int64_t> named);
  // Drops every soft constraint stated so far, a soft distribution included,
  // whose own text names a part the primary `target` names (LRM 18.5.13.2),
  // wherever `guard` holds.
  void DisableSoft(std::int64_t target, std::int64_t guard);
  // The bits the primary `before` names are chosen before those `after`
  // names (LRM 18.5.9).
  void SolveBefore(std::int64_t before, std::int64_t after);

  // A distribution of the value of `subject` (LRM 18.5.3), holding where
  // `guard` does, answered as which distribution it is; its items follow.
  // Its ranges compare as `is_signed` says. The subject is one of the values
  // an item of nonzero weight names, or any value at all where a default is
  // given, and which item's values it takes is chosen by weight among those
  // the constraints leave some value of; within it every value the
  // constraints allow is equally likely. A soft one holds where the other
  // constraints allow it, a soft constraint stated where it is (LRM 18.5.13),
  // whose own text names `named`.
  [[nodiscard]] auto Distribution(
      std::int64_t subject, std::int64_t guard, bool is_signed) -> std::int64_t;
  [[nodiscard]] auto SoftDistribution(
      std::int64_t subject, std::int64_t guard, bool is_signed,
      std::span<const std::int64_t> named) -> std::int64_t;
  // An item of the distribution `distribution`: the values from `low` to
  // `high`, weighing `weight` each where `per_value` is set (`:=`) and
  // `weight` together otherwise (`:/`). The weight is a value the
  // description reads, not one it chooses.
  void DistributionItem(
      std::int64_t distribution, std::int64_t low, std::int64_t high,
      std::int64_t weight, bool per_value);
  // `default :/ weight`: every value no item names, weighing `weight`
  // together.
  void DistributionDefault(std::int64_t distribution, std::int64_t weight);

  // A set of values that differ pairwise (LRM 18.5.4), answered as which set
  // it is; its members follow, and it is required, where `guard` holds, once
  // they are all named.
  [[nodiscard]] auto UniqueSet() -> std::int64_t;
  void UniqueMember(std::int64_t set, std::int64_t term);
  void UniqueRequire(std::int64_t set, std::int64_t guard);

  // The object a class's `randomize()` was called on, and the random objects
  // its handles reach (LRM 18.4, 18.6.2), each once; none for
  // `std::randomize()`.
  [[nodiscard]] auto Object() const -> const value::ObjectRef& {
    return object_;
  }
  // The object whose random handles are walked next, which reaches each
  // object they name.
  void WalkHandlesOf(const value::ObjectRef& container);
  // `nested` is named by a random handle of the object whose handles are
  // being walked, and joins the call's objects unless it is one already.
  void AddNested(const value::ObjectRef& nested);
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
  [[nodiscard]] auto Nested() const -> const std::vector<value::ObjectRef>& {
    return nested_;
  }

  // Whether an answer exists; where one does it is drawn and kept for landing.
  // A call whose orderings or disables in force still name a part it places
  // fails here, where nothing is left to place it.
  [[nodiscard]] auto Solve() -> bool;
  // Writes the drawn answer into every chosen variable, each as an assignment
  // to it is written (LRM 18.6.1).
  void Commit();

 private:
  struct Variable {
    ErasedReference lent;
    const value::ValueType* type;
    std::uint32_t term;
    std::vector<std::uint32_t> inputs;
    bool random;
    ConstraintCycle* cycle;
    // The values its enumeration names, in declared order, where its type is
    // one: all it takes where it is chosen. A member holding x or z, which no
    // constraint gives a variable (LRM 18.3), is none.
    std::optional<std::vector<std::optional<std::vector<bool>>>> members;
    // The array whose size this variable is, which is resized rather than
    // written; none for a variable that is storage.
    std::optional<std::size_t> size_of;
    // Which of its bits the call chooses, least significant first, where the
    // call names only some of them; none where it chooses every bit. A bit not
    // chosen holds what it holds now and is not written.
    std::optional<std::vector<bool>> chosen = std::nullopt;
  };
  struct RandomArray {
    ErasedReference whole;
    ArrayResizer resize;
    bool enabled;
    std::vector<std::size_t> elements;
    std::optional<std::size_t> size;
  };
  // Where a soft constraint stands among the others, which is its priority
  // (LRM 18.5.13.1), what its own text names, and where a disable drops it:
  // wherever the condition of some disable naming it holds.
  struct SoftStanding {
    std::size_t stated = 0;
    std::vector<ConstraintPrimary> named;
    CircuitLiteral dropped = kFalseLiteral;
  };
  struct Soft {
    CircuitLiteral condition;
    SoftStanding standing;
  };

  // What the soft constraint `soft` asks of an answer: its condition, except
  // where a disable drops it.
  [[nodiscard]] auto Asked(const Soft& soft) -> CircuitLiteral;

  // The bits of a term the description reads rather than chooses, least
  // significant first, which a weight's and a range's bounds are.
  [[nodiscard]] auto HeldBits(std::int64_t term) const -> std::vector<bool>;
  // Which item of each distribution its subject takes, each required where
  // its guard holds, `condition` being every constraint so far; false where
  // a distribution required to hold has no item the constraints leave room
  // for.
  [[nodiscard]] auto ChooseDistributions(CircuitLiteral& condition) -> bool;

  [[nodiscard]] auto Chosen(
      support::RandomQualifier declared, bool enabled,
      const void* storage) const -> bool;
  // A new variable, answering its term.
  auto AddVariable(
      const ErasedReference& lent, const void* value,
      const value::ValueType& type, bool random, ConstraintCycle* cycle,
      const value::Enumeration* members) -> std::int64_t;
  // The generator every draw of the call takes from.
  [[nodiscard]] auto CallGenerator() -> DrawRng&;
  // The values `variable` may take where it is chosen: the members its
  // enumeration names, or none where it may take any value.
  [[nodiscard]] static auto MemberValues(const Variable& variable)
      -> std::vector<std::vector<bool>>;
  // `variable` holding the value whose bits are `bits`, low bit first.
  [[nodiscard]] auto Pin(
      const Variable& variable, const std::vector<bool>& bits)
      -> CircuitLiteral;
  // Forgets everything stated, keeping which objects the call reaches and
  // what it lists.
  void Restart();
  // Chooses each `randc` variable's next value before anything else (LRM
  // 18.4.2), pinning it in `condition`; false where one has none left.
  [[nodiscard]] auto ChooseCycles(CircuitLiteral& condition) -> bool;
  [[nodiscard]] auto Bits(std::int64_t term) const -> const CircuitBits&;
  [[nodiscard]] auto Make(CircuitBits bits) -> std::int64_t;
  [[nodiscard]] auto Truth(std::int64_t term) -> CircuitLiteral;
  [[nodiscard]] auto VariableOf(std::int64_t term) const
      -> std::optional<std::size_t>;
  [[nodiscard]] auto PrimaryAt(std::int64_t primary) const
      -> const ConstraintPrimary&;
  // Where the next soft constraint stands, its own text naming the primaries
  // `named` answer as.
  [[nodiscard]] auto NextSoftStanding(std::span<const std::int64_t> named)
      -> SoftStanding;
  // Whether the primary an ordering or a disable names is a part the call
  // places, which the construct cannot act on until the answer has placed it
  // (LRM 18.5.9 orders variables, and such a part is none of them until then).
  // The first construct naming one is kept for `Solve` to fail the call by;
  // settling first can still place it, and the description is then stated
  // again.
  [[nodiscard]] auto Unplaced(std::int64_t primary, std::string_view construct)
      -> bool;
  // The inputs of the bits `primary` names that the call chooses, least
  // significant first.
  [[nodiscard]] auto InputsOf(const ConstraintPrimary& primary) const
      -> std::vector<std::uint32_t>;
  [[nodiscard]] auto SameWidth(std::int64_t a, std::int64_t b) const
      -> const CircuitBits&;

  // The run the call is made in, whose command line bounds how far a call
  // counts solutions and to which a draw past that is reported.
  RuntimeEffects* runtime_;
  base::SourceLocation written_at_;
  DrawRng* generator_;
  // What the call draws from: a generator split from `generator_` at the
  // first draw, after `pre_randomize` has run and may have seeded it (LRM
  // 18.13.3), so the object's own generator advances by the same amount
  // whatever the call draws, once it chooses anything.
  std::optional<DrawRng> call_generator_;
  value::ObjectRef object_;
  std::vector<value::ObjectRef> nested_;
  // The objects each of the call's objects reaches by its random handles, in
  // the order its handles are declared, and the object being walked.
  std::unordered_map<GcObject*, std::vector<GcObject*>> reaches_;
  GcObject* walking_ = nullptr;
  // The storage the call lists, where it lists any.
  std::optional<std::unordered_set<const void*>> listed_;
  ConstraintCircuit circuit_;
  std::vector<CircuitBits> terms_;
  std::vector<Variable> variables_;
  std::unordered_map<const void*, std::size_t> variable_at_;
  std::unordered_map<const void*, value::Enumeration> members_;
  std::vector<CircuitLiteral> hard_;
  std::vector<Soft> soft_;
  // How many soft constraints and soft distributions are stated so far.
  std::size_t softs_stated_ = 0;
  std::vector<ConstraintPrimary> primaries_;
  // Each ordering, as the inputs of the bits it names that the call chooses:
  // what is chosen first, and what after it.
  std::vector<std::pair<std::vector<std::uint32_t>, std::vector<std::uint32_t>>>
      order_;
  // The first ordering or disable stated that names a part the call places.
  std::optional<std::string_view> unplaced_;
  struct WeightedValues {
    CircuitLiteral member;
    Natural weight;
  };
  // A distribution, and where a soft one stands, which becomes the soft
  // constraint of the item chosen.
  struct WeightedChoice {
    CircuitBits subject;
    CircuitLiteral guard;
    bool is_signed;
    std::optional<SoftStanding> soft;
    std::vector<WeightedValues> items;
    std::optional<Natural> default_weight;
  };
  std::vector<WeightedChoice> distributions_;
  std::vector<std::vector<std::int64_t>> unique_;
  std::vector<RandomArray> arrays_;
  std::unordered_map<const void*, std::size_t> array_at_;
  // The variables wanted first, by their index, until settled.
  std::unordered_set<std::size_t> wanted_;
  // The storage settled first, held from then on.
  std::unordered_set<const void*> settled_;
  // How to put back each change settling made, in the order made.
  std::vector<std::function<void()>> undo_;
  bool settled_first_ = false;
  bool failed_ = false;
  // Whether some draw of the call was made past the budget.
  bool drew_past_budget_ = false;
  // The value drawn for each input of the circuit, once solved.
  std::vector<bool> answer_;
  // The value each `randc` variable took, which landing takes from its cycle.
  std::vector<std::pair<ConstraintCycle*, std::uint64_t>> cycled_;
  RandomWalk walk_;
};

}  // namespace lyra::runtime
