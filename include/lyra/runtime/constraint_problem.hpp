#pragma once

#include <cstddef>
#include <cstdint>
#include <initializer_list>
#include <optional>
#include <span>
#include <string_view>
#include <unordered_set>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/source_location.hpp"
#include "lyra/runtime/constraint_answers.hpp"
#include "lyra/runtime/constraint_cycle.hpp"
#include "lyra/runtime/constraint_term.hpp"
#include "lyra/runtime/natural.hpp"
#include "lyra/runtime/randomize_text.hpp"
#include "lyra/runtime/randomize_work.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/value_set.hpp"
#include "lyra/value/enumeration.hpp"

namespace lyra::runtime {

class RuntimeEffects;

// Bits chosen of a variable, or the size chosen for an array.
struct ChosenBits {
  Place variable;
  BitRun bits;
  TermValue value;
};
// The position of its cycle a `randc` variable took (LRM 18.4.2).
struct CycleTaken {
  Place variable;
  std::uint64_t position = 0;
};
struct ChosenValues {
  std::vector<ChosenBits> bits;
  std::vector<CycleTaken> cycles;
};

// What a statement came to. It met an evaluation error (LRM 18.5.12), of the
// constraint `constraint`; one of its constructs names a part at a position the
// call chooses, which nothing is left to place; its orderings put a variable
// before itself (LRM 18.5.9, 18.5.11); or nothing meets its constraints.
struct EvaluationError {
  EvaluationErrorKind kind = EvaluationErrorKind::kNullObject;
  base::SourceLocation at;
};
struct StatementFails {
  EvaluationError error;
  Place constraint;
};
struct PartIsUnplaced {
  std::string_view construct;
};
struct OrderedInACircle {
  std::string_view message;
};
struct NoAnswer {};
// It is a step, and the call is stated again after it: the arrays whose objects
// join later keep the sizes they have; each array named holds too few elements
// for the sizes its constraints allow, and is grown to the count beside it; or
// these values are held, those of `drawn_ahead` only because an order puts them
// before what the rest waits for.
struct HoldJoiningSizes {};
struct GrowArrays {
  std::vector<std::pair<Place, std::uint64_t>> counts;
};
struct HoldValues {
  ChosenValues values;
  std::vector<Place> drawn_ahead;
};
// It is answered.
struct Answered {
  ChosenValues values;
};
// Of what two parts of one statement come to, the call goes by the earlier of
// these: what the program states wrongly is an error whether or not the rest
// has an answer, and a part still to be stated may be wrong as well, so a step
// comes before there being none.
using StatementOutcome = std::variant<
    StatementFails, PartIsUnplaced, OrderedInACircle, HoldJoiningSizes,
    GrowArrays, NoAnswer, HoldValues, Answered>;

// Bits of variables drawn together, each value drawn being the bits beside it.
// `first` is the first of the variables tied so, those settled among them,
// which draws of one call are made in the order of.
struct BitsDrawnTogether {
  Place first;
  ValuesToDraw values;
  std::vector<std::pair<Place, BitRun>> bits;
};
// A statement answered by draws none of which follows from another, and by what
// it settled.
struct IndependentDraws {
  std::vector<BitsDrawnTogether> draws;
  std::vector<ChosenBits> settled;
};
// A statement some draw of which follows from one before it. Beside each
// `randc` variable it chooses is what tells the constraints on that one from
// others: equal for two calls where they are the same (LRM 18.4.2).
struct DependentDraws {
  std::vector<std::pair<Place, std::size_t>> cycle_signatures;
};
// What a statement comes to before anything is drawn.
using SettledStatement =
    std::variant<StatementOutcome, IndependentDraws, DependentDraws>;

// What one call draws with: a generator split from the one it is handed at the
// first draw, after `pre_randomize` has run and may have seeded it (LRM
// 18.13.3), so the object's own generator advances by the same amount whatever
// the call draws, once it chooses anything; and the work it may still do.
class CallDraws {
 public:
  CallDraws(RuntimeEffects& runtime, DrawRng& generator);

  [[nodiscard]] auto Generator() -> DrawRng&;
  [[nodiscard]] auto Work() -> RandomizeWork& {
    return work_;
  }
  // Says, once for the place the call is written at, that some solutions are
  // likelier than others, or stops the call where the run allows none such.
  void ReportUnequalChances();

 private:
  RuntimeEffects* runtime_;
  DrawRng* handed_;
  std::optional<DrawRng> generator_;
  RandomizeWork work_;
};

// The cycle each `randc` variable a statement chooses runs through, which its
// owner keeps, by the variable's place.
using CyclesByPlace = std::vector<std::pair<Place, ConstraintCycle*>>;

// The question one text and the values of its inputs ask (LRM 18.6.1, 18.12):
// which values the variables it may choose take so that every constraint in
// force holds. It follows from those alone, so everything here that draws
// nothing answers the same for every call that states them, and what a call
// adds -- a generator, the cycles of its variables -- is handed to `Draw`.
//
// Every value of the text is a term: a variable, a constant, or an operation
// over terms. Stating is the evaluation, before anything is solved, of every
// value the call does not choose (LRM 18.5.12), so a value may instead be an
// evaluation error; an operation over one is that error, except where Figure
// 18-3 lets a logical operation's other operand decide it, and a constraint
// reading one is not stated. A variable held is a constant.
//
// The size of a random array is chosen where a constraint reads it (LRM 18.4),
// together with what the constraints ask of the elements: an element is read
// where the size holds its position and reads as its type's default where it
// does not (LRM 7.4.5), and a position past what the array holds now reads a
// value nothing constrains until the array is grown to the largest size the
// constraints allow. So a text may ask for a step before its answer: the array
// is grown so; what a function is handed is chosen ahead of the constraints its
// answer enters (LRM 18.5.11); or a size a `foreach` or a reduction iterates
// over is chosen, and held, before the iteration is stated (LRM 18.5.7.1). A
// step holds what the rest waits for, and nothing that a part not stated yet
// could still constrain.
//
// An answer is drawn uniformly among the assignments making every hard
// constraint true (LRM 18.5.9), or, where that takes more work than a call may
// do, as any one of them, after keeping each soft constraint that can still
// hold, the latest stated first (LRM 18.5.13.1), and choosing the bits an
// ordering names before those it names after them, each set as late as the
// orderings let it be and among the values the later sets can complete (LRM
// 18.5.9), a size in a set above the elements it holds (LRM 18.4). A
// distribution is one of those constraints, and weighs its subject once the
// last of it is about to be drawn (LRM 18.5.3).
class ConstraintProblem {
 public:
  // What `text` asks, `inputs` being the words of its inputs in the order it
  // tells them, worked out within `work`.
  ConstraintProblem(
      std::span<const Told> text, std::span<const std::uint64_t> inputs,
      const RandomizeWork& work);

  // The answer to `question` about the value told at `of`.
  [[nodiscard]] auto Answer(Question question, Place of) -> std::int64_t;

  // What the statement comes to, as far as nothing need be drawn for it. Once
  // asked, what is left to draw is drawn by `Draw`.
  [[nodiscard]] auto Settle() -> SettledStatement;
  // Draws what the statement comes to. It works on the problem's own terms, so
  // a problem that is kept is copied for each draw.
  [[nodiscard]] auto Draw(CallDraws& draws, CyclesByPlace cycles)
      -> StatementOutcome;

  // The work done so far.
  [[nodiscard]] auto Spent() const -> std::size_t {
    return work_.Spent();
  }
  // About how many bytes it holds.
  [[nodiscard]] auto HeldBytes() const -> std::size_t;

 private:
  // A value the text reads and does not choose, of at most a word. Of the
  // elements of a list most are only gathered into a set of numbers, so one is
  // a term only once some operation reads it.
  struct HeldNumber {
    std::uint64_t number = 0;
    std::uint32_t width = 0;
  };
  using StatedTerm = std::variant<TermId, HeldNumber, EvaluationError>;

  // Bits of a variable that are chosen together: `width` of them from bit
  // `first` up, whose value is `leaf`.
  struct ChosenPart {
    LeafId leaf;
    std::uint32_t first = 0;
    std::uint32_t width = 0;
  };
  struct Variable {
    Place place;
    // What the call chooses of it, the least significant first: nothing where
    // it is held.
    std::vector<ChosenPart> parts;
    bool cyclic = false;
    // The enumeration whose members a cycle runs through, in declared order.
    std::optional<value::Enumeration> members;
    // The array whose size this variable is.
    std::optional<std::size_t> size_of;
  };
  // An array whose size the program chooses: its elements, and the variable its
  // size is where a constraint reads it while the call may choose it.
  struct RandomArray {
    Place place;
    std::int64_t largest_size = 0;
    std::uint64_t count = 0;
    std::uint64_t count_before = 0;
    // The array it lies within, and where that one holds it.
    std::optional<std::size_t> within;
    std::int64_t position = 0;
    std::vector<std::size_t> elements;
    std::optional<std::size_t> size;
    // Whether the text reads a position past what the array holds.
    bool read_past_storage = false;
    // Whether what is stated waits for its size to be chosen: a `foreach` or a
    // reduction over it, a position given by it, or a guard only its elements
    // may decide.
    bool awaited = false;
    // Whether the objects its elements name wait for its size to join.
    bool joins_later = false;
  };

  // A primary an ordering or a `disable soft` names, and one a soft
  // constraint's own text names directly (LRM 18.5.9, 18.5.13.2): bits of the
  // storage of its own a name reaches, lying in the variable the source
  // declares; the size of an array; each element an array holds, however many
  // the call makes it hold; every part of a declared variable, where the text
  // names it whole; a part at a position the call chooses, which stands for
  // every part of each declared variable some position reaches, past a handle
  // an element is among them, until the answer places it; or no part, for a
  // name reached through a handle that is null, which names no object (LRM
  // 8.4). Each is identified by storage, never by what the call chooses of it,
  // so it names the same thing whether the variable is chosen or held.
  struct BitsOfStorage {
    Place declared;
    Place storage;
    BitRun bits;
  };
  struct SizeOfArray {
    Place declared;
    Place array;
  };
  struct ElementsOfArray {
    Place declared;
    Place array;
  };
  struct EveryPartOfVariable {
    Place declared;
  };
  struct PartPlacedByCall {
    std::vector<Place> declared;
  };
  struct NoPart {};
  using Primary = std::variant<
      BitsOfStorage, SizeOfArray, ElementsOfArray, EveryPartOfVariable,
      PartPlacedByCall, NoPart>;

  // The bounds of the values an item names, and whether its weight is each
  // one's rather than all of theirs together.
  struct WeighedRange {
    TermId low;
    TermId high;
    bool per_value = false;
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
    std::vector<Primary> named;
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

  // What a text begins and names one by one: a distribution's terms (LRM
  // 18.5.3); a set of values that differ (LRM 18.5.4), each with the bit saying
  // it is one; whether a value is one of several, those named so far that are
  // numbers, whether it is one of the others, and the first error among them;
  // and the variables a computation reads (LRM 18.5.11).
  struct StatedItem {
    Place low;
    Place high;
    Place weight;
    bool per_value = false;
  };
  struct StatedDistribution {
    Place place;
    Place subject;
    bool is_signed;
    std::vector<StatedItem> items;
    std::optional<Place> default_weight;
  };
  struct UniqueMember {
    Place value;
    Place present;
  };
  struct StatedUniqueSet {
    Place place;
    std::vector<UniqueMember> members;
  };
  struct StatedMembership {
    Place place;
    Place of;
    std::vector<ValueRange> numbers;
    TermId is_other;
    std::optional<EvaluationError> error;
  };
  struct StatedComputation {
    Place place;
    std::unordered_set<std::size_t> reads;
  };
  struct StatedPrimary {
    Place place;
    Primary primary;
  };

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

  // States what is told at `at_`, taking its inputs from the front of
  // `inputs`.
  void State(const TellVariable& told, std::span<const std::uint64_t> inputs);
  void State(const TellChosenBits& told, std::span<const std::uint64_t> inputs);
  void State(const TellSizedArray& told, std::span<const std::uint64_t> inputs);
  void State(const TellHeld& told, std::span<const std::uint64_t> inputs);
  void State(const TellNoValue& told);
  void State(const TellUnary& told);
  void State(const TellBinary& told);
  void State(const TellEqual& told);
  void State(const TellSelect& told);
  void State(const TellResize& told);
  void State(const TellSlice& told);
  void State(const TellReverseBlocks& told);
  void State(const TellMembership& told);
  void State(const TellMembershipValue& told);
  void State(const TellMembershipHolds& told);
  void State(const TellSizeOf& told);
  void State(const TellHoldsPosition& told);
  void State(const TellPastStorage& told);
  void State(const TellUnconstrained& told);
  void State(const TellWaitsForSize& told);
  void State(const TellComputationReads& told);
  void State(const TellComputationUnknown& told);
  void State(const TellUnnamedPart& told);
  void State(const TellPrimaryPlacedBy& told);
  void State(const TellPrimaryMayBe& told);
  void State(const TellRequire& told);
  void State(const TellPrefer& told);
  void State(const TellDisableSoft& told);
  void State(const TellSolveBefore& told);
  void State(const TellDistributionItem& told);
  void State(const TellDistributionDefault& told);
  void State(const TellDistributionRequire& told);
  void State(const TellDistributionPrefer& told);
  void State(const TellUniqueMember& told);
  void State(const TellUniqueRequire& told);
  void State(const TellAsk& told);
  void StatePrimary(Primary primary);

  // The value told at `at_` is `stated`.
  void Make(StatedTerm stated);
  [[nodiscard]] auto Stated(Place place) const -> const StatedTerm&;
  [[nodiscard]] auto IsEvaluated(Place place) const -> bool;
  // The number told at `place`, where it is one of at most a word.
  [[nodiscard]] auto NumberAt(Place place) const
      -> std::optional<std::uint64_t>;
  // What is told at `place`, which is no evaluation error, and one bit saying
  // whether it is not zero.
  [[nodiscard]] auto Value(Place place) -> TermId;
  [[nodiscard]] auto Truth(Place place) -> TermId;
  // Whether the value at `place` is held at the truth `truth`.
  [[nodiscard]] auto HeldAs(Place place, bool truth) -> bool;
  // The first of `places` that is an evaluation error, which an operation over
  // them is; none where each has a value.
  [[nodiscard]] auto ErrorAmong(std::initializer_list<Place> places) const
      -> std::optional<EvaluationError>;
  [[nodiscard]] auto ErrorAmong(std::span<const Place> places) const
      -> std::optional<EvaluationError>;
  // The first of `places` that is an evaluation error, where the value of
  // another could decide the operation over them all the same. An element has
  // its value once the size of its array is chosen (LRM 18.5.7.1), so where
  // there is an error the sizes the others read elements by are awaited, and
  // the operation is stated again with them held.
  [[nodiscard]] auto ErrorUnlessDecided(std::initializer_list<Place> places)
      -> std::optional<EvaluationError>;
  // The constraint told at `at_` reads `error`, so it is not stated, and the
  // statement fails where it is not a step.
  void Unstated(const EvaluationError& error);
  // The value `assuming` gives the value at `place`, or that value itself where
  // it gives it none.
  [[nodiscard]] auto AsAssumed(Place place, std::span<const Assumed> assuming)
      -> Place;
  [[nodiscard]] auto LogicalOperation(const TellBinary& told) -> StatedTerm;

  [[nodiscard]] auto MakeLeaf(std::uint32_t width, LeafMeaning meaning)
      -> LeafId;
  // What `leaf` awaits, or none where it is no value awaited.
  [[nodiscard]] auto AwaitedAt(LeafId leaf) const -> const AwaitedValue*;
  // The random variables, by their index, that the value at `place` reads, and
  // those that each value it reads that is not known yet waits for.
  [[nodiscard]] auto RandomVariablesRead(Place place)
      -> std::unordered_set<std::size_t>;
  [[nodiscard]] auto AwaitedBy(Place place) -> std::unordered_set<std::size_t>;
  // Whether `of` is a value one of `members` names. A member holding x or z,
  // which no constraint gives a variable (LRM 18.3), names none.
  [[nodiscard]] auto IsMember(TermId of, const value::Enumeration& members)
      -> TermId;
  // One bit: whether `a` is below `b`.
  [[nodiscard]] auto Below(TermId a, TermId b, bool is_signed) -> TermId;
  [[nodiscard]] auto SizeOf(const RandomArray& array) -> TermId;
  // One bit: whether the size the answer gives `array` holds `position`.
  [[nodiscard]] auto Holds(const RandomArray& array, std::int64_t position)
      -> TermId;

  // The variable or the array told at `place`, by its index, where one is.
  [[nodiscard]] auto VariableAt(Place place) const
      -> std::optional<std::size_t>;
  [[nodiscard]] auto ArrayAt(Place place) const -> std::optional<std::size_t>;
  [[nodiscard]] auto PrimaryAt(Place place) const -> const Primary&;
  [[nodiscard]] auto PrimariesAt(std::span<const Place> places) const
      -> std::vector<Primary>;
  // The variables the source declares that a primary may lie in.
  [[nodiscard]] static auto DeclaredOf(const Primary& primary)
      -> std::vector<Place>;
  // Whether the primary at `place`, which `construct` names, is a part the call
  // places, which the construct cannot act on until the answer has placed it
  // (LRM 18.5.9 orders variables, and such a part is none of them until then).
  // The first construct naming one is kept: a step can still place it, and
  // where none does the statement fails by it.
  [[nodiscard]] auto Unplaced(Place place, std::string_view construct) -> bool;
  // What the call chooses of what `primary` names.
  [[nodiscard]] auto LeavesOf(const Primary& primary) const
      -> std::vector<LeafId>;
  // Whether two primaries share a part: bits of one storage that meet, the
  // size of one array or the elements it holds, an element or an array's size
  // one names and the other holds, or anything of a declared variable every
  // part of which one of them stands for. No part is shared with anything.
  [[nodiscard]] auto Overlaps(const Primary& a, const Primary& b) const -> bool;
  // Whether the array told at `outer` holds the one told at `inner`, or the
  // element told at `storage`, at any depth below it.
  [[nodiscard]] auto HoldsArray(Place outer, Place inner) const -> bool;
  [[nodiscard]] auto HoldsElement(Place array, Place storage) const -> bool;
  // Whether the array `inner` is the array `outer` or lies within it.
  [[nodiscard]] auto LiesWithin(std::size_t inner, std::size_t outer) const
      -> bool;

  // What the soft constraint `soft` asks of an answer once its disables are
  // taken in: where one drops it, it asks nothing and weighs nothing.
  [[nodiscard]] auto Asked(const Soft& soft) -> Constraint;
  // What the distribution told at `place` asks of an answer under the guard at
  // `guard`: that its subject be a value something of nonzero weight names (LRM
  // 18.5.3). None where something it reads has no value, and it is not stated.
  [[nodiscard]] auto ConstraintOf(Place place, Place guard)
      -> std::optional<Constraint>;
  // The numbers `weighing` weighs by, in the order of its items: the bounds of
  // each, where it has some, and its weight.
  [[nodiscard]] static auto NumbersOf(const Weighing& weighing)
      -> std::vector<TermId>;
  // Every term `constraint` states: its condition, and, of a distribution, its
  // subject and all that weighing it reads.
  [[nodiscard]] static auto TermsOf(const Constraint& constraint)
      -> std::vector<TermId>;
  // Replaces every value `by` names in every term stated.
  void Substitute(const LeafTerms& by);

  // Random variables that constraints tie together, by their index, which are
  // drawn apart from every other: what every answer meets, the distributions
  // among that, and the soft constraints on them, the highest ranked first.
  // What is chosen of them is a constant to all of it. `named` is what the
  // constraints of the program name, a soft one's only where it is kept, each
  // read off its text as stated, since a value chosen can take a name out of
  // it.
  struct SoftOfGroup {
    Constraint asks;
    std::vector<LeafId> named;
  };
  struct TiedVariables {
    std::vector<TermId> conditions;
    std::vector<Weighing> weighings;
    std::vector<SoftOfGroup> soft;
    std::vector<std::size_t> variables;
    std::vector<LeafId> named;
  };
  // The groups of variables tied together, each worked out apart; none where a
  // constraint reading nothing the call chooses does not hold (LRM 18.11.1).
  [[nodiscard]] auto Tie() -> std::optional<std::vector<TiedVariables>>;
  // Settles what of `tied` nothing is drawn for: which soft constraints are
  // kept, and the sizes that keep the length their array had. False where
  // nothing meets the constraints.
  [[nodiscard]] auto KeepSoftAndLengths(TiedVariables& tied) -> bool;
  // Takes `chosen` as part of the answer, a constant to what is asked next.
  void Choose(TiedVariables& tied, const LeafTerms& chosen);
  // What is not chosen yet of the variables of `tied`.
  [[nodiscard]] auto LeavesLeft(const TiedVariables& tied) const
      -> std::vector<LeafId>;
  // The bits of variables, or the sizes, that `leaves` are.
  [[nodiscard]] auto BitsOf(std::span<const LeafId> leaves) const
      -> std::vector<std::pair<Place, BitRun>>;
  // What was chosen of the variables `taken`, by their index.
  [[nodiscard]] auto Chosen(std::span<const std::size_t> taken) const
      -> ChosenValues;

  // Draws every group; false where nothing meets the constraints.
  [[nodiscard]] auto Solve(CallDraws& draws) -> bool;
  // Draws `tied`, whose parts are chosen in the order `height` gives.
  [[nodiscard]] auto SolveTied(
      CallDraws& draws, TiedVariables tied, std::span<const std::size_t> height)
      -> bool;
  // Picks an item of each of `due`, the distributions of what is drawn with the
  // values `set`. Whether one is asked for, its bounds and its weights are
  // known before its item is picked; where they differ among the answers left,
  // they are held to what a uniform draw of the set gives them, and what they
  // are computed from is left to be drawn. What is picked and held is added to
  // `conditions`. False where nothing meets the constraints.
  [[nodiscard]] auto WeighAll(
      CallDraws& draws, std::vector<TermId>& conditions,
      std::vector<Weighing> due, std::span<const LeafId> set) -> bool;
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
  // That the subject is among an item's values, for every item of `due`.
  [[nodiscard]] static auto ItemsOf(std::span<const Weighing> due)
      -> std::vector<TermId>;
  // Picks one of `candidates` by weight among those the constraints leave some
  // value of, and holds the subject to its values (LRM 18.5.3). `held` holds
  // the same constraints as `conditions`.
  static void Pick(
      CallDraws& draws, std::vector<TermId>& conditions, HeldConditions& held,
      std::vector<WeightedValues> candidates);
  // A draw of the values `leaves` take together where `conditions` hold,
  // uniform or reported as not; none where nothing makes them hold.
  [[nodiscard]] auto DrawLeaves(
      CallDraws& draws, std::span<const TermId> conditions,
      std::span<const LeafId> leaves) -> std::optional<LeafTerms>;
  // Chooses the next value of each `randc` variable of `tied` before anything
  // else (LRM 18.4.2); false where one has none left.
  [[nodiscard]] auto ChooseCycles(CallDraws& draws, TiedVariables& tied)
      -> bool;
  // The words of `term` where what it reads is what `chosen` says.
  [[nodiscard]] auto ValueWith(TermId term, const LeafTerms& chosen)
      -> TermValue;

  // What tells the constraints on each `randc` variable from others. An
  // ordering is no constraint on one, so this is read before any variable is
  // parted by the orderings.
  [[nodiscard]] auto CycleSignatures()
      -> std::vector<std::pair<Place, std::size_t>>;
  // Parts each variable an ordering names bits of where those bits end, so that
  // what an ordering names is whole parts (LRM 18.5.9).
  void PartAtOrderings();
  // The size of an array at a position of an array around it whose size is
  // open is pinned to its length where the answer does not hold that
  // position: the array is then no part of the answer (LRM 18.4), so nothing
  // else bounds it.
  void PinSizesTheAnswerDrops();
  // The counts to grow the arrays to whose sizes may pass what they hold, once
  // no value not known yet bears on a size: the largest the hard constraints
  // allow.
  [[nodiscard]] auto CountsToGrowTo()
      -> std::vector<std::pair<Place, std::uint64_t>>;
  // Chooses what the rest of the text waits for -- the variables a computation
  // reads (LRM 18.5.11), a size an iteration waits for (LRM 18.5.7.1) -- where
  // no other variable it waits for is ordered before it, and with it whatever
  // is chosen before it (LRM 18.5.9). It is chosen against every constraint but
  // those split off from it: one reading a value not yet known, or a variable
  // ordered a step after it (LRM 18.5.11).
  [[nodiscard]] auto ChooseAwaited(CallDraws& draws) -> StatementOutcome;
  // The variables the rest of the text waits for, by their index: every one,
  // and those that a part of it not stated yet waits for -- a name whose part
  // is not known, a `foreach` whose array's size is open. Such a part may
  // constrain any variable once it is stated, so while there is one a step
  // holds what it waits for, and what is chosen before that, and no more.
  [[nodiscard]] auto Awaited() const -> std::unordered_set<std::size_t>;
  [[nodiscard]] auto AwaitedByTheUnstated() const
      -> std::unordered_set<std::size_t>;
  // What is chosen of `variable`, the least significant first.
  [[nodiscard]] static auto LeavesOf(const Variable& variable)
      -> std::vector<LeafId>;
  // What the call chooses of what the array `array` holds: its elements, and
  // the size and the elements of each array within it.
  [[nodiscard]] auto LeavesHeldBy(std::size_t array) const
      -> std::vector<LeafId>;
  // What every constraint stated reads, by its place in `hard_` and `soft_`,
  // each value once and in increasing order.
  struct LeavesOfConstraints {
    std::vector<std::vector<LeafId>> hard;
    std::vector<std::vector<LeafId>> soft;
  };
  [[nodiscard]] auto EveryLeafRead() -> LeavesOfConstraints;
  // Which group each value nothing holds is in, joined wherever a hard
  // constraint reads two of them, `read` giving what each of those reads.
  [[nodiscard]] auto GroupsTiedByHard(std::span<const std::vector<LeafId>> read)
      const -> std::vector<std::uint32_t>;
  // The same, joined wherever a hard or soft constraint or an ordering reads
  // two of them, so that independent groups are drawn apart: a uniform draw
  // over a product is a uniform draw of each factor.
  [[nodiscard]] auto Groups(const LeavesOfConstraints& read) const
      -> std::vector<std::uint32_t>;
  // How late each part is chosen (LRM 18.5.9): its height is the longest run
  // of orderings from it to one nothing is ordered after, so a part no
  // ordering names is chosen with the last set. A size is ordered before the
  // elements its array holds (LRM 18.4), and a variable a computation reads
  // before what reads its value (LRM 18.5.11), so each is chosen in a set above
  // the last whether or not what follows it is stated yet. None where the
  // orderings close a circle.
  [[nodiscard]] auto Heights() const -> std::optional<std::vector<std::size_t>>;
  // An order between two sets of parts: `first` is chosen before `after`, and
  // at least `steps` steps before it.
  struct Precedence {
    std::vector<LeafId> first;
    std::vector<LeafId> after;
    std::size_t steps = 0;
  };
  // The orderings in force, which take no step: those the text states, in the
  // order it states them, then a size before the elements its array holds.
  [[nodiscard]] auto Orderings() const -> std::vector<Precedence>;
  // The orderings in force and those a computation sets: each other random
  // variable of a constraint reading a value not known yet is chosen a step
  // after the variables the value waits for (LRM 18.5.11).
  [[nodiscard]] auto Precedences(const LeavesOfConstraints& read) const
      -> std::vector<Precedence>;
  // How many steps each part waits behind the variables chosen first; none
  // where a circle runs through a computed value. A circle of orderings alone
  // keeps every depth, and leaves the heights none.
  [[nodiscard]] auto Depths(std::span<const Precedence> precedences) const
      -> std::optional<std::vector<std::size_t>>;
  // The circle the orderings in force close, where they do. It is asked once
  // the parts are split, and choosing values closes none.
  [[nodiscard]] auto CircleOfOrderings() -> std::optional<OrderedInACircle>;

  RandomizeWork work_;
  // The place being stated.
  Place at_;
  ConstraintTerms terms_;
  // What each value nothing holds stands for.
  std::vector<LeafMeaning> meanings_;
  // The value told at each place, a place that tells none having the number
  // zero.
  std::vector<StatedTerm> stated_;
  // What the text told of each kind, in the order of their places.
  std::vector<Variable> variables_;
  std::vector<RandomArray> arrays_;
  std::vector<StatedPrimary> primaries_;
  std::vector<StatedDistribution> distributions_;
  std::vector<StatedUniqueSet> unique_;
  std::vector<StatedMembership> memberships_;
  std::vector<StatedComputation> computations_;
  std::vector<Hard> hard_;
  // In the order stated, which is their priority, the last the highest (LRM
  // 18.5.13.1).
  std::vector<Soft> soft_;
  // Each ordering, as the primaries it names: what is chosen first, and what
  // after it.
  std::vector<std::pair<Primary, Primary>> order_;
  // The first ordering or disable stated that names a part the call places.
  std::optional<std::string_view> unplaced_;
  // The random variables, by their index, that the position of a name the call
  // places reads.
  std::unordered_set<std::size_t> placing_;
  // The first error a constraint met.
  std::optional<StatementFails> error_;
  // The cycles of the call `Draw` draws for.
  CyclesByPlace cycles_;
  // The value chosen for each part of a variable, and the position each `randc`
  // variable took.
  LeafTerms answer_;
  std::vector<CycleTaken> cycled_;
};

}  // namespace lyra::runtime
