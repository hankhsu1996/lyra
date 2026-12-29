#pragma once

#include <cstdint>
#include <map>
#include <optional>
#include <set>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/id.hpp"
#include "lyra/base/id_range.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/assertion.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/lowering/hir_to_mir/property_condition.hpp"
#include "lyra/lowering/hir_to_mir/saved_operands.hpp"
#include "lyra/support/evaluation_words.hpp"

namespace lyra::lowering::hir_to_mir {

// A property as the code checking it is written from it, and where each thing
// an attempt can wait for is kept from one tick to the next.
//
// Attempts are kept side by side, a bit each, so a thing they can wait for is a
// machine word saying which do, or a queue of such words where how long each
// has waited matters. What is stated here follows the source's text and never a
// bound written in it.

struct KeptWordIdTag {
  static constexpr bool kStableWithinBody = true;
};
using KeptWordId = base::Id<KeptWordIdTag>;

struct WaitQueueIdTag {
  static constexpr bool kStableWithinBody = true;
};
using WaitQueueId = base::Id<WaitQueueIdTag>;

struct LaidSequenceIdTag {
  static constexpr bool kStableWithinBody = true;
};
using LaidSequenceId = base::Id<LaidSequenceIdTag>;

struct LaidPropertyIdTag {
  static constexpr bool kStableWithinBody = true;
};
using LaidPropertyId = base::Id<LaidPropertyIdTag>;

struct LaidTableIdTag {
  static constexpr bool kStableWithinBody = true;
};
using LaidTableId = base::Id<LaidTableIdTag>;
inline constexpr LaidTableId kAttemptsTable{0};

struct KeptValueIdTag {
  static constexpr bool kStableWithinBody = true;
};
using KeptValueId = base::Id<KeptValueIdTag>;

struct ValueUseIdTag {
  static constexpr bool kStableWithinBody = true;
};
using ValueUseId = base::Id<ValueUseIdTag>;

struct ValueDefIdTag {
  static constexpr bool kStableWithinBody = true;
};
using ValueDefId = base::Id<ValueDefIdTag>;

struct RepetitionCountIdTag {
  static constexpr bool kStableWithinBody = true;
};
using RepetitionCountId = base::Id<RepetitionCountIdTag>;

struct LaidPlaceIdTag {
  static constexpr bool kStableWithinBody = true;
};
using LaidPlaceId = base::Id<LaidPlaceIdTag>;
// Where every attempt begins.
inline constexpr LaidPlaceId kAttemptsPlace{0};

struct LaidRepetitionIdTag {
  static constexpr bool kStableWithinBody = true;
};
using LaidRepetitionId = base::Id<LaidRepetitionIdTag>;

struct BeginsIdTag {
  static constexpr bool kStableWithinBody = true;
};
using BeginsId = base::Id<BeginsIdTag>;

struct MatchEndIdTag {
  static constexpr bool kStableWithinBody = true;
};
using MatchEndId = base::Id<MatchEndIdTag>;

// What a value is of: a local variable of the source, how many repetitions of a
// sequence are done, or what an attempt saved, which never changes.
using ValueSource =
    std::variant<hir::ProceduralVarId, RepetitionCountId, SavedOperandId>;

// What `source` is as one entry of the sequence or property declaring it has it
// (LRM 16.10): a value for each evaluation of `table`, set anew where no value
// it had before can still be read.
struct KeptValue {
  ValueSource source;
  LaidTableId table;
  // Whether it is kept as it was before the settings of a tick too. Something
  // reads it so, or an evaluation given it can set it at the tick it begins at,
  // while what it was given still tells it from the others begun there.
  bool kept_as_before = false;
  // The waits something still reads it after, by where who waits is kept. In
  // any other it is of no matter, whatever it is.
  std::set<KeptWordId> live_in;
  std::set<WaitQueueId> live_in_queues;
};
// One read of a value: as it stands, or as it was before the tick.
struct ValueUse {
  KeptValueId value;
  bool as_before = false;
};
// One place giving a value anew. Where `first`, an evaluation comes to it once
// and before any other giving the same value, so there is none it had before.
struct ValueDef {
  KeptValueId value;
  bool first = false;
};

// Holds where `least` repetitions or more are done.
struct CountReaches {
  RepetitionCountId count;
  std::uint32_t least = 0;
};
using LaidTest = std::variant<PropertyCondition, CountReaches>;
// A condition, and each value an evaluation alone holds that it reads. One that
// reads none is answered once for all of them.
struct LaidCondition {
  LaidTest test;
  std::vector<ValueUseId> reads;
};

// Every formal of an instance that is a local variable set to its actual, all
// of them read before any is set (LRM 16.10).
struct EntersInstance {
  std::vector<hir::LocalArgument> arguments;
  // The variables started at their type's default, since what gives one its
  // first value writes a part of it alone.
  std::vector<hir::ProceduralVarId> at_default;
};
// Match items run in the order written (LRM 16.10, 16.11), a declaration
// assignment among them as the item it is rewritten to (LRM F.4.3).
//
// A subroutine among them is called once for each attempt a match is of. One
// evaluation can be of several attempts, and several can be of one, so where
// there is a subroutine `caller` is begun with the values as the match ended,
// and does the calling.
struct RunsMatchItems {
  std::vector<hir::MatchItem> items;
  std::optional<BeginsId> caller;
};
// No repetition is done.
struct StartsCount {
  RepetitionCountId count;
};
// One more is, `most` standing for that many and any more.
struct CountsRepetition {
  RepetitionCountId count;
  std::uint32_t most = 0;
};
using LaidRun =
    std::variant<EntersInstance, RunsMatchItems, StartsCount, CountsRepetition>;
struct LaidAction {
  LaidRun run;
  std::vector<ValueUseId> reads;
  std::vector<ValueDefId> sets;
  // Whether it is what an instance does as it is entered, ahead of its body.
  bool at_entry = false;
};

// What an evaluation needs another of its own table to come to, to hold itself.
struct NeededOutcome {
  bool holds = true;
};

// An evaluation of `table` begins from `place`, where another comes to this.
// The values that place is given are those of the one that comes to it, which
// `reads` takes, as `runs`, in the order written, leave them. In a table whose
// evaluations need one another, `needs` is what the one coming to it does.
struct BeginsEvaluation {
  LaidTableId table;
  LaidPlaceId place;
  std::vector<LaidRun> runs;
  std::vector<ValueUseId> reads;
  std::optional<NeededOutcome> needs;
};

// Where a match ends of one of the sequences another is made of: an evaluation
// of `table` begins from `place` at the tick, and what `reads` takes there are
// the values the match has. Where a match goes on standing for later ones of
// the other sequence, `kept` has the evaluations that do. `is_empty` says that
// it is the empty match, which ended before the first tick, so that nothing
// ends at the tick it is come to at.
struct MatchEnd {
  LaidTableId table;
  LaidPlaceId place;
  bool is_empty = false;
  std::optional<KeptWordId> kept;
  std::vector<ValueUseId> reads;
};

// The waits below count what comes to them: each tick, or each tick where a
// Boolean holds.

// Over the next time: `##1`.
struct WaitForNext {
  KeptWordId word;
};
// Over from the next time on, and never past: `##[1:$]`.
struct WaitFromNext {
  KeptWordId word;
};
// Over from the `least`th time on, and never past: `##[m:$]`. Who has waited
// that long is in `released`.
struct WaitFrom {
  WaitQueueId queue;
  KeptWordId released;
  std::uint32_t least = 0;
};
// Over from the `least`th time to the `most`th: `##[m:n]`.
struct WaitWindow {
  WaitQueueId queue;
  std::uint32_t least = 0;
  std::uint32_t most = 0;
};
using Wait = std::variant<WaitForNext, WaitFromNext, WaitFrom, WaitWindow>;

// The matches of a sequence that end at a tick (LRM 16.7), an empty match,
// which ends at none, being resolved by whatever holds the sequence
// (LRM 16.9.2.1).

// Matches at a tick where `condition` holds.
struct MatchesWhere {
  LaidCondition condition;
};
// One way from a place in a concatenation to what follows it: at once, after a
// wait, or either.
struct Way {
  // Whether it begins where the concatenation does, rather than where the head
  // has matched.
  bool from_start = false;
  bool at_once = false;
  std::optional<Wait> wait;
};
// `head ##[m:n] tail` with what empty matches of either leave: the tail begins
// by `to_tail`, and `to_end` ends a match with no tail. With no way through, it
// is a sequence that never matches.
struct Concatenates {
  std::optional<LaidSequenceId> head;
  std::vector<Way> to_tail;
  std::optional<LaidSequenceId> tail;
  std::vector<Way> to_end;
};
// A match of `sequence` at every tick of which `condition` holds:
// `condition throughout sequence` (LRM 16.9.9).
//
// Here and in every operator below that asks who is in progress in its
// operands, or has them end, `waiting` has who is, whatever they are made of.
// It is absent where nobody is past the tick an operand begins at.
struct MatchesThroughout {
  LaidCondition condition;
  LaidSequenceId sequence;
  std::optional<KeptWordId> waiting;
};
// A Boolean repeated with ticks between where it does not hold (LRM 16.9.2): a
// match ends at a tick where `condition` holds and the wait counting those
// ticks is over. Where `between` is there, one ends at every tick from that one
// until `condition` holds again too, `between` having who is there, and with
// `none_is_enough` also before it holds a first time.
//
// A wait that counts past one counts for many evaluations at once, so
// `condition` reads a value an evaluation alone holds only where the wait is
// over the first time.
struct MatchesAtCount {
  LaidCondition condition;
  std::optional<Wait> counted;
  std::optional<KeptWordId> between;
  bool none_is_enough = false;
};
struct MatchesEither {
  LaidSequenceId lhs;
  LaidSequenceId rhs;
};
// A match of each, beginning at one tick, that end at one tick:
// `lhs intersect rhs` (LRM 16.9.6).
struct MatchesTogether {
  LaidSequenceId lhs;
  LaidSequenceId rhs;
  std::optional<KeptWordId> waiting;
};
// A match of each, beginning at one tick, ending where the later one does:
// `lhs and rhs` (LRM 16.9.5). Who has a match of one side stands in its word,
// from the tick it begins at where that side matches empty.
struct MatchesBoth {
  struct Side {
    LaidSequenceId sequence;
    bool empty = false;
    KeptWordId matched;
  };
  Side lhs;
  Side rhs;
  std::optional<KeptWordId> waiting;
};
// The matches of `sequence` ending at the first tick any does (LRM 16.9.8).
struct MatchesFirst {
  LaidSequenceId sequence;
};
// `body[*1:$]`: `again` has who begins another repetition at the next tick.
struct MatchesRepeatedly {
  LaidSequenceId body;
  KeptWordId again;
};
// The matches of a sequence evaluated in a table of its own, from every tick
// this begins at. One attempt begins it at several, and which matches belong to
// one beginning matters, so each has an evaluation of its own there.
struct MatchesEvaluated {
  BeginsId begins;
};
// The matches of `sequence`, `action` running at the end of each.
struct MatchesRunning {
  LaidSequenceId sequence;
  LaidAction action;
};
using LaidSequence = std::variant<
    MatchesWhere, Concatenates, MatchesThroughout, MatchesAtCount,
    MatchesEither, MatchesTogether, MatchesBoth, MatchesFirst,
    MatchesRepeatedly, MatchesEvaluated, MatchesRunning>;

// The properties of LRM 16.12, evaluated from the tick a match or an attempt
// brings them. An attempt a property has not answered is one that waits for
// something in it, so nothing else says which those are.
//
// The ticks a sequence counts and reads at are those of `clock` (LRM 16.13), so
// nothing of it moves at a step that is none of them. One that comes to it at
// such a step begins it at the first tick from there (Annex F.5.1.2), and waits
// for that in `before`, absent where they only come at a tick. A sequence over
// at the very step it is come to, reading nothing, has no clock.
struct ClockedSequence {
  LaidSequenceId sequence;
  std::optional<hir::AssertionClockId> clock;
  std::optional<KeptWordId> before;
};
struct SequenceMatches {
  ClockedSequence matches;
  bool strong = false;
};
// The consequent holds from every tick a match of the antecedent ends at. Where
// `strong`, an antecedent that can still match as the run ends fails, as a
// strong operator over a range of ticks does whose range the run did not reach
// the end of.
struct Implies {
  ClockedSequence antecedent;
  LaidPropertyId consequent;
  bool strong = false;
};
// `operand` from the next step on, whichever clock ticks there, as the delay of
// a tick between two clocks has it (LRM 16.13.1, Annex F.3.4.3.3). `due` has
// who comes to it then. Where the run ends before that, it fails if `strong`.
struct AtNextStep {
  LaidPropertyId operand;
  KeptWordId due;
  bool strong = false;
};
struct Negates {
  LaidPropertyId operand;
};
struct BothHold {
  LaidPropertyId lhs;
  LaidPropertyId rhs;
};
struct EitherHolds {
  LaidPropertyId lhs;
  LaidPropertyId rhs;
};
// `lhs iff rhs`. `held` has whose first side to answer held, where one can
// answer before the other.
struct BothAgree {
  LaidPropertyId lhs;
  LaidPropertyId rhs;
  std::optional<KeptWordId> held;
};
// The first arm whose condition holds where the property begins, `otherwise`
// where none does, and true with neither (LRM 16.12.6, 16.12.16).
struct Selects {
  struct Arm {
    LaidCondition condition;
    LaidPropertyId property;
  };
  std::vector<Arm> arms;
  std::optional<LaidPropertyId> otherwise;
};
// `lhs until rhs` (LRM 16.12.12), of two properties that answer where they
// begin: `again` has whom both are asked of at the next tick of `clock`. Where
// `overlapping`, `lhs` holds at the tick `rhs` does too. One whose operands can
// wait goes on as another evaluation at each tick instead; with neither
// waiting, a bit tells all there is to one.
struct Until {
  LaidPropertyId lhs;
  LaidPropertyId rhs;
  hir::AssertionClockId clock;
  KeptWordId again;
  bool strong = false;
  bool overlapping = false;
};
// `operand`, settled where `condition` holds while it has no answer from before
// (LRM 16.12.14): at a tick of `only_at`, or at every step where that is
// absent. `aborted` has those that waited where `condition` holds, from before
// anything of `operand` takes that tick until they are told. Where `over_needs`
// an evaluation that comes to this can need others of its table, which stand
// under it as well, so the table is what ends them, and knows it by that word.
struct Aborts {
  LaidCondition condition;
  LaidPropertyId operand;
  bool accept = false;
  std::optional<hir::AssertionClockId> only_at;
  bool over_needs = false;
  KeptWordId aborted;
  std::optional<KeptWordId> waiting;
};
// Holds, having begun an evaluation. One of the table around is waited for by
// whoever comes to this, wherever its `Evaluated` stands. One of the same table
// answers for the evaluation that comes to this, to whoever asks for it, unless
// that one needs it, whose own part this is then all of.
struct Begins {
  BeginsId begins;
};
// Every evaluation of `table` holds that the one coming to this has begun, at
// whatever tick and from wherever in its property. One evaluation can wait for
// several of them, so each has a row of its own there.
struct Evaluated {
  LaidTableId table;
};

// A match ends at `end`, all that the evaluation coming to it is for. One that
// is kept has no answer, and stays until nothing asks for it.
struct EndsMatch {
  MatchEndId end;
};
// The matches of one of the sequences another is made of, evaluated in the
// table `table` from where `leads`, which holds, begins them, each of them one
// of `ends`.
struct MatchesApart {
  LaidPropertyId leads;
  LaidTableId table;
  std::vector<MatchEndId> ends;
};
// Begins `begins`, with the values of both, for every match of `lhs` and one of
// `rhs` of which the later ends at the tick and the earlier, where it is not
// this tick's too, is one that is kept: `lhs and rhs`, `lhs intersect rhs` and
// `lhs within rhs` differ in which are (LRM 16.9.5, 16.9.6, 16.9.10). Holds
// once no two can come any more, but where the run ends before that and
// `strong`.
struct PairsMatches {
  MatchesApart lhs;
  MatchesApart rhs;
  BeginsId begins;
  bool strong = false;
  // Whether a match of each side can be to come with no tick left that two can
  // end at, which only what each side waits for tells.
  bool compared = false;
  KeptWordId waiting;
};
// Begins `begins` for every match of `of` ending at the first tick any does
// (LRM 16.9.8). Holds as `PairsMatches` does.
struct TakesFirst {
  MatchesApart of;
  BeginsId begins;
  bool strong = false;
  KeptWordId waiting;
};

using LaidProperty = std::variant<
    SequenceMatches, Implies, AtNextStep, Negates, BothHold, EitherHolds,
    BothAgree, Selects, Until, Aborts, Begins, Evaluated, EndsMatch,
    PairsMatches, TakesFirst>;

// Those from `first` up to `end` of the words of a table, of its queues, or of
// the tables inside it.
struct KeptRun {
  std::uint32_t first = 0;
  std::uint32_t end = 0;
};
// Where all is that an evaluation has of one part of its property or sequence,
// `inner` counting along the `inner` of its table. What else stands there is
// only of evaluations begun from another place, so clearing an evaluation from
// the whole of it ends that part of it and nothing else.
struct KeptRegion {
  KeptRun words;
  KeptRun queues;
  KeptRun inner;
};

// The attempts that may run a statement for coming to `outcome`, one of the
// `support::kAssertion*` bits (LRM 20.11).
struct AllowedAttempts {
  std::uint64_t outcome = 0;
  KeptWordId word;
};

// What the evaluations of a property inside another say of themselves at a
// tick, a word each, for those asking for them to read.
struct ToldWords {
  KeptWordId holds;
  KeptWordId fails;
  KeptWordId waits;
  // What each comes to if the run ends now.
  KeptWordId would_hold;
  KeptWordId would_fail;
};

// A place evaluations of a table begin from: `begins` has those that do at the
// tick, each given the values `parameters` set.
struct LaidPlace {
  KeptWordId begins;
  std::vector<ValueDefId> parameters;
};
struct EvaluatedFrom {
  LaidPlace place;
  LaidPropertyId property;
  // The innermost repetition whose body this is in, and for each one around it
  // that counts them the value that has how many are done.
  std::optional<LaidRepetitionId> repetition;
  std::map<LaidRepetitionId, KeptValueId> done;
};

// `[*least:most]` of a body taken apart, whose evaluations are in `table`: one
// begins another from `body`, and goes on from `ended` at each match of it,
// with as many done as that makes. There it comes to `follows`, what is after
// all of them, or `again` to one more, where the number allows each. A body
// goes on nowhere else, so `ended` is where all there is in it leads.
struct LaidRepetition {
  LaidTableId table;
  LaidPlaceId body;
  LaidPlaceId ended;
  LaidPropertyId follows;
  LaidPropertyId again;
  std::uint32_t least = 1;
  std::optional<std::uint32_t> most;
  // The one it is itself in the body of.
  std::optional<LaidRepetitionId> around;
};

struct EvaluatesProperty {
  std::vector<EvaluatedFrom> places;
  // Whether one holds only where others of the table come to what it needs of
  // them, as well as its own part holding.
  bool needs = false;
  // Whether one can begin another of the table.
  bool begins_its_own = false;
  // Absent of the attempts, which nothing asks for.
  std::optional<ToldWords> told;

  [[nodiscard]] auto PlaceIds() const -> base::IdRange<LaidPlaceId> {
    return base::IdRange<LaidPlaceId>{
        static_cast<std::uint32_t>(places.size())};
  }
};
// An evaluation says at each tick of `clock` whether a match ends there, and
// whether it waits for another or has ended, with none to come. At any other
// step it goes on waiting.
struct EvaluatesSequence {
  hir::AssertionClockId clock;
  LaidPlace place;
  LaidSequenceId root;
  KeptWordId matched;
  KeptWordId waits;
  KeptWordId ended;
};
// An evaluation is over with the tick it begins at, and runs `items`, those a
// match has, for every attempt that match is of (LRM 16.11). `reads` takes the
// values the match had as it ended.
struct RunsList {
  LaidPlace place;
  std::vector<hir::MatchItem> items;
  std::vector<ValueUseId> reads;
};
using Evaluates = std::variant<EvaluatesProperty, EvaluatesSequence, RunsList>;

// The evaluations of one property or sequence side by side. The first table
// holds the attempts, and every other the evaluations of a part of the property
// that those of the table it is inside ask for. What runs a list is inside the
// table of attempts, after all that is no list, and is in the `lists` of each
// table with a match it is run for.
struct LaidTable {
  Evaluates evaluates;
  std::uint32_t words = 0;
  std::uint32_t queues = 0;
  std::vector<LaidTableId> inner;
  std::set<LaidTableId> lists;
  std::vector<LaidPropertyId> aborts;
  // What is read of an evaluation at any step for as long as it is there,
  // whatever it waits for.
  std::vector<ValueUseId> read_throughout;
  // The word of the table around that has who waits for an evaluation here.
  // Absent of the attempts, which nothing asks for, and of what runs a list,
  // which says nothing to wait for.
  std::optional<KeptWordId> waiting;
};

// The instances an assertion in a procedure has queued that have matured
// (LRM 16.14.6). Each is an attempt from then on, with what it saved, and
// stands in `waiting` until the leading clock ticks, where it begins.
struct MaturedInstances {
  KeptWordId waiting;
  std::vector<SavedOperand> saved;
};

// Whether an attempt is vacuous so far (LRM 16.14.8), as a property of its own
// beside the one attempted: `vacuous` fails as soon as nothing still to come
// can have a success be vacuous, and `nonvacuous` has those it failed for.
struct AttemptVacuity {
  LaidPropertyId vacuous;
  KeptWordId nonvacuous;
};

struct AttemptsLayout {
  // The clocks something reads or counts at, that attempts begin at first.
  std::vector<hir::AssertionClockId> clocks;
  // Absent of a static assertion, which has an attempt begin at every tick of
  // its leading clock (LRM 16.14.5).
  std::optional<MaturedInstances> matured;
  // What an attempt has that the disable condition reads, and that the
  // statement its outcome selects does.
  std::vector<ValueUseId> read_by_disable;
  std::vector<ValueUseId> read_by_pass;
  std::vector<ValueUseId> read_by_fail;
  // Whether something can come of a step none of whose clocks tick, or where
  // only another's does, so that what reads at one asks whether it does.
  bool steps_without_tick = false;
  // Whether every attempt has its answer at the tick it begins, so that nothing
  // of one is kept for a later tick.
  bool answered_as_begun = false;
  base::Arena<LaidSequence, LaidSequenceId> sequences;
  base::Arena<LaidProperty, LaidPropertyId> properties;
  // The region of each of them.
  std::vector<KeptRegion> sequence_regions;
  std::vector<KeptRegion> property_regions;
  std::vector<LaidTable> tables;
  // All that the conditions and match items can name, whether or not anything
  // reads a value of it at a later tick.
  std::set<ValueSource> variables;
  std::vector<KeptValue> values;
  std::vector<ValueUse> reads;
  std::vector<ValueDef> sets;
  std::vector<BeginsEvaluation> begins;
  std::vector<MatchEnd> ends;
  std::vector<LaidRepetition> repetitions;
  // The storage the conditions of the asynchronous aborts name, whose change
  // can end an evaluation between two ticks.
  std::vector<hir::StaticPrefix> read_between_ticks;
  // Whether one of those conditions can come to hold between two ticks.
  bool aborts_between_ticks = false;
  // Whether conditions tested between ticks are evaluated anew at each change
  // of what they last read: those of asynchronous aborts, which hold in the
  // time step of the change or in the next by how each part of one is sampled
  // (LRM 16.5.1), and a disable condition reading what only evaluating it
  // tells, by a call or through a handle.
  bool evaluates_between_ticks = false;
  // Whether a match calls a subroutine, which is owed whatever the attempt
  // comes to (LRM 16.11).
  bool calls = false;
  // The `MatchesTogether`s an evaluation can wait in both sides of with no tick
  // left that both can end at, which only what each side waits for tells. One
  // that is part of another is not here, since what the other can still end at
  // takes in what this one can.
  std::set<LaidSequenceId> compared;
  // The outcomes an attempt can come to that run a statement. One allowed none
  // of them a statement as it would begin owes nothing, so it does not begin,
  // unless a match calls a subroutine.
  std::uint64_t reports = 0;
  // Which attempts each of them is allowed, where an attempt can be in flight
  // that is not. Absent where every one is.
  std::vector<AllowedAttempts> allowed;
  // Absent where a pass is nonvacuous whatever comes, or runs no statement.
  std::optional<AttemptVacuity> vacuity;

  [[nodiscard]] auto ValueIds() const -> base::IdRange<KeptValueId> {
    return base::IdRange<KeptValueId>{
        static_cast<std::uint32_t>(values.size())};
  }
  // The property the table `id`, one that evaluates a property, does.
  [[nodiscard]] auto PropertyOf(LaidTableId id) const
      -> const EvaluatesProperty& {
    return std::get<EvaluatesProperty>(tables[id.value].evaluates);
  }
  // All the evaluations of the table `id` begun from `place` answer, each apart
  // from the others.
  [[nodiscard]] auto AnsweredFrom(LaidTableId id, LaidPlaceId place) const
      -> std::vector<LaidPropertyId> {
    std::vector<LaidPropertyId> answered{
        PropertyOf(id).places[place.value].property};
    if (id == kAttemptsTable && vacuity.has_value()) {
      answered.push_back(vacuity->vacuous);
    }
    return answered;
  }
  // The same of one that evaluates a sequence.
  [[nodiscard]] auto SequenceOf(LaidTableId id) const
      -> const EvaluatesSequence& {
    return std::get<EvaluatesSequence>(tables[id.value].evaluates);
  }
  [[nodiscard]] auto RegionOf(LaidSequenceId id) const -> const KeptRegion& {
    return sequence_regions[id.value];
  }
  [[nodiscard]] auto RegionOf(LaidPropertyId id) const -> const KeptRegion& {
    return property_regions[id.value];
  }
  // The table what `id` begins is evaluated in.
  [[nodiscard]] auto TableOf(BeginsId id) const -> LaidTableId {
    return begins[id.value].table;
  }
  [[nodiscard]] auto PlaceOf(LaidTableId table, LaidPlaceId place) const
      -> const LaidPlace& {
    return std::visit(
        Overloaded{
            [&](const EvaluatesProperty& property) -> const LaidPlace& {
              return property.places[place.value].place;
            },
            [](const EvaluatesSequence& sequence) -> const LaidPlace& {
              return sequence.place;
            },
            [](const RunsList& list) -> const LaidPlace& {
              return list.place;
            }},
        tables[table.value].evaluates);
  }
  [[nodiscard]] auto PlaceOf(LaidTableId table, LaidPlaceId place)
      -> LaidPlace& {
    return std::visit(
        Overloaded{
            [&](EvaluatesProperty& property) -> LaidPlace& {
              return property.places[place.value].place;
            },
            [](EvaluatesSequence& sequence) -> LaidPlace& {
              return sequence.place;
            },
            [](RunsList& list) -> LaidPlace& { return list.place; }},
        tables[table.value].evaluates);
  }
};

// The word of the evaluations beginning at a tick in a table where they all do
// from one place.
inline constexpr KeptWordId kBeginsWord{support::kBegunEvaluationsWord};

// The properties `property` is an operator on, each evaluated in its own table.
[[nodiscard]] auto OperandsOf(const LaidProperty& property)
    -> std::vector<LaidPropertyId>;

// What an assertion in a procedure has besides its property: what each instance
// of it saves, and the statements of its action block, which read that too
// (LRM 16.14.6.1).
struct ProceduralInstances {
  std::vector<SavedOperand> saved;
  std::optional<hir::StmtId> pass;
  std::optional<hir::StmtId> fail;
};

// The property `spec` of `body` laid out for an assertion running a statement
// for the outcomes of `acting`, `instances` being absent of a static one.
[[nodiscard]] auto LayOutAttempts(
    const hir::CompilationUnit& unit, const hir::ProceduralBody& body,
    const hir::PropertySpec& spec, std::uint64_t acting,
    const std::optional<ProceduralInstances>& instances) -> AttemptsLayout;

// Whether nothing `sequence` is made of waits for a later tick, so that every
// match of it ends at the tick it begins at.
[[nodiscard]] auto EndsAtOnce(
    const AttemptsLayout& layout, LaidSequenceId sequence) -> bool;

// The sequences `sequence` is an operator on, that of a table it asks included.
[[nodiscard]] auto PartsOf(
    const AttemptsLayout& layout, LaidSequenceId sequence)
    -> std::vector<LaidSequenceId>;

// Whether a match of `sequence`, or of what it is made of, calls a subroutine.
// Such a part is evaluated at each tick it can still match at, whatever the
// others of its operator come to there (LRM 16.11).
[[nodiscard]] auto CallsSubroutine(
    const AttemptsLayout& layout, LaidSequenceId sequence) -> bool;

// Whether every match of `sequence` begun at one tick ends at one tick.
[[nodiscard]] auto MatchesAtOneTick(
    const AttemptsLayout& layout, LaidSequenceId sequence) -> bool;

// The outcomes running a statement that an attempt still in flight as the run
// ends can come to (Annex F.5.3.1).
[[nodiscard]] auto OutcomesAtTraceEnd(const AttemptsLayout& layout)
    -> std::uint64_t;

}  // namespace lyra::lowering::hir_to_mir
