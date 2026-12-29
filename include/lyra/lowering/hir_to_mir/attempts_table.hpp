#pragma once

#include <cstdint>
#include <functional>
#include <initializer_list>
#include <map>
#include <optional>
#include <set>
#include <span>
#include <utility>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/assertion.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/attempts_layout.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::lowering::hir_to_mir {

// Writes the statement of one attempt that came to `outcome`, passing or
// failing as `support::kAssertion*` bits.
using WritesOutcome =
    std::function<diag::Result<void>(const WalkFrame&, std::uint64_t outcome)>;

// Writes one match item (LRM 16.10, 16.11).
using WritesItem =
    std::function<diag::Result<void>(const WalkFrame&, const hir::MatchItem&)>;

// Writes a condition, answering it as a machine truth value.
using WritesTest = std::function<diag::Result<mir::ExprId>(const WalkFrame&)>;

// Writes what tests the condition of an abort.
using WritesAbortTest =
    std::function<diag::Result<void>(const WalkFrame&, hir::ExprId condition)>;

// A pass of a time step a table is taken through, each part a local of the code
// being written: whether each clock is heard to tick in it, whether each was in
// an earlier pass of the same time step (LRM 4.4), and whether time has moved
// since the last pass, since what begins at the step after another does not at
// a later pass of the same. The code written adds to `due`, a machine word, the
// attempts something begins for at the next step.
struct AttemptsStep {
  std::map<hir::AssertionClockId, mir::LocalId> ticks;
  std::map<hir::AssertionClockId, mir::LocalId> ticked_already;
  std::optional<mir::LocalId> moved;
  std::optional<mir::LocalId> due;
};

// The code a property laid out as `layout` compiles to, over the table among
// `cells`, which holds its attempts 64 to a block. A block is taken through a
// step by the property's operators in the order the source nests them, each
// once, as arithmetic on words of a bit an attempt. What reads at the ticks of
// a clock is under a test of whether that ticks, unless every step is a tick
// of the only one.
//
// The evaluations of a table inside begun at earlier steps are taken through
// the step before the block that asks for them. Each that begins at the step
// takes its first where it is asked for, by the same walk written for its row
// alone. No wait of it is over yet, and none of the earlier ones begins, so
// each of the two writes only what its evaluations can meet.
//
// The value a local variable has in an evaluation is in a cell of its own among
// `cells`, and what reads or sets one goes through the rows one at a time. So
// is each value an attempt saved.
class AttemptsTable {
 public:
  AttemptsTable(
      ProcessLowerer& action, const AttemptsLayout& layout,
      const AttemptsCells& cells, WritesItem item);

  // Declares, once in a function that ends attempts, steps them or answers
  // them, every value saved, which holds the value of whichever row the code
  // reading it is at. Answers the frame that code is written in, where what the
  // source reads of a value saved is what is declared of it.
  auto DeclareSaved(const WalkFrame& frame) -> WalkFrame;

  // Ends every attempt that has begun, with no answer, and where `begins`, a
  // local that has whether the matured instances begin at the step, those too.
  void End(const WalkFrame& frame, std::optional<mir::LocalId> begins);
  // The same of each that `test` holds of, written once for an attempt with the
  // values it saved.
  auto EndWhere(
      const WalkFrame& frame, std::optional<mir::LocalId> begins,
      const WritesTest& test) -> diag::Result<void>;
  // The same of the matured instances yet to begin.
  void EndMatured(const WalkFrame& frame);

  // Has an instance that matures be an attempt yet to begin, `saved` holding
  // the values it saved, in the order the layout lists them.
  void Mature(const WalkFrame& frame, std::span<const mir::LocalId> saved);

  // Takes every attempt through a step, `begins`, a machine word, being whether
  // any begin at it -- one, or the matured instances -- and `allowed` which
  // outcomes the control lets those run a statement for. `run` writes the
  // statement of each that comes to one. `step` says nothing where the layout
  // has every step a tick.
  auto Step(
      const WalkFrame& frame, const AttemptsStep& step, mir::LocalId begins,
      mir::LocalId allowed, const WritesOutcome& run) -> diag::Result<void>;

  // Declares a machine word that is zero where no attempt that has begun is in
  // flight.
  [[nodiscard]] auto DeclareInFlight(const WalkFrame& frame) -> mir::LocalId;

  // Has `test` write what tests the condition of each asynchronous abort where
  // an evaluation waits under it, which is where such a condition is tested
  // (LRM 16.12.14): for each evaluation, with the values it saved, where the
  // condition reads one, and otherwise once for all.
  auto TestAborts(const WalkFrame& frame, const WritesAbortTest& test)
      -> diag::Result<void>;

  // Answers every attempt still in flight as the run ends: a strong operator
  // still waiting fails, and any other holds (Annex F.5.3.1).
  auto TraceEnd(const WalkFrame& frame, const WritesOutcome& run)
      -> diag::Result<void>;

 private:
  // A word of a bit an attempt, absent where there can be none, so nothing is
  // written for them.
  using Rows = std::optional<mir::LocalId>;
  // The attempts of a block a property comes to an answer for at a tick, and
  // those it has none for yet, which wait for something in it.
  struct Answers {
    Rows holds = std::nullopt;
    Rows fails = std::nullopt;
    Rows waits = std::nullopt;
  };
  using AnswerKind = Rows Answers::*;
  // Where an attempt goes once a property has its answer: out of the table with
  // all it waits for, or on, for something the property is an operand of.
  enum class Answered : std::uint8_t { kLeavesTable, kGoesOn };
  using WritesBlock = std::function<diag::Result<void>(const WalkFrame&)>;
  using WritesRows =
      std::function<diag::Result<void>(const WalkFrame&, mir::LocalId rows)>;
  using WritesAnswers =
      std::function<diag::Result<void>(const WalkFrame&, const Answers&)>;
  using AddsRows = std::function<void(std::vector<mir::ExprId>&)>;

  [[nodiscard]] auto Laid(LaidTableId id) const -> const LaidTable&;

  [[nodiscard]] auto WordType() const -> mir::TypeId;
  [[nodiscard]] auto Number(mir::Builder block, std::uint64_t value) const
      -> mir::ExprId;
  [[nodiscard]] auto Of(mir::Builder block, mir::LocalId local) const
      -> mir::ExprId;
  // `rows` as a word, of nobody where they are absent.
  [[nodiscard]] auto WordOf(mir::Builder block, Rows rows) const -> mir::ExprId;
  [[nodiscard]] auto Apply(
      mir::Builder block, mir::BinaryOp op, mir::ExprId lhs,
      mir::ExprId rhs) const -> mir::ExprId;
  [[nodiscard]] auto And(mir::Builder block, mir::ExprId lhs, mir::ExprId rhs)
      const -> mir::ExprId;
  // Those of `word` not in `other`.
  [[nodiscard]] auto Without(
      mir::Builder block, mir::ExprId word, mir::ExprId other) const
      -> mir::ExprId;
  [[nodiscard]] auto Union(
      mir::Builder block, std::span<const mir::ExprId> words) const
      -> mir::ExprId;
  [[nodiscard]] auto IsAny(mir::Builder block, mir::ExprId word) const
      -> mir::ExprId;
  // The first of `rows` alone, or nobody where there are none.
  [[nodiscard]] auto LowestOf(mir::Builder block, mir::LocalId rows) const
      -> mir::ExprId;
  // The union of `words`, absent where there are none.
  [[nodiscard]] auto DeclareUnion(
      const WalkFrame& frame, std::span<const mir::ExprId> words) const -> Rows;
  [[nodiscard]] auto DeclareNobody(const WalkFrame& frame) const
      -> mir::LocalId;
  [[nodiscard]] auto AnyOf(
      const WalkFrame& frame, std::initializer_list<Rows> parts) const -> Rows;
  [[nodiscard]] auto AnyOf(
      const WalkFrame& frame, std::span<const Rows> parts) const -> Rows;
  [[nodiscard]] auto InBoth(const WalkFrame& frame, Rows lhs, Rows rhs) const
      -> Rows;
  // Those of `rows` in none of `others`.
  [[nodiscard]] auto Except(
      const WalkFrame& frame, Rows rows,
      std::initializer_list<Rows> others) const -> Rows;
  void Assign(mir::Builder block, mir::LocalId local, mir::ExprId value) const;
  // `rows` are in the word `local` too.
  void AddTo(mir::Builder block, mir::LocalId local, mir::ExprId rows) const;
  // Whether `number` is that of an evaluation rather than of none.
  [[nodiscard]] auto IsEvaluation(mir::Builder block, mir::LocalId number) const
      -> mir::ExprId;

  [[nodiscard]] auto TablePointer() const -> mir::TypeId;
  [[nodiscard]] auto TablePlace(const WalkFrame& frame, LaidTableId id) const
      -> mir::ExprId;
  [[nodiscard]] auto TableAddress(const WalkFrame& frame, LaidTableId id) const
      -> mir::ExprId;
  // Declares where each table inside `id` lies.
  void ReachInner(const WalkFrame& frame, LaidTableId id);
  // A call on `table`, answering a value of `type`.
  [[nodiscard]] auto Call(
      const WalkFrame& frame, LaidTableId table, support::BuiltinFn entry,
      std::vector<mir::ExprId> arguments, mir::TypeId type) const
      -> mir::ExprId;
  void Do(
      const WalkFrame& frame, LaidTableId table, support::BuiltinFn entry,
      std::vector<mir::ExprId> arguments) const;
  // Those being taken through the tick that ask for an evaluation of `inner`
  // whose bit in `word` is set.
  [[nodiscard]] auto Askers(
      const WalkFrame& frame, LaidTableId inner, KeptWordId word) const
      -> mir::ExprId;
  // Those being taken through the tick wait for an evaluation of `inner` where
  // one in `waits` still does, which is asked only where `changed` has anybody.
  void KeepAskersStillWaiting(
      const WalkFrame& frame, LaidTableId inner, mir::ExprId changed,
      KeptWordId waiting, KeptWordId waits) const;
  // A call on `queue` of the block being written.
  [[nodiscard]] auto OnQueue(
      const WalkFrame& frame, support::BuiltinFn entry, WaitQueueId queue,
      std::vector<mir::ExprId> arguments, mir::TypeId type) const
      -> mir::ExprId;

  // Those of `word`, one of the block being written, that are being taken
  // through the tick.
  [[nodiscard]] auto Taken(mir::Builder block, mir::ExprId word) const
      -> mir::ExprId;
  // A word the block being written keeps, as the place it is. `Kept` reads it
  // of those being taken through the tick, and `Keep` writes it of them.
  [[nodiscard]] auto Place(mir::Builder block, KeptWordId word) const
      -> mir::ExprId;
  [[nodiscard]] auto Kept(mir::Builder block, KeptWordId word) const
      -> mir::ExprId;
  void Keep(mir::Builder block, KeptWordId word, mir::ExprId value) const;
  void Store(mir::Builder block, KeptWordId word, mir::ExprId value) const;
  void Join(mir::Builder block, KeptWordId word, Rows rows) const;
  void Drop(mir::Builder block, KeptWordId word, Rows rows) const;

  // The block being written: the table it is of, its number there, and a
  // pointer to its words.
  struct WrittenBlock {
    LaidTableId table;
    mir::LocalId number;
    mir::LocalId words;
    mir::TypeId words_type;
    mir::TypeId words_pointer;
    // The one row taken through the tick, its first, where it is not every row.
    Rows first = std::nullopt;
    // The rows each value something reads as it was before the tick has been
    // set anew for at it.
    std::map<KeptValueId, mir::LocalId> set_anew;
  };
  // Declares where the words of the block `number` of `table` lie.
  [[nodiscard]] auto DeclareBlock(
      const WalkFrame& frame, LaidTableId table, mir::LocalId number) const
      -> WrittenBlock;
  // Declares the words of a block that is of this tick alone, the attempts
  // `begins` beginning in it.
  [[nodiscard]] auto DeclareOwnBlock(
      const WalkFrame& frame, mir::LocalId begins) const -> WrittenBlock;
  // The type of the words of a block of `table`.
  [[nodiscard]] auto WordsType(LaidTableId table) const -> mir::TypeId;
  // Writes `write` for each block of `table`, whose words it is then of.
  void InEachBlock(
      const WalkFrame& frame, LaidTableId table,
      const std::function<void(const WalkFrame&)>& write);
  // The same, told which rows of each the one row `row` of the block being
  // written asks for.
  void InEachBlockAskedBy(
      const WalkFrame& frame, LaidTableId table, mir::LocalId row,
      const std::function<void(const WalkFrame&, mir::LocalId evaluations)>&
          write);
  // Writes `write` for each number below `count`, of the local it is in.
  void ForEachNumber(
      const WalkFrame& frame, mir::LocalId count,
      const std::function<void(const WalkFrame&, mir::LocalId number)>& write)
      const;
  // The same for each row of `rows`, of the local having its bit alone.
  void ForEachRow(
      const WalkFrame& frame, mir::LocalId rows,
      const std::function<void(const WalkFrame&, mir::LocalId row)>& write)
      const;

  // Writes `write` for the block `number` of `table`, or for the row `first` of
  // it alone, which takes its first tick.
  auto InBlock(
      const WalkFrame& frame, LaidTableId table, mir::LocalId number,
      Rows first, const WritesBlock& write) -> diag::Result<void>;
  // The same for each of the `count` blocks of `table`.
  auto ForEachBlock(
      const WalkFrame& frame, LaidTableId table, mir::LocalId count,
      const WritesBlock& write) -> diag::Result<void>;
  [[nodiscard]] auto DeclareBlocks(const WalkFrame& frame, LaidTableId id) const
      -> mir::LocalId;
  // The rows of the block being written that began at this tick.
  [[nodiscard]] auto DeclareBegun(const WalkFrame& frame) const -> mir::LocalId;

  // Has the attempts that begin at this step, where `begins` says some do, each
  // stand in a row as one that does. Declares how many blocks there are then.
  [[nodiscard]] auto BeginAttempts(const WalkFrame& frame, mir::LocalId begins)
      -> mir::LocalId;
  // The same of the one attempt of a tick, by the words of the first block. The
  // library finds it a row only where that block has none vacant.
  void BeginInVacantRow(const WalkFrame& frame);
  // Has the library find an attempt a row, standing in `word`, once those that
  // go on alike share one where it lacks room. Answers the row's number.
  [[nodiscard]] auto StandAttempt(const WalkFrame& frame, KeptWordId word)
      -> mir::ExprId;

  // Takes the attempts of the block being written through a step, as `Step`
  // does.
  auto TakeAttempts(
      const WalkFrame& frame, mir::LocalId allowed, const WritesOutcome& run)
      -> diag::Result<void>;
  // Takes the evaluations of every table inside `id` through a tick, but for
  // those yet to begin at it.
  auto TakeInner(const WalkFrame& frame, LaidTableId id) -> diag::Result<void>;
  // Ends all that stands under an abort of the table `id` whose condition holds
  // at this tick, before any of it takes the tick.
  auto Abort(const WalkFrame& frame, LaidTableId id) -> diag::Result<void>;
  // `TestAborts` of the aborts of the table `id` and of those inside it.
  auto TestAbortsIn(
      const WalkFrame& frame, LaidTableId id, const WritesAbortTest& test)
      -> diag::Result<void>;
  // The tables inside `id` that evaluate a property.
  [[nodiscard]] auto EvaluatedInside(LaidTableId id) const
      -> std::vector<LaidTableId>;
  // Takes the block being written, of the table `id` inside another, through a
  // tick, or the one row alone that begins at it, and has its evaluations say
  // what they came to.
  auto TakeEvaluations(const WalkFrame& frame, LaidTableId id)
      -> diag::Result<void>;
  auto TakeEvaluations(
      const WalkFrame& frame, const EvaluatesProperty& property)
      -> diag::Result<void>;
  auto TakeEvaluations(
      const WalkFrame& frame, const EvaluatesSequence& sequence)
      -> diag::Result<void>;
  auto TakeEvaluations(const WalkFrame& frame, const RunsList& list)
      -> diag::Result<void>;
  // Has each of `lists` run for the attempts come to since it was last. Ahead
  // of anything that has those no longer wait for what matched.
  auto RunLists(const WalkFrame& frame, const std::set<LaidTableId>& lists)
      -> diag::Result<void>;
  // The lists of the matches in `id` or in a table inside it.
  [[nodiscard]] auto ListsWithin(LaidTableId id) const -> std::set<LaidTableId>;
  // Has the evaluations being taken through the tick say `answers` of
  // themselves.
  void Tell(
      const WalkFrame& frame, const EvaluatesProperty& evaluates,
      const Answers& answers) const;
  // `rows` of the block being written, of a table inside another, have nothing
  // more to say.
  void Leave(const WalkFrame& frame, Rows rows) const;
  // `rows` ask for the evaluation `begins` says, begun at this tick by the
  // first to. Where the place is given values that is one for each row, whose
  // own they are.
  [[nodiscard]] auto Begin(
      const WalkFrame& frame, const BeginsEvaluation& begins, Rows rows) const
      -> diag::Result<void>;
  [[nodiscard]] auto BeginWithValues(
      const WalkFrame& frame, const BeginsEvaluation& begins,
      const LaidPlace& at_place, mir::LocalId row) const -> diag::Result<void>;
  // Each evaluation of `id` begun at this tick that has yet to take it does,
  // those they go on as included, and the lists run that this calls for.
  auto TakeBegun(const WalkFrame& frame, LaidTableId id) -> diag::Result<void>;
  // Has the evaluations of `id` that need one another answer, each by its own
  // part and by what it needs, once those there have taken the tick.
  void Resolve(const WalkFrame& frame, LaidTableId id) const;
  // The same of what each would come to if the run ended now.
  void ResolveAsItStands(const WalkFrame& frame, LaidTableId id) const;
  // Has every evaluation of `id`, and of every table inside, answer as the run
  // ends, `answers` told what those of `id` come to.
  auto TakeTraceEnd(
      const WalkFrame& frame, LaidTableId id, mir::LocalId count,
      const WritesAnswers& answers) -> diag::Result<void>;

  // Has the evaluations of `id` that go on alike share a row, where it lacks
  // room for the ones to begin. Those of a table with values do where each
  // value still read is the same of both.
  void ShareWhereAlike(const WalkFrame& frame, LaidTableId id);
  // The same of every table inside `id`.
  void ShareInside(const WalkFrame& frame, LaidTableId id);
  void ShareAlikeInBlock(
      const WalkFrame& frame, std::span<const KeptValueId> values);

  // The value `value` of each row, as it stands or, where `as_before`, as it
  // was before the tick.
  [[nodiscard]] auto CellOf(KeptValueId value, bool as_before) const
      -> const AttemptsCell&;
  [[nodiscard]] auto ValueType(KeptValueId value) const -> mir::TypeId;
  [[nodiscard]] auto DeclareRowNumber(
      const WalkFrame& frame, mir::LocalId row) const -> mir::LocalId;
  [[nodiscard]] auto DeclareAsIndex(
      const WalkFrame& frame, mir::ExprId number) const -> mir::LocalId;
  [[nodiscard]] auto VariableOf(
      const WalkFrame& frame, const ValueSource& source) const -> AccessPath;
  [[nodiscard]] auto VariableOf(const WalkFrame& frame, KeptValueId value) const
      -> AccessPath;
  [[nodiscard]] auto ValueAt(
      const WalkFrame& frame, const AttemptsCell& cell, KeptValueId value,
      mir::LocalId number, support::Mutability mutability) const -> AccessPath;
  // Has `cell` hold a value for the row of the number `number`.
  void MakeRoomIn(
      const WalkFrame& frame, const AttemptsCell& cell,
      mir::LocalId number) const;
  // Declares every local variable of the property and every count, which holds
  // the value of whichever row the code reading or setting it is at.
  auto DeclareVariables(const WalkFrame& frame) -> diag::Result<void>;
  // Has each variable `reads` takes be as it is in `row`, whose number is
  // `number`.
  void TakeValues(
      const WalkFrame& frame, std::span<const ValueUseId> reads,
      mir::LocalId row, mir::LocalId number) const;
  void AssignVariable(
      const WalkFrame& frame, const ValueSource& source,
      mir::ExprId value) const;
  // Has `cell`, one of those of `value` with room for the row `number`, hold
  // `stored` for it.
  void StoreValue(
      const WalkFrame& frame, KeptValueId value, const AttemptsCell& cell,
      mir::LocalId number, mir::ExprId stored) const;
  // Sets the value `set` is of in `row` to what its variable came to.
  void SetValue(
      const WalkFrame& frame, const ValueDef& set, mir::LocalId row,
      mir::LocalId number) const;
  // Writes `action` for the evaluation `row`.
  auto RunAction(
      const WalkFrame& frame, const LaidAction& action, mir::LocalId row)
      -> diag::Result<void>;
  // The same of what it runs alone, from and to the variables.
  [[nodiscard]] auto Run(
      const WalkFrame& frame, const LaidRun& run, mir::LocalId row) const
      -> diag::Result<void>;
  [[nodiscard]] auto Enter(const WalkFrame& frame, const EntersInstance& enters)
      const -> diag::Result<void>;
  // The items in order, each subroutine called `attempts` times over, or left
  // where that is absent.
  [[nodiscard]] auto RunItems(
      const WalkFrame& frame, std::span<const hir::MatchItem> items,
      std::optional<mir::LocalId> attempts) const -> diag::Result<void>;

  // Whether `test` holds of the tick's sampled values (LRM 16.5.1) and of the
  // values the variables have.
  [[nodiscard]] auto DeclareWhether(
      const WalkFrame& frame, const LaidTest& test) const
      -> diag::Result<mir::LocalId>;
  [[nodiscard]] auto CompareCount(
      const WalkFrame& frame, mir::BinaryOp op, RepetitionCountId count,
      std::uint32_t with) const -> mir::ExprId;
  // Writes `holds` for where `test` holds and `otherwise`, if any, for where it
  // does not, `test` read only where `asking` has an attempt.
  auto WhereHolds(
      const WalkFrame& frame, mir::LocalId asking, const LaidTest& test,
      const WritesBlock& holds, const WritesBlock& otherwise)
      -> diag::Result<void>;
  // The same, each told which of `asking` it is written for. A condition
  // reading what an evaluation alone holds can hold of some and not of others,
  // and `otherwise` comes first there.
  auto WhereHolds(
      const WalkFrame& frame, mir::LocalId asking,
      const LaidCondition& condition, const WritesRows& holds,
      const WritesRows& otherwise) -> diag::Result<void>;

  // Who something stands evaluated for as it comes to the tick: `begin`, and
  // those `waiting` adds, who waited in it from the ticks before.
  [[nodiscard]] auto InProgressAt(
      const WalkFrame& frame, Rows begin, const AddsRows& waiting) const
      -> Rows;
  // The same, `waiting` having those who waited.
  [[nodiscard]] auto InProgressAt(
      const WalkFrame& frame, Rows begin,
      std::optional<KeptWordId> waiting) const -> Rows;
  // What `wait` counts comes once more: those whose wait is over at it.
  [[nodiscard]] auto DoneWaiting(const WalkFrame& frame, const Wait& wait) const
      -> Rows;
  // `rows` begin to wait, having seen what `wait` counts `seen` times, unless
  // that is as often as they would.
  void BeginWait(
      const WalkFrame& frame, const Wait& wait, Rows rows,
      std::uint32_t seen) const;
  // Those who took one of `ways`, from where the head has matched or where the
  // concatenation began.
  [[nodiscard]] auto TakingWays(
      const WalkFrame& frame, std::span<const Way> ways, Rows began,
      Rows matched, std::vector<mir::ExprId>& arrived) const -> Rows;
  // Those for whom a match of `id` ends at this tick, `begin` beginning it. Any
  // whose wait in it is over at the tick is added to `arrived`, so one of them
  // or of `begin` that neither matches nor waits can match no more.
  auto Matched(
      const WalkFrame& frame, LaidSequenceId id, Rows begin,
      std::vector<mir::ExprId>& arrived) -> diag::Result<Rows>;
  auto MatchedWhere(
      const WalkFrame& frame, const LaidCondition& condition, Rows begin)
      -> diag::Result<Rows>;
  auto MatchedConcatenation(
      const WalkFrame& frame, const Concatenates& parts, Rows begin,
      std::vector<mir::ExprId>& arrived) -> diag::Result<Rows>;
  auto MatchedThroughout(
      const WalkFrame& frame, const MatchesThroughout& throughout, Rows begin,
      std::vector<mir::ExprId>& arrived) -> diag::Result<Rows>;
  auto MatchedAtCount(
      const WalkFrame& frame, const MatchesAtCount& at_count, Rows begin,
      std::vector<mir::ExprId>& arrived) -> diag::Result<Rows>;
  auto MatchedTogether(
      const WalkFrame& frame, LaidSequenceId id,
      const MatchesTogether& together, Rows begin,
      std::vector<mir::ExprId>& arrived) -> diag::Result<Rows>;
  auto MatchedBoth(
      const WalkFrame& frame, const MatchesBoth& both, Rows begin,
      std::vector<mir::ExprId>& arrived) -> diag::Result<Rows>;
  auto MatchedEvaluated(
      const WalkFrame& frame, const MatchesEvaluated& evaluated, Rows begin,
      std::vector<mir::ExprId>& arrived) -> diag::Result<Rows>;
  auto MatchedRunning(
      const WalkFrame& frame, const MatchesRunning& running, Rows begin,
      std::vector<mir::ExprId>& arrived) -> diag::Result<Rows>;

  // Which rows waiting in both of two sequences that make one have no tick left
  // that both can end at, a set of ticks being worked out for each side of a
  // row, counted from this tick. How long a match of a part takes, and so what
  // follows a wait in it, is the same of every row but for how many of a
  // repetition are done, so it is worked out once, before the rows are gone
  // through. A set is named by a local.
  struct Comparison {
    // Where what is the same of every row is written.
    WalkFrame once;
    mir::LocalId sets;
    // The set of no tick, and of this one.
    mir::LocalId none;
    mir::LocalId now;
    // How many ticks after it begins a match of each part can end, and one that
    // what a property begins goes on to, as `LengthOf` has it.
    std::map<LaidSequenceId, mir::LocalId> lengths;
    std::map<
        std::pair<LaidPropertyId, std::optional<LaidRepetitionId>>,
        mir::LocalId>
        begun_lengths;
  };
  // Writes whether a row has a tick left that both sides can end at.
  using WritesShared = std::function<mir::ExprId(
      Comparison&, const WalkFrame&, mir::LocalId row)>;
  // Joins to `over` those of `rows` with no tick left.
  void AddWithNoSharedEnd(
      const WalkFrame& frame, mir::LocalId rows, mir::LocalId over,
      const WritesShared& shared);
  [[nodiscard]] auto SetsType() const -> mir::TypeId;
  [[nodiscard]] auto SetsPointer() const -> mir::TypeId;
  [[nodiscard]] auto OnSets(
      const WalkFrame& frame, mir::LocalId sets, support::BuiltinFn entry,
      std::vector<mir::ExprId> arguments, mir::TypeId type) const
      -> mir::ExprId;
  [[nodiscard]] auto DeclareTicks(
      const WalkFrame& frame, mir::LocalId sets, std::uint64_t first,
      std::uint64_t last) const -> mir::LocalId;
  [[nodiscard]] auto DeclareSet(
      const WalkFrame& frame, const Comparison& comparison,
      support::BuiltinFn entry, std::initializer_list<mir::LocalId> of) const
      -> mir::LocalId;
  // The ticks of `after` counted from each of `from`, which are those of the
  // one where the other is this tick alone.
  [[nodiscard]] auto DeclareSum(
      const WalkFrame& frame, const Comparison& comparison, mir::LocalId from,
      mir::LocalId after) const -> mir::LocalId;
  // `into` and `set` as one, `into` absent having none.
  [[nodiscard]] auto DeclareBothSets(
      const Comparison& comparison, std::optional<mir::LocalId> into,
      mir::LocalId set) const -> mir::LocalId;
  auto LengthOf(Comparison& comparison, LaidSequenceId id) -> mir::LocalId;
  // How many ticks are put before what follows them by as many repetitions as
  // `done` is short of a number from `least` to `most`, one taking a tick more
  // than `body`.
  [[nodiscard]] auto DeclareRepetitions(
      const WalkFrame& frame, const Comparison& comparison, mir::LocalId body,
      mir::ExprId done, std::uint64_t least, std::uint64_t most) const
      -> mir::LocalId;
  auto DeclareRepetitions(
      Comparison& comparison, const MatchesRepeatedly& repeats) -> mir::LocalId;
  // From where a way begins to where the whole ends, `after` being what follows
  // the way.
  [[nodiscard]] auto DeclareAlong(
      const Comparison& comparison, const Way& way, mir::LocalId after) const
      -> mir::LocalId;

  // The one row a set is worked out for, `into`, and where that is written.
  struct ComparedRow {
    WalkFrame frame;
    mir::LocalId row;
    mir::LocalId into;
  };
  // Adds the ticks the whole can end at by what the row waits for in `id`,
  // `rest` being from the end of `id` to that of the whole.
  void AddEnds(
      Comparison& comparison, const ComparedRow& row, LaidSequenceId id,
      mir::LocalId rest);
  void AddEnds(
      const Comparison& comparison, const ComparedRow& row, const Wait& wait,
      mir::LocalId rest) const;
  void AddEndsOfConcatenation(
      Comparison& comparison, const ComparedRow& row, const Concatenates& parts,
      mir::LocalId rest);
  void AddEndsOfBoth(
      Comparison& comparison, const ComparedRow& row, const MatchesBoth& both,
      mir::LocalId rest);
  void AddEndsOfEvaluated(
      Comparison& comparison, const ComparedRow& row,
      const MatchesEvaluated& evaluated, mir::LocalId rest);
  // The ticks `id` alone can end at for `row`.
  [[nodiscard]] auto DeclareEnds(
      Comparison& comparison, const WalkFrame& frame, mir::LocalId row,
      LaidSequenceId id) -> mir::LocalId;
  void AddSet(
      const WalkFrame& frame, const Comparison& comparison, mir::LocalId into,
      mir::LocalId set) const;
  // The same where the row is in `word`.
  void AddSetWhereIn(
      const Comparison& comparison, const ComparedRow& row, KeptWordId word,
      mir::LocalId set) const;

  // The same of matches told by what they begin. What is in the body of a
  // repetition goes on to nothing past the end of that, so a length is up to
  // there, `in` being the innermost repetition, or up to the end of the
  // sequence where it is in none.
  auto LengthOf(
      Comparison& comparison, LaidPropertyId id,
      std::optional<LaidRepetitionId> in) -> mir::LocalId;
  auto LengthOf(
      Comparison& comparison, BeginsId id, std::optional<LaidRepetitionId> in)
      -> mir::LocalId;
  // How many ticks `repetition` puts after the end of one that makes `done` of
  // them, up to the end of the last.
  auto DeclareRepetitions(
      const WalkFrame& frame, Comparison& comparison,
      const LaidRepetition& repetition, mir::ExprId done) -> mir::LocalId;
  // The ticks a match of one side can end at, and those one of the other can
  // end at to make one with it: the same ones, and where it is kept any later.
  struct SideTicks {
    mir::LocalId ends;
    mir::LocalId goes_with;
  };
  auto LengthOf(Comparison& comparison, const MatchesApart& side) -> SideTicks;
  auto DeclareEnds(
      Comparison& comparison, const WalkFrame& frame, mir::LocalId row,
      const MatchesApart& side) -> SideTicks;
  // The ticks a match of each can end at to make one, the later of the two.
  [[nodiscard]] auto DeclareMade(
      const WalkFrame& frame, const Comparison& comparison,
      const PairsMatches& pairs, const SideTicks& lhs,
      const SideTicks& rhs) const -> mir::LocalId;
  void AddEnds(
      Comparison& comparison, const ComparedRow& row, LaidPropertyId id,
      std::optional<LaidRepetitionId> in);
  // The same of all the row, one evaluated from `from`, waits for.
  void AddEnds(
      Comparison& comparison, const ComparedRow& row, LaidPlaceId place,
      const EvaluatedFrom& from);
  // How many of `repetition` the row has done, or as good as one where the
  // number matters to nothing.
  [[nodiscard]] auto DoneBy(
      const WalkFrame& frame, const EvaluatedFrom& from,
      LaidRepetitionId repetition, mir::LocalId row) const -> mir::ExprId;

  // What `id` answers at this tick, `begin` beginning it and `answered` being
  // where an attempt goes from there.
  auto Answer(
      const WalkFrame& frame, LaidPropertyId id, Rows begin, Answered answered)
      -> diag::Result<Answers>;
  // Writes `reads` where `clock` ticks at the step, and `otherwise` where it
  // does not. Where it did in an earlier pass, those under way were taken
  // through that tick there, so `reads` is for `begin` alone, as at a first
  // tick, since a tick of the step they come at counts for them (LRM 16.13.1).
  auto AtTickOf(
      const WalkFrame& frame, hir::AssertionClockId clock, Rows begin,
      const WritesBlock& reads,
      const std::function<void(mir::Builder)>& otherwise) -> diag::Result<void>;
  // Who a sequence stood evaluated for at a step, and for whom it matched
  // there.
  struct SequenceRows {
    Rows came;
    Rows matched;
  };
  auto Read(const WalkFrame& frame, const ClockedSequence& sequence, Rows begin)
      -> diag::Result<SequenceRows>;
  // Whether one for whom `sequence` has matched can wait in it still.
  [[nodiscard]] auto WaitsPastMatch(const ClockedSequence& sequence) const
      -> bool;
  auto AnswerAtNextStep(
      const WalkFrame& frame, const AtNextStep& next, Rows begin,
      Answered answered) -> diag::Result<Answers>;
  auto AnswerSequence(
      const WalkFrame& frame, const SequenceMatches& matches, Rows begin,
      Answered answered) -> diag::Result<Answers>;
  auto AnswerImplication(
      const WalkFrame& frame, const Implies& implies, Rows begin,
      Answered answered) -> diag::Result<Answers>;
  auto AnswerSelection(
      const WalkFrame& frame, const Selects& selects, Rows begin,
      Answered answered) -> diag::Result<Answers>;
  auto AnswerUntil(const WalkFrame& frame, const Until& until, Rows begin)
      -> diag::Result<Answers>;
  auto AnswerAbort(
      const WalkFrame& frame, const Aborts& aborts, Rows begin,
      Answered answered) -> diag::Result<Answers>;
  auto AnswerEvaluated(
      const WalkFrame& frame, LaidPropertyId id, const Evaluated& evaluated,
      Answered answered) -> diag::Result<Answers>;
  // Of those who stand evaluated for in the matches of one of the sequences
  // another is made of: for whom one ends at this tick, whose can still end
  // later, and who has one kept.
  struct SideRows {
    mir::LocalId ended;
    mir::LocalId goes_on;
    Rows kept;
  };
  // Takes `side` through this tick, `begin` beginning it.
  auto TakeApart(const WalkFrame& frame, const MatchesApart& side, Rows begin)
      -> diag::Result<SideRows>;
  // Writes what is done with one match, having the values it sets in their
  // variables, `is_new` being somebody where it ends at this tick.
  using WritesEnd =
      std::function<diag::Result<void>(const WalkFrame&, mir::LocalId is_new)>;
  // For each match `side` has of `row`, those ending at this tick and those
  // kept, but of the kept only those in `with_kept` where that is given.
  auto ForEachEnd(
      const WalkFrame& frame, const MatchesApart& side, mir::LocalId row,
      std::optional<mir::LocalId> with_kept, const WritesEnd& write)
      -> diag::Result<void>;
  auto AnswerPairs(
      const WalkFrame& frame, LaidPropertyId id, const PairsMatches& pairs,
      Rows begin, Answered answered) -> diag::Result<Answers>;
  auto AnswerFirst(
      const WalkFrame& frame, LaidPropertyId id, const TakesFirst& first,
      Rows begin, Answered answered) -> diag::Result<Answers>;
  // What something only beginning others answers, `came` standing evaluated for
  // in it and `over` having no more to begin.
  [[nodiscard]] auto AnswerOver(
      const WalkFrame& frame, LaidPropertyId id, KeptWordId waiting, Rows came,
      Rows over, Answered answered) const -> Answers;
  // Has `waiting` say that `waits` are who a property waits for, of those taken
  // through this tick.
  void KeepWaiting(mir::Builder block, KeptWordId waiting, Rows waits) const;
  // What `id` answers of the attempts that wait, were the run to end now.
  [[nodiscard]] auto AnswerAsItStands(
      const WalkFrame& frame, LaidPropertyId id) const -> Answers;
  [[nodiscard]] auto AnswerAsItStands(
      const WalkFrame& frame, std::span<const EvaluatedFrom> places) const
      -> Answers;

  // What an operator answers from what the parts it is made of do, however they
  // came to it.
  [[nodiscard]] auto AnswerFromOperand(
      const WalkFrame& frame, const Aborts& aborts, Rows aborted,
      const Answers& operand) const -> Answers;
  // Those of the block being written that stand under `aborts` from an earlier
  // tick, which its condition can end.
  [[nodiscard]] auto DeclareStandingUnder(
      const WalkFrame& frame, const Aborts& aborts) const -> mir::LocalId;
  // Those `aborts` has ended and not told of, who are told of now.
  [[nodiscard]] auto TakeAborted(
      const WalkFrame& frame, const Aborts& aborts) const -> mir::LocalId;

  // Those of `waits` left once `known` have their answer, who are withdrawn
  // from `part`, where they waited, if they stay in the table.
  [[nodiscard]] auto StillWaiting(
      const WalkFrame& frame, Rows known, Rows waits, Answered answered,
      const KeptRegion& part) const -> Rows;
  // What the operator `id` answers from its two operands: one of them answering
  // `decides` is enough for the whole to, and it answers `otherwise` where both
  // do.
  [[nodiscard]] auto Combine(
      const WalkFrame& frame, LaidPropertyId id, const Answers& lhs,
      const Answers& rhs, AnswerKind decides, AnswerKind otherwise,
      Answered answered) const -> Answers;
  // Whether two operands came to the same answer, once both have one.
  [[nodiscard]] auto Agreement(
      const WalkFrame& frame, const BothAgree& agree, const Answers& lhs,
      const Answers& rhs) const -> Answers;
  // The answers of properties of which an attempt is in one at most.
  [[nodiscard]] auto Merge(
      const WalkFrame& frame, std::span<const Answers> parts) const -> Answers;
  // What the attempts `waiting` come to as the run ends, where something
  // `strong` or weak has not answered them.
  [[nodiscard]] auto AnswerOfWait(
      const WalkFrame& frame, bool strong,
      std::span<const mir::ExprId> waiting) const -> Answers;

  // The attempts any part of what is laid out waits for. A part whose operator
  // keeps who is in progress in it is asked for no more than that.
  void AddWaiting(
      const WalkFrame& frame, const Wait& wait,
      std::vector<mir::ExprId>& waiting) const;
  void AddWaiting(
      const WalkFrame& frame, LaidSequenceId id,
      std::vector<mir::ExprId>& waiting) const;
  void AddWaiting(
      const WalkFrame& frame, const ClockedSequence& clocked,
      std::vector<mir::ExprId>& waiting) const;
  void AddWaiting(
      const WalkFrame& frame, LaidPropertyId id,
      std::vector<mir::ExprId>& waiting) const;

  // The same of one sequence.
  [[nodiscard]] auto WaitingIn(const WalkFrame& frame, LaidSequenceId id) const
      -> Rows;

  // Ends what `rows` have in progress in `part`.
  void Withdraw(
      const WalkFrame& frame, const KeptRegion& part, mir::LocalId rows) const;

  // Lets the answered attempts of a block go, running the statement of each
  // allowed one.
  [[nodiscard]] auto Settle(
      const WalkFrame& frame, const Answers& answers,
      const WritesOutcome& run) const -> diag::Result<void>;
  // Runs the statement of each allowed attempt of `rows`, which came to
  // `outcome`.
  [[nodiscard]] auto RunOutcome(
      const WalkFrame& frame, Rows rows, std::uint64_t outcome,
      const WritesOutcome& run) const -> diag::Result<void>;
  // Runs it for each attempt of `acting`, with the values the variables have.
  [[nodiscard]] auto RunOutcomeForEach(
      const WalkFrame& frame, mir::LocalId acting, std::uint64_t outcome,
      const WritesOutcome& run) const -> diag::Result<void>;
  // Whether tables stand inside the attempts', which name its rows. The library
  // then begins and ends an attempt, having those to tell. Otherwise nothing
  // but the words and the queues of its block tells of one, so the code written
  // does.
  [[nodiscard]] auto HasTablesInside() const -> bool;
  // `rows` of the block being written, of the attempts, leave the table.
  void EndRows(const WalkFrame& frame, mir::ExprId rows) const;
  // The same of those that have their answer at this step.
  void EndAnswered(const WalkFrame& frame, const Answers& answers) const;
  // Declares how many attempts are in `acting`.
  [[nodiscard]] auto DeclareCountOf(
      const WalkFrame& frame, mir::LocalId acting) const -> mir::LocalId;
  // The attempts of the block being written that have begun, or do at this step
  // where `begins` has the matured instances begin at it.
  [[nodiscard]] auto DeclareStarted(
      const WalkFrame& frame, std::optional<mir::LocalId> begins) const
      -> mir::LocalId;
  [[nodiscard]] auto WhereAllowed(
      mir::Builder block, mir::ExprId rows, std::uint64_t outcome) const
      -> mir::ExprId;
  [[nodiscard]] auto WherePassingRuns(
      mir::Builder block, mir::LocalId holds) const -> mir::ExprId;

  ProcessLowerer* action_;
  mir::CompilationUnit* unit_;
  const AttemptsLayout* layout_;
  // Absent where nothing of an attempt is kept.
  std::optional<AttemptsCell> cell_;
  std::map<KeptValueId, AttemptsCell> values_;
  std::map<KeptValueId, AttemptsCell> values_before_;
  WritesItem item_;
  // The local each count is in, in the code being written.
  std::map<RepetitionCountId, mir::LocalId> counts_;
  // The local each value saved is in there, and what the source reads of it
  // bound to that.
  std::vector<BindingOriginId> saved_;
  std::vector<BoundExpr> bound_;
  // Where each table but the attempts' lies, in the code being written.
  std::map<LaidTableId, mir::LocalId> inner_;
  std::optional<WrittenBlock> written_;
  // The step the code being written takes.
  AttemptsStep step_;
};

}  // namespace lyra::lowering::hir_to_mir
