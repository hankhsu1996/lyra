#pragma once

#include <array>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <memory>
#include <optional>
#include <set>
#include <span>
#include <tuple>
#include <vector>

#include "lyra/runtime/tick_sets.hpp"
#include "lyra/support/evaluation_words.hpp"
#include "lyra/support/tick_set.hpp"

namespace lyra::runtime {

// Rows waiting for something to come a number of times, in the order they began
// to wait. What comes is whatever the queue is asked at, a tick of the clock or
// a tick where some Boolean holds, and each `Release` is one more of it. A row
// can wait several times at once, each since a time of its own.
//
// Two groups stand in it, those that have waited long enough and those that
// have not, and which rows are in each is read without walking it. Each group
// is a queue answering the union of its members, kept as the two stacks a queue
// is made of are: `onward` is the union from a wait to the last one of its
// group counted together with it, and the rows that came after are beside it.
class RowQueue {
 public:
  // `rows` wait from now on, having seen it `seen` times, which is no more than
  // any that waits already has.
  void Push(std::uint64_t rows, std::uint64_t seen);

  // It comes once more. The rows that have seen it `least` times or more, of
  // which a wait that has seen it `most` times is over.
  auto Release(std::uint64_t least, std::uint64_t most) -> std::uint64_t;

  // Every row that waits.
  [[nodiscard]] auto Waiting() const -> std::uint64_t {
    return Released() | Unreleased();
  }

  // No wait of `rows` stands here any more.
  void Remove(std::uint64_t rows);

  void Clear();

  // The rows of `among` that wait since the same times as the row `as`.
  [[nodiscard]] auto WaitingAs(std::uint32_t as, std::uint64_t among) const
      -> std::uint64_t;

  // Adds to `ticks` how many times more it can come as a wait of the one row
  // `row` is over, each over from the `least`th time to the `most`th, or on
  // without end where that is `kNoLastTick`.
  void AddRemaining(
      support::TickSet& ticks, std::uint64_t row, std::uint64_t least,
      std::uint64_t most) const;

 private:
  struct Wait {
    std::uint64_t since;
    std::uint64_t rows;
    std::uint64_t onward;
  };

  [[nodiscard]] auto Released() const -> std::uint64_t {
    return (head_ < released_counted_ ? waits_[head_].onward : 0) |
           released_after_;
  }
  [[nodiscard]] auto Unreleased() const -> std::uint64_t {
    return (released_end_ < unreleased_counted_ ? waits_[released_end_].onward
                                                : 0) |
           unreleased_after_;
  }
  void Count(std::size_t from, std::size_t to);
  void ReleaseOldest();
  void DropOldest();

  std::vector<Wait> waits_;
  // How often it has come.
  std::uint64_t now_ = 0;
  // Those before `head_` are over, and those before `released_end_` have waited
  // long enough.
  std::size_t head_ = 0;
  std::size_t released_end_ = 0;
  std::size_t released_counted_ = 0;
  std::size_t unreleased_counted_ = 0;
  std::uint64_t released_after_ = 0;
  std::uint64_t unreleased_after_ = 0;
};

// The number the row `row` of the block `block` has among those of every block.
[[nodiscard]] inline auto EvaluationRowNumber(
    std::uint64_t block, std::uint64_t row) -> std::uint64_t {
  return (block * support::kEvaluationsOfABlock) +
         static_cast<std::uint64_t>(std::countr_zero(row));
}

// The bit in the words of its block of the row of the number `row`, or of the
// place `row` in it.
[[nodiscard]] constexpr auto RowBit(std::uint64_t row) -> std::uint64_t {
  return std::uint64_t{1} << (row % support::kEvaluationsOfABlock);
}

// The evaluations of one property that have no answer yet, side by side: 64 to
// a block, one a row, so what the property's code does to one it does to all of
// a block at once. A word of a block holds a bit a row, and which words there
// are and what each says is the property's code's own, but for the first few.
// What a row waits for by how often it comes stands in a queue instead.
//
// Where nothing but those words and queues tells of an evaluation, the
// property's code begins and ends one by setting and clearing its bits, and
// asks for a row here only where the first block has none vacant. The rest is
// for tables with others inside, which name the rows of the one around.
//
// A part of the property one evaluation begins at several ticks is evaluated in
// a table of its own, inside this one. The part is laid out as one place or
// more to go on from, each with a word that has the rows beginning there at the
// tick, and names the place. An evaluation is told by the tick it begins at,
// the place, and the values it is given, so the rows asking for one alike in
// all three ask for the same, and the inner table keeps which rows those are.
// What the ones begun before come to at a tick is told by them alone, so they
// take it before the rows here do; those begun at it take it once asked for.
//
// An evaluation in the inner table comes to such a place itself, and goes on as
// another one there. That is the last it does, so the rows that asked for it
// ask for the other from then on.
//
// Evaluations standing alike in every word and every queue, and asking the same
// inner ones, go on alike, so they share a row, which counts them.
class EvaluationTable {
 public:
  EvaluationTable() = default;
  EvaluationTable(const EvaluationTable&) = delete;
  auto operator=(const EvaluationTable&) -> EvaluationTable& = delete;
  EvaluationTable(EvaluationTable&&) = delete;
  auto operator=(EvaluationTable&&) -> EvaluationTable& = delete;
  ~EvaluationTable() = default;

  // Every block has `words` words, the fixed ones included, and `queues`
  // queues, and `inner` tables stand inside this one. There is a block from now
  // on.
  void Install(std::uint64_t words, std::uint64_t queues, std::uint64_t inner);

  [[nodiscard]] auto Inner(std::uint64_t inner) -> EvaluationTable* {
    return inner_[inner].get();
  }

  // The evaluations here have values of their own, which the property's code
  // keeps by the number of the row. Two of them that stand alike go on alike
  // only where those values are the same, so that code says which share a row,
  // by `Share`, ahead of a tick that finds this one to lack room, and then has
  // it make what is lacking still, by `MakeRoom`.
  void KeepValues() {
    keeps_values_ = true;
  }

  // Whether there are rows for fewer evaluations than began at the last tick.
  [[nodiscard]] auto LacksRoom() -> bool;
  // Has rows enough be vacant for the ticks to come.
  void MakeRoom();

  // The rows of a block past its row `row` that stand as it does, none where
  // that row holds no evaluation.
  [[nodiscard]] auto StandingAs(std::uint64_t block, std::uint64_t row) const
      -> std::uint64_t;

  // The evaluations of the row `other` of a block stand in its row `into` from
  // now on.
  void Share(std::uint64_t block, std::uint64_t into, std::uint64_t other);

  // A tick comes, here and in every table inside, and `evaluations` that go on
  // alike begin at it, in one row, or none. Answers how many blocks there are.
  auto BeginTick(std::uint64_t evaluations) -> std::uint64_t;

  // An evaluation has a row from now on and stands in the word `word`: that of
  // those that begin at this tick, or one of nothing else for those that begin
  // at a tick still to come. Answers the number of the row.
  auto Stand(std::uint64_t word) -> std::uint64_t;

  // Those standing in `word` begin at this tick, no longer standing in it.
  void BeginStanding(std::uint64_t word);

  [[nodiscard]] auto Blocks() const -> std::uint64_t {
    return blocks_.size();
  }

  // The next evaluation, past the one numbered `after`, that began at this tick
  // from the place `place` and that `rows` of the block `asker` of `from` can
  // ask for, where it was given the same values. `from` is the table around, or
  // this one, whose rows then go on as that evaluation. `kNoEvaluation` stands
  // before the first and after the last. One that everyone asking for it has
  // left is no evaluation any more.
  //
  // One that went on itself has handed on those that asked for it by then, so
  // only they can ask for it again.
  [[nodiscard]] auto BegunFor(
      const EvaluationTable* from, std::uint64_t asker, std::uint64_t rows,
      std::uint64_t place, std::uint64_t after) const -> std::uint64_t;

  // `rows` ask for the evaluation `evaluation`, begun at this tick.
  void Join(
      const EvaluationTable* from, std::uint64_t asker, std::uint64_t rows,
      std::uint64_t evaluation);

  // An evaluation begins from the place `place`, and `rows` ask for it. Answers
  // the number of its row.
  auto Begin(
      const EvaluationTable* from, std::uint64_t asker, std::uint64_t rows,
      std::uint64_t place) -> std::uint64_t;

  // `rows`, if there are any, ask for the evaluation begun at this tick from a
  // place that is given no values, which begins where none can be asked for.
  void Ask(
      const EvaluationTable* from, std::uint64_t asker, std::uint64_t rows,
      std::uint64_t place);

  // The next evaluation asked for at this tick that has yet to take it, or
  // `kNoEvaluation`.
  auto NextBegun() -> std::uint64_t;

  // `evaluation`, begun at this tick, does what it does for the outermost
  // evaluations that `rows` of the block `asker` of `from`, any table of those
  // evaluations, are part of. Those rows do not wait for it, so it stays where
  // they leave.
  void RunFor(
      const EvaluationTable* from, std::uint64_t asker, std::uint64_t rows,
      std::uint64_t evaluation);

  // How many outermost evaluations the one in the row `row` of a block does it
  // for that no answer before this one counted. More can join what they are
  // part of until the tick is over, so one answer is not the last.
  auto AttemptsYetToRun(std::uint64_t block, std::uint64_t row)
      -> std::uint64_t;

  // The rows of the block `asker` of the table around that ask for an
  // evaluation whose bit in `word` is set.
  [[nodiscard]] auto Askers(std::uint64_t asker, std::uint64_t word) const
      -> std::uint64_t;

  // `rows` of the block `asker` of the table around ask for nothing any more.
  // An evaluation nothing asks for leaves.
  void Forget(std::uint64_t asker, std::uint64_t rows);

  // `rows` of a block need the evaluation `evaluation` of this table to hold,
  // or to fail where not `holds`.
  void Need(
      std::uint64_t block, std::uint64_t rows, std::uint64_t evaluation,
      bool holds);

  // `rows`, if there are any, need the evaluation begun at this tick from a
  // place that is given no values, which begins where there is none.
  void NeedFrom(
      std::uint64_t block, std::uint64_t rows, std::uint64_t place, bool holds);

  // The next evaluation, past the one numbered `after`, that began at this tick
  // from the place `place` and that `row` of a block can need to come to
  // `holds`, where it was given the same values. `kNoEvaluation` is as in
  // `BegunFor`.
  [[nodiscard]] auto BegunToNeed(
      std::uint64_t block, std::uint64_t row, std::uint64_t place, bool holds,
      std::uint64_t after) const -> std::uint64_t;

  // `rows` begin under the abort `abort`, whose condition decides that they
  // hold, or that they fail where not `holds`. So does whatever they need.
  void StandUnder(
      std::uint64_t block, std::uint64_t rows, std::uint64_t abort, bool holds);

  // The rows of a block that stand under `abort` and have no answer, whose
  // evaluations are the ones its condition can end (LRM 16.12.14).
  [[nodiscard]] auto StandingUnder(
      std::uint64_t block, std::uint64_t abort) const -> std::uint64_t;

  // The condition of `abort` holds for `rows` of a block, which ends those
  // that stand under it, before any of them takes the tick.
  void EndUnder(std::uint64_t block, std::uint64_t rows, std::uint64_t abort);

  // The words `holds` and `fails` have the evaluations whose own part came to
  // that. One holds where everything it needs is met too, and fails where
  // anything is not. The words have those answers from here on, and `waits`
  // those with none.
  void Resolve(std::uint64_t holds, std::uint64_t fails, std::uint64_t waits);

  // The words `would_hold` and `would_fail` have what the own part of each
  // evaluation with no answer would come to if the run ended now, and from here
  // on what every evaluation would, `holds` having those that have held.
  void ResolveAsItStands(
      std::uint64_t holds, std::uint64_t would_hold, std::uint64_t would_fail);

  // The evaluations of `rows` have their answer, and leave as the next tick
  // comes, those asking for them having read it.
  void Answer(std::uint64_t block, std::uint64_t rows) {
    blocks_[block]->answered |= rows;
  }

  // The words of a block, which stay where they are until the next tick.
  [[nodiscard]] auto Block(std::uint64_t block) -> std::uint64_t* {
    return blocks_[block]->words.data();
  }

  // `rows` of a block wait in `queue` from now on, what they wait for having
  // come `seen` times.
  void Wait(
      std::uint64_t block, std::uint64_t queue, std::uint64_t rows,
      std::uint64_t seen);

  // What a block waits for in `queue` comes once more. The rows that have seen
  // it `least` times or more; a wait that has seen it `most` times is over.
  auto Release(
      std::uint64_t block, std::uint64_t queue, std::uint64_t least,
      std::uint64_t most) -> std::uint64_t;

  // Every row that waits in `queue`.
  [[nodiscard]] auto Waiting(std::uint64_t block, std::uint64_t queue) const
      -> std::uint64_t;

  // `rows` of a block stand in none of the words from `first_word` up to
  // `end_word` any more, wait in none of those queues, and ask none of those
  // tables inside for anything.
  void Withdraw(
      std::uint64_t block, std::uint64_t rows, std::uint64_t first_word,
      std::uint64_t end_word, std::uint64_t first_queue,
      std::uint64_t end_queue, std::uint64_t first_inner,
      std::uint64_t end_inner);

  // The rows of `block` that `rows` of the block `asker` of the table around
  // ask for.
  [[nodiscard]] auto Asked(
      std::uint64_t asker, std::uint64_t rows, std::uint64_t block) const
      -> std::uint64_t;

  // Keeps in `sets` how many times more what `queue` waits for can come as a
  // wait of the one row `row` is over, one being over from the `least`th time
  // to the `most`th.
  auto Remaining(
      TickSets* sets, std::uint64_t block, std::uint64_t queue,
      std::uint64_t row, std::uint64_t least, std::uint64_t most) const
      -> std::uint64_t;

  // Where the sets of ticks the rows are told apart by are worked out.
  [[nodiscard]] auto Sets() -> TickSets* {
    return &sets_;
  }

  // How many evaluations `rows` of a block stand for.
  [[nodiscard]] auto Evaluations(std::uint64_t block, std::uint64_t rows) const
      -> std::uint64_t;

  // The evaluations of `rows` leave, having their answer or ended without one.
  void Settle(std::uint64_t block, std::uint64_t rows);

 private:
  static constexpr std::uint32_t kRows = support::kEvaluationsOfABlock;
  static constexpr std::uint64_t kNever = ~std::uint64_t{0};

  // When an evaluation began.
  struct Beginning {
    // The last one where several share the row.
    std::uint64_t tick = 0;
    // Which one in order it was then. One that did not begin at this tick can
    // have the place of another that did.
    std::size_t order = 0;
  };
  struct RowBlock {
    std::vector<std::uint64_t> words;
    std::vector<RowQueue> queues;
    // The rows that leave as the next tick comes.
    std::uint64_t answered = 0;
    // How many each row marked as shared stands for, none until one is.
    std::vector<std::uint64_t> evaluations;
    // Of each row, none until one is begun here.
    std::vector<Beginning> beginnings;
    // For each block of the table around, which of its rows ask for each row.
    std::vector<std::array<std::uint64_t, kRows>> askers;

    [[nodiscard]] auto Vacant() const -> std::uint64_t {
      return ~(
          words[support::kLiveEvaluationsWord] |
          words[support::kLeavingEvaluationsWord]);
    }
    // How many evaluations the row at `row` stands for.
    [[nodiscard]] auto EvaluationsOf(std::uint32_t row) const -> std::uint64_t;
    // The row at `row` stands for `count` evaluations.
    void SetEvaluations(std::uint32_t row, std::uint64_t count);
  };

  // The abort an evaluation stands under, whose condition decides that it
  // holds, or that it fails, while it has no answer (LRM 16.12.14).
  struct Under {
    std::uint64_t abort = 0;
    bool holds = false;

    auto operator==(const Under&) const -> bool = default;
  };
  // What an evaluation needs another of this table to come to.
  struct NeededAnswer {
    std::uint64_t of = support::kNoEvaluation;
    bool holds = true;

    auto operator==(const NeededAnswer&) const -> bool = default;
  };
  // What is known of an evaluation's part in others and theirs in it.
  struct Needs {
    std::vector<NeededAnswer> needed;
    // Those that need this one, once for each time they do.
    std::vector<std::uint64_t> needed_by;
    // From the outermost in, each abort once, since of two with one condition
    // the outer decides. One needed stands under all that whoever needs it
    // does.
    std::vector<Under> under;
    // The outermost of them whose condition held, until it has its answer.
    std::optional<std::size_t> ended_by;
    // Its own part has held.
    bool held = false;

    // Whether an evaluation with these comes to what one with `other` does,
    // which who needs either has no part in.
    [[nodiscard]] auto GoesOnAs(const Needs& other) const -> bool;
  };
  // Where the answers are written.
  struct AnswerWords {
    std::uint64_t holds;
    std::uint64_t fails;
  };

  // An evaluation begun at this tick.
  struct Begun {
    std::uint64_t row;
    std::uint64_t place;
    // The aborts it stood under as it began, its own place's aside.
    std::vector<Under> around;
    bool went_on;
  };
  // One evaluation of this table or of one around it, told by the tick it began
  // at too, since a row left in a tick can be another's before it is over.
  struct Part {
    const EvaluationTable* table;
    std::uint64_t row;
    std::uint64_t begun;
  };
  // The evaluations another is run for, and those they are part of, each once.
  // The first `answered` of them are in an answer already given.
  struct RunsFor {
    std::vector<Part> parts;
    std::set<std::tuple<const EvaluationTable*, std::uint64_t, std::uint64_t>>
        known;
    std::size_t answered = 0;

    // Whether `part` was not among them.
    auto Add(const Part& part) -> bool;
  };

  // Whether each evaluation holds, absent where that is not known.
  using Outcomes = std::vector<std::optional<bool>>;
  // Adds to `outcomes` those that follow from what the own part of each has
  // come to, `own`, and from one another.
  void WorkOutOutcomes(Outcomes& outcomes, const Outcomes& own) const;

  // The evaluation `row` has the answer `holds`, which those that need it are
  // still to be told.
  void AnswerNeeded(std::uint64_t row, bool holds, const AnswerWords& words);
  // `row` came to what those that need it need, so they need it no more.
  void TellAnswer(std::uint64_t row);
  // What `row` needs to hold is needed instead by whoever needs it to hold, or
  // asks for it, so that it stands for its own part alone. Answers whether any
  // was.
  auto HandOn(std::uint64_t row, const AnswerWords& words) -> bool;
  // Drops each that `row` needs to fail and that needs the opposite of what
  // `row` does too, so that it fails wherever the rest are met. Kept, it would
  // go on needing others of its own and decide nothing.
  void DropSubsumed(std::uint64_t row);
  // `row` holds just where all of `same` are met. So whoever needs it to hold
  // needs each of those instead, and whoever needs it to fail needs the
  // opposite where they are one. Answers whether any did.
  auto NeedInstead(std::uint64_t row, std::span<const NeededAnswer> same)
      -> bool;
  // `row`, whose own part has held, comes to what those it needs do. Whoever
  // needs it needs them instead, where that can be said of them one by one.
  // Answers whether any did.
  auto PassOver(std::uint64_t row) -> bool;
  // The aborts that one stands under which `row` needs to come to `holds`.
  [[nodiscard]] auto AroundWhatIsNeeded(std::uint64_t row, bool holds) const
      -> std::vector<Under>;
  // `row` takes nothing more: all it waited for, asked and needed is dropped.
  void End(std::uint64_t row);
  // `row` needs nothing any more, and what it did is left to be looked at.
  void DropNeeds(std::uint64_t row);
  // The evaluations no longer needed that nothing else needs or asks for leave.
  void LeaveUnwanted();
  void RemoveRows(std::uint64_t block, std::uint64_t rows);
  // Those that have had their answer leave, whoever asked for them having heard
  // it, so what is told next is told of the others alone.
  void LeaveAnswered();
  // Whether the evaluation `row` is there and has no answer.
  [[nodiscard]] auto IsOpen(std::uint64_t row) const -> bool;
  [[nodiscard]] auto IsAskedFor(std::uint64_t row) const -> bool;
  [[nodiscard]] auto IsSet(std::uint64_t row, std::uint64_t word) const -> bool;
  void Set(std::uint64_t row, std::uint64_t word, bool value);
  // `row` begun at this tick stands no more for all that begins there.
  void MarkWentOn(std::uint64_t row);

  // The next that began at this tick from `place`, past the one numbered
  // `after`, and that `serves` accepts.
  [[nodiscard]] auto NextBegunFrom(
      std::uint64_t place, std::uint64_t after,
      const std::function<bool(const Begun&)>& serves) const -> std::uint64_t;
  // `evaluations` that go on alike have a vacant row from now on, standing in
  // `word`. Answers its number.
  auto TakeRow(std::uint64_t evaluations, std::uint64_t word) -> std::uint64_t;
  // The same, beginning at this tick from the place `place`.
  auto BeginRow(std::uint64_t evaluations, std::uint64_t place)
      -> std::uint64_t;
  void AddBegun(std::uint64_t row, std::uint64_t place);
  // Where the evaluation in the row numbered `row` is in `begun_`, whose size
  // is the answer where it did not begin at this tick.
  [[nodiscard]] auto FindBegun(std::uint64_t row) const -> std::size_t;
  void AddBlock();
  // Those who began at the last tick are no longer the ones who begin.
  void ForgetBegun();
  // Whether everything `rows` ask on behalf of asks for `evaluation` already.
  [[nodiscard]] auto Covers(
      const EvaluationTable* from, std::uint64_t asker, std::uint64_t rows,
      std::uint64_t evaluation) const -> bool;
  // The tick the evaluation in the row numbered `row` began at.
  [[nodiscard]] auto BegunAt(std::uint64_t row) const -> std::uint64_t;
  static void RemoveLeaving(RowBlock& block);
  void ShareRows(std::uint64_t number);
  // Whether `rows` rows or more are vacant, which counts no more than those.
  [[nodiscard]] auto HasVacant(std::size_t rows) const -> bool;
  // The rows of `among`, of the block `asker` of the table around, that ask for
  // the same evaluations as its row `as`.
  [[nodiscard]] auto AskingAs(
      std::uint64_t asker, std::uint32_t as, std::uint64_t among) const
      -> std::uint64_t;

  std::uint64_t words_ = 0;
  std::uint64_t queues_ = 0;
  std::uint64_t now_ = 0;
  bool keeps_values_ = false;
  std::vector<std::unique_ptr<EvaluationTable>> inner_;
  // The table this one stands inside, none of the outermost.
  const EvaluationTable* around_ = nullptr;
  // By the number of the row, what each evaluation begun at this tick runs for.
  std::vector<RunsFor> runs_for_;
  // In the order they began, those before `taken_` having taken the tick.
  std::vector<Begun> begun_;
  std::size_t taken_ = 0;
  std::vector<std::unique_ptr<RowBlock>> blocks_;
  // By the number of the row, none in a table whose evaluations need no other
  // of it.
  std::vector<Needs> needs_;
  std::vector<std::uint64_t> no_longer_needed_;
  // How many times those here have begun to say what they come to, which they
  // do at each tick and wherever an answer comes between two.
  std::uint64_t tellings_ = 0;
  // The telling at which what they need was last looked at, and how many of
  // those begun at the tick had taken it by then.
  std::uint64_t resolved_telling_ = kNever;
  std::size_t resolved_ = 0;
  TickSets sets_;
};

}  // namespace lyra::runtime
