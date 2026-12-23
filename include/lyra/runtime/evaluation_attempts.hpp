#pragma once

#include <cstddef>
#include <cstdint>
#include <memory>
#include <new>
#include <optional>
#include <span>
#include <variant>
#include <vector>

#include "lyra/base/time.hpp"
#include "lyra/runtime/attempt_evaluation.hpp"
#include "lyra/runtime/closure.hpp"
#include "lyra/runtime/pending_obligations.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/timer.hpp"
#include "lyra/support/callable_bounds.hpp"
#include "lyra/support/property_answer.hpp"
#include "lyra/support/property_program.hpp"

namespace lyra::runtime {

class AssertionControl;
class RuntimeEffects;
class EvaluationAttempts;

// The blocks one storage's attempt closures lie in, kept as LLVM's `Recycler`
// keeps the nodes of one size it handed out: a block goes on a free list as
// its closure ends and is handed out again for a later attempt's, so a run
// holds as many as it ever had in use at once. Every closure one assertion
// makes is of one type, so every block it asks for is of one size.
//
// A closure made elsewhere and handed over in its box -- the one a static
// assertion's attempts share -- ends into the free list like the rest and is
// freed with it, which is why these blocks are the storage's own and not the
// run's, whose blocks only it hands out.
class ClosureRecycler {
 public:
  // Ends a closure and puts the block it lay in on the free list.
  struct EndAndRecycle {
    ClosureRecycler* recycler;
    void operator()(ClosureValue* closure) const noexcept;
  };

  ClosureRecycler() = default;
  ClosureRecycler(const ClosureRecycler&) = delete;
  auto operator=(const ClosureRecycler&) -> ClosureRecycler& = delete;
  ClosureRecycler(ClosureRecycler&&) = delete;
  auto operator=(ClosureRecycler&&) -> ClosureRecycler& = delete;
  ~ClosureRecycler();

  // A block of `size` bytes at the default alignment.
  [[nodiscard]] auto Allocate(std::size_t size) -> void*;

 private:
  struct FreeBlock {
    FreeBlock* next;
  };

  void Deallocate(void* block) noexcept;

  FreeBlock* free_ = nullptr;
  std::size_t size_ = 0;
};

// What answers the evaluation of an attempt: its closure, generated code bound
// to the values the attempt was made with -- what a procedural assertion saved
// where it was queued (LRM 16.14.6.1), and nothing for every other placement
// -- so whatever reads them, or the values of the attempt's local variable
// contexts the body keeps beside the statement, is a call of it
// (`support::AttemptEvent`). The attempts of a static assertion save nothing
// and read what one another read, so they share one evaluator.
struct Evaluator {
  // The closure as the library holds it, in a block of the storage holding the
  // attempts, called with the event, what the event asks of, the context that
  // acts on and the second context it names.
  using Closure = std::unique_ptr<ClosureValue, ClosureRecycler::EndAndRecycle>;

  // What the closure answers when asked `event` of `asked` on `context`, with
  // `other` the second context an event names.
  [[nodiscard]] auto Answer(
      support::AttemptEvent event, std::uint64_t asked = 0,
      std::uint64_t context = 0, std::uint64_t other = 0) const
      -> std::uint64_t;

  // What the closure does for `event`, on `asked`, `context` and `other` as
  // the event names them.
  void Run(
      support::AttemptEvent event, std::uint64_t asked = 0,
      std::uint64_t context = 0, std::uint64_t other = 0) const;

  Closure closure;
  // Where the closure was made for one attempt, by a procedure's statement
  // queuing an instance that matured (LRM 16.14.6), what that procedure's
  // instance ran in as it matured: the procedure decides the attempt's action
  // at whichever tick it settles. None for the evaluator a static assertion
  // binds, whose attempts its clock's process decides, or where no outcome runs
  // a statement.
  std::optional<NoThreadContext> queued_in;
};

// One evaluation attempt of a property (LRM 16.14.1, 16.17): the evaluation
// it carries, which is the library's, run over the property's program, asking
// an evaluator for each Boolean and assignment -- one of its own where its
// closure was made for it, or else the one its static assertion binds.
class EvaluationAttempt {
 public:
  // What an attempt is made of, as Rust's `into_parts` splits a value: its own
  // evaluator, whose closure the statement its answer selects still runs, and
  // the evaluation, which a later attempt runs in once it is restarted.
  struct Parts {
    std::optional<Evaluator> own;
    AttemptEvaluation evaluation;
  };

  // An attempt running `evaluation`, which stands before its first step, asking
  // `own` where it has an evaluator of its own, and keeping `allowed`, what its
  // control allowed as it began (LRM 20.11).
  EvaluationAttempt(
      std::optional<Evaluator> own, AttemptEvaluation evaluation,
      std::uint64_t allowed);

  EvaluationAttempt(const EvaluationAttempt&) = delete;
  auto operator=(const EvaluationAttempt&) -> EvaluationAttempt& = delete;
  EvaluationAttempt(EvaluationAttempt&&) noexcept = default;
  auto operator=(EvaluationAttempt&&) noexcept -> EvaluationAttempt& = default;
  ~EvaluationAttempt() = default;

  // The evaluator this attempt holds of its own, or null where it asks the one
  // its assertion bound.
  [[nodiscard]] auto OwnEvaluator() -> Evaluator* {
    return own_.has_value() ? &*own_ : nullptr;
  }

  // The step the clocks of `attempts` stand at, answered by `evaluator`, and
  // by `attempts` for a condition every attempt reads alike once for all of
  // them.
  void Step(Evaluator& evaluator, EvaluationAttempts& attempts);

  // The time step moved since the last step: an asynchronous abort reads its
  // condition (LRM 16.12.14).
  void TestAborts(Evaluator& evaluator, EvaluationAttempts& attempts);

  // Whether some part of the attempt goes on at the next step, whatever ticks
  // there.
  [[nodiscard]] auto DueAtNextStep() const -> bool;

  // Whether no continuation of the trace can change the attempt's answer.
  [[nodiscard]] auto Settled() const -> bool;

  // Whether the attempt holds as its answer stands, which is what a finished
  // trace says of one still in flight (Annex F.5.3.1).
  [[nodiscard]] auto Holds() const -> bool;

  // Whether the statement the attempt's answer selects may run, as its control
  // allowed when it began and by whether a success was vacuous (LRM 20.11,
  // 16.14.8).
  [[nodiscard]] auto ActionRuns() const -> bool;

  [[nodiscard]] auto IntoParts() && -> Parts;

 private:
  std::optional<Evaluator> own_;
  AttemptEvaluation evaluation_;
  std::uint64_t allowed_;
};

// Every attempt of one property still in flight, and those matured but not yet
// begun. A concurrent assertion begins an attempt wherever its enabling
// condition holds at a tick of its leading clock and each carries its own
// result, so what is held here is a list of attempts and never one merged
// state: two attempts that reach their answers at the same tick owe two
// actions. An expect statement begins one, and its process waits for that
// one's answer.
//
// An attempt matures where a procedural assertion's pending instance matures
// (LRM 16.14.6), its closure made here with what it saved, and where an expect
// is reached, which begins its one attempt at the next tick (LRM 16.17). This
// storage alone knows whether the leading clock has ticked in the current time
// step, which decides whether the attempt begins now or waits for the next
// tick (LRM 16.14.6). A static assertion begins one at every tick of its
// leading clock, which LRM 16.14.5 makes the same statement reached in an
// `always` procedure; it saves nothing, so each is evaluated by the one
// evaluator bound here as the design activates.
//
// A property is evaluated once at a time step, over every clock of it that
// ticks there (Annex F.5.1). A property of one clock is evaluated as that
// clock ticks. The clocks of a property of several tick one after another, so
// each is noted as it does and the property is evaluated once the pass of the
// region they tick in has run them all. One that ticks only in a later pass of
// the time step carries on what was waiting for it.
//
// The property's program is given at installation and decoded once, and what
// it is decides how an attempt is carried. An attempt of a one-tick property,
// which only a procedural assertion keeps here, is answered at the tick it
// starts by its closure's code and leaves nothing in flight
// (`support::IsOneTickProperty`). Where every attempt of a static
// assertion is one obligation (`support::ObligationOf`), its attempts in
// flight are kept as nothing but the tick each began at and what its control
// allowed then. Every other attempt runs the program in an evaluation of its
// own. A condition that reads no local variable and no saved value is the
// same for every attempt at one tick, so it is asked of one attempt's closure
// and its answer kept for the rest of that tick; so is a disable condition
// that reads no saved value, at each moment it is tested.
//
// What a settled attempt leaves is used again here, as a regular-expression
// engine keeps its threads and their storage between searches: the block its
// closure lay in once the closure ends, and its evaluation at once. An attempt
// takes its first step in the evaluation the last one left, and is kept as an
// attempt in flight only where that step leaves it pending, so one its first
// step settles leaves nothing behind. The values of local variables are kept
// by the body the statement is written in, by context number, and the numbers
// come from that body's pool, so they follow the contexts live at once and not
// the attempts made. So once as many attempts and contexts have been in flight
// together as ever will be, a run allocates nothing more for them however
// long it is.
class EvaluationAttempts {
 public:
  EvaluationAttempts() = default;

  // Non-movable for the reason every member storage is: a place resolves to
  // this address, so it has to stay put once anything has named it.
  EvaluationAttempts(const EvaluationAttempts&) = delete;
  auto operator=(const EvaluationAttempts&) -> EvaluationAttempts& = delete;
  EvaluationAttempts(EvaluationAttempts&&) = delete;
  auto operator=(EvaluationAttempts&&) -> EvaluationAttempts& = delete;
  ~EvaluationAttempts() = default;

  // Fixes the property's program, as the machine integers the design carries
  // it in, the control whose state decides whether an attempt begins and
  // which statement its outcome may run (LRM 20.11), which reaches these
  // attempts again to abort them, and `acting_outcomes`, the outcomes whose
  // statement does anything, in the bits that control allows each by. An
  // outcome outside it starts nothing in the Reactive region (LRM 16.14.1).
  //
  // `contexts` is the pool of the body the statement is written in, which
  // numbers the local variable contexts of every attempt where the property
  // declares local variables (LRM 16.10).
  //
  // Registering here is what puts the answers of attempts the run ends in the
  // middle of before the design's `final` procedures, which read what those
  // statements wrote.
  void Install(
      RuntimeEffects& effects, std::span<const std::int64_t> program,
      AssertionControl* control, std::uint64_t acting_outcomes,
      LocalContexts* contexts);

  // Fixes the same for the one attempt of an expect statement, whose process
  // reads the answer itself (LRM 16.17): nothing runs when it settles and
  // nothing is owed when the run ends, since a process still waiting then
  // never goes on. `control` decides which arm an answer may run; nothing
  // turns an expect off or aborts it (LRM 20.11).
  void Hold(
      std::span<const std::int64_t> program, const AssertionControl* control,
      LocalContexts* contexts);

  // The evaluator of every attempt of an installed assertion that saves
  // nothing, whose closure the design's activation made once in `box`;
  // the box is ended here as a block of this storage.
  void Bind(OwnedClosure<support::AttemptClosureSignature> box);

  // Hands the code maturing an attempt -- a procedural assertion's, or an
  // expect statement's as it is reached -- a block for the attempt's closure,
  // which it builds in place and commits.
  [[nodiscard]] auto Allocate(std::size_t size, std::size_t alignment) -> void*;

  // The closure made in what `Allocate` handed out has matured.
  void Commit(void* made);

  // The process waiting on the held attempt stopped waiting, answered or not:
  // the attempt ends wherever it stands, in flight or matured, giving back the
  // contexts it held and the block its closure lay in, and the storage stands
  // as it did before it held one, keeping every block and evaluation it has.
  void Release();

  // The clock `clock`, one of those the property's program numbers, ticks. An
  // installed assertion is evaluated at this time step, now where the property
  // has one clock, and once every clock ticking in this pass has where it has
  // several; a held attempt is evaluated where its wait says so.
  void Tick(std::uint64_t clock);

  // The property is evaluated at this time step, at every clock that has
  // ticked in it, or at none where it is read between ticks. Where it has one
  // clock, its next step is the clock's next tick (LRM 16.13.1), so between
  // ticks its attempts only read their asynchronous abort conditions (LRM
  // 16.12.14).
  void Step();

  // Whether a time step no clock may tick at has to be evaluated after this
  // one: an attempt goes on there, and may reach an asynchronous abort whose
  // condition holds only then.
  [[nodiscard]] auto DueAtNextStep() const -> bool;

  // What the disable condition reads changed between ticks: every attempt
  // whose condition holds is aborted, settling nothing and running no
  // statement (LRM 16.12). One matured is no attempt yet and is kept.
  void TestDisable();

  // What an asynchronous abort condition of an installed assertion reads
  // changed: the property is evaluated at the next time step, whose sampled
  // values are the first to show it, in the Observed region with whatever ticks
  // there, so of two aborts holding at one step the outer decides (LRM 4.4.2.5,
  // 16.12.14). A held attempt's wait arranges that step itself, as it does each
  // tick.
  void AbortConditionChanged();

  // Aborts every attempt in flight, a Kill (LRM 20.11). One matured is no
  // attempt yet and is kept; it begins only where checking is on when its tick
  // comes.
  void Discard();

  // What the held attempt has come to, as a `support::AttemptAnswer`.
  [[nodiscard]] auto Answer() const -> std::uint64_t;

  // Whether the arm the held attempt's answer selects may run.
  [[nodiscard]] auto ActionRuns() const -> bool;

  // The run is over, so no tick will settle what is left. An attempt's last
  // answer is what the finished trace says (Annex F.5.3.1): it succeeded where
  // that answer holds, and failed otherwise.
  void SettleAtEndOfRun();

  // How every attempt here numbers its local variable contexts.
  [[nodiscard]] auto Contexts() const -> ContextNumbering {
    return contexts_;
  }

  // The property's clocks at the step every attempt here is evaluated at.
  [[nodiscard]] auto Clocks() const -> const PropertyClocks& {
    return clocks_;
  }

  // Whether `condition` holds on `context` at this moment, as `evaluator`
  // answers it. One every attempt reads alike is asked of the first attempt to
  // ask it since the moment began, and its answer kept for the rest.
  auto ConditionHolds(
      Evaluator& evaluator, support::ConditionId condition, ContextId context)
      -> bool;

 private:
  // Where the storage stands: before the design activates it, nothing is known
  // of the property or whose control decides. Once activated, what an answered
  // attempt does depends on the placement. An installed assertion starts the
  // statement its answer selects in the Reactive region of now (LRM 16.14.1),
  // and its control reaches these attempts again to abort them; a held attempt
  // keeps its answer for the process waiting on it, and its control only
  // decides which arm may run.
  //
  // An installed assertion that saves nothing asks one evaluator for every
  // attempt, bound as the design activates.
  struct Uninstalled {};
  struct Installed {
    RuntimeEffects* effects;
    const AssertionControl* control;
    std::uint64_t acting_outcomes;
    std::optional<Evaluator> bound;
  };
  struct Held {
    support::AttemptAnswer answer;
    bool action_runs;
    const AssertionControl* control;
  };

  // The statement a settled attempt's answer selected, which runs in the
  // Reactive region of now as an execution of no lineage drawing from what
  // the procedure deciding it hands over (LRM 16.14.1): the one that queued
  // the attempt's instance, or the process of a clock ticking where it settled.
  struct SelectedStatement {
    std::optional<Evaluator> own;
    support::AttemptEvent event;
    NoThreadContext taken;
  };

  // How the attempts are carried, which the program decides as the storage is
  // activated, and for a static assertion, which every attempt is one
  // obligation of, the binding of the evaluator they share. An
  // attempt of a one-tick property is answered as it begins and leaves nothing
  // in flight; pending obligations keep a static assertion's attempts as the
  // ticks they began at; every other attempt in flight runs an evaluation of
  // its own, and a settled one's evaluation, restarted, waits for a later one.
  struct OneTickChecks {};
  struct InFlightEvaluations {
    std::vector<EvaluationAttempt> attempts;
    std::vector<AttemptEvaluation> idle;
  };
  using Carried =
      std::variant<OneTickChecks, InFlightEvaluations, PendingObligations>;

  // What installing and holding share: the program, decoded and prepared once,
  // and how its attempts number their contexts in `contexts`.
  void Activate(std::span<const std::int64_t> program, LocalContexts* contexts);
  void RequireInstalled() const;
  [[nodiscard]] auto HasOneClock() const -> bool;
  // The step now is this time step.
  void ReachThisStep();
  // Evaluates the property at the step now. Every attempt in flight takes the
  // step, then where the leading clock ticks every matured attempt begins where
  // checking is on now (LRM 20.11), and so does one of the bound evaluator
  // where there is one, each taking its first step. One whose disable condition
  // holds is discarded: a disabled attempt is neither a success nor a failure
  // and runs no statement (LRM 16.12, 16.14.1).
  void TakeStep();
  // Evaluates the property once this pass has run everything it held, in
  // `taken`.
  void StepAtPassEnd(RuntimeEffects& effects, const NoThreadContext& taken);
  // Evaluates the property at the next time step, whether or not a clock ticks
  // at it.
  void StepAtNextSlot(RuntimeEffects& effects);
  // Every attempt in flight reads its asynchronous abort conditions as this
  // time step samples them, and settles where one holds (LRM 16.12.14).
  void TestAborts();
  // The control of an activated storage.
  [[nodiscard]] auto Control() const -> const AssertionControl&;
  // The outcomes whose statement does anything, in the bits the control allows
  // each by.
  [[nodiscard]] auto ActingOutcomes() const -> std::uint64_t;
  // An evaluator of `closure`, which ends as a block of this storage.
  [[nodiscard]] auto EvaluatorOver(ClosureValue* closure) -> Evaluator;
  // The attempt `own` evaluates has matured: it begins at the tick of the
  // leading clock in this time step, or where that has not come, at the next
  // one (LRM 16.14.6, 16.17).
  void Mature(Evaluator own);
  // Whether the leading clock has ticked in this time step.
  [[nodiscard]] auto LeadingClockTicksNow() const -> bool;
  // Every matured attempt begins, each taking its first step.
  void BeginMatured();
  // An attempt begins and takes its first step, asking `own` where it has an
  // evaluator of its own.
  void Begin(std::optional<Evaluator> own);
  // An attempt of a one-tick property begins and concludes, as its evaluator
  // answers, keeping `allowed` of what its control allowed.
  void CheckOneTick(std::optional<Evaluator> own, std::uint64_t allowed);
  // An attempt begins in an evaluation `in_flight` keeps, and is kept there
  // where its first step leaves it pending.
  void BeginEvaluation(
      InFlightEvaluations& in_flight, std::optional<Evaluator> own,
      std::uint64_t allowed);
  // The evaluator bound for every attempt with no evaluator of its own, null
  // where none is.
  [[nodiscard]] auto BoundEvaluator() -> Evaluator*;
  // The evaluator an attempt asks, given the one it has of its own, if any.
  [[nodiscard]] auto EvaluatorOf(Evaluator* own) -> Evaluator&;
  // Evaluates every attempt in flight at this step.
  void Evaluate(InFlightEvaluations& in_flight);
  // A tick of the obligations every attempt of the bound evaluator is: those
  // in flight are evaluated and one begins, as an attempt with an evaluation
  // would, the whole of them withdrawn where the disable condition holds.
  void TickObligations(PendingObligations& obligations);
  // What pending obligations ask at a tick, answered here.
  class ObligationAnswers;
  // Evaluates `attempt` at this step, concluding it where that settles it or
  // its disable condition holds; whether it is still in flight.
  auto Advance(InFlightEvaluations& in_flight, EvaluationAttempt& attempt)
      -> bool;
  // A new moment the shared conditions are read at.
  void ForgetSharedConditions();
  // Whether the disable condition holds at this moment, as `evaluator` answers
  // it.
  auto Disabled(Evaluator& evaluator) -> bool;
  void Conclude(InFlightEvaluations& in_flight, EvaluationAttempt attempt);
  void ConcludeDisabled(
      InFlightEvaluations& in_flight, EvaluationAttempt attempt);
  // An attempt concluded, holding or not, and whether the statement its answer
  // selects runs, which `own`, where it has an evaluator of its own, starts.
  void Report(std::optional<Evaluator> own, bool holds, bool runs);
  // An attempt was disabled (LRM 16.12).
  void ReportDisabled();
  // Restarts the evaluation `attempt` ran, giving back every context it held,
  // and keeps it in `in_flight` for a later attempt to run in; what is left is
  // the attempt's own evaluator, if it had one.
  auto Recycle(InFlightEvaluations& in_flight, EvaluationAttempt attempt)
      -> std::optional<Evaluator>;
  // Starts every statement selected since the last time this ran.
  void StartSelected();

  // First, so it is ended last, once every closure in its blocks has been.
  ClosureRecycler recycler_;
  PreparedProperty property_;
  ContextNumbering contexts_;
  Carried carried_;
  // The matured assertion queue (LRM 16.14.6): the evaluators of the attempts
  // that wait for a tick.
  std::vector<Evaluator> matured_;
  // The statements selected and not yet started, which one Reactive effect
  // starts, submitted as the first is selected.
  std::vector<SelectedStatement> selected_;
  // The property's clocks at the last time step the property was evaluated at,
  // and which that is.
  PropertyClocks clocks_;
  std::optional<SimTime> stepped_at_;
  // Whether the property has several clocks and an asynchronous abort, whose
  // condition is read at time steps none of them ticks at.
  bool reads_between_ticks_ = false;
  // Whether the end of this pass is to evaluate the property.
  bool step_due_ = false;
  // The step the bound evaluator's last attempt began at, 0 before the first.
  std::uint64_t bound_began_at_ = 0;
  // Each shared condition's answer at this moment, where one was asked: 0 or
  // 1, or none.
  std::vector<std::optional<bool>> shared_answers_;
  // The disable condition's answer at this moment, where every attempt reads
  // it alike and one was asked.
  std::optional<bool> shared_disabled_;
  // What asks an installed assertion to be evaluated at the next time step,
  // bound to the procedure installing the storage, and while it is pending,
  // what the evaluation runs in, taken where it was asked for.
  Timer next_slot_;
  std::optional<NoThreadContext> next_slot_runs_in_;
  std::variant<Uninstalled, Installed, Held> state_;
};

}  // namespace lyra::runtime

// The allocation functions a placement new-expression making an attempt's
// closure in the attempts it begins finds by its argument (LRM 16.14.6).
[[nodiscard]] auto operator new(
    std::size_t size, lyra::runtime::EvaluationAttempts* attempts) -> void*;
[[nodiscard]] auto operator new(
    std::size_t size, std::align_val_t alignment,
    lyra::runtime::EvaluationAttempts* attempts) -> void*;
