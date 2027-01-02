#pragma once

#include <bit>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <memory>
#include <optional>
#include <span>
#include <utility>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/base/function_ref.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/demanded_waits.hpp"
#include "lyra/runtime/region.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime_process.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/combinational_updates.hpp"
#include "lyra/support/region.hpp"
#include "lyra/support/scope_execution.hpp"
#include "lyra/support/waits_on_every_input.hpp"

namespace lyra::runtime {

class Runtime;
class RuntimeEffects;
class Reaction;
class Scope;

// The construct whose wait a reaction stops at, named as the reaction is given
// its wait: an event control a change decides (LRM 9.4.2), the implicit list of
// an `always_comb` or `always_latch`, told each change or the net change of an
// interval (LRM 9.2.2.2), or the sensitivity of a continuous process (LRM
// 4.9.1). How the reaction stops there, whether resuming is a report flush
// point, and the dialect it runs combinational logic in each follow from it.
enum class ReactionWait : std::uint8_t {
  kEventControl,
  kImplicitListPerChange,
  kImplicitListPerInterval,
  kContinuous,
};

// What is in force during one evaluation of a reaction, held by whoever runs
// the evaluation for its length, since none of it outlives one. A reaction run
// at an occurrence is evaluated inside another's evaluation, so the run names
// the innermost going on, and each names the one it began inside.
class ReactionEvaluation {
 public:
  // Goes on inside whatever `runtime` has going on, the innermost until it
  // ends.
  explicit ReactionEvaluation(Runtime& runtime) noexcept;
  ReactionEvaluation(const ReactionEvaluation&) = delete;
  auto operator=(const ReactionEvaluation&) -> ReactionEvaluation& = delete;
  ReactionEvaluation(ReactionEvaluation&&) = delete;
  auto operator=(ReactionEvaluation&&) -> ReactionEvaluation& = delete;
  ~ReactionEvaluation();

  // An evaluation of `evaluated` begins here, where the one before it ended.
  void Begin(Reaction& evaluated) noexcept {
    evaluated_ = &evaluated;
    state_.BeginEvaluationOf(evaluated);
  }

  // The evaluation of `reaction` going on, here or in one this began inside;
  // none where none is.
  [[nodiscard]] auto Of(const Reaction& reaction) noexcept
      -> ReactionEvaluation* {
    ReactionEvaluation* going = this;
    while (going != nullptr && going->evaluated_ != &reaction) {
      going = going->outer_;
    }
    return going;
  }

  [[nodiscard]] auto State() noexcept -> RunningState& {
    return state_;
  }

  // `made` is the evaluated reaction's process, made during it: held to its
  // end, since its own ending may drop every other hold on it, and drawn from
  // for the rest of it.
  void Made(std::shared_ptr<RuntimeProcess> made);

  // Whether a process was made during it, which is let go of only once the
  // evaluated reaction is no longer what runs.
  [[nodiscard]] auto HoldsWhatItMade() const noexcept -> bool {
    return made_ != nullptr;
  }
  void LetGoOfWhatItMade() noexcept {
    made_.reset();
  }

 private:
  Runtime* runtime_;
  ReactionEvaluation* outer_;
  Reaction* evaluated_ = nullptr;
  RunningState state_;
  std::shared_ptr<RuntimeProcess> made_;
};

// A reaction: a static process whose body stops only at the head of its loop
// (LRM 4.9.1, Annex P), each evaluation of which runs the loop's body from its
// start. It needs a lasting identity and an evaluation the scheduler can
// queue, and no continuation, since it always carries on from the start of its
// body; so it is no activation, and nothing of it is a frame. It holds what
// never changes once it has its wait -- the compiled definition every object
// starting the process shares, the scope its parts run on, its number among the
// run's procedures, the region set it runs in and where a wake places it, and
// that wait, which its definition records or its setup builds: which
// construct's, and the memberships it is enrolled with, in storage the run
// keeps for it, which are its own for its whole life and tell this process
// directly, but for the wait on a clock it waits for with others -- the seed of
// its generator (LRM 18.14.1), and one disposition: blocked on that wait,
// runnable, executing, stopped from outside, or terminated. Everything else it
// runs in follows from those. Its first evaluation calls the setup, where it
// has one, and the first pass too where its loop runs before it stops; each one
// after it calls a pass, a plain call returning before the evaluation does; the
// evaluation is what stops it at its wait again.
//
// What the language may ask of it as a process -- `process::self()`, the
// parent of a process it forks, the pass its deferred reports belong to,
// process control (LRM 9.7, 9.5, 12.4.2.1) -- is answered by its process, which
// is made the first time it is asked for. Making it creates nothing the
// language can see: it only gives an existing process its object, which from
// then on holds its generator, and which process control acts on through it.
//
// What is in force while it is evaluated is held by the run for the
// evaluation, never by the reaction, since none of it outlives one.
class Reaction final : public Schedulable, public ProcessExecution {
 public:
  // A reaction compiled as `definition` says, the run's procedure
  // `procedure`, which `procedure` also says the scope and the place of, in
  // the region set of `runs_in`, a root of `program` where that is not none.
  // `seed` starts its generator, which is made the first time it draws.
  Reaction(
      const abi::ReactionDefinition& definition,
      const ProcedureContext& procedure, support::ScopeExecution runs_in,
      ProgramThreads* program, SplitSeed seed);
  Reaction(const Reaction&) = delete;
  auto operator=(const Reaction&) -> Reaction& = delete;
  Reaction(Reaction&&) = delete;
  auto operator=(Reaction&&) -> Reaction& = delete;
  ~Reaction();

  // What it runs in is what it is queued and woken in as well.
  [[nodiscard]] auto Context() const noexcept -> ExecutionContext;
  // The procedure it runs as, as what works for it refers to it.
  [[nodiscard]] auto Procedure() const noexcept -> ProcedureRef {
    return ProcedureRef(*this);
  }
  // The same, which a report names, read off what it holds for as long as the
  // run keeps it, ended or not.
  [[nodiscard]] auto AsProcedure() const noexcept -> ProcedureContext;
  // Whether it runs several processes of the source as one.
  [[nodiscard]] auto RunsSeveralAsOne() const noexcept -> bool {
    return !definition_->joined.Entries().empty();
  }
  // How many procedures the source writes it runs, which have its number and
  // the ones right after.
  [[nodiscard]] auto ProcedureCount() const noexcept -> std::size_t {
    return RunsSeveralAsOne() ? definition_->joined.Entries().size() : 1;
  }
  // Hands over each procedure the source writes that it runs, in the order it
  // runs them: itself, or each of those it runs as one, whose first has its
  // number and the others the ones after.
  void ForEachProcedure(
      base::FunctionRef<void(const ProcedureContext&)> visit) const;

  // The region set it runs in.
  [[nodiscard]] auto Regions() const noexcept -> RegionSet {
    return RegionsOf(runs_in_);
  }

  // Taken off its queue, it is evaluated: its pending deferred reports are
  // withdrawn first where its wait is a flush point and it has a process to
  // keep them (LRM 12.4.2.1, 16.4.2), since every evaluation after the first
  // resumes it from that wait. One whose evaluations are intervals settles
  // after each which inputs it waits for.
  auto RunQueued(RuntimeEffects& effects) -> bool;

  // The same, where an evaluation is a call of its pass and nothing else,
  // which is the whole of what nearly every evaluation costs. Defined where
  // the runtime is whole, so the engine's loop calls the pass itself, having
  // published this as what runs. What unwinds out of the pass leaves this too,
  // to a handler of the engine's standing around the loop, which lands it
  // here; `evaluating` names this while the pass runs and only then, so the
  // handler lands what left the pass and nothing the stop after it raises.
  // `kCharges` says whether the run charges what each procedure takes.
  template <bool kCharges>
  void RunPassAlone(RuntimeEffects& effects, Reaction*& evaluating);
  void LandUnwound(RuntimeEffects& effects, const Unwound& unwound);
  // Settles which inputs it waits for from here on, its pass alone just run and
  // `told_before` changes told when that began. One that can say what its
  // result rests on is asked it once enough passes in a row changed nothing
  // anything waits on. While it is away from some input it is asked after every
  // pass that changed nothing, for as long as being away pays, and waits for
  // every input again after any other.
  void SettleWhatItWaitsFor(RuntimeEffects& effects, std::uint64_t told_before);

  // Its wait, just begun on `triggers` with `watched`, may leave the inputs its
  // definition says its result does not rest on, where it says that and a
  // change queues it in the Active region.
  void MayLeaveInputs(
      std::span<const Trigger> triggers, std::span<WaitMembership> watched);
  // Waits for every input again, where it had left some, `why` saying what has
  // it do so. A change of one of those that it would not have run for yet
  // reaches it now.
  void WaitForEveryInput(RuntimeEffects& effects, WaitsAgainBecause why);
  // Its pass is about to run while it is away from some input.
  void BeginRunWhileAway(std::uint64_t told) {
    WaitsItMayLeave()->BeginRunWhileAway(told);
  }
  // A change reached `told`, through which it is told of what it writes while
  // it is away from some input. It waits for every input again. The variable
  // that changed may be an input it had left, by another name.
  void OutputChanged(RuntimeEffects& effects, const WaitMembership& told);

  // The generator it draws from, made now where it has none: its process's,
  // once that is made.
  [[nodiscard]] auto Generator() -> DrawRng&;

  // An occurrence reached `membership`, one of its wait's. Blocked, it is
  // woken where the occurrence is an event for that wait (LRM 9.4.2), and
  // placed as its context places what is woken. Otherwise nothing is placed --
  // one already runnable reads the change as it runs, and one stopped from
  // outside listens for nothing (LRM 9.7) -- and how it stood is noted for its
  // next stop, where its wait decides what the reach calls for. One already
  // runnable has nothing to note where being reached decides alone: the run to
  // come reads the change, and no value is kept to be measured from again.
  void Reached(RuntimeEffects& effects, const WaitMembership& membership) {
    switch (disposition_) {
      [[likely]] case Disposition::kBlocked:
        if (ReachingIsAnEvent(membership)) {
          WakeThrough(effects, membership);
        }
        return;
      case Disposition::kRunnable:
        if (membership.deciding_and_through.Deciding() == nullptr) {
          return;
        }
        break;
      case Disposition::kExecuting:
      case Disposition::kSuspendedBlocked:
      case Disposition::kSuspendedRunnable:
      case Disposition::kTerminal:
        break;
    }
    last_reached_while_ = disposition_;
  }

  // The same through a membership that being reached alone wakes it through,
  // which then asks nothing of the occurrence or of the runtime. Answers
  // whether it woke, and whoever reached it then places it in the queue of the
  // region a wake queues it in. It is in no queue until then.
  [[nodiscard]] auto ReachedAlone() noexcept -> bool {
    switch (disposition_) {
      [[likely]] case Disposition::kBlocked:
        disposition_ = Disposition::kRunnable;
        return true;
      case Disposition::kRunnable:
        return false;
      case Disposition::kExecuting:
      case Disposition::kSuspendedBlocked:
      case Disposition::kSuspendedRunnable:
      case Disposition::kTerminal:
        break;
    }
    last_reached_while_ = disposition_;
    return false;
  }

  // Counts a wake of it as made through `membership`, one of its wait's, where
  // the run is counted.
  void CountWokenThrough(const WaitMembership& membership) const;
  // Keeps, where the run is counted, why each procedure it runs waits on every
  // input throughout: what its definition says, and for one that can be asked
  // what its result rests on, what the run `found` as it began to wait, if
  // anything.
  void CountWhyItWaitsOnEvery(
      std::optional<support::WaitsOnEveryInput> found) const;
  // Counts that the procedure at position `which` of those it runs, in the
  // order it runs them, is asked what its result rests on, where the run is
  // counted.
  void CountAsked(std::size_t which) const;

  // The region of the current slot a wake queues it in; none where a wake runs
  // it at the occurrence.
  [[nodiscard]] auto RegionWokenIn() const noexcept
      -> std::optional<support::Region> {
    return runtime::RegionWokenIn(placement_on_wake_, Regions());
  }

  // Its number among the run's procedures.
  [[nodiscard]] auto ProcedureNumber() const noexcept -> ProcedureId {
    return ProcedureId{procedure_};
  }

  // What its text accesses, read on its object; none where nothing is stated.
  [[nodiscard]] auto Summary() const noexcept -> const abi::AccessSummary* {
    return definition_->process->summary;
  }
  [[nodiscard]] auto Object() const noexcept -> Scope* {
    return scope_;
  }

  // How many places its wait watches, none before it has a wait.
  [[nodiscard]] auto PlacesWatched() const noexcept -> std::size_t {
    return Watched().size();
  }

  // Whether it is stopped at its wait, with nothing having woken it.
  [[nodiscard]] auto IsBlocked() const noexcept -> bool {
    return disposition_ == Disposition::kBlocked;
  }

  // Whether it has ended, after which nothing runs it again.
  [[nodiscard]] auto HasEnded() const noexcept -> bool {
    return disposition_ == Disposition::kTerminal;
  }

  // Whether a change it makes to what it waits on, as it executes, runs it
  // again: a continuous process's does, since the change may follow its
  // reading (LRM 4.9.1), while a procedure's timing control measures afresh
  // from what the change left (LRM 9.4.2). None does before it has a wait.
  [[nodiscard]] auto RunsAgainOnAChangeItMakes() const noexcept -> bool;

  // Asked only while it executes: what its evaluation holds.
  [[nodiscard]] auto State() -> RunningState&;
  [[nodiscard]] auto ProcessIfMade() -> RuntimeProcess*;
  // Its process, made now where it has none, and kept by the run.
  [[nodiscard]] auto Process() -> RuntimeProcess*;

  // The activation of its body its instance keeps, where the body holds a
  // disable target (LRM 9.6.2).
  [[nodiscard]] auto OwnActivation() const -> CancellableActivation*;

  // Its process, made now and handed to whoever is to keep it: an initial
  // procedure of a program is one of the program's roots (LRM 24.3).
  [[nodiscard]] auto MakeProcess() -> std::shared_ptr<RuntimeProcess>;

  // Gives it its wait, once: that of `construct`, with `watched`, which are
  // enrolled telling it and which it holds from here on and ends with its
  // execution.
  void WaitAt(ReactionWait construct, std::span<WaitMembership> watched);

  // Waits from here on as its definition records, still due to run for the
  // first time, so that what it waits for is known before anything runs.
  void WaitBeforeItRuns();

  // Has each of the processes of the source its pass runs run by itself from
  // here on, a reaction of its own on the same object, and ends this one;
  // nothing where it has ended. Where this one is due to run, each of them runs
  // in its place in the queue, in the order its pass runs them; otherwise each
  // waits, since this one ran them all for the last change any of them reads.
  void TakeApart(Runtime& runtime);

  // Nothing of it runs again, the wait it held ends, and what it writes no
  // longer orders the reactions.
  void ReleaseExecution(RuntimeEffects& effects);
  // Blocked, its wait is told it stops listening; runnable, it leaves its
  // queue.
  void StopFromOutside();
  // Stopped runnable, or owed a departure, it is queued; stopped blocked, its
  // wait is asked afresh (LRM 9.7).
  void StartAgain(RuntimeEffects& effects, bool departure_due);
  void TakeOffWhatRunsIt() noexcept;
  // Nothing of a pass outlives it, so only an evaluation holds any.
  [[nodiscard]] auto HeldState() const -> const RunningState*;
  [[nodiscard]] auto Activity() const -> ProcessExecutionState;

 private:
  // Calls its pass or, where the run charges what each procedure takes and it
  // runs several as one, what does the same and tells them apart.
  template <bool kCharges>
  void CallPass();
  // Calls the pass each of the processes it runs as one has by itself, in
  // their order, which does what its own pass does, each charged to its own.
  void CallEachPassCharged();

  // How it takes part in execution, the one authoritative state of it. Its
  // wait, its queue place and its being in force agree with it: only a blocked
  // one is woken, only a runnable one sits in a queue, only an executing one is
  // what runs. Stopped from outside, it keeps which of the first two it was,
  // since starting it again restores that (LRM 9.7).
  enum class Disposition : std::uint8_t {
    kBlocked,
    kRunnable,
    kExecuting,
    kSuspendedBlocked,
    kSuspendedRunnable,
    kTerminal,
  };

  // What few reactions hold: the generator it draws from, made from its seed,
  // until its process is made and holds it, and that process from then on,
  // which the language asks for of few; the program whose initial procedure it
  // is, which keeps it (LRM 24.3); where the source writes it, where a bind
  // directive wrote that apart for each object (LRM 23.11), so its definition
  // states none; and its waits as what may leave some of them, where it may.
  struct Extension {
    explicit Extension(SplitSeed seed) : generator(std::in_place, seed) {
    }

    std::optional<DrawRng> generator;
    RuntimeProcess* process = nullptr;
    ProgramThreads* program = nullptr;
    base::SourceLocation written_at;
    std::unique_ptr<DemandedWaits> demanded_waits;
  };

  // The seed its generator starts from until something only an extension
  // holds is asked for, and the extension, made from that seed, from then on:
  // a lazy cell, as Rust's `LazyCell` holds what it is made from until it is
  // made. A seed and an address share one word, as LLVM's `PointerUnion` holds
  // a `PointerEmbeddedInt` beside a pointer: the seed gives up a bit to say
  // which, set in the low place an aligned address leaves clear.
  class OnDemand {
   public:
    // Holds `made` where it is not none, and `seed` until asked otherwise.
    OnDemand(SplitSeed seed, std::unique_ptr<Extension> made) noexcept
        : word_(
              made != nullptr ? std::bit_cast<std::uintptr_t>(made.release())
                              : (seed.value << 1U) | kHoldsSeed) {
    }
    OnDemand(const OnDemand&) = delete;
    auto operator=(const OnDemand&) -> OnDemand& = delete;
    OnDemand(OnDemand&&) = delete;
    auto operator=(OnDemand&&) -> OnDemand& = delete;
    ~OnDemand() {
      const std::unique_ptr<Extension> made(IfMade());
    }

    // The extension, made now where it was not.
    [[nodiscard]] auto Get() -> Extension& {
      if ((word_ & kHoldsSeed) != 0) {
        word_ = std::bit_cast<std::uintptr_t>(
            std::make_unique<Extension>(SplitSeed{word_ >> 1U}).release());
      }
      return *std::bit_cast<Extension*>(word_);
    }

    // The extension, none where none was made.
    [[nodiscard]] auto IfMade() const noexcept -> Extension* {
      return (word_ & kHoldsSeed) != 0 ? nullptr
                                       : std::bit_cast<Extension*>(word_);
    }

   private:
    static constexpr std::uint64_t kHoldsSeed = 1;
    static_assert(alignof(Extension) > kHoldsSeed);

    std::uint64_t word_;
  };

  // The extension a reaction compiled as `definition` holds from the start,
  // where it is a root of `program` or its definition does not state where
  // `procedure` is written; none otherwise.
  [[nodiscard]] static auto ExtensionAtStart(
      const abi::ReactionDefinition& definition,
      const ProcedureContext& procedure, ProgramThreads* program,
      SplitSeed seed) -> std::unique_ptr<Extension>;

  // Where the source writes it.
  [[nodiscard]] auto WrittenAt() const noexcept -> base::SourceLocation;

  // What a reach that did not wake it, made while it stood as `disposition`,
  // calls for at its next stop: while it executes, the change may have followed
  // its reading, whoever made it (LRM 4.9.1); queued or stopped from outside,
  // it came before the evaluation that reads it. Blocked, it waits there and
  // its wait measures the reach as it comes, and ended, it stops nowhere
  // again, so neither calls for anything.
  [[nodiscard]] static constexpr auto ReachedWhile(Disposition disposition)
      -> ReachSinceWaitBegan {
    switch (disposition) {
      case Disposition::kExecuting:
        return ReachSinceWaitBegan::kWhileExecuting;
      case Disposition::kRunnable:
      case Disposition::kSuspendedBlocked:
      case Disposition::kSuspendedRunnable:
        return ReachSinceWaitBegan::kWhileNotExecuting;
      case Disposition::kBlocked:
      case Disposition::kTerminal:
        return ReachSinceWaitBegan::kNone;
    }
    std::unreachable();
  }

  // Made runnable and placed as its context places what is woken: an event on
  // its wait, a change made while it executed calling for another evaluation,
  // or being started again (LRM 4.9.1, 9.7).
  void Wake(RuntimeEffects& effects);
  // The same where an occurrence reached `membership`, one of its wait's.
  void WakeThrough(RuntimeEffects& effects, const WaitMembership& membership);

  // Keeps how the engine runs it. An evaluation is a call of its pass and
  // nothing else where it has its wait, no process keeps deferred reports for
  // it or has to be held through the evaluation, and its updates are told as
  // each lands rather than once an interval ends. Asked again wherever one of
  // those changes, and wherever it leaves an input or comes back to all.
  void KeepWhatRunsIt();

  // What settling comes to where it waited for every input as its evaluation
  // ended, and where it was away from some, `told_before` changes told when the
  // evaluation began.
  void SettleWaitingForEvery(
      RuntimeEffects& effects, std::uint64_t told_before);
  void SettleWhileAway(RuntimeEffects& effects, std::uint64_t told_before);
  // Settles the same of one whose evaluations are intervals: the interval has
  // ended by then, so what it changed is told, and leaving an input or coming
  // back to it cuts none in two.
  void SettleAfterAnInterval(
      RuntimeEffects& effects, std::uint64_t told_before);
  // Whether the evaluation just over told no change and left it blocked.
  [[nodiscard]] auto ChangedNothingSince(
      const RuntimeEffects& effects, std::uint64_t told_before) const -> bool;

  // Its waits as what may leave some of them, none where it may leave none.
  [[nodiscard]] auto WaitsItMayLeave() const noexcept -> DemandedWaits*;

  // Keeps, where the run is counted, that it waits on every input again and
  // why.
  void CountWaitingAgain(WaitsAgainBecause why) const;

  // Asks its definition what the result rests on, waits for each such input,
  // and leaves each other one that ran it for nothing.
  void WaitForWhatIsDemanded(RuntimeEffects& effects);
  // Asks again after a run that changed nothing while it is away from some
  // input, and waits for every input again where being away does not pay.
  void AskAgainWhereAwayPays(RuntimeEffects& effects);

  // Waits from here on as its definition records.
  void WaitAsRecorded();

  // Where it has not run yet, calls the setup, where it has one, has it wait as
  // its definition records, where that records a wait, and then calls the first
  // pass where the loop runs before it stops; a pass alone otherwise. Answers
  // whether the body returned -- it runs once, or returned before its loop --
  // or what left it.
  auto Evaluate() -> std::expected<bool, Unwound>;

  // Stops at its wait once its evaluation is over, as its body's loop stops
  // at the head: blocked there, or queued again where its wait says a change
  // made while it executed calls for another evaluation (LRM 4.9.1).
  void StopAtItsWait(RuntimeEffects& effects);

  // Its wait begins for `stopping`, as its construct begins one.
  void BeginItsWait(Stopping& stopping) const;

  // Stopped from outside as it stands now, blocked or runnable, keeping which.
  void StopAsItStands();

  // Carries on as its wait placed it: at once, queued to run again, or
  // blocked until an occurrence wakes it.
  void CarryOnAsPlaced(RuntimeEffects& effects, const Stopping& stopping);

  // Its body ran its last statement: its process, where made, settles that
  // way (LRM 9.7), and nothing runs it again.
  void End(RuntimeEffects& effects, bool killed);

  // Left from inside a part, as a body is left (LRM 9.6.2, 9.7): it ends there,
  // and an error that left it is reported once it has, under its procedure.
  void Land(RuntimeEffects& effects, const Unwound& unwound);

  // Ends every membership of its wait, where it has one.
  void EndWait() noexcept;

  // The construct whose wait it stops at, asked only once it has its wait.
  [[nodiscard]] auto Wait() const -> ReactionWait;

  // Whether resuming from its wait is a report flush point (LRM 12.4.2.1,
  // 16.4.2), false before it has one.
  [[nodiscard]] auto ResumesAtFlushPoint() const noexcept -> bool;

  // The dialect of the `always_comb` or `always_latch` whose wait it stops at
  // (LRM 9.2.2.2, 9.2.2.3); none for every other wait, and before it has one.
  [[nodiscard]] auto Dialect() const noexcept
      -> std::optional<support::CombinationalUpdates>;

  // Whether each of its evaluations is an interval whose net change what it
  // reads tells its wait (LRM 9.2.2.2); none is before it has a wait.
  [[nodiscard]] auto EachEvaluationIsAnInterval() const noexcept -> bool;

  // The memberships of its wait, from the first to the one last in its row;
  // none before it has a wait, once it has ended, or where it watches nothing.
  [[nodiscard]] auto Watched() const noexcept -> std::span<WaitMembership>;

  // The evaluation of it going on, none where it does not execute.
  [[nodiscard]] auto Evaluation() const -> ReactionEvaluation*;

  // How far its body has come: its setup not begun; begun, and no wait given
  // it yet; or given the wait of one construct. One byte, as Rust lays out an
  // `Option<Option<ReactionWait>>`, the first two in values no construct takes.
  class BodyProgress {
   public:
    [[nodiscard]] auto SetUp() const noexcept -> bool {
      return value_ != kNotSetUp;
    }
    // The construct whose wait it was given, none before it was.
    [[nodiscard]] auto Wait() const noexcept -> std::optional<ReactionWait> {
      if (value_ >= kSetUpWaitingNowhere) {
        return std::nullopt;
      }
      return static_cast<ReactionWait>(value_);
    }

    void BeginSetup() noexcept {
      value_ = kSetUpWaitingNowhere;
    }
    void WaitAt(ReactionWait construct) noexcept {
      value_ = std::to_underlying(construct);
    }

   private:
    static constexpr std::uint8_t kSetUpWaitingNowhere = 0xfe;
    static constexpr std::uint8_t kNotSetUp = 0xff;
    static_assert(
        std::to_underlying(ReactionWait::kContinuous) < kSetUpWaitingNowhere);

    std::uint8_t value_ = kNotSetUp;
  };

  // Its number among the run's procedures. Every static process is numbered
  // as the run brings it up, before any thread can spawn another, so its
  // number is among the first and fits here.
  std::uint32_t procedure_;
  // Queued to start, as every static process is (LRM Annex P).
  Disposition disposition_ = Disposition::kRunnable;
  // Whether the definition of the instance whose code it evaluates is a
  // program's, which says the region set it runs in (LRM 24.3.1), and where a
  // wake places it, which its kind of process says. Neither changes once it is
  // made and every wake reads both, so they share a byte read in one load.
  support::ScopeExecution runs_in_ : 1;
  WakePlacement placement_on_wake_ : 2;
  // How it stood when a reach of its wait last found it not blocked there
  // since the wait began, and blocked where none has, which calls for nothing
  // as a blocked one's reach does. It is told directly, so the wait never is,
  // and noting this is all such a reach does; what it calls for is worked out
  // once, as it next stops, since reaches outnumber stops. Within one wait it
  // executes, if at all, last before it stops, so the last reach says the
  // most. Nothing has measured a baseline before the first stop, which is as
  // though something had reached it while it was queued.
  Disposition last_reached_while_ = Disposition::kRunnable;
  BodyProgress progress_;
  const abi::ReactionDefinition* definition_;
  // The scope its parts run on, which is the object they are called on.
  Scope* scope_;
  // The first membership of its wait, none before it has one, once it has
  // ended, or where it watches nothing.
  WaitMembership* watched_ = nullptr;
  OnDemand on_demand_;
};

// One stands for every static process whose body stops only at the head of its
// loop, so its size is a cost per process of the whole design; it is held to
// it here, and changing the number is a decision the change states.
static_assert(sizeof(Reaction) == 64);

// A reaction's setup has `reaction` wait from here on as a frame holding the
// wait of the same name would: on `triggers`, as an event control (LRM 9.4.2).
// The triggers are read here and not kept.
void ReactionWaitsOn(void* reaction, std::span<const Trigger> triggers);

// Every reaction of the run and the memberships of each one's wait, each in
// storage that never moves, made a page at a time so that a design of millions
// of them makes no allocation for each. They live for the run, as static
// processes do.
class ReactionTable {
 public:
  ReactionTable() = default;
  ReactionTable(const ReactionTable&) = delete;
  auto operator=(const ReactionTable&) -> ReactionTable& = delete;
  ReactionTable(ReactionTable&&) = delete;
  auto operator=(ReactionTable&&) -> ReactionTable& = delete;
  ~ReactionTable();

  // A reaction made as its constructor makes one from the same.
  auto Add(
      const abi::ReactionDefinition& definition,
      const ProcedureContext& procedure, support::ScopeExecution runs_in,
      ProgramThreads* program, SplitSeed seed) -> Reaction&;

  // `places` memberships for one reaction's wait, unlinked: from the last page
  // where they fit there, or from a page of their own where more than a page
  // holds.
  auto Memberships(std::size_t places) -> std::span<WaitMembership>;

  // Calls `visit` on every reaction, in the order they were added.
  template <typename Visit>
  void ForEach(const Visit& visit) {
    for (std::size_t page = 0; page < pages_.size(); ++page) {
      for (Reaction& reaction : Made(page)) {
        visit(reaction);
      }
    }
  }

 private:
  static constexpr std::size_t kPerPage = 256;
  static constexpr std::size_t kMembershipsPerPage = 256;

  // The reactions page `page` holds: all it has room for, but for the last
  // page, those made in it so far.
  [[nodiscard]] auto Made(std::size_t page) const -> std::span<Reaction>;

  // Declared before the reactions, so the reactions, which end the
  // memberships they were handed, end first. A page is never resized, so a
  // membership never moves.
  std::vector<std::vector<WaitMembership>> membership_pages_;
  // How many memberships of the last page are taken.
  std::size_t memberships_used_ = 0;
  // Storage for `kPerPage` reactions each, a reaction made in place as it is
  // added and ended with the table, as LLVM's `SpecificBumpPtrAllocator` and
  // rustc's `TypedArena` hold objects of one type, so a reaction takes its own
  // size and no more.
  std::vector<Reaction*> pages_;
  // How many reactions the last page holds.
  std::size_t used_ = 0;
};

}  // namespace lyra::runtime
