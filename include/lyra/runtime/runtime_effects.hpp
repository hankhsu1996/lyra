#pragma once

#include <cstdint>
#include <exception>
#include <memory>
#include <span>
#include <string_view>
#include <utility>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/function_ref.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/closure.hpp"
#include "lyra/runtime/coroutine.hpp"
#include "lyra/runtime/deferred_effects.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/owned_call.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/region.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/callable_bounds.hpp"
#include "lyra/support/region.hpp"
#include "lyra/value/format.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/real.hpp"
#include "lyra/value/string.hpp"

namespace lyra::abi {
struct ObjectDefinition;
}  // namespace lyra::abi

namespace lyra::runtime {

class AssertionControl;
class AssertionControls;
class CancellationTarget;
class DiagnosticDispatcher;
class FileTable;
class JobQueues;
class LoopBlocks;
struct IntervalAccumulator;
class CommandLine;
class BoundMembers;
class CarriedDrives;
class InterfacePortConnections;
class EffectStorage;
class NetUpdateStorage;
class VariableCell;
class CoroutineThread;
class ConnectableNet;
class Observable;
class RuntimeProcess;
class Scope;
class Timer;
class ValueDumps;
class VpiCallbacks;
class RandomizeDescriptions;
class RandomizeSettings;
class RegionQueue;
class RuntimeEffects;
enum class RunsApartBecause : std::uint8_t;

// The runtime capability surface reachable from generated code. Every side
// effect an emitted body performs -- I/O, scheduler verbs, time queries,
// deferred check submission, fork spawn -- lands on a method here. The host
// boundary (BindDesign, Run, elaboration walks) is added by the concrete
// Runtime; a caller holding a `RuntimeEffects&` cannot reach it.
//
// Non-polymorphic base: Runtime is the sole concrete implementation and every
// entry resolves at compile time. Inheritance carries the type-level access
// split without a vtable.
class RuntimeEffects {
 public:
  auto Diagnostic() -> DiagnosticDispatcher&;
  auto Files() -> FileTable&;
  // The command line the program was started with (LRM 38.17).
  auto CommandLine() -> runtime::CommandLine&;
  // LRM 21.7: the run's value dump, which the design's `$dump*` tasks act on.
  auto Dumps() -> ValueDumps&;
  // LRM 20.15: the queues the design's `$q_` tasks manage.
  auto JobQueues() -> runtime::JobQueues&;
  // LRM 18.6: how the run's `randomize()` calls draw.
  auto Randomize() -> RandomizeSettings&;
  // What those calls have stated, kept for the calls that state it again.
  auto Descriptions() -> RandomizeDescriptions&;

  // LRM 4.4: place `scheduled` in `region` of the time slot at `when`, to be
  // run when that region runs. Naming the placement is the whole of what a
  // suspending construct tells the engine; nothing here says what it waits for.
  void Schedule(SimTime when, support::Region region, Schedulable* scheduled);
  // The same, where whoever places it has already found `when` to be after
  // now, so the slot is a later one and the time is not read again.
  void ScheduleLater(
      SimTime when, support::Region region, Schedulable* scheduled);
  // The same for a timer, which fires when that region runs.
  void Schedule(SimTime when, support::Region region, Timer& timer);

  // The wait that parked `activation` is satisfied, so it is placed as a woken
  // execution is. Ending the wait belongs to the same step: nothing it was
  // parked on -- the sibling observables of an `@(a or b)`, the event it
  // waited for -- may fire it a second time, and a suspend in the
  // woken-but-not-yet-resumed window then saves a runnable disposition rather
  // than a blocked one.
  void Wake(Activation* activation);

  // `woken`, which runs in `regions`, is placed as `placement` says: runnable
  // in the current slot, in the Active region of that region set -- Reactive
  // for a program's (LRM 4.5, 24.3.1) -- or in its Observed region, where a
  // property is evaluated (LRM 4.4.2.5); or run at the occurrence itself, once
  // the waits it reached have all been asked and before whatever made it
  // occur goes on, where Lyra takes a clocking block's samples (LRM 14.13) and
  // as a covergroup is sampled (LRM 19.3). Both are handed over by whoever
  // wakes it, which holds them, so placing asks nothing of `woken` but in a
  // build counting its run, which asks what procedure it works for.
  void PlaceWoken(
      Schedulable& woken, WakePlacement placement, RegionSet regions);

  // `update`, in no queue, gives what just changed to the names the design's
  // own drives give it to, which is part of the change: it is placed ahead of
  // every process, behind the updates placed before it that have yet to run. So
  // the names are told in the order what they are given changed, as they are
  // where one storage holds them all.
  void PlaceUpdate(Schedulable& update);

  // The queue of what a wake queues in `region`: the current slot's, which
  // lasts the whole run, so it is the same queue whenever it is asked.
  [[nodiscard]] auto WokenQueueIn(support::Region region) -> RegionQueue&;

  // `callbacks` holds callbacks of foreign code an occurrence made due, which
  // run at the occurrence as an execution woken there does (LRM 38.36.1).
  void RunCallbacksAtTheOccurrence(VpiCallbacks& callbacks);

  // Something has happened where the waits enrolled on `enrolled` watch, and
  // reached every one of them whatever it was -- a named event triggered, a
  // process terminated, an object expiring, or a change of the whole of a
  // place where each wait reads all of it and none is told per interval. Each
  // wait asks its awaiter what is parked there now and whether this was an
  // event for it: an event control whose
  // evaluation only reads storage by what its expression is worth now, a wait
  // for a state by whether that state holds, and every other wait by having
  // been reached at all, its process deciding once it runs (LRM 4.5,
  // 9.2.2.2.1, 9.4.2, 15.5.1). Waking only queues and leaves every membership
  // where it is, so each execution is woken as it is found; what is woken to
  // run at the occurrence runs once every membership has been asked, so no
  // code of the design runs while the list is walked.
  void WakeParkedOn(IntrusiveHList<WaitMembership>& enrolled);
  // The same of waits that are some of those one occurrence reaches, which
  // whoever tells it counts.
  void WakeEach(IntrusiveHList<WaitMembership>& enrolled);

  // As for an occurrence reaching the waits of one list, for a write to the
  // part of `place` at `written`, `change` being what the write did to that
  // part: the waits on the part, on each part holding it and on each part
  // inside it are asked, and no other wait of the place is visited.
  // `accumulated` says whether the open interval accumulated the write, in
  // which case a per-interval observer is told only the interval's net change
  // when it ends (LRM 9.2.2.2).
  void WakeParkedOn(
      Observable& place, const PartPath& written, const Change& change,
      bool accumulated);
  // The same of an occurrence no interval accumulated: a net resolving,
  // an event triggered, any write a variable's own write path did not make.
  void WakeParkedOn(
      Observable& place, const PartPath& written, const Change& change);

  // Tells one occurrence that changed several places, by `tell`, which tells
  // each of them as the change of a single place is told. What any of them
  // woke to run at the occurrence runs once every one has been told, so
  // nothing of the design runs between two of them: several names of one net
  // changing at once are one change of it (LRM 10.11, 23.3.3.7).
  void TellOneOccurrence(base::FunctionRef<void()> tell);

  // Asks each wait on `enrolled`, waits on one part of a place that a write
  // changed as they wait for, whether that was an event for it, and runs
  // nothing woken. `accumulated` says whether the open interval accumulated the
  // write, which a per-interval observer is then told of only by the interval's
  // net change when it ends. A reaction told there of a change of what it
  // writes is told once every wait has been asked, since it takes waits off
  // lists and puts others on. Asked inside the extent of telling an occurrence,
  // which the caller holds for every part it tells, or of waits that being
  // reached alone puts in a queue, which runs nothing.
  void TellChange(IntrusiveHList<WaitMembership>& enrolled, bool accumulated);

  // Tells the waits on `enrolled` the net change an interval left
  // there. Each write of it told every other wait as it landed, so only a
  // per-interval observer is told. The procedure making the execution is not
  // parked on its own wait while the interval is open, since it is running,
  // and a change it makes while running is no event for it (LRM 9.4.2).
  void TellIntervalChange(IntrusiveHList<WaitMembership>& enrolled);

  // `accumulator` keeps the originals of the parts of its place the open
  // interval modified, and their net change is told when the interval ends.
  // It leaves the list as the interval ends, so one that ends first is asked
  // nothing.
  void JoinInterval(IntervalAccumulator& accumulator);

  // Ends the open interval: tells the per-interval observers the net
  // change of every part it modified, measured from each part's original, and
  // a new interval begins. Run when an execution ends, and whenever a
  // per-interval observer begins or stops listening -- arming its wait, started
  // again, stopped, or moved to other storage -- so none is told what changed
  // before it listened, nor misses what changed while it did.
  void EndInterval();

  // Whether what runs now is an execution of an `always_comb` or
  // `always_latch` whose updates coalesce, which is an interval.
  [[nodiscard]] auto IntervalOpen() const -> bool;

  // Where the run's deferred effects, and the originals an interval
  // keeps, get their bytes.
  [[nodiscard]] auto StorageForEffects() -> EffectStorage&;

  // Where a net's update keeps what it works on.
  [[nodiscard]] auto StorageForNetUpdates() -> NetUpdateStorage&;

  // The members of scopes that references were bound into, which naming a
  // place through one goes by (LRM 23.3.3).
  [[nodiscard]] auto Bound() -> BoundMembers&;

  // The connecting of the design's interface ports as it resolves (LRM 25.3).
  [[nodiscard]] auto InterfacePorts() -> InterfacePortConnections&;

  // Every scope of the design hierarchy whose class is `cls` or extends it, in
  // the tree's order: what a name reaching a member through a virtual
  // interface of that class can name (LRM 25.9). The hierarchy is complete
  // once the design is built, so this is asked while the design activates or
  // after, and answers the same every time.
  [[nodiscard]] auto ScopesOfClass(const abi::ObjectDefinition* cls)
      -> std::span<Scope* const>;

  // The continuous drives that give a net or a variable the whole of an object
  // of its own type, which the run carries itself (LRM 23.3.3, 10.3).
  [[nodiscard]] auto Carried() -> CarriedDrives&;

  // Something other than the design's drives and combinational logic is about
  // to decide what `place` holds, or to run inside a change of it, as `why`
  // says, so each process writing it runs by itself from here on. Said before
  // it does.
  void AnotherDecides(const Observable& place, RunsApartBecause why);

  // Whether the scope resolving now is a program's, whose continuous
  // assignments update their targets in the reactive region set (LRM 24.3.1),
  // so that a driver attached as it resolves runs there.
  [[nodiscard]] auto ResolvingProgramScope() const -> bool;

  // States that a continuous assignment drives `variable` (LRM 10.3). A
  // variable does not say so itself: the fact is asked only as a procedural
  // continuous assignment comes to cover one (LRM 10.6.2), so it is kept here
  // and a write to a variable costs nothing for it.
  void DriveContinuously(const VariableCell& variable);
  [[nodiscard]] auto DrivenContinuously(const VariableCell& variable) const
      -> bool;

  // LRM 4.4: the deferred effects of `region` in the time slot at `when`, which
  // an effect the library defers is made in and kept by. A deferred effect
  // runs where it is placed and never suspends whoever submitted it.
  [[nodiscard]] auto EffectsAt(SimTime when, support::Region region)
      -> DeferredEffects&;
  template <typename Effect>
  void Submit(SimTime when, support::Region region, Effect&& effect) {
    EffectsAt(when, region).Emplace(std::forward<Effect>(effect));
  }

  // The deferred effects of the regions the program writes an effect into, one
  // entry each: the construct that writes it fixes the region within the
  // writing thread's region set, and the slot is the current one unless the
  // entry takes a delay. The program makes its closure in the storage they
  // hand out and keeps it there, and it runs once, where it lands, unless
  // something withdraws it first. A closure for this slot's NBA region performs
  // the effects of `statements` statements, each an event of the slot (LRM
  // 4.3).
  [[nodiscard]] auto NbaEffects(std::uint64_t statements) -> DeferredEffects*;
  // LRM 9.4.5: a nonblocking effect carrying a delay control schedules its
  // update into the NBA region of its thread's region set -- Re-NBA for a
  // program's -- in the slot that delay names (LRM 4.4.2.4, 4.4.2.8).
  // `duration` is an amount in the scope's time unit, read exactly as a delay
  // control reads one; an integral amount of any type is read through its
  // planes.
  [[nodiscard]] auto NbaEffectsAfter(
      const value::ConstIntegralView& duration, std::int64_t unit_power,
      std::int64_t precision_power) -> DeferredEffects*;
  template <value::IntegralValue T>
  [[nodiscard]] auto NbaEffectsAfter(
      const T& duration, std::int64_t unit_power, std::int64_t precision_power)
      -> DeferredEffects* {
    return NbaEffectsAfter(
        duration.AsWords().View(), unit_power, precision_power);
  }
  [[nodiscard]] auto NbaEffectsAfterReal(
      const value::Real& duration, std::int64_t unit_power,
      std::int64_t precision_power) -> DeferredEffects*;
  // The effects of `region` itself, a position of `support::Region`, in the
  // slot a delay names, whichever region set the writing thread runs in: where
  // a construct places its effect in a region it names itself, as a clocking
  // block keeps in the Active region an input's value that skew behind its
  // signal, for the sample taken at an event there to read (LRM 14.13).
  [[nodiscard]] auto RegionEffectsAfter(
      std::int64_t region, const value::ConstIntegralView& duration,
      std::int64_t unit_power, std::int64_t precision_power)
      -> DeferredEffects*;
  template <value::IntegralValue T>
  [[nodiscard]] auto RegionEffectsAfter(
      std::int64_t region, const T& duration, std::int64_t unit_power,
      std::int64_t precision_power) -> DeferredEffects* {
    return RegionEffectsAfter(
        region, duration.AsWords().View(), unit_power, precision_power);
  }
  [[nodiscard]] auto RegionEffectsAfterReal(
      std::int64_t region, const value::Real& duration, std::int64_t unit_power,
      std::int64_t precision_power) -> DeferredEffects*;
  // The effects run once the pass of the region running now has run
  // everything it held, and before anything that pass placed: where what the
  // pass did is settled as one, as a clocking block puts onto its output's
  // signal only the last value the pass's drives gave it (LRM 14.16.2).
  [[nodiscard]] auto PassEndEffects() -> DeferredEffects*;
  [[nodiscard]] auto PostponedEffects() -> DeferredEffects*;
  // The deferred effects of the Observed and the Reactive region of the
  // current slot, where a construct the standard places in one of them puts
  // its effect: a clocking block's event (LRM 14.10) and an observed deferred
  // assertion's report (LRM 16.4.1) in Observed, a subroutine call attached to
  // a sequence's match in Reactive (LRM 16.11).
  [[nodiscard]] auto ObservedEffects() -> DeferredEffects*;
  [[nodiscard]] auto ReactiveEffects() -> DeferredEffects*;
  // The effects run in the Observed region of the next time slot the run has,
  // whenever that is, once the clocks ticking there have been told: where a
  // sampled value first shows what changed in the current slot (LRM 16.5.1), as
  // an asynchronous abort reads its condition (LRM 16.12.14).
  [[nodiscard]] auto NextObservedEffects() -> DeferredEffects*;
  // LRM 12.4.2.1: the effects a violation report made now is made in and
  // matures in -- the Observed region's of the current slot, or, once the slot
  // has reached its Postponed region, after which no earlier region runs again,
  // the Postponed region's. The slot has no Observed region left and its
  // active set can glitch no more, so maturing where it was made reports what
  // the Observed region would have, at the same time.
  [[nodiscard]] auto ViolationReportEffects() -> DeferredEffects*;
  // Keeps the violation report made at `made` in `matures_in`, those effects,
  // where it matures unless the process that raised it reaches a flush point,
  // or `control` is killed, first (LRM 20.11).
  void KeepViolationReport(
      void* made, DeferredEffects& matures_in, const AssertionControl& control);
  // LRM 16.14.6: a procedural concurrent assertion's pending instance, made at
  // `made` in `observed`, the Observed region's effects, matures there unless
  // one of the sources that can
  // flush it -- the executing process's pass, the assertion's own label block
  // or the process's outermost scope disabled (LRM 16.14.6.2, 16.14.6.4), or a
  // Kill of `control` (LRM 20.11) -- moved first.
  void KeepPendingInstance(
      void* made, DeferredEffects& observed, const AssertionControl& control);
  // LRM 16.4: a deferred immediate assertion's action is queued where the
  // statement is reached and acts later only if every source that could
  // withdraw it still stands -- the executing process's pass, the disable
  // targets that can name the assertion or flush its queue (16.4.2, 16.4.4),
  // and the assertion's own control, which a Kill withdraws it through (LRM
  // 20.11). An observed (`#0`) report matures in the Observed region and acts
  // in Reactive; a final one matures and acts in Postponed. Maturing discards
  // what it validated, which is why a matured report can no longer be
  // withdrawn (16.4.1). The action is a subroutine call, which can be a task
  // (16.4), so `body` is what it runs as, built where the statement is with
  // the arguments it was handed there. An observed one reached once the slot
  // is in its Postponed region has no Observed or Reactive region left to
  // mature and act in, and running its action in Postponed would run code that
  // may write what the region forbids writing (LRM 4.4.2.9), so it is the
  // design's error, at the statement `control` is the control of.
  void SubmitDeferredObserved(
      Coroutine<void> body, const AssertionControl& control);
  void SubmitDeferredFinal(
      Coroutine<void> body, const AssertionControl& control);
  // The same for an action that cannot stop, made at `made` in the effects of
  // the region it matures in, `matures_in`, and called to its end once it is
  // due, so it needs no frame of its own.
  void KeepDeferredObserved(
      void* made, DeferredEffects& matures_in, const AssertionControl& control);
  void KeepDeferredFinal(
      void* made, DeferredEffects& matures_in, const AssertionControl& control);

  // LRM 20.11: every control the design registered, which a task selects
  // from.
  [[nodiscard]] auto AssertionControlsOfTheRun() -> AssertionControls&;
  // LRM 20.11: an assertion control task, its `control_type`,
  // `assertion_type`, `directive_type` and `levels` as the arguments evaluated
  // to, applied to what it names -- nothing, which is the whole design; an
  // instance or a generate block, `levels` from it down; or a block or a task,
  // an assertion's label among the blocks. A call naming several applies once
  // for each, which is the same as once for all, since applying any control
  // twice leaves a statement as applying it once does. A control type Table
  // 20-5 does not give selects nothing, and the call is ignored with a
  // warning placed at `at`, where the task was written, as a dump task's
  // argument it cannot use is.
  void AssertControlOfDesign(
      std::int64_t control_type, std::int64_t types, std::int64_t directives,
      std::int64_t levels, base::SourceLocation at);
  void AssertControlOfScope(
      Scope* scope, std::int64_t control_type, std::int64_t types,
      std::int64_t directives, std::int64_t levels, base::SourceLocation at);
  void AssertControlOfBlock(
      const CancellationTarget* block, std::int64_t control_type,
      std::int64_t types, std::int64_t directives, base::SourceLocation at);
  void AssertControlOfLoop(
      const LoopBlocks* blocks, std::int64_t control_type, std::int64_t types,
      std::int64_t directives, std::int64_t levels, base::SourceLocation at);

  // LRM 16.14.5: a concurrent assertion's attempts outlive the tick that
  // started them, so an attempt can still be in flight when the run ends. What
  // it comes to then is what the finished trace says of it rather than anything
  // a tick settles (Annex F.5.3.1), and the run's own tail is what supplies it
  // -- ahead of the design's `final` procedures, which read what the statements
  // it runs wrote. Holds `settle`, which answers the attempts one assertion has
  // in flight, until then.
  void SubmitAtTraceEnd(OwnedCall settle);

  // A net declared while the design is built, whose connections and drivers
  // the design states as it resolves (LRM 23.3.3.7, 10.11). It is told once
  // every one of them has been stated.
  void RegisterNet(ConnectableNet& net);

  // LRM 20.2: a simulation control task ends the run, and its finish number
  // selects what the tool prints about it (Table 20-1). `task` is the one the
  // design called, which is the whole of what a run nothing can resume has to
  // tell `$stop` and `$finish` apart by.
  void EndRun(std::string_view task, std::int64_t finish_number);
  // Adopts `coroutine` as a spawned child of the executing process's
  // lineage (LRM 9.5), schedules it, and answers the process it now is.
  auto Spawn(Coroutine<void> coroutine) -> std::shared_ptr<RuntimeProcess>;

  // Takes `coroutine` on as an execution of no lineage and runs it up to its
  // first wait: what a statement leaves going that the standard makes no
  // process of, so nothing that names processes finds it (LRM 9.6.1, 9.6.3).
  void RunDetached(Coroutine<void> coroutine);

  // The same for an execution that observes what it waits for: each time it
  // is woken it runs inside the occurrence that woke it, as though the
  // execution that made it occur had called it -- a covergroup sampled on its
  // clocking event (LRM 19.3).
  void RunObserving(Coroutine<void> coroutine);

  // Has `update`, which the statement running now makes, land in the NBA region
  // of the time slot `due` ends in, in the turn the statement runs in: a
  // control says when an update is due and nothing of its order, so of the
  // updates landing together an earlier statement's lands first, whichever came
  // due first (LRM 4.6, 9.4.5, 10.4.2). `due` waits out the control the
  // statement executes, as an execution of no lineage, since the standard makes
  // no process of the update (LRM 9.6.1, 9.6.3).
  void SubmitNbaOnceDue(
      Coroutine<void> due, OwnedClosure<support::EffectSignature> update);

  // Holds `closure` until the simulation has ended, and runs it after the final
  // procedures (LRM 9.2.3): what writes the coverage database (LRM 19.9).
  void SubmitAtRunEnd(OwnedClosure<support::EffectSignature> closure);

  // The process of the thread running now, whose object is made here where it
  // has none yet, since the language asked for it: what `process::self()`
  // names, what a fork is a child of, what a deferred report is withdrawn with
  // (LRM 9.7, 9.5, 12.4.2.1). Null where code runs on no thread.
  [[nodiscard]] auto RunningProcess() -> RuntimeProcess*;
  // The same where its object has been made, and null where it has not: a
  // process nobody can name yet has no termination due, no descendants and is
  // no process a handle names, so a question of that kind makes none.
  [[nodiscard]] auto RunningProcessIfMade() -> RuntimeProcess*;
  // The thread of frames running now, which is what calls a task, makes a
  // foreign call that may stop, calls the final procedures, waits for its
  // forks, or builds a wait its frame holds (LRM 9.5, 35.5, 9.2.3, 9.6.1): only
  // a body that can stop does those, and such a body always runs as frames.
  [[nodiscard]] auto RunningThread() -> CoroutineThread&;

  // What is running: a thread of frames, a reaction's evaluation, or code on
  // no thread; none where nothing is.
  [[nodiscard]] auto RunningExecution() -> Runner*;
  [[nodiscard]] auto RunningExecution() const -> const Runner*;

  // What is running: the generator a randomization system call draws from (LRM
  // 18.13, 18.14) and the scope chain a DPI-C foreign call reports through (LRM
  // 35.5.3). A thread installs its own, a reaction one in force for each
  // evaluation, and so does code that runs on no thread: a static
  // initialization, and a deferred body that evaluates what the source wrote,
  // which enters the context it took where it was made. A call reaching this
  // with neither running is a defect of the tool.
  [[nodiscard]] auto Running() -> RunningState&;
  // Nullable form of `Running()`, for a query that can arrive from foreign code
  // while nothing of the design is executing -- `svGetScope` outside an
  // imported subroutine (LRM 35.5.3) reports a null scope rather than faulting.
  [[nodiscard]] auto TryRunning() -> RunningState*;

  // The seed of the run, which every container's initialization generator
  // starts from (LRM 18.14.1).
  [[nodiscard]] auto Seed() const -> RunSeed;

  // The seed every `$random` called with no seed advances (LRM 20.14.1).
  [[nodiscard]] auto UnseededRandomSeed() -> std::int32_t&;

  // A fatal report Lyra writes for the design, placed where the operation being
  // carried out was written, followed by the end of the run (LRM 20.10). It is
  // the composition a `$fatal` makes, minus the departure -- for a condition
  // found where nothing may leave by unwinding, which is any frame reached from
  // foreign code. The second is that of a condition of the run's own.
  void ReportDesignFailure(const base::DiagMessage& message);
  void ReportDesignFailure(
      base::NoSourceLocation no_location, const base::DiagMessage& message);

  [[nodiscard]] auto Now() const -> SimTime;
  // Whether the simulation's time-zero cycle has begun, which it does once
  // every initializer has run and every scope has activated (LRM 10.5,
  // 38.36.3).
  [[nodiscard]] auto SimulationStarted() const noexcept -> bool;
  [[nodiscard]] auto GlobalPrecisionPower() const -> std::int8_t;
  // `steps` of 10^`unit_power` seconds in a scope whose precision is
  // 10^`precision_power`, as ticks of the global time precision (LRM 3.14).
  [[nodiscard]] auto TicksOf(
      SimDuration steps, std::int8_t unit_power,
      std::int8_t precision_power) const -> SimDuration;

  // LRM 20.4.3: the design-wide `$timeformat` state.
  [[nodiscard]] auto TimeFormat() const -> const value::TimeFormat&;
  void SetTimeFormat(
      std::int64_t units_power, std::int64_t precision,
      const value::String& suffix, std::int64_t min_width);
  void ResetTimeFormat();

  // How many times a change of some storage was told to what waits on it, so
  // that whoever ran something between two readings that agree knows it changed
  // nothing anything waits on.
  [[nodiscard]] auto ChangesTold() const noexcept -> std::uint64_t {
    return changes_told_;
  }
  void CountChangeTold() noexcept {
    ++changes_told_;
  }

  RuntimeEffects(const RuntimeEffects&) = delete;
  auto operator=(const RuntimeEffects&) -> RuntimeEffects& = delete;
  RuntimeEffects(RuntimeEffects&&) = delete;
  auto operator=(RuntimeEffects&&) -> RuntimeEffects& = delete;

 protected:
  RuntimeEffects() = default;
  ~RuntimeEffects() = default;

 private:
  std::uint64_t changes_told_ = 0;

  void StartDetached(
      Coroutine<void> coroutine, const ExecutionContext& context);
  // Runs what occurrences woke to run at them, once no occurrence is still
  // being told to the waits it reaches. Asked after every occurrence told, and
  // nearly always finding nothing, so the run itself is a call of its own.
  void RunWokenAtTheOccurrence();
  void RunEachWokenAtTheOccurrence();
  // Holds `woken` to run at the occurrence that woke it. Few executions are
  // placed so, so it is kept apart from the placement every wake makes, which
  // then pays nothing for it.
  [[gnu::cold]] [[gnu::noinline]] void RunExecutionAtTheOccurrence(
      Schedulable& woken);
  // Tells `first`, a wait on `enrolled`, and every wait after it that an
  // occurrence reached it, whatever the occurrence was: from the first wait
  // being reached alone does not settle by placing something in a queue -- an
  // awaiter, a qualifier, a process woken at the occurrence. Kept out of the
  // walk that settles the rest, which then calls nothing.
  [[gnu::noinline]] void TellFrom(
      IntrusiveHList<WaitMembership>& enrolled, WaitMembership& first);
};

// Reports a run-time error that left a body or a time-zero phase, and asks the
// run to end. A design's error is the fatal report LRM 20.10 asks a tool to
// make for it and ends the simulation as `$fatal` does, so every `final`
// procedure still runs (LRM 9.2.3); a limit of the tool, or a failure of the
// tool itself, reaches no end the language defines and ends the run without
// them.
void ReportRaisedError(
    RuntimeEffects& effects, const std::exception_ptr& raised);

// LRM 13.4.4: a function may schedule what cannot become active until it has
// returned -- a nonblocking assignment or event trigger, a fork-join_none --
// only where the thread calling it was created by an initial or always
// procedure, or a fork of one, and it is the design's error otherwise. Asked
// where such a statement runs during a function call, which is known where the
// statement is written; the running thread is what only the run knows.
void RequireCallerMayScheduleAfterReturn(
    RuntimeEffects& effects, base::SourceLocation at);

// What work handed over to run where no thread runs it takes where it is made:
// the context an execution of no lineage started here would run in, and a
// generator what is running hands over to it (LRM 18.14). A deferred body that
// evaluates what the source wrote -- a `$strobe`'s arguments (LRM 21.2.2), a
// concurrent assertion's tick (LRM 16.5), a clocking block's sample of an
// input skewed by a delay (LRM 14.13) and the settling of its output at the end
// of a pass (LRM 14.16.2), a covergroup sampled under `strobe` (LRM 19.7), what
// starts a concurrent assertion's action (LRM 16.14.1) -- runs in it on no
// thread once its region runs it, and a deferred assertion's action is started
// from it as an execution of no lineage (LRM 16.4).
[[nodiscard]] auto TakeNoThreadContext(RuntimeEffects& effects)
    -> NoThreadContext;

// How many scopes of the design hierarchy are of the class `cls` or extend it,
// and the one at `position` among them, in the tree's order (LRM 25.9).
[[nodiscard]] auto ScopesOfClassCount(
    RuntimeEffects& runtime, const abi::ObjectDefinition* cls) -> std::int64_t;
[[nodiscard]] auto ScopeOfClassAt(
    RuntimeEffects& runtime, const abi::ObjectDefinition* cls,
    std::int64_t position) -> Scope*;

// Whether the scope holding `instance` is to connect its interface port at
// `port`, among the members its class published, now (LRM 25.3).
[[nodiscard]] auto ClaimPortConnection(
    RuntimeEffects& runtime, const Scope* instance, std::int64_t port) -> bool;

// The `RuntimeEffects` view of the Runtime attached to this thread. Reached
// without a receiver, so every body kind -- module process, class method,
// package function, class static method -- takes one uniform runtime-access
// path.
//
// Lifetime is Runtime attachment: valid for the full lifetime of the owning
// Runtime on this thread, including elaboration phases, scheduler-dispatch
// windows, and any span in which the Runtime exists but no generated code is
// currently executing. Throws when read on a thread with no attached Runtime
// so a stray access surfaces as a located error rather than reading a stale
// handle.
[[nodiscard]] auto CurrentRuntime() -> RuntimeEffects&;

// The procedure an effect made now is made for: the one running on the runtime
// attached to this thread, or none with no runtime attached.
[[nodiscard]] auto ProcedureMakingEffects() -> ProcedureRef;

// An object that waits reached through a weak reference has expired (LRM
// 8.30.1): the waits on `expiry` move to the runtime attached to this thread,
// which tells them once the execution running now has handed control back, so
// nothing of the design runs while the object is being destroyed. With no
// runtime attached nothing waits, and the list is left to end with its object.
void HandOverExpiry(IntrusiveHList<WaitMembership>& expiry) noexcept;

// RAII publication of a `RuntimeEffects` view as the current thread's ambient
// runtime. Save-and-restore of any previously-published handle, so a nested
// construction (a test spawning a second Runtime while the first is still
// torn down) leaves the outer handle in place until the outer's own guard
// destructs.
class CurrentRuntimeGuard {
 public:
  explicit CurrentRuntimeGuard(RuntimeEffects& effects);
  ~CurrentRuntimeGuard();

  CurrentRuntimeGuard(const CurrentRuntimeGuard&) = delete;
  auto operator=(const CurrentRuntimeGuard&) -> CurrentRuntimeGuard& = delete;
  CurrentRuntimeGuard(CurrentRuntimeGuard&&) = delete;
  auto operator=(CurrentRuntimeGuard&&) -> CurrentRuntimeGuard& = delete;

 private:
  RuntimeEffects* previous_;
};

}  // namespace lyra::runtime
