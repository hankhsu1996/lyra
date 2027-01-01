#pragma once

#include <algorithm>
#include <array>
#include <atomic>
#include <bit>
#include <cstddef>
#include <cstdint>
#include <deque>
#include <limits>
#include <map>
#include <memory>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/function_ref.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/access_report.hpp"
#include "lyra/runtime/assertion_control.hpp"
#include "lyra/runtime/bound_members.hpp"
#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/carried_drives.hpp"
#include "lyra/runtime/clocked_processes.hpp"
#include "lyra/runtime/closure.hpp"
#include "lyra/runtime/command_line.hpp"
#include "lyra/runtime/coroutine.hpp"
#include "lyra/runtime/demanded_waits.hpp"
#include "lyra/runtime/diagnostic.hpp"
#include "lyra/runtime/effect_storage.hpp"
#include "lyra/runtime/event_queue.hpp"
#include "lyra/runtime/file_table.hpp"
#include "lyra/runtime/interface_port_connections.hpp"
#include "lyra/runtime/interval_accumulator.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/job_queue.hpp"
#include "lyra/runtime/joined_reactions.hpp"
#include "lyra/runtime/mem_file.hpp"
#include "lyra/runtime/net_update_storage.hpp"
#include "lyra/runtime/observable.hpp"
#include "lyra/runtime/owned_call.hpp"
#include "lyra/runtime/owned_processes.hpp"
#include "lyra/runtime/program_threads.hpp"
#include "lyra/runtime/randomization.hpp"
#include "lyra/runtime/reaction.hpp"
#include "lyra/runtime/reaction_order.hpp"
#include "lyra/runtime/region.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/run_optimizations.hpp"
#include "lyra/runtime/run_options.hpp"
#include "lyra/runtime/run_queue.hpp"
#include "lyra/runtime/run_time_class.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/sim_time.hpp"
#include "lyra/runtime/time_slot.hpp"
#include "lyra/runtime/value_dumps.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/callable_bounds.hpp"
#include "lyra/support/region.hpp"
#include "lyra/support/scope_execution.hpp"
#include "lyra/support/start_kind.hpp"
#include "lyra/value/format.hpp"

namespace lyra::abi {
struct ObjectDefinition;
struct ProcedureDescription;
struct ProcessDefinition;
struct ReactionDefinition;
struct ScopeDeclarations;
}  // namespace lyra::abi

namespace lyra::runtime {

class Design;
class NameLookup;
class Observable;
class RandomizeDescriptions;
class RuntimeProcess;
class Scope;
class SignalWatcher;
class VpiCallbacks;

struct RuntimeOptions {
  // The command line the program was started with, its own name first.
  std::vector<std::string> command_line;
};

// The turn a kind of process starts in at time zero. The kinds start in turn,
// each turn once the one before it has run to its first waits. The standard
// leaves the order of one slot's processes open (LRM 4.7), and this is the one
// a design can lean on either way:
//
// - An `always` procedure that starts by waiting for a change is waiting
//   before a continuous driver first evaluates, so the first value a driver
//   gives a name is a change the procedure sees (LRM 4.9.1). A register whose
//   only reset is tied to a constant is reset by that change.
// - Every `initial` procedure, and every other `always` procedure, starts once
//   the drivers have evaluated, so it reads what a constant drives and not the
//   value the name held before. There is no implied order between the two
//   kinds (LRM 9.2), so they share a turn and start in the order they were
//   registered, as a SystemC kernel runs every process not marked to wait on
//   its sensitivity in the order it was made.
// - An `always_comb` or `always_latch` is triggered after all initial and
//   always procedures have been started (LRM 9.2.2.2).
// - An execution of the scope that is no procedure and is woken by what it
//   waits for -- inside each occurrence, or into the Observed region -- starts
//   in the turn of the procedures waiting for a change, so it is waiting, as
//   they are, before anything it waits for can occur.
constexpr auto TurnOf(support::StartKind kind) -> std::size_t {
  switch (kind) {
    case support::StartKind::kAlwaysWaitingFirst:
    case support::StartKind::kObserver:
    case support::StartKind::kClockingEventEvaluator:
      return 0;
    case support::StartKind::kContinuousDriver:
      return 1;
    case support::StartKind::kInitialProcedure:
    case support::StartKind::kAlwaysExecutingFirst:
      return 2;
    case support::StartKind::kTriggeredProcedure:
      return 3;
  }
  throw InternalError("TurnOf: a kind of starting process has no turn");
}

inline constexpr std::size_t kStartTurnCount =
    TurnOf(support::StartKind::kTriggeredProcedure) + 1;

// A final procedure bound to the instance it runs for: the call, and what it
// runs in, which the thread calling it takes on for the length of the call (LRM
// 9.2.3).
struct RegisteredFinal {
  ExecutionContext context;
  OwnedCall call;
};

// What is owed because the simulation is over: the call, and the procedure that
// asked for it, which what the call reports names, no process running then.
struct OwedAtRunEnd {
  ProcedureRef procedure;
  OwnedCall call;
};

// The concrete simulation runtime. Owns every mutable piece of simulator
// state -- time, region queues, execution ambient, the file table, the attached
// design, the executions no process started -- and drives the resolve walk and
// the run.
// Generated code sees only the `RuntimeEffects` view; the host boundary here
// (BindDesign, Run) is not visible through that view.
class Runtime final : public RuntimeEffects {
 public:
  Runtime();
  explicit Runtime(RuntimeOptions options);

  Runtime(const Runtime&) = delete;
  auto operator=(const Runtime&) -> Runtime& = delete;
  Runtime(Runtime&&) = delete;
  auto operator=(Runtime&&) -> Runtime& = delete;
  ~Runtime();

  // Takes ownership of the elaborated `design` and resolves every scope's
  // cross-instance references, which is the last of elaboration (LRM 3.12).
  // Initializing state and creating processes are simulation activity at time
  // zero, so they belong to the run rather than to binding.
  void BindDesign(std::unique_ptr<Design> design);
  // Ends the design's resolution: every connection and every driver it states
  // has been stated, so what each declared net reaches is laid out for the run
  // to read, and every type of instances the design loaded is linked against
  // the others. Binding a design ends it once every scope has resolved; code
  // that builds nets with no design to bind ends it itself.
  void EndResolution();
  // The `$root` of the bound design. What a foreign call resolves a scope name
  // against is the design, so the boundary that stands the run up reads it from
  // here rather than from whoever happened to allocate the tree.
  [[nodiscard]] auto DesignRoot() -> Scope&;
  // The packages and compilation units' scopes the bound design brought up,
  // each one object of its own beside the instance tree (LRM 37.10), in the
  // order their storage was installed.
  [[nodiscard]] auto Namespaces() const
      -> std::span<const abi::ScopeDeclarations* const>;
  void RegisterNamespace(const abi::ScopeDeclarations& scope_declarations);
  // Where a name from outside the design is looked up among what its classes
  // and namespaces declare, made at the first name once the design is bound.
  [[nodiscard]] auto Names() -> NameLookup&;
  auto Run() -> int;

  // The simulation reached its end -- the design asked (LRM 20.2), or a
  // run-time error of its own ended it the way `$fatal` does (LRM 20.10) -- so
  // the run walks the whole of what it owes.
  void RequestSimulationEnd();

  // A run-time error of the design: the fatal report LRM 20.10 asks a tool to
  // make for it, placed at `at`, where the operation that failed was written,
  // at the procedure where that is no place, and the implicit `$finish` that
  // follows one.
  void ReportDesignError(
      base::SourceLocation at, const base::DiagMessage& message);

  // A limit of the tool met while the design runs: what the standard would
  // carry on, this simulator cannot. It is reported as a design's error is,
  // since the reader's next step is in the design or a request for support,
  // and it ends the run without the design's own ending, since the simulation
  // reached no end the language defines (LRM 9.2.3).
  void ReportToolLimit(
      base::SourceLocation at, const base::DiagMessage& message);

  // A defect of the tool met while the design runs. It is placed as a design's
  // error is, so whoever meets one can reduce it to a case, asks to be
  // reported, and ends the run without the design's own ending.
  void ReportInternalError(base::SourceLocation at, std::string_view invariant);

  // LRM 20.2, Table 20-1: what a simulation control task prints, chosen by its
  // finish number, where `task` names the one that was called.
  void ReportSimulationControl(std::string_view task, int finish_number);

  // Keeps `process`, which no process started: a procedure, or an execution of
  // no lineage. It is kept until it ends, and what it started and is still
  // alive once it is gone is kept from then on.
  // Public because the free registration functions live outside this class.
  void AdoptProcess(std::shared_ptr<RuntimeProcess> process);

  // Keeps where the hints the summary in `definition` gives of `process`, a
  // static process run as a coroutine on `object` and just made, are read,
  // where something the run does has a use for them: what it writes, which
  // orders the reactions its writes as it runs reach after it, and names what
  // its writes wake once a time slot is given up. A reaction's are read off
  // its kind. Public because the free registration functions live outside this
  // class.
  void TakeHints(
      const abi::ProcessDefinition& definition, void* object,
      const std::shared_ptr<RuntimeProcess>& process);

  // What the reactions watch or which of them run changed: a reaction was given
  // its wait, whose places a write may reach, or a reaction ended, so the order
  // ranks them afresh.
  void MarkReactionOrderStale() noexcept;

  // Runs an assertion's pass or fail statement as an execution of no lineage
  // (LRM 16.4, 16.14.1), here and to its first stop, and keeps it until it
  // ends. It runs at once rather than being queued: its caller is the region
  // the statement is due in, where nothing runs ahead of it, or the end of the
  // run, where nothing queued would run at all. Public because the entries
  // that start an assertion's actions live outside this class.
  void StartAction(
      const ExecutionContext& context, Coroutine<void> coroutine, DrawRng rng);
  // The same for a statement that cannot stop, called here to its end as an
  // execution of no lineage whose process is made only where the language asks
  // for it, so it needs no frame of its own. Nothing suspends it, so it may be
  // called inside whatever runs, as a final procedure reaching a final
  // deferred assertion does, and gives what runs its place back as it returns.
  void CallAction(
      const ExecutionContext& context, base::FunctionRef<void()> body,
      DrawRng rng);

  // LRM 9.2.3: a `final` procedure is called at the end of simulation, after
  // the last slot, in the order the procedures registered.
  void RegisterFinal(RegisteredFinal registered);

  // A process that starts at time zero waits for the turn its kind has, in the
  // region set it runs in: the design's, or a program's (LRM 24.3.1).
  void QueueStart(support::StartKind kind, Schedulable* top);

  // Keeps a static process whose body stops only at the head of its loop for
  // the run (LRM 4.9.1, Annex P), as `ReactionTable::Add` makes one, so the
  // reactions are ranked again by what it writes. Public because the free
  // registration functions live outside this class.
  auto AdoptReaction(
      const abi::ReactionDefinition& definition,
      const ProcedureContext& procedure, support::ScopeExecution runs_in,
      ProgramThreads* program, SplitSeed seed) -> Reaction&;

  // Keeps and queues to start what `joined` compiles, several processes
  // `procedure` gives the scope and the place of, and the last number made:
  // one reaction running them all where it alone decides what they write, and
  // otherwise one for each. Either way each of them has a number, right after
  // that one. Public for the same reason.
  void RegisterJoined(
      const abi::ReactionDefinition& joined, ProcedureContext procedure,
      support::ScopeExecution runs_in, SplitSeed seed);

  // `places` memberships for the wait a reaction is given, which last the run.
  // Public because what gives one its wait lives outside this class.
  auto ReactionMemberships(std::size_t places) -> std::span<WaitMembership> {
    return reactions_.Memberships(places);
  }

  // The processes that wait together for an edge of a clock.
  [[nodiscard]] auto Clocked() -> ClockedProcesses& {
    return clocked_;
  }

  // The waits of each reaction away from some input its result does not rest
  // on.
  [[nodiscard]] auto AwayFromInputs() -> IntrusiveList<DemandedWaits>& {
    return away_from_inputs_;
  }
  // Has each of them wait for every input again: asked before the places each
  // reaction waits on are read off its waits, where one it left is not found.
  void WaitForEveryInput();
  // How many changes the design had told as its active region was last empty,
  // by when everything queued there had run (LRM 4.5).
  [[nodiscard]] auto ActiveRegionLastEmpty() const noexcept -> std::uint64_t {
    return active_region_last_empty_;
  }

  // Runs `scheduled` as one execution of its region, with nothing running
  // around it, and ends the execution. A pass alone leaves itself published as
  // what runs, since the next execution publishes its own, and is named by
  // `evaluating` while it runs; what unwinds out of it leaves this too, to a
  // handler standing around every execution of a stretch, which lands it with
  // `LandEvaluation` and goes on past it. `kCharges` says whether the run
  // charges what each procedure takes.
  template <bool kCharges>
  void RunExecution(Schedulable& scheduled, Reaction*& evaluating);
  void LandEvaluation(Reaction*& evaluating, const Unwound& unwound);
  // Counts `updates` updates scheduled against the slot's events, up to where
  // each execution is checked and no further: what one execution schedules is
  // finite, however much, so it alone never has the slot given up. A write pays
  // for this, so it is a subtraction with no branch.
  void CountUpdates(std::uint64_t updates) noexcept {
    events_before_checking_ -= std::min(updates, events_before_checking_ - 1);
  }
  // Counts the processes one execution ran, each as the execution itself is
  // counted.
  void CountProcesses(std::uint64_t ran) noexcept {
    const std::uint64_t before = std::min(ran, events_before_checking_ - 1);
    events_before_checking_ -= before;
    events_left_once_checked_ -=
        std::min(ran - before, events_left_once_checked_);
  }
  // Whether a process may run after what is running now, and a later slot after
  // this one: neither does once the run has been asked to end, as it has by the
  // time it is over.
  [[nodiscard]] auto TimeMovesOn() const -> bool {
    return std::holds_alternative<Running>(state_);
  }

  // Has the region running now run every effect of `effects` next, ahead of
  // what it still holds. Asked only by an effect of that region.
  void RunNext(DeferredEffects& effects) {
    pass_.effects.RunNext(effects);
  }
  // The effects `region` holds in the slot running now, for what moves them as
  // a whole and schedules none.
  [[nodiscard]] auto EffectsHeldNow(support::Region region)
      -> DeferredEffects& {
    return event_queue_.Current()[region].EffectsToKeep();
  }

  // The evaluation of `reaction` going on, none where it does not execute.
  [[nodiscard]] auto EvaluationOf(const Reaction& reaction) const noexcept
      -> ReactionEvaluation* {
    return innermost_evaluation_ != nullptr
               ? innermost_evaluation_->Of(reaction)
               : nullptr;
  }

  // The threads of the program instance `program`.
  [[nodiscard]] auto ProgramOf(const Scope& program) -> ProgramThreads&;

  // A program's initial procedures have all ended. Once that holds of every
  // program while the simulation runs, it ends, by the implicit `$finish` LRM
  // 24.3 makes.
  void ProgramEnded();

  // Takes code that runs on no thread on as what is running. A static
  // initialization runs in `context`, and `seeds`, the initialization RNG of
  // the instance or package it belongs to, hands it its generator and seeds the
  // objects it makes (LRM 18.14.1); a deferred body that evaluates what the
  // source wrote runs in the context it took where it was made, until the
  // effect running it has returned, however it returns, so nothing in the body
  // gives it back. Public because the entries generated code reaches live
  // outside this class.
  void EnterStaticInit(
      const ExecutionContext& context, InitializationRng& seeds);
  void EnterNoThread(const NoThreadContext& taken);
  // Gives back the code running on no thread that entered last.
  void LeaveNoThread();

  // What the code running runs in.
  [[nodiscard]] auto RunningContext() const -> ExecutionContext;
  // The region set alone, which every nonblocking assignment asks.
  [[nodiscard]] auto RunningRegions() const -> RegionSet;

  // Where the run stands, which decides where work made now can still run:
  // before the regions have begun, it starts with the processes; the Pre-Active
  // region runs once as a slot begins and not again (LRM 4.5); once the slot
  // has reached its Postponed region no earlier region of the slot runs again
  // (LRM 4.4.2.9, 4.5); and once the simulation is over no region runs at all
  // (LRM 9.2.3).
  enum class Phase : std::uint8_t {
    kBringingUp,
    kInPreActive,
    kRunningRegions,
    kInPostponed,
    kOver,
  };
  [[nodiscard]] auto CurrentPhase() const -> Phase {
    return phase_;
  }

  // Whether work placed in `region` of the slot at `at` is placed where the run
  // still goes (LRM 4.4, Table 4-1): a later slot, where one runs at all, which
  // none does once the run has been asked to end; the slot under way, where
  // that region still comes after what is running now. This is the one answer
  // every placement asks; placing work is no promise it runs, since the run may
  // still be ended before it is reached.
  [[nodiscard]] auto CanSchedule(SimTime at, support::Region region) const
      -> bool;

  // Whether storage may be written now: not once the slot has reached its
  // read-only Postponed region (LRM 4.4.2.9, 4.4.3.10), nor in a slot given up
  // on, which runs nothing a write could wake.
  [[nodiscard]] auto MayWriteNow() const -> bool {
    return phase_ != Phase::kInPostponed && !slot_given_up_;
  }

  // Places `timer` in the Pre-Active region of the slot time next moves to,
  // whichever that is (LRM 38.36.2 cbNextSimTime, Table 4-1). It makes no slot
  // of its own, so a run that has nothing later ends without it firing.
  void ScheduleAtNextSlot(Timer& timer);

  // The times of the slots that hold events, earliest first (LRM 37.81): the
  // current one where it holds any ahead of its read-only Postponed region,
  // then each later one.
  [[nodiscard]] auto TimeQueues() const -> std::vector<SimTime>;

  // What owns the process's signals while the run stands, none where nothing
  // does.
  [[nodiscard]] auto Signals() -> SignalWatcher* {
    return signals_;
  }

  // The callbacks foreign code registered (LRM 38.36), made with the first.
  [[nodiscard]] auto Callbacks() -> VpiCallbacks&;
  // The same, none where no callback was ever registered.
  [[nodiscard]] auto CallbacksIfMade() -> VpiCallbacks* {
    return callbacks_.get();
  }

  // A procedure's number, told apart from every other the run has made.
  [[nodiscard]] auto NextProcedureId() -> ProcedureId {
    return ProcedureId{.value = ++procedures_made_};
  }

  // Keeps `procedure`, which is no reaction, until the run ends.
  [[nodiscard]] auto KeepProcedure(const ProcedureContext& procedure)
      -> ProcedureRef;

  // The procedure an assertion's action runs as where no procedure of the
  // source decided it, made as the first of its actions runs and the same for
  // every later one, so what an assertion runs again and again holds no more.
  [[nodiscard]] auto ProcedureOfAction(
      Scope* scope, base::SourceLocation written_at,
      const abi::ProcedureDescription* description) -> ProcedureRef;

  // The procedure what is running belongs to: the running process's or that
  // of the code running on no thread, or that of whatever made the effect or
  // bound the timer a region is running, no process running then. None where
  // the run's own work is running. Read by a run stopped from outside and by
  // a crash's report, so it reads only what a signal handler may.
  [[nodiscard]] auto RunningProcedure() const noexcept -> ProcedureRef;

  // The initialization RNG of the namespace named `name` (LRM 18.14.1), seeded
  // with the default seed as the first initializer drawing from it runs. Held
  // for the run, as an instance's is.
  [[nodiscard]] auto NamespaceSeeds(std::string_view name)
      -> InitializationRng&;

  // Takes the one bring-up a namespace's initializers get, answering false
  // where something already took it. A namespace's initializers run before any
  // procedure starts (LRM 26.2) and each is reached both by the design's own
  // bring-up and by every namespace whose initializers read it, so the entry
  // is asked more than once and must run once. Held for the run rather than in
  // the generated code, so a second design brought up in one process starts
  // with none of them taken.
  auto ClaimNamespaceInitialization(std::string_view name) -> bool;

  // The run-time classes the run has of the design's classes (LRM 6.22, 8.25).
  [[nodiscard]] auto RunTimeClasses() -> RunTimeClassDictionary& {
    return run_time_classes_;
  }

 private:
  friend class RuntimeEffects;
  friend class CurrentRuntimeGuard;
  friend class RunnerGuard;
  friend class ReactionEvaluation;
  friend class SignalWatcher;
  friend void HandOverExpiry(IntrusiveHList<WaitMembership>& expiry) noexcept;

  struct Running {};
  // The simulation reached its end (LRM 9.2.3): it was asked to end, or no work
  // was left.
  struct SimulationEnded {};
  struct ToolStopped {};
  using RunState = std::variant<Running, SimulationEnded, ToolStopped>;

  // Whether `region` of the current slot runs after what is running now, so
  // that what is placed there is run in this slot.
  [[nodiscard]] auto RunsLaterInThisSlot(support::Region region) const -> bool;

  // The tool cannot carry the run on, so the design's end-of-simulation
  // procedures do not run: the state they would read is already known to be
  // wrong.
  void RequestToolStop();
  // The machine refused what the run's own options asked of it, which no
  // SystemVerilog construct expresses and no severity describes, so it is
  // stated plainly and the run exits failing.
  void ReportHostError(std::string_view message);

  // Counts a request that the run end, and has every execution after it in the
  // slot checked, so none resumes once the run no longer goes on.
  void NoteEndRequest() noexcept {
    ++end_requests_;
    events_left_once_checked_ += events_before_checking_ - 1;
    events_before_checking_ = 1;
  }

  // How many events one slot may hold before the run is stopped, where its
  // command line does not say. An event is a process run or an update scheduled
  // (LRM 4.3), and a pass of a region is one as well, which foreign code alone
  // can keep coming. A slot runs until it is empty (LRM 4.5), and nothing tells
  // one that will never be from one with much left to do, so the limit is how
  // long a user would wait to be told, and how much memory it may take: the
  // updates a clock of no period schedules all wait in the slot, since a `#0`
  // runs ahead of them (LRM 4.4.2.3).
  static constexpr std::uint64_t kDefaultEventLimit = 10'000'000;
  // The limit the command line gives: every event a count can hold where 0
  // removes the limit, so that a slot meets the same test whatever was given.
  static auto EventLimitOf(const CountOption& given) -> std::uint64_t {
    const std::uint64_t limit = given.count.value_or(kDefaultEventLimit);
    return limit == 0 ? std::numeric_limits<std::uint64_t>::max() : limit;
  }
  // How many process runs and passes a slot checks before its limit, noting
  // which procedures run: enough for a loop of many processes to come round,
  // and few enough that the updates they schedule, which then count for
  // nothing, add little.
  static constexpr std::uint64_t kCheckedEvents = 10'000;
  // How many procedures the report of an unsettled slot names one by one.
  static constexpr std::size_t kMaxNamedProcedures = 8;

  // What ran while each execution was checked: each procedure, and whether one
  // was an `always_comb` or `always_latch` triggered by each change, which a
  // design built to coalesce combinational updates might have settled.
  struct NotedRuns {
    std::vector<ProcedureRef> ran;
    bool ran_per_change_combinational_logic = false;
  };
  // Has the slot under way count its events from the start. Nearly every slot
  // empties well inside the limit, and nothing is asked of what it runs but
  // this one count.
  void BeginCountingEvents() noexcept {
    events_left_once_checked_ = std::min(event_limit_, kCheckedEvents);
    events_before_checking_ = event_limit_ - events_left_once_checked_ + 1;
    noted_runs_.ran.clear();
    noted_runs_.ran_per_change_combinational_logic = false;
  }
  // Counts an execution or a pass about to run, and answers whether it is to be
  // checked: once one is, so is every one after it in the slot.
  [[nodiscard]] auto CountEventToCheck() noexcept -> bool {
    if (--events_before_checking_ != 0) [[likely]] {
      return false;
    }
    events_before_checking_ = 1;
    return true;
  }
  // Takes one of the events the slot has left once each is checked, or, with
  // none left, gives the slot up with its report and answers false. A slot
  // given up is reported whether or not the run was asked to end, since what it
  // still held is lost either way.
  [[gnu::cold]] [[gnu::noinline]] auto TakeEventOrGiveUpSlot() -> bool;

  // The slot at `when`, which most placements naming a time ask of the time
  // now, so the current slot is answered inline and only a later one costs a
  // call.
  auto SlotAt(SimTime when) -> TimeSlot& {
    return when == now_ ? event_queue_.Current() : LaterSlotAt(when);
  }
  // A later slot, created on first use. The current slot is held apart, and an
  // earlier one would never run because the simulator never goes backwards in
  // time (LRM 4.4), so naming either faults here rather than placing work where
  // it would run out of order or be lost.
  auto LaterSlotAt(SimTime when) -> TimeSlot&;
  // LRM 4.4, 4.5: moves time to the earliest later slot that holds something
  // and makes its events the current slot's, or answers false where none is
  // left. The reactions are ranked afresh here, between two slots, where what
  // they watch, or what writes it, changed since they last were.
  auto AdvanceToNextSlot() -> bool;
  // Has the dump windows that open or close before `next` do so, time standing
  // at each, and those of `next` itself as its slot ends. The run may end here,
  // by a dump file that cannot be written.
  [[gnu::cold]] void ActOnDumpWindowEdgesUpTo(SimTime next);

  void EnsureReadyToRun();
  // Warns of each option on the command line that is the run's own and that it
  // does nothing with, save a dump option's value, which is read against the
  // design as the dump starts.
  void ReportIgnoredOptions();
  // LRM 3.14.3: the design-global tick is the minimum precision the tree's
  // scopes and the registered namespaces declare.
  void ResolveGlobalTimePrecision();
  void WalkResolve(Scope& scope);
  void WalkInitialize(Scope& scope);
  void WalkActivate(Scope& scope);
  // The processes that start at time zero in one region set, by turn, until
  // each turn comes.
  struct StartingTurns {
    RegionSet regions;
    std::array<IntrusiveList<Schedulable>, kStartTurnCount> turns;
  };

  // Releases the processes of `turn` into the first slot, and each later turn
  // once the one before it has run to its first waits.
  void StartFrom(StartingTurns& starting, std::size_t turn);

  // LRM 4.5: Preponed, then Pre-Active; then the active region set run until
  // it is empty and the reactive set likewise, repeated until nothing in
  // Active through Re-NBA remains, and Pre-Postponed once nothing does, again
  // while it places work there; then Postponed.
  void ExecuteTimeSlot();
  // Gives back, as it ends, whatever entered to run on no thread while it
  // stood, restoring what was running as it began.
  class NoThreadRunsScope;
  // Takes `taken` on as what is running, an object made there seeded from
  // `objects_from` where there is one.
  void InstallNoThreadRun(
      const NoThreadContext& taken, InitializationRng* objects_from);
  // One pass of `region` within LRM 4.5's execution of `executed`, which is
  // `region` itself where LRM 4.5 runs it until it is empty, and otherwise
  // the region its events are moved into as a whole.
  void RunRegion(support::Region region, support::Region executed);
  // The three kinds of event a pass of `region` runs, each called only where
  // the pass holds some: its deferred effects in the order they were kept, its
  // timers, and its executions from `runs_from` until it is empty, or until the
  // slot is given up.
  void RunEffects(support::Region region);
  void FireTimers(support::Region region);
  void RunExecutions(support::Region region, RunQueue& runs_from);
  // Calls back each signal a callback traps that arrived since this was last
  // asked (LRM 38.36.3).
  [[gnu::noinline]] void CallBackTrappedSignals();
  // The end of one event's execution -- a process up to its stop, one deferred
  // update, one timer firing (LRM 4.5) -- once it has handed control back: the
  // interval it opened ends, and the waits on objects that expired
  // meanwhile are told.
  void EndEventExecution();
  // Tells the waits on objects that expired since this was last asked (LRM
  // 8.30.3), with no execution running: each runs where its context places a
  // wake, as at any other occurrence, and what that runs may expire more.
  void TellExpired();
  // Calls back the foreign code placed for an error (LRM 38.36.3, cbError)
  // with the one the run is ending by.
  void CallBackError(base::SourceLocation at, const base::DiagMessage& message);
  // The report of a slot that met the limit on its events, a limit of the tool,
  // and of what ran last in it.
  void ReportUnsettledSlot();
  // The final procedures are not processes of their own but a series of
  // function calls from a single one (LRM 9.2.3), made here once the
  // simulation has ended.
  void ExecuteFinalProcedures();
  // The body of the thread the final procedures are called from: each in turn
  // until one ends the simulation. It never stops to wait, since a final
  // procedure is a function call; it is a coroutine only because a thread runs
  // one.
  auto CallingFinalProcedures() -> Coroutine<void>;
  // LRM 4: variable initialization and process activation are simulation
  // activity at time zero, so a run-time error raised by either is the design's
  // and ends the run the same way one raised later does.
  void RunSimulation();
  // The current time with its unit, as a report states it, and the context of a
  // report made now. A run stopped from outside and a crash's report ask both,
  // so each reads only what a signal handler may.
  [[nodiscard]] auto CurrentTimestamp() const noexcept -> Timestamp;
  [[nodiscard]] auto ReportContext() const noexcept
      -> DiagnosticDispatcher::Context;
  // LRM 16.3 requires a tool to report immediate cover results at the end of
  // simulation where it offers no assertion API to ask for them on demand.
  void ReportCoverage();
  // Writes what a counting run counted of its own work where its options asked,
  // a file it cannot write being the tool's failure.
  void WriteStatistics();

  // Raises that generated code asked what runs where nothing does. Kept apart
  // from the asking, which every nonblocking assignment and every delayed drive
  // does, so that it pays nothing for building the error it never raises.
  [[noreturn]] [[gnu::cold]] [[gnu::noinline]] static void NothingRunning();

  FileTable files_;
  runtime::CommandLine command_line_;
  // What the command line's plusargs give as each limit of the run, read before
  // what it governs.
  CountOption warning_repeat_limit_given_;
  CountOption event_limit_given_;
  DiagnosticDispatcher diagnostic_{
      files_, warning_repeat_limit_given_.count.value_or(0)};
  // How many events one slot may hold.
  std::uint64_t event_limit_;
  // Built from the command line's plusargs.
  ValueDumps dumps_;
  runtime::JobQueues job_queues_;
  RandomizeSettings randomize_settings_;
  std::unique_ptr<RandomizeDescriptions> randomize_descriptions_;
  CurrentRuntimeGuard current_runtime_guard_{*this};
  // The waits on objects that expired and have not been told yet. Declared
  // before everything that holds an object, so it outlives every object that
  // can expire into it.
  IntrusiveHList<WaitMembership> expired_;
  // The places keeping the originals of what the open interval
  // modified, whose net change is told when it ends. Declared before
  // everything that holds a place, each of which leaves the list as it ends.
  IntrusiveList<IntervalAccumulator> interval_accumulators_;
  // Every procedure the run made that is no reaction, where nothing moves it.
  // Declared before everything that refers to one -- a thread, a timer, an
  // effect -- so it outlives all of them, and a run stopped from outside reads
  // a whole one however late it is asked.
  std::deque<ProcedureContext> procedures_;
  // Those an assertion's actions run as, by the scope the assertion stands in,
  // where it is written -- line, column and file -- and what it is written as.
  std::map<
      std::tuple<
          const Scope*, std::uint32_t, std::uint32_t, std::string_view,
          const abi::ProcedureDescription*>,
      ProcedureRef>
      action_procedures_;
  // Where every deferred effect of the run gets its bytes, whichever slot and
  // region holds it, and every original an interval keeps, so it
  // outlives every slot and every place.
  EffectStorage effect_storage_;
  // Where every update of a net keeps what it works on, one after another.
  NetUpdateStorage net_update_storage_;
  std::unique_ptr<Design> design_;
  // The run-time classes loaded of the design's classes for its instances (LRM
  // 6.22, 8.25), each loaded as a scope resolves and ended before any scope is.
  RunTimeClassDictionary run_time_classes_;
  // The current slot and those of the later times something was placed at.
  // Naming a later time makes its slot, which is what lets a nonblocking
  // assignment carrying a delay reach the NBA region of a later slot (LRM
  // 4.4.2.4, 10.4.2).
  EventQueue event_queue_{effect_storage_};
  // The final procedures, kept here rather than in any slot: LRM 9.2.3 has
  // them called after the last one, when no slot is left to hold them.
  std::vector<RegisteredFinal> finals_;
  // What is owed because the simulation is over, held from wherever the run
  // asked for it and run once the final procedures have.
  std::vector<OwedAtRunEnd> at_run_end_;
  // What an occurrence woke to run at it, held while the waits it reached are
  // still being asked, and how deep that asking is: an execution, or the
  // callbacks of foreign code an occurrence made due (LRM 38.36.1).
  std::vector<std::variant<Schedulable*, VpiCallbacks*>>
      woken_at_the_occurrence_;
  int occurrences_being_told_ = 0;
  // The update of what the design's own drives give placed last, whether or not
  // it has run. None before the first.
  Schedulable* last_update_placed_ = nullptr;
  // The timers due as the slot time next moves to begins (LRM 38.36.2).
  IntrusiveList<Timer> due_at_next_slot_;
  // The effects kept for the Observed region of the slot time next moves to,
  // and those the slot running now was moved to with, until that region runs.
  DeferredEffects next_observed_effects_{effect_storage_};
  DeferredEffects observed_effects_due_{effect_storage_};
  // The design's processes start in the active region set, and a program's in
  // the reactive one once the design's have settled (LRM 24.3.1).
  StartingTurns design_starting_{.regions = kActiveRegionSet, .turns = {}};
  StartingTurns program_starting_{.regions = kReactiveRegionSet, .turns = {}};
  // What answers the attempts no tick settled, one call for each concurrent
  // assertion that can have some, run before the finals.
  std::vector<OwnedCall> at_trace_end_;
  // Every net declared while the design was built, until the design has
  // resolved and each has been told so.
  std::vector<ConnectableNet*> declared_nets_;
  // The callbacks foreign code registered, which are enrolled on the design's
  // places and linked into the slots' queues, so released before both.
  std::unique_ptr<VpiCallbacks> callbacks_;
  // What owns the process's signals while the run stands, which hands a
  // signal a callback traps to the run at its next safe point (LRM 38.36.3).
  SignalWatcher* signals_ = nullptr;
  // What the region pass running now holds of the slot.
  PassHoldings pass_{effect_storage_};
  // The event of the slot under way, counted from the next, from which each
  // execution and pass is checked until time moves on: the first of the last
  // before its limit, or the next once the run is asked to end. A checked
  // execution meets the run's state, so none resumes once the run has stopped,
  // and then the limit.
  std::uint64_t events_before_checking_ = 1;
  // How many the slot may still hold from there.
  std::uint64_t events_left_once_checked_ = 0;
  NotedRuns noted_runs_;
  // Every assertion control the design registered (LRM 20.11).
  AssertionControls assertion_controls_;
  BoundMembers bound_members_;
  InterfacePortConnections interface_ports_;
  // The scopes of each class some code asked for, in the tree's order, found
  // the first time it asks.
  std::map<const abi::ObjectDefinition*, std::vector<Scope*>> scopes_of_class_;
  CarriedDrives carried_drives_;
  // Whether the scope resolving now is a program's.
  bool resolving_program_scope_ = false;
  std::unordered_set<const VariableCell*> driven_continuously_;
  // What the run may do to cost less, as its command line leaves it.
  RunOptimizations optimizations_;
  // The order a pass takes the reactions woken in it in.
  ReactionOrder order_;
  ClockedProcesses clocked_;
  IntrusiveList<DemandedWaits> away_from_inputs_;
  std::uint64_t active_region_last_empty_ = 0;
  // What is running: what a randomization call draws from (LRM 18.13,
  // 18.14), what a DPI-C foreign call reports its scope through (LRM 35.5.3),
  // and what a stop parks. Atomic, as the current time is, because a run
  // stopped from outside, or ended by a crash, is asked where it is from a
  // signal handler, which may read nothing else. Each is stored with release
  // and read with acquire, so what a handler reads through one was whole before
  // it was published there, and lives until the one storing it is put back.
  // Declared before the executions below, since a call in a frame released with
  // one asks as it ends whether anything runs.
  std::atomic<Runner*> running_ = nullptr;
  // Every reaction of the run, released after the processes made for them
  // and before the queues above, which one still waiting sits in.
  ReactionTable reactions_;
  JoinedReactions joined_reactions_{*this};
  // Every execution no process started and no program keeps. Released before
  // the queues above, which a running one is still placed in.
  OwnedProcesses roots_;
  // Each program instance's threads, by the instance, released before the
  // queues above as the runtime's own are. A map holds each where it was made,
  // which its roots point back at.
  std::map<const Scope*, ProgramThreads> programs_;
  // The innermost evaluation of a reaction going on, none where none is.
  ReactionEvaluation* innermost_evaluation_ = nullptr;
  // What each evaluation of a pass alone holds, one after another for the
  // whole run: such an evaluation stops nowhere and runs nothing inside it, so
  // one never overlaps another, and every evaluation that does run inside one
  // goes on in an evaluation of its own on top of this. Declared after the
  // innermost evaluation, so it is made the outermost and ended before that
  // is.
  ReactionEvaluation evaluation_alone_{*this};
  // A handler may only read what needs no lock.
  static_assert(std::atomic<Runner*>::is_always_lock_free);
  static_assert(std::atomic<ProcedureRef>::is_always_lock_free);
  // The procedure in force while nothing runs: that of whoever made the effect
  // or bound the timer a region is running. Atomic for the same reader.
  std::atomic<ProcedureRef> procedure_in_force_{ProcedureRef(kNoProcedure)};
  // How many procedures the run has made.
  std::uint64_t procedures_made_ = 0;
  // The stream of every `$random` called with no seed (LRM 20.14.1). The
  // standard states no start for it; zero is what the algorithm itself
  // replaces with its own constant (LRM Annex N).
  std::int32_t unseeded_random_seed_ = 0;
  // The code running on no thread: static initializations, which own no
  // object to keep their state on and whose entry and exit are two separate
  // calls from generated code with no frame spanning them, and deferred bodies,
  // which enter from inside the effect running them -- so the runtime holds the
  // stack. A deque because the pointer above stays valid across a push.
  std::deque<NoThreadRun> no_thread_runs_;
  Phase phase_ = Phase::kBringingUp;
  // Whether the slot under way was given up on, at the limit on its events or
  // for work its Postponed region placed back into it; nothing more of it runs,
  // and the run ends.
  bool slot_given_up_ = false;
  // The initialization RNG of each namespace an initializer has drawn from, by
  // its name (LRM 18.14.1), held for the run as an instance holds its own.
  std::unordered_map<std::string, InitializationRng> namespace_seeds_;
  // The namespaces whose one bring-up has been taken. Each reaches its
  // initializers through whichever of its readers got there first, so what
  // orders them is this set plus the calls each one makes, and no party holds
  // the whole graph.
  std::unordered_set<std::string> initialized_namespaces_;
  std::vector<const abi::ScopeDeclarations*> namespaces_;
  // None until a name from outside the design is looked up.
  std::unique_ptr<NameLookup> names_;
  std::atomic<SimTime> now_ = 0;
  // Atomic as the current time is, for the same reader.
  std::atomic<std::int8_t> global_precision_power_ = kDefaultTimePrecisionPower;
  TickScale tick_scale_{kDefaultTimePrecisionPower};
  value::TimeFormat time_format_;
  RunState state_ = Running{};
  // Every request that the run end, counted, because LRM 9.2.3 has a `$finish`
  // from within a `final` procedure end the simulation immediately, and by then
  // the simulation has already ended, so the state alone cannot say one was
  // made.
  std::uint64_t end_requests_ = 0;
  bool bound_ = false;
  bool resolution_ended_ = false;
  bool ran_ = false;
  bool simulation_started_ = false;
};

// The runtime a `RuntimeEffects` view is a view of. `Runtime` is the only class
// deriving from the view, so every view is one.
[[nodiscard]] auto AsRuntime(RuntimeEffects& effects) -> Runtime&;
[[nodiscard]] auto AsRuntime(const RuntimeEffects& effects) -> const Runtime&;

// Reached by the generated registration builtins: creates a static process
// bound to `owning_scope` and registers it in the ambient runtime. LRM 9.2
// lifecycle: every kind starts at time zero, in the turn its kind has, which
// its `definition` states, a constant of the program's that lasts the whole
// run; `written_at` is where the source writes it, which text supplied to the
// definition from outside puts apart for each object. The scope handle arrives
// as a pointer because the generated call site is holding the `self` pointer
// from its enclosing body. `unit_instance` is the module, interface, or program
// instance whose text creates the process, which holds the seeds LRM 18.14.1
// starts a static process from: the scope itself unless the process is
// declared inside a generate scope, which has no seeds of its own. `runs_as`
// is the instance whose code it evaluates, whose class states the region set
// it runs in (LRM 24.3.1): the creating instance but for the drive across a
// child's output port, which the instantiation creates and which evaluates
// the child's code (LRM 4.9.6, 24.3.2).
//
// The two are one operation over the two ways a body is compiled: a coroutine
// the run resumes where it stopped, and a body that runs to its end each time
// it is triggered, whose `reaction` says how the body was split into and names
// its definition, and whose parts the run calls on the scope, the object
// either body runs on. The hints the definition's summary gives are read on
// the scope each time the run ranks, once every reference is bound.
void RegisterCoroutine(
    Scope* owning_scope, Scope* unit_instance, Scope* runs_as,
    const abi::ProcessDefinition* definition, base::SourceLocation written_at,
    Coroutine<void> coroutine);
void RegisterReaction(
    Scope* owning_scope, Scope* unit_instance, Scope* runs_as,
    base::SourceLocation written_at, const abi::ReactionDefinition* reaction);

// Where a static process of `kind` is placed once what it waits for is
// satisfied: inside the occurrence where it is an observer (LRM 14.7), in the
// Observed region where it runs what a clocking event has evaluated (LRM
// 4.4.2.5), and in the Active region of its region set otherwise.
[[nodiscard]] constexpr auto WakePlacementOf(support::StartKind kind) noexcept
    -> WakePlacement {
  switch (kind) {
    case support::StartKind::kObserver:
      return WakePlacement::kAtTheOccurrence;
    case support::StartKind::kClockingEventEvaluator:
      return WakePlacement::kObservedRegion;
    case support::StartKind::kInitialProcedure:
    case support::StartKind::kAlwaysWaitingFirst:
    case support::StartKind::kContinuousDriver:
    case support::StartKind::kAlwaysExecutingFirst:
    case support::StartKind::kTriggeredProcedure:
      return WakePlacement::kActiveRegion;
  }
  std::unreachable();
}

// What a static process of `kind` runs in: `procedure`, the region set of the
// definition whose code it evaluates, which `runs_in` says (LRM 24.3.1), what
// created its thread, and where a wake places it; a root of `program` where it
// is an initial procedure of a program instance (LRM 24.3, 24.7).
[[nodiscard]] auto StaticProcessContext(
    support::StartKind kind, ProcedureRef procedure,
    support::ScopeExecution runs_in, ProgramThreads* program) noexcept
    -> ExecutionContext;

// A continuous driver the run carries, or a process that runs as part of
// another, which is registered as none of its own and is still a static process
// of `unit_instance`, whose text creates it: it skips, at its place among them,
// the generator such a process is started from (LRM 10.3, 18.14.1).
void SeedUnregisteredProcess(Scope* unit_instance);

// Reached by the generated registration of a final procedure: keeps `call`, a
// final procedure bound to its instance, to be called at the end of
// simulation (LRM 9.2.3), as the procedure `description` says the source
// writes at `written_at`. The two scopes are those a process registration
// takes.
void RegisterFinalProcedure(
    Scope* owning_scope, Scope* unit_instance,
    OwnedClosure<support::EffectSignature> call,
    base::SourceLocation written_at,
    const abi::ProcedureDescription* description);

// LRM 24.7 `$exit`: ends the program the running thread originates in, the
// running thread with it; from any other thread it is ignored, and says so at
// `at`, where the call is written.
void Exit(RuntimeEffects& runtime, base::SourceLocation at);

// Reached by the generated code running a concurrent assertion's pass or fail
// statement in the Reactive region, or at the end of the run for an attempt
// still pending (LRM 16.14.1, 16.12.2), with what a registered process is
// started from. No process starts the action, so `wait fork` and
// `disable fork` do not reach it (LRM 9.6.1, 9.6.3). It is the work of the
// procedure whose evaluation decided it, and runs as that procedure, as a
// deferred assertion's action does; one the end of the run decides, where no
// procedure is in force, is a procedure of its own, written where its
// assertion is and as what it is, which `written_at` and `description` say. A
// statement that can stop is started, and kept until it ends; one that cannot
// is called to its end, borrowed for the call.
void StartAssertionAction(
    Scope* owning_scope, Scope* unit_instance, Coroutine<void> coroutine,
    base::SourceLocation written_at,
    const abi::ProcedureDescription* description);
void CallAssertionAction(
    Scope* owning_scope, Scope* unit_instance,
    base::FunctionRef<support::EffectSignature> body,
    base::SourceLocation written_at,
    const abi::ProcedureDescription* description);

// A static initializer runs before any procedure starts (LRM 10.5, 26.2), so
// the generator it draws from cannot be a process's. LRM 18.14.1 names the one
// it is instead: the initialization RNG of the module, interface, or program
// instance -- or of the package -- the declaration sits in, which the standard
// requires to serve static initializers as well as static processes. These
// bracket such a run: the enclosing generated body enters one, initializes, and
// leaves on every way out.
//
// `unit_instance` is the scope holding those seeds: the scope itself unless the
// declaration sits in a generate scope, which keeps no seeds of its own. A
// namespace has no instance at all (LRM 26.2); its entry names the namespace,
// whose initialization RNG starts from the default seed.
void EnterScopeStaticInit(RuntimeEffects& runtime, Scope* unit_instance);
void EnterNamespaceStaticInit(RuntimeEffects& runtime, const char* name);
void LeaveStaticInit(RuntimeEffects& runtime);

// Whether this call is the one that brings up the namespace named `name`: 1 on
// the call that takes it, which happens exactly once per run, and 0 on every
// other. Its initializers must have run before any procedure starts (LRM 26.2),
// and a namespace whose own initializers read another's cells reaches that one
// first, so the entry is called both by the design's bring-up and by each such
// reader; taking the claim before descending is what ends a cycle among them.
//
// A machine word rather than a host `bool` because the generated-code ABI
// spends that return type on one question -- whether a call parks its caller --
// and this parks nobody.
auto ClaimNamespaceInitialization(RuntimeEffects& runtime, const char* name)
    -> std::int64_t;

// A namespace's storage is being installed, which is where the design brings
// it up, so it is one of the run's from here.
void RegisterNamespace(
    RuntimeEffects& runtime, const abi::ScopeDeclarations* scope_declarations);

// The scope at the root of the design, which runs a process the design needs
// and no instance declares: one keeping a history that code of a namespace
// reads (LRM 16.9.3), since a namespace has no instance (LRM 26.2).
auto DesignRoot(RuntimeEffects& runtime) -> Scope*;

// `runner` is what runs, for the extent of a scope, in place of whatever ran
// before, which it puts back; so an execution started inside another, or a
// nested foreign call that re-enters generated code, leaves the outer one in
// place on its way out. Every resume of a frame takes one, and so does every
// evaluation of a reaction but the call of its pass alone the engine's loop
// makes, which nothing runs around: the loop publishes that one as it begins
// and puts nothing back. It is defined where the runtime is whole. Only the
// run's own thread stores what runs, and a signal handler only reads it, so
// reading the one in place and storing the new one need no atomic exchange.
class RunnerGuard {
 public:
  RunnerGuard(RuntimeEffects& effects, Runner& runner)
      : runtime_(&AsRuntime(effects)),
        previous_(runtime_->running_.load(std::memory_order_relaxed)) {
    runtime_->running_.store(&runner, std::memory_order_release);
  }
  ~RunnerGuard() {
    runtime_->running_.store(previous_, std::memory_order_release);
  }

  RunnerGuard(const RunnerGuard&) = delete;
  auto operator=(const RunnerGuard&) -> RunnerGuard& = delete;
  RunnerGuard(RunnerGuard&&) = delete;
  auto operator=(RunnerGuard&&) -> RunnerGuard& = delete;

 private:
  Runtime* runtime_;
  Runner* previous_;
};

// A reaction, which is nearly everything that asks, holds both answers itself,
// so asking it is no call; any other runner answers from its context.
inline auto Runner::Regions() const noexcept -> RegionSet {
  switch (kind_) {
    [[likely]] case RunnerKind::kReaction:
      return static_cast<const Reaction&>(*this).Regions();
    case RunnerKind::kCoroutineThread:
    case RunnerKind::kCalledProcess:
    case RunnerKind::kNoThreadRun:
      return Context().regions;
  }
  std::unreachable();
}

inline auto Runner::Procedure() const noexcept -> ProcedureRef {
  switch (kind_) {
    [[likely]] case RunnerKind::kReaction:
      return ProcedureRef(static_cast<const Reaction&>(*this));
    case RunnerKind::kCoroutineThread:
    case RunnerKind::kCalledProcess:
    case RunnerKind::kNoThreadRun:
      return Context().procedure;
  }
  std::unreachable();
}

inline auto Runtime::RunningRegions() const -> RegionSet {
  const Runner* const running = running_.load(std::memory_order_relaxed);
  if (running == nullptr) [[unlikely]] {
    NothingRunning();
  }
  return running->Regions();
}

inline auto Runtime::RunningProcedure() const noexcept -> ProcedureRef {
  const Runner* const running = running_.load(std::memory_order_acquire);
  return running == nullptr
             ? procedure_in_force_.load(std::memory_order_acquire)
             : running->Procedure();
}

template <bool kCharges>
inline void Reaction::CallPass() {
  if constexpr (kCharges) {
    if (RunsSeveralAsOne()) {
      CallEachPassCharged();
      return;
    }
  }
  definition_->pass(scope_);
}

template <bool kCharges>
inline void Reaction::RunPassAlone(
    RuntimeEffects& effects, Reaction*& evaluating) {
  disposition_ = Disposition::kExecuting;
  evaluating = this;
  CallPass<kCharges>();
  evaluating = nullptr;
  switch (ReachedWhile(last_reached_while_)) {
    [[likely]] case ReachSinceWaitBegan::kNone:
      disposition_ = Disposition::kBlocked;
      return;
    [[unlikely]] case ReachSinceWaitBegan::kWhileNotExecuting:
    case ReachSinceWaitBegan::kWhileExecuting:
      StopAtItsWait(effects);
      return;
  }
}

[[gnu::always_inline]] inline auto Reaction::ChangedNothingSince(
    const RuntimeEffects& effects, std::uint64_t told_before) const -> bool {
  return disposition_ == Disposition::kBlocked &&
         effects.ChangesTold() == told_before;
}

// Asked only once as much was wasted as asking costs, so all of it together
// never costs more than the waste did. An answer holds for the values there
// are, and a clock among them holds another at the next run, so it is asked in
// two runs in a row. Where both left nothing, it is asked again only once twice
// as much was wasted, and at the last not before a run changes something.
[[gnu::always_inline]] inline void Reaction::SettleWaitingForEvery(
    RuntimeEffects& effects, std::uint64_t told_before) {
  if (!ChangedNothingSince(effects, told_before)) {
    StartCountingWastedRuns();
  } else if (CountWastedRun()) {
    const unsigned wasted = WastedRuns();
    const unsigned first_of_two = wasted - (wasted % 2);
    if (wasted == 1) {
      WaitsItMayLeave()->BeginWaitingForEvery(0, effects.ChangesTold());
    } else if (
        wasted >= DemandedWaits::kRunsAskingCosts &&
        std::has_single_bit(first_of_two)) {
      WaitForWhatIsDemanded(effects);
    }
  }
}

[[gnu::always_inline]] inline void Reaction::SettleWhileAway(
    RuntimeEffects& effects, std::uint64_t told_before) {
  if (ChangedNothingSince(effects, told_before)) {
    AskAgainWhereAwayPays(effects);
  } else {
    WaitForEveryInput(effects, WaitsAgainBecause::kItChangedSomething);
  }
}

// Kept in the loop of the executions, since nearly every pass ends it after a
// compare or two, which the call would cost more than.
[[gnu::always_inline]] inline void Reaction::SettleWhatItWaitsFor(
    RuntimeEffects& effects, std::uint64_t told_before) {
  switch (RunBy()) {
    [[likely]] case RunsBy::kItsPass:
    case RunsBy::kItsEntry:
      return;
    case RunsBy::kItsPassThenAsked:
      SettleWaitingForEvery(effects, told_before);
      return;
    case RunsBy::kItsPassThenAskedWhileAway:
      SettleWhileAway(effects, told_before);
      return;
  }
}

// What runs is published as each execution begins and nowhere else: an
// evaluation of a pass alone stops nowhere, so nothing it runs needs what ran
// before it back, and the next execution publishes its own. Whatever runs
// between two executions -- ending an interval, telling expiry, letting go of a
// process a pass made, landing an unwind -- and whatever runs once a stretch of
// them is left, runs with nothing published, so each clears it first. A pass
// alone opens no interval, which is part of being one, so its end has only
// expiry and what it made to ask about.
template <bool kCharges>
[[gnu::always_inline]] inline void Runtime::RunExecution(
    Schedulable& scheduled, Reaction*& evaluating) {
  const auto run_pass = [&] -> Reaction& {
    Reaction* const reaction = &static_cast<Reaction&>(scheduled);
    evaluation_alone_.Begin(*reaction);
    running_.store(reaction, std::memory_order_release);
    reaction->RunPassAlone<kCharges>(*this, evaluating);
    return *reaction;
  };
  const auto let_go = [&] {
    if (evaluation_alone_.HoldsWhatItMade() || !expired_.Empty()) [[unlikely]] {
      running_.store(nullptr, std::memory_order_release);
      evaluation_alone_.LetGoOfWhatItMade();
      EndEventExecution();
    }
  };
  switch (scheduled.RunBy()) {
    [[likely]] case RunsBy::kItsPass:
      run_pass();
      let_go();
      return;
    case RunsBy::kItsPassThenAskedWhileAway:
      static_cast<Reaction&>(scheduled).BeginRunWhileAway(ChangesTold());
      [[fallthrough]];
    case RunsBy::kItsPassThenAsked: {
      const std::uint64_t told_before = ChangesTold();
      run_pass().SettleWhatItWaitsFor(*this, told_before);
      let_go();
      return;
    }
    case RunsBy::kItsEntry:
      running_.store(nullptr, std::memory_order_release);
      scheduled.RunQueued(*this);
      running_.store(nullptr, std::memory_order_release);
      EndEventExecution();
      return;
  }
}

}  // namespace lyra::runtime
