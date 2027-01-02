#include "lyra/runtime/runtime_effects.hpp"

#include <atomic>
#include <cstddef>
#include <cstdint>
#include <exception>
#include <memory>
#include <optional>
#include <span>
#include <string>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/diag_message.hpp"
#include "lyra/base/function_ref.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/assertion_control.hpp"
#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/class_definition.hpp"
#include "lyra/runtime/clocked_processes.hpp"
#include "lyra/runtime/closure.hpp"
#include "lyra/runtime/coroutine.hpp"
#include "lyra/runtime/deferred_effects.hpp"
#include "lyra/runtime/delay.hpp"
#include "lyra/runtime/diagnostic.hpp"
#include "lyra/runtime/fanout.hpp"
#include "lyra/runtime/interface_port_connections.hpp"
#include "lyra/runtime/interval_accumulator.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/loop_blocks.hpp"
#include "lyra/runtime/observable.hpp"
#include "lyra/runtime/owned_call.hpp"
#include "lyra/runtime/part_path.hpp"
#include "lyra/runtime/program_threads.hpp"
#include "lyra/runtime/property_wait.hpp"
#include "lyra/runtime/reaction.hpp"
#include "lyra/runtime/region.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/run_work.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/runtime_process.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/scope.hpp"
#include "lyra/runtime/timer.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/value_dump.hpp"
#include "lyra/runtime/vpi_callbacks.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/assertion_control.hpp"
#include "lyra/support/callable_bounds.hpp"
#include "lyra/support/region.hpp"
#include "lyra/value/format.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/real.hpp"

namespace lyra::runtime {

auto AsRuntime(RuntimeEffects& effects) -> Runtime& {
  return static_cast<Runtime&>(effects);
}

auto AsRuntime(const RuntimeEffects& effects) -> const Runtime& {
  return static_cast<const Runtime&>(effects);
}

namespace {

auto CurrentRuntimeSlot() -> RuntimeEffects*& {
  thread_local RuntimeEffects* slot = nullptr;
  return slot;
}

// Where a nonblocking assignment the running thread makes updates: NBA in the
// design, Re-NBA in a program's thread, wherever the code was declared (LRM
// 24.3.1, 24.5).
auto RunningNbaRegion(RuntimeEffects& effects) -> support::Region {
  return AsRuntime(effects).RunningRegions().nba;
}

// The executing process's pass, which the process reaching a flush point
// withdraws (LRM 12.4.2.1, 16.4.2), and none where code runs on no thread,
// which has no deferred report queue, so no flush point clears what it makes.
auto RunningPass(RuntimeEffects& effects)
    -> std::shared_ptr<const DeferredReportEpoch> {
  RuntimeProcess* process = effects.RunningProcess();
  return process != nullptr ? process->CurrentDeferredReportEpoch() : nullptr;
}

// What a violation report records where it is created: that pass and nothing
// more, which is the whole of the flush-point set LRM 12.4.2.1 lists.
auto ViolationReportValidity(RuntimeEffects& effects)
    -> DeferredReportValidity {
  return DeferredReportValidity{.pass = RunningPass(effects), .targets = {}};
}

// What a report of the assertion `control` is of records: the same pass, and in
// addition the disable targets that can withdraw it on their own (LRM 16.4.2,
// 16.4.4). The two constructs differ in what they record and in nothing else;
// both act only if everything they recorded still stands.
auto AssertionReportValidity(
    RuntimeEffects& effects, const AssertionControl& control)
    -> DeferredReportValidity {
  return DeferredReportValidity{
      .pass = RunningPass(effects),
      .targets = TargetsForReport(effects, control.Label())};
}

// A deferred assertion's action, started once it is due, as an execution of no
// lineage in the context of whatever reached the statement. No thread creates
// it, so its generator is one whatever reached the statement hands over, and
// that one's draws do not move (LRM 18.14).
auto StartWhenDue(RuntimeEffects& effects, Coroutine<void> action) {
  return [&runtime = AsRuntime(effects), taken = TakeNoThreadContext(effects),
          action = std::move(action)] mutable {
    runtime.StartAction(taken.context, std::move(action), taken.generator);
  };
}

// The same for an action that cannot stop, called to its end once it is due.
auto CallWhenDue(RuntimeEffects& effects, OwnedEffect action) {
  return [&runtime = AsRuntime(effects), taken = TakeNoThreadContext(effects),
          action = std::move(action)] mutable {
    auto call = [&action] { action.Call(); };
    runtime.CallAction(
        taken.context, base::FunctionRef<void()>(call), taken.generator);
  };
}

// An observed deferred assertion reached once its slot is in the Postponed
// region has no Observed or Reactive region left to mature and act in.
void RequireObservedRegionsAhead(
    const RuntimeEffects& effects, const AssertionControl& control) {
  const Runtime::Phase phase = AsRuntime(effects).CurrentPhase();
  if (phase != Runtime::Phase::kInPostponed && phase != Runtime::Phase::kOver) {
    return;
  }
  const base::SourceLocationScope bound(control.WrittenAt());
  throw SimulationError::LimitOfTheTool(
      "an observed deferred assertion cannot be reached once its time "
      "step's Observed region, where its report matures, and Reactive "
      "region, where its action runs, have passed");
}

// Kept apart from the one call that can reach it, which every write asks, so
// that the call pays nothing for building the error it almost never raises.
[[noreturn]] [[gnu::cold]] [[gnu::noinline]] void NoRuntimeAttached() {
  throw InternalError(
      "CurrentRuntime(): called on a thread with no attached Runtime");
}

// Something that lands later in the run was scheduled, by whatever runs now.
void CountScheduled() {
  if constexpr (kKeepsStatistics) {
    ++TheKeptWork().effects_scheduled;
  }
}

}  // namespace

auto CurrentRuntime() -> RuntimeEffects& {
  RuntimeEffects* handle = CurrentRuntimeSlot();
  if (handle == nullptr) [[unlikely]] {
    NoRuntimeAttached();
  }
  return *handle;
}

auto ProcedureMakingEffects() -> ProcedureRef {
  const RuntimeEffects* attached = CurrentRuntimeSlot();
  if (attached == nullptr) {
    return ProcedureRef(kNoProcedure);
  }
  return AsRuntime(*attached).RunningProcedure();
}

void HandOverExpiry(IntrusiveHList<WaitMembership>& expiry) noexcept {
  RuntimeEffects* attached = CurrentRuntimeSlot();
  if (attached == nullptr) return;
  AsRuntime(*attached).expired_.Append(expiry);
}

CurrentRuntimeGuard::CurrentRuntimeGuard(RuntimeEffects& effects)
    : previous_(CurrentRuntimeSlot()) {
  CurrentRuntimeSlot() = &effects;
}

CurrentRuntimeGuard::~CurrentRuntimeGuard() {
  CurrentRuntimeSlot() = previous_;
}

auto RuntimeEffects::Diagnostic() -> DiagnosticDispatcher& {
  return AsRuntime(*this).diagnostic_;
}

auto RuntimeEffects::Files() -> FileTable& {
  return AsRuntime(*this).files_;
}

auto RuntimeEffects::Dumps() -> ValueDumps& {
  return AsRuntime(*this).dumps_;
}

auto RuntimeEffects::JobQueues() -> runtime::JobQueues& {
  return AsRuntime(*this).job_queues_;
}

auto RuntimeEffects::Randomize() -> RandomizeSettings& {
  return AsRuntime(*this).randomize_settings_;
}

auto RuntimeEffects::Descriptions() -> RandomizeDescriptions& {
  return *AsRuntime(*this).randomize_descriptions_;
}

auto RuntimeEffects::CommandLine() -> runtime::CommandLine& {
  return AsRuntime(*this).command_line_;
}

void RuntimeEffects::Schedule(
    SimTime when, support::Region region, Schedulable* scheduled) {
  AsRuntime(*this).SlotAt(when)[region].Place(*scheduled);
}

void RuntimeEffects::ScheduleLater(
    SimTime when, support::Region region, Schedulable* scheduled) {
  AsRuntime(*this).event_queue_.Later(when)[region].Place(*scheduled);
}

void RuntimeEffects::Schedule(
    SimTime when, support::Region region, Timer& timer) {
  CountScheduled();
  AsRuntime(*this).SlotAt(when)[region].Place(timer);
}

void RuntimeEffects::Wake(Activation* activation) {
  ConsumeWait(activation);
  const ExecutionContext context = activation->Context();
  PlaceWoken(*activation, context.wake, context.regions);
}

void RuntimeEffects::PlaceWoken(
    Schedulable& woken, WakePlacement placement, RegionSet regions) {
  if constexpr (kKeepsStatistics) {
    KeptWork& kept = TheKeptWork();
    ++kept.counts.executions_woken;
    kept.CountWoken(woken);
  }
  if (const std::optional<support::Region> region =
          RegionWokenIn(placement, regions)) {
    WokenQueueIn(*region).Place(woken);
  } else {
    RunExecutionAtTheOccurrence(woken);
  }
}

void RuntimeEffects::PlaceUpdate(Schedulable& update) {
  if constexpr (kKeepsStatistics) {
    KeptWork& kept = TheKeptWork();
    ++kept.counts.executions_woken;
    kept.CountWoken(update);
  }
  // One that has run lies in no queue.
  Schedulable*& last = AsRuntime(*this).last_update_placed_;
  WokenQueueIn(ExecutionContext::OfTheRun().regions.active)
      .PlaceAfter(last != nullptr && last->Linked() ? last : nullptr, update);
  last = &update;
}

auto RuntimeEffects::WokenQueueIn(support::Region region) -> RegionQueue& {
  // An occurrence is now, so what it wakes lands in the slot running now.
  return AsRuntime(*this).event_queue_.Current()[region];
}

void RuntimeEffects::RunExecutionAtTheOccurrence(Schedulable& woken) {
  AsRuntime(*this).woken_at_the_occurrence_.emplace_back(&woken);
  RunWokenAtTheOccurrence();
}

auto RuntimeEffects::EffectsAt(SimTime when, support::Region region)
    -> DeferredEffects& {
  CountScheduled();
  Runtime& runtime = AsRuntime(*this);
  runtime.CountUpdates(1);
  return runtime.SlotAt(when)[region].EffectsToKeep();
}

auto RuntimeEffects::NbaEffects(std::uint64_t statements) -> DeferredEffects* {
  CountScheduled();
  // An update with no delay lands now, in the slot running now.
  Runtime& runtime = AsRuntime(*this);
  runtime.CountUpdates(statements);
  return &runtime.event_queue_.Current()[RunningNbaRegion(*this)]
              .EffectsToKeep();
}

auto RuntimeEffects::NbaEffectsAfter(
    const value::ConstIntegralView& duration, std::int64_t unit_power,
    std::int64_t precision_power) -> DeferredEffects* {
  return &EffectsAt(
      DeadlineAfterAmount(*this, duration, unit_power, precision_power),
      RunningNbaRegion(*this));
}

auto RuntimeEffects::NbaEffectsAfterReal(
    const value::Real& duration, std::int64_t unit_power,
    std::int64_t precision_power) -> DeferredEffects* {
  return &EffectsAt(
      DeadlineAfterRealAmount(*this, duration, unit_power, precision_power),
      RunningNbaRegion(*this));
}

auto RuntimeEffects::RegionEffectsAfter(
    std::int64_t region, const value::ConstIntegralView& duration,
    std::int64_t unit_power, std::int64_t precision_power) -> DeferredEffects* {
  return &EffectsAt(
      DeadlineAfterAmount(*this, duration, unit_power, precision_power),
      RegionOperand(region));
}

auto RuntimeEffects::RegionEffectsAfterReal(
    std::int64_t region, const value::Real& duration, std::int64_t unit_power,
    std::int64_t precision_power) -> DeferredEffects* {
  return &EffectsAt(
      DeadlineAfterRealAmount(*this, duration, unit_power, precision_power),
      RegionOperand(region));
}

auto RuntimeEffects::PassEndEffects() -> DeferredEffects* {
  return &AsRuntime(*this).pass_.at_end;
}

auto RuntimeEffects::PostponedEffects() -> DeferredEffects* {
  return &EffectsAt(Now(), support::Region::kPostponed);
}

void RuntimeEffects::SubmitAtTraceEnd(OwnedCall settle) {
  AsRuntime(*this).at_trace_end_.push_back(std::move(settle));
}

void RuntimeEffects::RegisterNet(ConnectableNet& net) {
  Runtime& runtime = AsRuntime(*this);
  if (runtime.resolution_ended_) {
    throw InternalError(
        "RuntimeEffects: every net is declared while the design is built, "
        "which is before it has resolved");
  }
  runtime.declared_nets_.push_back(&net);
}

auto RuntimeEffects::ObservedEffects() -> DeferredEffects* {
  return &EffectsAt(Now(), support::Region::kObserved);
}

auto RuntimeEffects::ReactiveEffects() -> DeferredEffects* {
  return &EffectsAt(Now(), support::Region::kReactive);
}

auto RuntimeEffects::NextObservedEffects() -> DeferredEffects* {
  return &AsRuntime(*this).next_observed_effects_;
}

auto RuntimeEffects::ViolationReportEffects() -> DeferredEffects* {
  return &EffectsAt(
      Now(), AsRuntime(*this).CurrentPhase() == Runtime::Phase::kInPostponed
                 ? support::Region::kPostponed
                 : support::Region::kObserved);
}

void RuntimeEffects::KeepViolationReport(
    void* made, DeferredEffects& matures_in, const AssertionControl& control) {
  const CapturedControl queued_under{
      .control = &control, .generation = control.Generation()};
  // Once the simulation is over no region runs, so the report matures as it is
  // made.
  if (AsRuntime(*this).CurrentPhase() == Runtime::Phase::kOver) {
    const OwnedEffect report = matures_in.Take(made);
    if (queued_under.Holds()) report.Call();
    return;
  }
  // The condition kept on the report holds it, so the two end together,
  // whether or not the condition lets it run; the report's own place in the
  // order is never committed, since the condition stands in it. LRM 12.4.2.1:
  // a pass that no longer stands is a flush point the process reached before
  // this report could mature, and only a Kill of its control withdraws one
  // made on no thread (LRM 20.11).
  matures_in.Emplace([validity = ViolationReportValidity(*this), queued_under,
                      report = matures_in.Take(made)] {
    if (validity.Holds() && queued_under.Holds()) {
      report.Call();
    }
  });
}

void RuntimeEffects::KeepPendingInstance(
    void* made, DeferredEffects& observed, const AssertionControl& control) {
  const CapturedControl queued_under{
      .control = &control, .generation = control.Generation()};
  // Maturing tests every source once and drops the record, so what the
  // instance then starts is beyond any later flush or `disable` (LRM
  // 16.14.6.4).
  observed.Emplace([validity = AssertionReportValidity(*this, control),
                    queued_under, instance = observed.Take(made)] {
    if (validity.Holds() && queued_under.Holds()) instance.Call();
  });
}

void RuntimeEffects::SubmitDeferredObserved(
    Coroutine<void> body, const AssertionControl& control) {
  RequireObservedRegionsAhead(*this, control);
  // LRM 16.4.1: the report is queued now and matures in Observed only if every
  // source it recorded still stands, then runs its action in the Reactive
  // region. Maturing discards the record, so the committed Reactive effect is
  // beyond the reach of any later flush, `disable` or Kill.
  Submit(
      Now(), support::Region::kObserved,
      [this, validity = AssertionReportValidity(*this, control),
       queued_under =
           CapturedControl{
               .control = &control, .generation = control.Generation()},
       action = StartWhenDue(*this, std::move(body))] mutable {
        if (!validity.Holds() || !queued_under.Holds()) return;
        Submit(Now(), support::Region::kReactive, std::move(action));
      });
}

void RuntimeEffects::SubmitDeferredFinal(
    Coroutine<void> body, const AssertionControl& control) {
  // Once the simulation is over no region runs, so the report matures as it is
  // reached and its action runs at once, inside what reached it, as an
  // execution of no lineage.
  if (AsRuntime(*this).CurrentPhase() == Runtime::Phase::kOver) {
    RunDetached(std::move(body));
    return;
  }
  auto action = StartWhenDue(*this, std::move(body));
  const CapturedControl queued_under{
      .control = &control, .generation = control.Generation()};
  // LRM 16.4.1: a final deferred assertion matures and runs in the Postponed
  // region, still withdrawn by anything that invalidated a source it recorded
  // before then. Nothing runs after the Postponed region in its slot, so
  // maturing and running are the one region.
  Submit(
      Now(), support::Region::kPostponed,
      [validity = AssertionReportValidity(*this, control), queued_under,
       action = std::move(action)] mutable {
        if (validity.Holds() && queued_under.Holds()) action();
      });
}

void RuntimeEffects::KeepDeferredObserved(
    void* made, DeferredEffects& matures_in, const AssertionControl& control) {
  // What is made has to be ended whatever happens, so it is taken before the
  // check that refuses it.
  OwnedEffect action = matures_in.Take(made);
  RequireObservedRegionsAhead(*this, control);
  const CapturedControl queued_under{
      .control = &control, .generation = control.Generation()};
  // As a body that can stop is queued, matured in Observed and run in
  // Reactive (LRM 16.4.1).
  matures_in.Emplace([this, validity = AssertionReportValidity(*this, control),
                      queued_under,
                      action = CallWhenDue(*this, std::move(action))] mutable {
    if (!validity.Holds() || !queued_under.Holds()) return;
    Submit(Now(), support::Region::kReactive, std::move(action));
  });
}

void RuntimeEffects::KeepDeferredFinal(
    void* made, DeferredEffects& matures_in, const AssertionControl& control) {
  auto action = CallWhenDue(*this, matures_in.Take(made));
  // Once the simulation is over no region runs, so the action is called as it
  // is reached, inside what reached it.
  if (AsRuntime(*this).CurrentPhase() == Runtime::Phase::kOver) {
    action();
    return;
  }
  const CapturedControl queued_under{
      .control = &control, .generation = control.Generation()};
  matures_in.Emplace([validity = AssertionReportValidity(*this, control),
                      queued_under, action = std::move(action)] mutable {
    if (validity.Holds() && queued_under.Holds()) action();
  });
}

namespace {

// The control a task's `control_type` asks for (LRM Table 20-5), none where
// the table gives none, which the run is told of and goes on past.
auto ControlTypeOf(RuntimeEffects& effects, std::int64_t control_type)
    -> std::optional<support::AssertionControlType> {
  if (control_type <
          static_cast<std::int64_t>(support::AssertionControlType::kLock) ||
      control_type > static_cast<std::int64_t>(
                         support::AssertionControlType::kVacuousOff)) {
    effects.Diagnostic().Report(
        Severity::kWarning,
        base::DiagMessage(
            "the assertion control type {} is none the standard defines; the "
            "call is ignored",
            control_type));
    return std::nullopt;
  }
  return static_cast<support::AssertionControlType>(control_type);
}

// A selection mask, as the bits of its low byte: Tables 20-6 and 20-7 give no
// meaning to a higher one.
auto MaskOf(std::int64_t mask) -> std::uint64_t {
  return static_cast<std::uint64_t>(mask) & 0xFFU;
}

}  // namespace

auto RuntimeEffects::AssertionControlsOfTheRun() -> AssertionControls& {
  return AsRuntime(*this).assertion_controls_;
}

void RuntimeEffects::AssertControlOfDesign(
    std::int64_t control_type, std::int64_t types, std::int64_t directives,
    std::int64_t levels, base::SourceLocation at) {
  const base::SourceLocationScope bound(at);
  const auto control = ControlTypeOf(*this, control_type);
  if (!control.has_value()) return;
  Runtime& rt = AsRuntime(*this);
  rt.assertion_controls_.ApplyToDesign(
      rt.DesignRoot(), *control, MaskOf(types), MaskOf(directives), levels);
}

void RuntimeEffects::AssertControlOfScope(
    Scope* scope, std::int64_t control_type, std::int64_t types,
    std::int64_t directives, std::int64_t levels, base::SourceLocation at) {
  const base::SourceLocationScope bound(at);
  const auto control = ControlTypeOf(*this, control_type);
  if (!control.has_value()) return;
  AsRuntime(*this).assertion_controls_.ApplyToScope(
      *scope, *control, MaskOf(types), MaskOf(directives), levels);
}

void RuntimeEffects::AssertControlOfBlock(
    const CancellationTarget* block, std::int64_t control_type,
    std::int64_t types, std::int64_t directives, base::SourceLocation at) {
  const base::SourceLocationScope bound(at);
  const auto control = ControlTypeOf(*this, control_type);
  if (!control.has_value()) return;
  AsRuntime(*this).assertion_controls_.ApplyToBlock(
      *block, *control, MaskOf(types), MaskOf(directives));
}

void RuntimeEffects::AssertControlOfLoop(
    const LoopBlocks* blocks, std::int64_t control_type, std::int64_t types,
    std::int64_t directives, std::int64_t levels, base::SourceLocation at) {
  const base::SourceLocationScope bound(at);
  const auto control = ControlTypeOf(*this, control_type);
  if (!control.has_value()) return;
  AssertionControls& controls = AsRuntime(*this).assertion_controls_;
  blocks->ForEach([&](Scope& block) {
    controls.ApplyToScope(
        block, *control, MaskOf(types), MaskOf(directives), levels);
  });
}

namespace {

// The extent of telling one occurrence to the waits it reaches, which ends
// however the telling does. What it wakes to run at it runs once the outermost
// such extent has ended.
class TellingAnOccurrence {
 public:
  explicit TellingAnOccurrence(int& depth) : depth_(depth) {
    ++depth_;
  }
  TellingAnOccurrence(const TellingAnOccurrence&) = delete;
  auto operator=(const TellingAnOccurrence&) -> TellingAnOccurrence& = delete;
  TellingAnOccurrence(TellingAnOccurrence&&) = delete;
  auto operator=(TellingAnOccurrence&&) -> TellingAnOccurrence& = delete;
  ~TellingAnOccurrence() {
    --depth_;
  }

 private:
  int& depth_;
};

}  // namespace

// What an occurrence woke to run at it runs in the order it was woken, which is
// the order its waits were reached in, and what waits again while running
// waits behind every wait already reached; so executions stopped at one event
// control run, at each occurrence they wait out, in the order they stopped
// there. A clocking block's drives land in the order they were made by this
// (LRM 14.16.2). The callbacks of foreign code an occurrence made due run in
// that order too, from the place the first of them was reached.
void RuntimeEffects::RunWokenAtTheOccurrence() {
  Runtime& rt = AsRuntime(*this);
  if (rt.occurrences_being_told_ != 0 || rt.woken_at_the_occurrence_.empty()) {
    return;
  }
  RunEachWokenAtTheOccurrence();
  // They ran inside a statement of what is running, and one of them may have
  // ended it, as a covergroup's sampling that kills the process does (LRM 9.7,
  // 19.3). Asked once all have run, since the occurrence is each one's.
  TakeDepartureIfDue(*this);
}

void RuntimeEffects::RunEachWokenAtTheOccurrence() {
  Runtime& rt = AsRuntime(*this);
  while (!rt.woken_at_the_occurrence_.empty()) {
    std::vector<std::variant<Schedulable*, VpiCallbacks*>> woken;
    woken.swap(rt.woken_at_the_occurrence_);
    for (const std::variant<Schedulable*, VpiCallbacks*>& each : woken) {
      std::visit(
          Overloaded{
              [&](Schedulable* scheduled) {
                if constexpr (kKeepsStatistics) {
                  ++TheKeptWork().counts.executions_run_at_the_occurrence;
                }
                const ProcedureRunUnderWay<kKeepsStatistics> counted(
                    *scheduled);
                scheduled->RunAtTheOccurrence(rt);
              },
              [](VpiCallbacks* callbacks) { callbacks->RunDue(); }},
          each);
    }
  }
}

void RuntimeEffects::RunCallbacksAtTheOccurrence(VpiCallbacks& callbacks) {
  AsRuntime(*this).woken_at_the_occurrence_.emplace_back(&callbacks);
  RunWokenAtTheOccurrence();
}

namespace {

// An occurrence reached a wait. Where nothing is stopped there it is no event
// for it, but for the wait of a continuous process, which keeps a change made
// while the process executes (LRM 4.9.1, 9.4.2).
void CountReachedWhileNotWaiting(const WatchingAwaiter& wait) {
  if constexpr (kKeepsStatistics) {
    if (wait.Parked() == nullptr && !wait.RunsAgainOnAChangeItMakes()) {
      TheKeptWork().CountReachedWhileNotWaiting(wait);
    }
  }
}

// Tells the observer of `membership` that an occurrence reached it, which what
// the occurrence was does not show to have passed it by.
void Reach(RuntimeEffects& effects, WaitMembership& membership) {
  std::visit(
      Overloaded{
          [&](WatchingAwaiter* awaiter) {
            CountReachedWhileNotWaiting(*awaiter);
            if (Activation* woken = awaiter->WokenBy(membership)) {
              effects.Wake(woken);
            }
          },
          [&](Reaction* reaction) {
            membership.reached_since_asked = true;
            reaction->Reached(effects, membership);
          },
          [&](Fanout* fanout) { fanout->Reached(effects); },
          [&](ClockedEdge* edge) { edge->Reached(effects); },
          [&](ProgramThreads* program) { program->RootsEnded(effects); },
          [&](PropertyEvaluationAwaiter* awaiter) {
            awaiter->Reached(membership);
          },
          [](DumpWatch* watch) { watch->Reached(); },
          [](CallbackWatch* watch) { watch->Reached(); }},
      membership.observer.Get());
}

// A wait told an occurrence whatever it was.
void CountReached() {
  if constexpr (kKeepsStatistics) {
    ++TheKeptWork().counts.memberships_reached;
  }
}

// Tells each reaction told through `enrolled` of a change of what it writes. A
// reaction takes every such membership of its own off its place, of which the
// list may hold several where the reaction writes one part under two names, so
// each is looked for from the front.
[[gnu::noinline]] void TellWritersOf(
    RuntimeEffects& effects, IntrusiveHList<WaitMembership>& enrolled) {
  const auto next = [&] {
    return enrolled.ForEachWhile([](const WaitMembership& membership) {
      return !membership.reads.IsEmpty();
    });
  };
  for (WaitMembership* told = next(); told != nullptr; told = next()) {
    told->observer.GetIf<Reaction>()->OutputChanged(effects, *told);
  }
}

// Has `walk`, which visits waits on `enrolled`, reach each that `told` answers
// true of. A reaction told there of a change of what it writes waits for
// nothing by it, and is told once the walk has ended, since it takes others off
// the list and puts others on.
template <class Walk, class Told>
void TellWaits(
    RuntimeEffects& effects, IntrusiveHList<WaitMembership>& enrolled,
    Walk walk, Told told) {
  bool tells_a_writer = false;
  walk([&](WaitMembership& membership) {
    CountReached();
    if (membership.reads.IsEmpty()) {
      tells_a_writer = true;
    } else if (told(membership)) {
      Reach(effects, membership);
    }
  });
  if (tells_a_writer) [[unlikely]] {
    TellWritersOf(effects, enrolled);
  }
}

}  // namespace

void RuntimeEffects::TellChange(
    IntrusiveHList<WaitMembership>& enrolled, bool accumulated) {
  TellWaits(
      *this, enrolled, [&](const auto& visit) { enrolled.ForEach(visit); },
      [&](const WaitMembership& membership) {
        return !accumulated || !ToldPerInterval(membership);
      });
}

void RuntimeEffects::WakeParkedOn(IntrusiveHList<WaitMembership>& enrolled) {
  if constexpr (kKeepsStatistics) {
    ++TheKeptWork().counts.changes_told;
  }
  WakeEach(enrolled);
}

// What being reached alone places in a queue is placed in the walk itself,
// which then runs nothing of the design and places nothing at the occurrence,
// so it needs no extent of telling. The first wait that asks for more is told
// with every one after it as any occurrence tells them.
void RuntimeEffects::WakeEach(IntrusiveHList<WaitMembership>& enrolled) {
  WaitMembership* const rest =
      enrolled.ForEachWhile([this](WaitMembership& membership) {
        if (!membership.IsQueuedByReaching() || membership.reads.IsEmpty()) {
          return false;
        }
        CountReached();
        Reach(*this, membership);
        return true;
      });
  if (rest != nullptr) {
    TellFrom(enrolled, *rest);
  }
}

void RuntimeEffects::TellFrom(
    IntrusiveHList<WaitMembership>& enrolled, WaitMembership& first) {
  {
    const TellingAnOccurrence telling(AsRuntime(*this).occurrences_being_told_);
    TellWaits(
        *this, enrolled,
        [&](const auto& visit) { enrolled.ForEachFrom(first, visit); },
        [](const WaitMembership&) { return true; });
  }
  RunWokenAtTheOccurrence();
}

void RuntimeEffects::WakeParkedOn(
    Observable& place, const PartPath& written, const Change& change) {
  const bool accumulated = false;
  WakeParkedOn(place, written, change, accumulated);
}

void RuntimeEffects::WakeParkedOn(
    Observable& place, const PartPath& written, const Change& change,
    bool accumulated) {
  if (written.IsWhole() && !change.ReachesNothing()) {
    if (!place.HasObserverRecord()) {
      if (!place.Quiet()) {
        place.WakeReachedAlone();
      }
      return;
    }
    if (place.EveryWaitOnAPartIsReachedAlone()) {
      place.PlaceReadersOfMoved(*this, change);
      place.WakeEveryWait(*this);
      return;
    }
  }
  if constexpr (kKeepsStatistics) {
    ++TheKeptWork().counts.changes_told;
  }
  {
    const TellingAnOccurrence telling(AsRuntime(*this).occurrences_being_told_);
    place.TellChange(*this, written, change, accumulated);
  }
  RunWokenAtTheOccurrence();
}

void RuntimeEffects::TellOneOccurrence(base::FunctionRef<void()> tell) {
  {
    const TellingAnOccurrence telling(AsRuntime(*this).occurrences_being_told_);
    tell();
  }
  RunWokenAtTheOccurrence();
}

void RuntimeEffects::TellIntervalChange(
    IntrusiveHList<WaitMembership>& enrolled) {
  enrolled.ForEach([&](WaitMembership& membership) {
    CountReached();
    if (ToldPerInterval(membership)) {
      Reach(*this, membership);
    }
  });
}

// What runs on no thread -- a deferred effect, a timer -- or nothing at all
// runs no combinational procedure, so in no interval.
auto RuntimeEffects::IntervalOpen() const -> bool {
  const Runner* const running = RunningExecution();
  return running != nullptr &&
         running->Context().RunsCombinationalLogicPerInterval();
}

auto RuntimeEffects::StorageForEffects() -> EffectStorage& {
  return AsRuntime(*this).effect_storage_;
}

auto RuntimeEffects::StorageForNetUpdates() -> NetUpdateStorage& {
  return AsRuntime(*this).net_update_storage_;
}

void RuntimeEffects::JoinInterval(IntervalAccumulator& accumulator) {
  AsRuntime(*this).interval_accumulators_.PushBack(accumulator);
}

// Telling queues what it wakes and runs nothing, so a wait woken here runs
// after the execution, wherever the interval ends. An accumulator leaves the
// list before it is told and is emptied however telling ends, so one a telling
// raised in is left keeping nothing and linked nowhere.
void RuntimeEffects::EndInterval() {
  Runtime& runtime = AsRuntime(*this);
  while (IntervalAccumulator* accumulator =
             runtime.interval_accumulators_.PopFront()) {
    for (const PartOriginalAt& kept : accumulator->parts) {
      if (const std::optional<Change> change = kept.original->Changed()) {
        if constexpr (kKeepsStatistics) {
          ++TheKeptWork().counts.changes_told;
        }
        accumulator->place->TellIntervalChange(*this, kept.at, *change);
      }
    }
    for (BitsOriginalAt& kept : accumulator->bits) {
      if (const std::optional<Change> change = kept.bits.Changed()) {
        if constexpr (kKeepsStatistics) {
          ++TheKeptWork().counts.changes_told;
        }
        accumulator->place->TellIntervalChange(*this, kept.at, *change);
      }
    }
    accumulator->parts.clear();
    accumulator->bits.clear();
  }
}

auto RuntimeEffects::Bound() -> BoundMembers& {
  return AsRuntime(*this).bound_members_;
}

auto RuntimeEffects::InterfacePorts() -> InterfacePortConnections& {
  return AsRuntime(*this).interface_ports_;
}

auto RuntimeEffects::ScopesOfClass(const abi::ObjectDefinition* cls)
    -> std::span<Scope* const> {
  Runtime& runtime = AsRuntime(*this);
  const auto known = runtime.scopes_of_class_.find(cls);
  if (known != runtime.scopes_of_class_.end()) return known->second;
  std::vector<Scope*> found;
  const auto walk = [&](const auto& self, Scope& scope) -> void {
    if (IsOfClass(scope.definition, cls)) found.push_back(&scope);
    scope.ForEachChild([&](Scope& child) { self(self, child); });
  };
  walk(walk, runtime.DesignRoot());
  return runtime.scopes_of_class_.emplace(cls, std::move(found)).first->second;
}

auto ScopesOfClassCount(
    RuntimeEffects& runtime, const abi::ObjectDefinition* cls) -> std::int64_t {
  return static_cast<std::int64_t>(runtime.ScopesOfClass(cls).size());
}

auto ScopeOfClassAt(
    RuntimeEffects& runtime, const abi::ObjectDefinition* cls,
    std::int64_t position) -> Scope* {
  const std::span<Scope* const> scopes = runtime.ScopesOfClass(cls);
  if (position < 0 || std::cmp_greater_equal(position, scopes.size())) {
    throw InternalError(
        "ScopeOfClassAt: a position past the scopes of a class was asked for "
        "-- please report this as a bug");
  }
  return scopes[static_cast<std::size_t>(position)];
}

auto ClaimPortConnection(
    RuntimeEffects& runtime, const Scope* instance, std::int64_t port) -> bool {
  return runtime.InterfacePorts().Claim(*instance, port);
}

auto RuntimeEffects::Carried() -> CarriedDrives& {
  return AsRuntime(*this).carried_drives_;
}

void RuntimeEffects::AnotherDecides(
    const Observable& place, RunsApartBecause why) {
  AsRuntime(*this).joined_reactions_.AnotherDecides(place, why);
}

auto RuntimeEffects::ResolvingProgramScope() const -> bool {
  return AsRuntime(*this).resolving_program_scope_;
}

void RuntimeEffects::DriveContinuously(const VariableCell& variable) {
  AsRuntime(*this).driven_continuously_.insert(&variable);
}

auto RuntimeEffects::DrivenContinuously(const VariableCell& variable) const
    -> bool {
  return AsRuntime(*this).driven_continuously_.contains(&variable);
}

void RuntimeEffects::EndRun(std::string_view task, std::int64_t finish_number) {
  Runtime& rt = AsRuntime(*this);
  rt.ReportSimulationControl(task, static_cast<int>(finish_number));
  rt.RequestSimulationEnd();
}

void ReportRaisedError(
    RuntimeEffects& effects, const std::exception_ptr& raised) {
  Runtime& rt = AsRuntime(effects);
  // Asked rather than looked at: an exception put away as an `exception_ptr`
  // answers what it is only by being raised again into a handler. A control
  // effect is not derived from this hierarchy (LRM 9.6.2), so one arriving here
  // left its owner: that is a defect of the tool, and it surfaces rather than
  // being reported as something the design did.
  try {
    std::rethrow_exception(raised);
  } catch (const SimulationError& error) {
    const base::DiagMessage message("{}", error.what());
    switch (error.CausedBy()) {
      case SimulationError::Cause::kTheDesign:
        rt.ReportDesignError(error.At(), message);
        break;
      case SimulationError::Cause::kTheTool:
        rt.ReportToolLimit(error.At(), message);
        break;
    }
  } catch (const InternalError& error) {
    rt.ReportInternalError(error.At(), error.Invariant());
  } catch (const std::exception& escaped) {
    const InternalError unhandled = UnhandledException(escaped);
    rt.ReportInternalError(unhandled.At(), unhandled.Invariant());
  }
}

void RequireCallerMayScheduleAfterReturn(
    RuntimeEffects& effects, base::SourceLocation at) {
  if (!CreatedByInitialOrAlways(AsRuntime(effects).RunningContext().creator)) {
    const base::SourceLocationScope bound(at);
    throw SimulationError(
        "a function cannot schedule what takes effect after it returns "
        "unless the thread calling it was created by an initial or always "
        "procedure or a fork of one");
  }
}

auto RuntimeEffects::Spawn(Coroutine<void> coroutine)
    -> std::shared_ptr<RuntimeProcess> {
  RuntimeProcess* const spawner = RunningProcess();
  if (spawner == nullptr) {
    throw InternalError(
        "RuntimeEffects::Spawn: no ambient process to parent the branch to");
  }
  RuntimeProcess& parent = *spawner;
  // Hierarchical seeding (LRM 18.14.1): the branch's generator is taken out of
  // the spawner's, so a whole subtree of threads follows from the seed of the
  // one at its root and the order the branches then run in does not move any
  // of it.
  auto child = CoroutineProcess::Create(
      parent.Context().ForStarted(), std::move(coroutine),
      parent.Generator().Split());
  Activation* const activation = child->Thread().TopActivation();
  child->RecordStartedInside(parent, *RunningExecution());
  parent.Children().Adopt(child);
  Schedule(Now(), child->Context().regions.active, activation);
  return child;
}

void RuntimeEffects::RunDetached(Coroutine<void> coroutine) {
  StartDetached(
      std::move(coroutine), AsRuntime(*this).RunningContext().WithoutLineage());
}

namespace {

auto LandOnceDue(
    RuntimeEffects* effects, Coroutine<void> due,
    OwnedClosure<support::EffectSignature> update, std::uint64_t turn)
    -> Coroutine<void> {
  co_await std::move(due);
  effects->NbaEffects(1)->EmplaceInTurn(turn, std::move(update));
}

}  // namespace

void RuntimeEffects::SubmitNbaOnceDue(
    Coroutine<void> due, OwnedClosure<support::EffectSignature> update) {
  RunDetached(LandOnceDue(
      this, std::move(due), std::move(update), StorageForEffects().TakeTurn()));
}

void RuntimeEffects::RunObserving(Coroutine<void> coroutine) {
  StartDetached(
      std::move(coroutine),
      AsRuntime(*this).RunningContext().WokenAtTheOccurrence());
}

void RuntimeEffects::StartDetached(
    Coroutine<void> coroutine, const ExecutionContext& context) {
  Runtime& rt = AsRuntime(*this);
  // What it waits for is evaluated there and again at each candidacy, so it
  // draws from a generator of its own. No thread creates it, so that generator
  // is one whatever reached the statement hands over, and that one's draws do
  // not move (LRM 18.14).
  auto execution = CoroutineProcess::Create(
      context, std::move(coroutine), Running().HandOff());
  Activation* const activation = execution->Thread().TopActivation();
  // No lineage and no record of a target it was started inside: the standard
  // makes a process of neither an update it carries out nor a covergroup's
  // sampling, so nothing that names processes may find it (LRM 9.6.1, 9.6.3).
  // What keeps it alive until it ends is therefore the runtime itself.
  rt.AdoptProcess(execution);
  // Reached before the regions have begun -- a static initialization making a
  // covergroup sampled on its event (LRM 19.3) -- it starts with the
  // processes, since nothing it waits for can happen before they run.
  if (rt.CurrentPhase() == Runtime::Phase::kBringingUp) {
    Schedule(Now(), execution->Context().regions.active, activation);
    return;
  }
  // It runs now, as the statement that reached it, until it first waits: the
  // statement executes the control it carries (LRM 9.4.5). So the object an
  // event names and the value a change is measured from are those of that
  // moment, a change the process makes after the statement is one the wait
  // sees, an error evaluating the control is the statement's, and what
  // evaluating it ended runs no further.
  activation->RunAtTheOccurrence(*this);
  TakeDepartureIfDue(*this);
}

void RuntimeEffects::SubmitAtRunEnd(
    OwnedClosure<support::EffectSignature> closure) {
  Runtime& rt = AsRuntime(*this);
  rt.at_run_end_.push_back(
      OwedAtRunEnd{
          .procedure = rt.RunningProcedure(), .call = std::move(closure)});
}

auto RuntimeEffects::RunningProcess() -> RuntimeProcess* {
  Runner* const running = RunningExecution();
  return running != nullptr ? running->Process() : nullptr;
}

auto RuntimeEffects::RunningProcessIfMade() -> RuntimeProcess* {
  Runner* const running = RunningExecution();
  return running != nullptr ? running->ProcessIfMade() : nullptr;
}

auto RuntimeEffects::RunningExecution() -> Runner* {
  return AsRuntime(*this).running_.load(std::memory_order_relaxed);
}

auto RuntimeEffects::RunningExecution() const -> const Runner* {
  return AsRuntime(*this).running_.load(std::memory_order_relaxed);
}

auto RuntimeEffects::RunningThread() -> CoroutineThread& {
  Runner* const running = RunningExecution();
  if (running != nullptr) {
    switch (running->Kind()) {
      case RunnerKind::kCoroutineThread:
        return static_cast<CoroutineThread&>(*running);
      case RunnerKind::kReaction:
      case RunnerKind::kCalledProcess:
      case RunnerKind::kNoThreadRun:
        break;
    }
  }
  throw InternalError(
      "RuntimeEffects::RunningThread: what runs is no frame, and only a "
      "frame stops or calls what may -- please report this as a bug");
}

auto RuntimeEffects::Running() -> RunningState& {
  RunningState* running = TryRunning();
  if (running == nullptr) {
    throw InternalError(
        "RuntimeEffects::Running: a generated body reached the runtime with no "
        "process running and nothing running on no thread -- please report "
        "this as a bug");
  }
  return *running;
}

auto TakeNoThreadContext(RuntimeEffects& effects) -> NoThreadContext {
  return NoThreadContext{
      .context = AsRuntime(effects).RunningContext().WithoutLineage(),
      .generator = effects.Running().HandOff()};
}

void NoThreadContext::Enter() const {
  AsRuntime(CurrentRuntime()).EnterNoThread(*this);
}

auto RuntimeEffects::TryRunning() -> RunningState* {
  Runner* const running = RunningExecution();
  return running != nullptr ? &running->State() : nullptr;
}

auto RuntimeEffects::Seed() const -> RunSeed {
  return AsRuntime(*this).seed_;
}

auto RuntimeEffects::UnseededRandomSeed() -> std::int32_t& {
  return AsRuntime(*this).unseeded_random_seed_;
}

void RuntimeEffects::ReportDesignFailure(const base::DiagMessage& message) {
  AsRuntime(*this).ReportDesignError(
      base::BoundSourceLocation(message.Text()), message);
}

void RuntimeEffects::ReportDesignFailure(
    base::NoSourceLocation no_location, const base::DiagMessage& message) {
  AsRuntime(*this).ReportDesignError(
      static_cast<base::SourceLocation>(no_location), message);
}

auto RuntimeEffects::Now() const -> SimTime {
  return AsRuntime(*this).now_;
}

auto RuntimeEffects::SimulationStarted() const noexcept -> bool {
  return AsRuntime(*this).simulation_started_;
}

auto RuntimeEffects::GlobalPrecisionPower() const -> std::int8_t {
  return AsRuntime(*this).global_precision_power_;
}

auto RuntimeEffects::TicksOf(
    SimDuration steps, std::int8_t unit_power,
    std::int8_t precision_power) const -> SimDuration {
  return AsRuntime(*this).tick_scale_.Ticks(steps, unit_power, precision_power);
}

auto RuntimeEffects::TimeFormat() const -> const value::TimeFormat& {
  return AsRuntime(*this).time_format_;
}

void RuntimeEffects::SetTimeFormat(
    std::int64_t units_power, std::int64_t precision,
    const value::String& suffix, std::int64_t min_width) {
  AsRuntime(*this).time_format_ = value::TimeFormat{
      .units_power = static_cast<std::int8_t>(units_power),
      .precision = static_cast<std::int32_t>(precision),
      .suffix = std::string(suffix.View()),
      .min_width = static_cast<std::int32_t>(min_width)};
}

void RuntimeEffects::ResetTimeFormat() {
  Runtime& rt = AsRuntime(*this);
  rt.time_format_ = value::TimeFormat{};
  rt.time_format_.units_power = rt.global_precision_power_;
}

}  // namespace lyra::runtime
