#include "lyra/runtime/runtime.hpp"

#include <algorithm>
#include <array>
#include <atomic>
#include <cstddef>
#include <cstdint>
#include <ctime>
#include <exception>
#include <expected>
#include <format>
#include <fstream>
#include <functional>
#include <limits>
#include <map>
#include <memory>
#include <optional>
#include <ranges>
#include <span>
#include <string>
#include <string_view>
#include <tuple>
#include <unordered_map>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/base/diag_message.hpp"
#include "lyra/base/function_ref.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/output_stream.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/peak_memory.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/access_report.hpp"
#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/clocked_processes.hpp"
#include "lyra/runtime/closure.hpp"
#include "lyra/runtime/coroutine.hpp"
#include "lyra/runtime/demanded_waits.hpp"
#include "lyra/runtime/design.hpp"
#include "lyra/runtime/diagnostic.hpp"
#include "lyra/runtime/file_table.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/joined_reactions.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/name_lookup.hpp"
#include "lyra/runtime/net.hpp"
#include "lyra/runtime/owned_call.hpp"
#include "lyra/runtime/program_threads.hpp"
#include "lyra/runtime/randomize_descriptions.hpp"
#include "lyra/runtime/reaction_order.hpp"
#include "lyra/runtime/region.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/run_optimizations.hpp"
#include "lyra/runtime/run_options.hpp"
#include "lyra/runtime/run_queue.hpp"
#include "lyra/runtime/run_work.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/runtime_process.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/scope.hpp"
#include "lyra/runtime/signal_watcher.hpp"
#include "lyra/runtime/sim_time.hpp"
#include "lyra/runtime/time_slot.hpp"
#include "lyra/runtime/timer.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/vpi_callbacks.hpp"
#include "lyra/runtime/vpi_object.hpp"
#include "lyra/runtime/vpi_variable.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/callable_bounds.hpp"
#include "lyra/support/file_descriptor.hpp"
#include "lyra/support/region.hpp"
#include "lyra/support/scope_execution.hpp"
#include "lyra/support/start_kind.hpp"
#include "lyra/support/waits_on_every_input.hpp"
#include "lyra/value/string.hpp"

namespace lyra::runtime {

namespace {

// What the run has cost the processor so far.
auto ProcessorSeconds() -> double {
  return static_cast<double>(std::clock()) /
         static_cast<double>(CLOCKS_PER_SEC);
}

auto Times(std::size_t count) -> std::string {
  return count == 1 ? "once" : std::format("{} times", count);
}

// A procedure no process is running in force for as long as what it asked for
// runs, however that is left. What runs reports for that procedure, and is
// charged to it.
class RunningAnEffect {
 public:
  RunningAnEffect(std::atomic<ProcedureRef>& in_force, ProcedureRef made_by)
      : in_force_(&in_force),
        outer_(in_force.load(std::memory_order_relaxed)),
        charged_(made_by) {
    in_force.store(made_by, std::memory_order_release);
  }
  ~RunningAnEffect() {
    in_force_->store(outer_, std::memory_order_release);
  }

  RunningAnEffect(const RunningAnEffect&) = delete;
  auto operator=(const RunningAnEffect&) -> RunningAnEffect& = delete;
  RunningAnEffect(RunningAnEffect&&) = delete;
  auto operator=(RunningAnEffect&&) -> RunningAnEffect& = delete;

 private:
  std::atomic<ProcedureRef>* in_force_;
  ProcedureRef outer_;
  ChargedTo<kKeepsStatistics> charged_;
};

// Kept apart from the one call that can reach it, which every delay asks, so
// that the call pays nothing for building the error it never raises.
[[noreturn]] [[gnu::cold]] [[gnu::noinline]] void NoLaterSlotAtOrBeforeNow() {
  throw InternalError(
      "Runtime::LaterSlotAt: only a time after the current one has a later "
      "slot -- please report this as a bug");
}

// The regions LRM 4.5 executes, each of which runs its own events and those of
// the regions it moves into itself.
enum class Execution : std::uint8_t {
  kPreponed,
  kPreActive,
  kActive,
  kReactive,
  kPrePostponed,
  kPostponed,
};

// The region an execution runs and the regions whose events it moves into it,
// of which LRM 4.5 runs the earliest holding any next.
auto RegionsRun(Execution execution) -> RegionRange {
  using support::Region;
  switch (execution) {
    case Execution::kPreponed:
      return {Region::kPreponed, Region::kPreponed};
    case Execution::kPreActive:
      return {Region::kPreActive, Region::kPreActive};
    case Execution::kActive:
      return kActiveIteration;
    case Execution::kReactive:
      return kReactiveIteration;
    case Execution::kPrePostponed:
      return {Region::kPrePostponed, Region::kPrePostponed};
    case Execution::kPostponed:
      return {Region::kPostponed, Region::kPostponed};
  }
  throw InternalError("RegionsRun: unknown execution");
}

// The execution LRM 4.5 takes once none of the regions `done` runs holds
// anything, none where the slot is over.
auto NextExecution(Execution done, const TimeSlot& slot)
    -> std::optional<Execution> {
  if (!slot.MayHold(kEveryRegion)) {
    return std::nullopt;
  }
  switch (done) {
    case Execution::kPreponed:
      return Execution::kPreActive;
    case Execution::kPreActive:
      return Execution::kActive;
    case Execution::kActive:
      return Execution::kReactive;
    case Execution::kReactive:
      return slot.MayHold(kActiveIteration) ? Execution::kActive
                                            : Execution::kPrePostponed;
    case Execution::kPrePostponed:
      return slot.MayHold(kActiveIteration) || slot.MayHold(kReactiveIteration)
                 ? Execution::kActive
                 : Execution::kPostponed;
    case Execution::kPostponed:
      return std::nullopt;
  }
  throw InternalError("NextExecution: unknown execution");
}

auto PhaseDuring(Execution execution) -> Runtime::Phase {
  switch (execution) {
    case Execution::kPreActive:
      return Runtime::Phase::kInPreActive;
    case Execution::kPostponed:
      return Runtime::Phase::kInPostponed;
    case Execution::kPreponed:
    case Execution::kActive:
    case Execution::kReactive:
    case Execution::kPrePostponed:
      return Runtime::Phase::kRunningRegions;
  }
  throw InternalError("PhaseDuring: unknown execution");
}

}  // namespace

// Every effect runs inside one, and nearly none enters anything, so what it
// keeps is what was running as it began: whatever else installs what is running
// has given it back by the time the effect returns, so anything still standing
// then entered to run on no thread, and is left, innermost first.
class Runtime::NoThreadRunsScope {
 public:
  explicit NoThreadRunsScope(Runtime& runtime)
      : runtime_(&runtime), began_with_(runtime.RunningExecution()) {
  }
  NoThreadRunsScope(const NoThreadRunsScope&) = delete;
  auto operator=(const NoThreadRunsScope&) -> NoThreadRunsScope& = delete;
  NoThreadRunsScope(NoThreadRunsScope&&) = delete;
  auto operator=(NoThreadRunsScope&&) -> NoThreadRunsScope& = delete;
  ~NoThreadRunsScope() {
    while (runtime_->RunningExecution() != began_with_) {
      runtime_->LeaveNoThread();
    }
  }

 private:
  Runtime* runtime_;
  const Runner* began_with_;
};

Runtime::Runtime() : Runtime(RuntimeOptions{}) {
}

Runtime::Runtime(RuntimeOptions options)
    : command_line_(std::move(options.command_line)),
      warning_repeat_limit_given_(ReadNumberOption(
          command_line_.Plusargs(), RunOption::kWarningRepeatLimit)),
      event_limit_given_(
          ReadNumberOption(command_line_.Plusargs(), RunOption::kEventLimit)),
      seed_given_(ReadNumberOption(command_line_.Plusargs(), RunOption::kSeed)),
      event_limit_(EventLimitOf(event_limit_given_)),
      seed_(seed_given_.number.value_or(RunSeed::kDefault)),
      dumps_(command_line_.Plusargs()),
      randomize_settings_(command_line_.Plusargs()),
      randomize_descriptions_(std::make_unique<RandomizeDescriptions>()),
      optimizations_(command_line_.Plusargs()),
      order_(optimizations_.Enabled(RunOptimization::kOrderWakeups)),
      clocked_(optimizations_.Enabled(RunOptimization::kSkipIdleProcesses)) {
  diagnostic_.SetContextSource([this] { return ReportContext(); });
  BeginCountingEvents();
}

Runtime::~Runtime() = default;

void Runtime::BindDesign(std::unique_ptr<Design> design) {
  if (bound_) {
    throw InternalError("Runtime::BindDesign called more than once");
  }
  bound_ = true;
  design_ = std::move(design);
  // The root is handed over here, as every other scope is handed to its
  // parent, which is where its construction ends.
  if constexpr (kKeepsStatistics) {
    TheKeptWork().BuildingEnds(design_->Root());
  }
  // The whole tree already exists: the generated `$root` constructor built
  // the top-level units as its owned children, and each child built its
  // own subtree. Resolving is one top-down walk from the root that recurses
  // through the owned-children relation, so the design-wide barrier holds --
  // every scope resolves before any initializes.
  WalkResolve(design_->Root());
  EndResolution();
}

void Runtime::EndResolution() {
  if (resolution_ended_) {
    throw InternalError("Runtime::EndResolution called more than once");
  }
  resolution_ended_ = true;
  interface_ports_.DesignResolved();
  for (ConnectableNet* net : declared_nets_) {
    net->DesignResolved();
  }
  for (ConnectableNet* net : declared_nets_) {
    net->Settle();
  }
  declared_nets_ = {};
  carried_drives_.DesignResolved();
  // Each scope loads the types of instances its text names as it resolves, and
  // once every scope has, each is linked: what it extends and names is a type
  // of instances the whole tree reaches.
  run_time_classes_.Link();
}

auto Runtime::DesignRoot() -> Scope& {
  if (design_ == nullptr) {
    throw InternalError(
        "Runtime::DesignRoot: no design is bound -- please report this as a "
        "bug");
  }
  return design_->Root();
}

void Runtime::WalkResolve(Scope& scope) {
  switch (scope.Definition().Execution()) {
    case support::ScopeExecution::kDesign:
      resolving_program_scope_ = false;
      break;
    case support::ScopeExecution::kProgram:
      resolving_program_scope_ = true;
      break;
  }
  interface_ports_.ConnectAll(scope);
  scope.Resolve();
  scope.ForEachChild([this](Scope& child) { WalkResolve(child); });
}

void Runtime::WalkInitialize(Scope& scope) {
  scope.Initialize();
  scope.ForEachChild([this](Scope& child) { WalkInitialize(child); });
}

void Runtime::WalkActivate(Scope& scope) {
  scope.CreateProcesses();
  scope.ForEachChild([this](Scope& child) { WalkActivate(child); });
}

auto Runtime::Run() -> int {
  EnsureReadyToRun();
  ResolveGlobalTimePrecision();
  ReportIgnoredOptions();
  // Said before anything of the design runs, so that a run that fails, however
  // it does, has already said how to repeat it.
  if (seed_given_.number.has_value()) {
    diagnostic_.Line(
        std::format(
            "note: random values start from seed {}", *seed_given_.number));
  }
  dumps_.Begin(*this, design_->Root(), global_precision_power_);
  RunSimulation();
  // The dump file is complete once the run is: what it recorded is written
  // and the file ended, a failure to write it reported as the design's own.
  RunAsLanding(*this, [this] { dumps_.End(); });
  // What the run counted of its own work is complete once nothing of the design
  // runs any more.
  if constexpr (kKeepsStatistics) {
    WriteStatistics();
  }
  // Owed because the run is over, whichever way it ended: LRM 16.3 asks a tool
  // with no assertion API to report immediate cover results at the end of
  // simulation.
  ReportCoverage();
  // What the run wrote is delivered as it ends, and output lost while the
  // design was never told of it fails the run, as an output stream reports an
  // error its client never checked. A design that asks `$ferror` and is
  // answered handles the loss itself.
  const std::vector<LostOutput> lost = files_.Finish();
  for (const LostOutput& one : lost) {
    const std::array notes{base::DiagMessage(
        "ask '$ferror' after writing to handle it in the design")};
    diagnostic_.Report(
        base::kNoSourceLocation, Severity::kError,
        base::DiagMessage(
            "output written to {} was lost ({})", one.destination,
            one.refused.message()),
        notes);
  }
  // Said last, once nothing more can be reported.
  diagnostic_.ReportWarningsNotShown();
  return diagnostic_.ReportedFatal() ||
                 std::holds_alternative<ToolStopped>(state_) || !lost.empty()
             ? 1
             : 0;
}

void Runtime::RunSimulation() {
  try {
    // LRM 4: every scope initializes before any activates, so a time-zero
    // initializer reads bound endpoints and no process runs before all of
    // them have.
    //
    // Neither stretch runs in a process, so whatever leaves one lands here. An
    // initializer that ends the run -- by asking (LRM 20.2) or by an error of
    // the design (LRM 20.10) -- leaves the initialization itself, and what is
    // left of it does not run. The rest of the run still walks to its end --
    // creating a process runs none of its statements, and the final procedures
    // run because the simulation reached its end (LRM 9.2.3). Creating
    // processes is therefore left only by a failure of the tool, which is
    // reported and ends the run.
    RunAsLanding(*this, [this] { WalkInitialize(design_->Root()); });
    RunAsLanding(*this, [this] {
      WalkActivate(design_->Root());
      joined_reactions_.AllAreAdded();
    });
    // LRM 38.36.3: the beginning of the time-zero cycle, before any process
    // runs a statement.
    simulation_started_ = true;
    if (callbacks_ != nullptr) {
      callbacks_->ActionOccurred(
          SimulatorAction::kSimulationStarted, Occurrence{});
    }
    // The drives the run carries itself take the continuous drivers' turn
    // with every other (LRM 4.9.1).
    QueueStart(support::StartKind::kContinuousDriver, &carried_drives_);
    StartFrom(design_starting_, 0);
    StartFrom(program_starting_, 0);
    phase_ = Phase::kRunningRegions;

    while (std::holds_alternative<Running>(state_)) {
      ExecuteTimeSlot();
      // LRM 9.2.3: a run reaches the end of simulation time by exhausting its
      // work as much as by being asked to end.
      if (std::holds_alternative<Running>(state_) && !AdvanceToNextSlot()) {
        state_ = SimulationEnded{};
      }
    }

    phase_ = Phase::kOver;

    // LRM 9.2.3: a final procedure occurs at the end of simulation time. A tool
    // that cannot carry the run on has no such end to offer, and running the
    // design's procedures over a state known to be wrong, or one the standard
    // would have carried further, is not one.
    const bool ends_the_simulation = std::visit(
        Overloaded{
            [](const Running&) -> bool {
              throw InternalError(
                  "Runtime::RunSimulation: the region loop ended with the "
                  "simulation still running -- please report this as a bug");
            },
            [](const SimulationEnded&) { return true; },
            [](const ToolStopped&) { return false; }},
        state_);
    if (ends_the_simulation) {
      // An evaluation attempt still in flight is one no tick will settle now,
      // so it comes to what the finished trace says of it (Annex F.5.3.1) --
      // before the finals, which read what its statements wrote. What settling
      // one evaluates of the design runs on no thread, as what building the
      // design evaluates does.
      for (OwnedCall& settle : at_trace_end_) {
        if (std::holds_alternative<ToolStopped>(state_)) break;
        const NoThreadRunsScope ends(*this);
        EnterNoThread(NoThreadContext{});
        RunAsLanding(*this, settle);
      }
      if (!std::holds_alternative<ToolStopped>(state_)) {
        ExecuteFinalProcedures();
      }
      // What the design asked to have done once it is over -- writing the
      // coverage database (LRM 19.9) -- reads the same state the finals do,
      // and none of it is done once the tool has stopped the run, from inside
      // a final procedure or inside one of these.
      for (OwedAtRunEnd& owed : at_run_end_) {
        if (std::holds_alternative<ToolStopped>(state_)) break;
        const RunningAnEffect running(procedure_in_force_, owed.procedure);
        RunAsLanding(*this, owed.call);
      }
      // LRM 38.36.3: the simulation has ended, by running out of work or by
      // being asked to, and everything the design asked for at its end has
      // run.
      if (callbacks_ != nullptr &&
          !std::holds_alternative<ToolStopped>(state_)) {
        callbacks_->ActionOccurred(
            SimulatorAction::kSimulationEnded, Occurrence{});
      }
    }
  } catch (const std::exception&) {
    // A control effect is not derived from this hierarchy (LRM 9.6.2), so one
    // reaching here left its owner: that is a defect of the tool, and it
    // surfaces rather than being reported as something the design did.
    ReportRaisedError(*this, std::current_exception());
  }
  // No callback outlives the run that foreign code registered it with, and a
  // signal one trapped is handled as it was before, from here on.
  callbacks_.reset();
}

void Runtime::RequestSimulationEnd() {
  NoteEndRequest();
  // What is left of a region pass still runs after the tool stops the run, and
  // one of it asking to end does not make that the design's end, whose final
  // procedures would read a state already known to be wrong.
  if (!std::holds_alternative<ToolStopped>(state_)) {
    state_ = SimulationEnded{};
  }
}

void Runtime::RequestToolStop() {
  NoteEndRequest();
  state_ = ToolStopped{};
}

void Runtime::ReportDesignError(
    base::SourceLocation at, const base::DiagMessage& message) {
  diagnostic_.ReportAt(at, Severity::kFatal, message);
  RequestSimulationEnd();
  CallBackError(at, message);
}

void Runtime::ReportToolLimit(
    base::SourceLocation at, const base::DiagMessage& message) {
  diagnostic_.ReportAt(at, Severity::kFatal, message);
  RequestToolStop();
  CallBackError(at, message);
}

void Runtime::CallBackError(
    base::SourceLocation at, const base::DiagMessage& message) {
  // LRM 38.36.3 cbError: foreign code is called back with the error, which
  // `vpi_chk_error` then reports, once the run is ending by it.
  if (callbacks_ != nullptr) {
    callbacks_->ErrorReported(at, message);
  }
}

void Runtime::ReportInternalError(
    base::SourceLocation at, std::string_view invariant) {
  diagnostic_.ReportInternalError(at, invariant);
  RequestToolStop();
}

void Runtime::ReportHostError(std::string_view message) {
  diagnostic_.Line(std::format("error: {}", message));
  RequestToolStop();
}

void Runtime::ReportSimulationControl(
    std::string_view task, int finish_number) {
  // A finish number other than 0, 1 or 2 has no meaning in the standard, and
  // the front end accepts one (LRM 20.2). It prints what an omitted one prints.
  const int selected =
      finish_number < 0 || finish_number > 2 ? 1 : finish_number;
  if (selected == 0) {
    return;
  }
  base::StringOutputStream when;
  WriteTimestamp(when, CurrentTimestamp());
  std::string line = std::format(
      "{}: note: '{}' at time {}",
      SourceLocationText(base::BoundSourceLocation(task)), task,
      std::move(when).Text());
  // The most verbose number asks for statistics of the memory and the processor
  // time the run has used (LRM 20.2, Table 20-1).
  if (selected == 2) {
    line += std::format(", {:.3f}s of processor time", ProcessorSeconds());
    if (const std::optional<std::uint64_t> peak = base::PeakResidentSize()) {
      line += std::format(
          ", {:.1f} MiB of peak memory",
          static_cast<double>(*peak) / (1024 * 1024));
    }
  }
  diagnostic_.Line(line);
}

auto Runtime::CurrentTimestamp() const noexcept -> Timestamp {
  return {
      .ticks = now_.load(), .precision_power = global_precision_power_.load()};
}

auto Runtime::ReportContext() const noexcept -> DiagnosticDispatcher::Context {
  const ProcedureContext procedure = ProcedureOf(RunningProcedure());
  return {
      .scope = procedure.scope,
      .time = CurrentTimestamp(),
      .written_at = procedure.written_at};
}

auto Runtime::TakeEventOrGiveUpSlot() -> bool {
  if (events_left_once_checked_ == 0) {
    slot_given_up_ = true;
    ReportUnsettledSlot();
    return false;
  }
  --events_left_once_checked_;
  return true;
}

void Runtime::ReportUnsettledSlot() {
  // The standard carries a slot that never empties on for ever, calling it a
  // deadlock and a hang rather than an error (LRM 9.2.2.1, 12.7.6), so stopping
  // it is the tool's limit and no end of the simulation.
  ReportToolLimit(
      static_cast<base::SourceLocation>(base::kNoSourceLocation),
      base::DiagMessage(
          "the time step has not ended after {} event{}", event_limit_,
          event_limit_ == 1 ? "" : "s"));

  // Each procedure once, in the order they first ran, with how many times it
  // ran. The run's own work -- a connection's update, which only follows what
  // it copies -- is no procedure, and never what keeps a slot going alone.
  struct Counted {
    ProcedureContext procedure;
    std::size_t runs;
  };
  std::vector<Counted> counted;
  std::map<ProcedureId, std::size_t> index_of;
  std::size_t all_runs = 0;
  for (const ProcedureRef ran : noted_runs_.ran) {
    const ProcedureContext procedure = ProcedureOf(ran);
    if (procedure.id == kNoProcedure.id) {
      continue;
    }
    const auto [at, first] = index_of.try_emplace(procedure.id, counted.size());
    if (first) {
      counted.push_back(Counted{.procedure = procedure, .runs = 0});
    }
    ++counted.at(at->second).runs;
    ++all_runs;
  }
  // What keeps a slot going is what comes back most often, so that is named
  // first.
  std::ranges::stable_sort(counted, std::ranges::greater{}, &Counted::runs);

  const std::size_t named = std::min(counted.size(), kMaxNamedProcedures);
  const std::span<const Counted> shown = std::span{counted}.first(named);
  // Where a note on `procedure` is placed, as the text its line opens with.
  const auto placed_at = [](const ProcedureContext& procedure) {
    const std::string written_at = SourceLocationText(procedure.written_at);
    return written_at.empty() ? written_at : written_at + ": ";
  };
  // A namespace's initializer runs in no scope, and an action it started
  // keeps that.
  const auto in_scope = [](const ProcedureContext& procedure) {
    return procedure.scope == nullptr
               ? std::string{}
               : std::format(
                     " in '{}'",
                     std::string_view{
                         procedure.scope->HierarchicalPath().View()});
  };

  // Under each process, what wakes it that a process named writes, placed at
  // the writer: the steps of the loop, each found from what the writer's
  // definition states it writes and the waits the one woken stands in.
  std::vector<ProcedureId> procedures;
  for (const Counted& one : shown) {
    procedures.push_back(one.procedure.id);
  }
  WaitForEveryInput();
  const std::vector<ReactionOrder::Wake> wakes =
      order_.WakesAmong(reactions_, procedures);
  const std::unordered_map<WrittenStorage, std::string> storage_names =
      FullNamesByWrittenStorage(*this);
  for (const Counted& one : shown) {
    diagnostic_.Line(
        std::format(
            "{}note: this process{} ran {} in the last {} process run{}",
            placed_at(one.procedure), in_scope(one.procedure), Times(one.runs),
            all_runs, all_runs == 1 ? "" : "s"));
    for (const ReactionOrder::Wake& wake : wakes) {
      const auto name = storage_names.find(wake.storage);
      if (wake.woken != one.procedure.id || name == storage_names.end()) {
        continue;
      }
      const ProcedureContext& writer =
          std::ranges::find(shown, wake.writer, [](const Counted& counted) {
            return counted.procedure.id;
          })->procedure;
      diagnostic_.Line(
          std::format(
              "{}note: it is woken by '{}', which {}", placed_at(writer),
              name->second,
              wake.writer == wake.woken
                  ? std::string{"it writes itself"}
                  : std::format("the process{} writes", in_scope(writer))));
    }
  }
  if (named < counted.size()) {
    diagnostic_.Line(
        std::format("note: and {} more processes", counted.size() - named));
  }
  // The usual cause is two `always_comb` procedures each assigning a default
  // and then a value, each reading the other's output: every write is a
  // change, so each wakes the other however the execution ends.
  if (noted_runs_.ran_per_change_combinational_logic) {
    diagnostic_.Line(
        "note: an 'always_comb' or 'always_latch' is triggered by each change "
        "of what it reads, a value written and written back included; to "
        "trigger one only by the net change an execution of another leaves, "
        "build with '--coalesce-comb-updates'");
  }
  diagnostic_.Line(
      std::format(
          "note: if this time step would end, raise the limit with "
          "'+{}<count>'; 0 removes it",
          SpellingOf(RunOption::kEventLimit)));
}

void Runtime::ReportIgnoredOptions() {
  // No statement of the design wrote the command line.
  const auto warn = [&](const base::DiagMessage& message) {
    diagnostic_.Report(base::kNoSourceLocation, Severity::kWarning, message);
  };
  for (const base::DiagMessage& message :
       MiswrittenRunOptions(command_line_.Plusargs())) {
    warn(message);
  }
  for (const std::string& word : optimizations_.Unrecognized()) {
    warn(
        base::DiagMessage(
            "'{}' given to '+{}' turns no optimization of the run on or off; "
            "it is ignored",
            word, SpellingOf(RunOption::kOptimize)));
  }
  for (const auto& [option, unread] :
       {std::pair{
            RunOption::kWarningRepeatLimit, warning_repeat_limit_given_.unread},
        std::pair{RunOption::kEventLimit, event_limit_given_.unread},
        std::pair{
            RunOption::kRandomizeNodes,
            randomize_settings_.UnreadNodeBudget()}}) {
    if (unread.has_value()) {
      warn(
          base::DiagMessage(
              "'{}' given to '+{}' is not a count; it is ignored", *unread,
              SpellingOf(option)));
    }
  }
  if (seed_given_.unread.has_value()) {
    warn(
        base::DiagMessage(
            "'{}' given to '+{}' is not a whole number from 0 to {}; it is "
            "ignored",
            *seed_given_.unread, SpellingOf(RunOption::kSeed),
            std::numeric_limits<std::uint64_t>::max()));
  }
  for (const std::string& plusarg : command_line_.Plusargs()) {
    const std::optional<std::string_view> version =
        GivenTo(plusarg, RunOption::kVpiCompatibility);
    if (version.has_value() && !VpiModeNamed(*version).has_value()) {
      warn(
          base::DiagMessage(
              "'{}' given to '+{}' names no version of the standard; it is "
              "ignored",
              *version, SpellingOf(RunOption::kVpiCompatibility)));
    }
  }
  if (!kKeepsStatistics &&
      IsGiven(command_line_.Plusargs(), RunOption::kStatistics)) {
    warn(
        base::DiagMessage(
            "'+{}' is given to a program built without "
            "'--runtime-statistics'; it is ignored",
            SpellingOf(RunOption::kStatistics)));
  }
}

void Runtime::WriteStatistics() {
  const std::optional<std::string> file =
      RunStatisticsFile(command_line_.Plusargs());
  const OutputOperation operation;
  if (!file.has_value() || operation.OutputCut()) {
    return;
  }
  // The run's own share runs up to now, which nothing has charged yet.
  KeptWork& kept = TheKeptWork();
  Charging::SwitchTo(kept.UsageOf(ProcedureRef(kNoProcedure)));
  kept.counts.procedures_kept = procedures_.size();
  std::ofstream out(*file);
  WriteRunStatistics(out, kept, *this);
  out.flush();
  if (!out) {
    ReportHostError(
        std::format(
            "the run's statistics could not be written to '{}'", *file));
  }
}

void Runtime::ReportCoverage() {
  for (const std::string& line : assertion_controls_.CoverReport()) {
    files_.Writeln(support::kStdoutFd, value::ByteString{line});
  }
}

void Runtime::EnsureReadyToRun() {
  if (!bound_) {
    throw InternalError("Runtime::Run called before BindDesign");
  }
  if (ran_) {
    throw InternalError("Runtime::Run called more than once");
  }
  ran_ = true;
}

// The minimum of every precision the design's source states, its packages'
// and compilation units' as much as its instances' (LRM 3.14.3); one left to
// the default states none, and where none is stated the default is the
// minimum. The design's root states none.
void Runtime::ResolveGlobalTimePrecision() {
  std::optional<std::int8_t> finest;
  const auto fold = [&](const abi::DefinitionRecord& definition) {
    if (!definition.TimeStated()) return;
    const std::int8_t power = definition.time_precision_power;
    finest = finest.has_value() ? std::min(*finest, power) : power;
  };
  design_->ForEachScope([&](Scope& scope) { fold(scope.Definition()); });
  for (const abi::ScopeDeclarations* ns : namespaces_) fold(*ns->definition);
  global_precision_power_ = finest.value_or(kDefaultTimePrecisionPower);
  tick_scale_ = TickScale(global_precision_power_);
  // LRM Table 20-3: the default `%t` display unit is the design-global
  // precision (the smallest across all timescale directives).
  time_format_.units_power = global_precision_power_;
}

void Runtime::AdoptProcess(std::shared_ptr<RuntimeProcess> process) {
  roots_.Adopt(std::move(process));
}

auto Runtime::AdoptReaction(
    const abi::ReactionDefinition& definition,
    const ProcedureContext& procedure, support::ScopeExecution runs_in,
    ProgramThreads* program, SplitSeed seed) -> Reaction& {
  Reaction& adopted =
      reactions_.Add(definition, procedure, runs_in, program, seed);
  if constexpr (kKeepsStatistics) {
    auto keep = [](const ProcedureContext& each) { TheKeptWork().Keep(each); };
    adopted.ForEachProcedure(
        base::FunctionRef<void(const ProcedureContext&)>(keep));
  }
  adopted.CountWhyItWaitsOnEvery(std::nullopt);
  MarkReactionOrderStale();
  return adopted;
}

void Runtime::RegisterJoined(
    const abi::ReactionDefinition& joined, ProcedureContext procedure,
    support::ScopeExecution runs_in, SplitSeed seed) {
  const std::span<const abi::JoinedProcess> processes = joined.joined.Entries();
  // Each process has a number of its own, `procedure` naming the first's.
  procedures_made_ += processes.size() - 1;
  if (JoinedReactions::DecidesWhatItWrites(joined, procedure.scope)) {
    Reaction& made = AdoptReaction(joined, procedure, runs_in, nullptr, seed);
    QueueStart(joined.process->Kind(), &made);
    joined_reactions_.Add(made);
    return;
  }
  if constexpr (kKeepsStatistics) {
    ++TheKeptWork().counts.reactions_taken_apart.at(
        std::to_underlying(RunsApartBecause::kAnotherDrivesTheirNet));
  }
  for (const abi::JoinedProcess& process : processes) {
    QueueStart(
        process.alone->process->Kind(),
        &AdoptReaction(*process.alone, procedure, runs_in, nullptr, seed));
    ++procedure.id.value;
  }
}

void Runtime::StartAction(
    const ExecutionContext& context, Coroutine<void> coroutine, DrawRng rng) {
  if (const Runner* const running = RunningExecution(); running != nullptr) {
    switch (running->Kind()) {
      case RunnerKind::kNoThreadRun:
        break;
      case RunnerKind::kCoroutineThread:
      case RunnerKind::kReaction:
      case RunnerKind::kCalledProcess:
        throw InternalError(
            "Runtime::StartAction: an action starts from the region it is due "
            "in, between executions, and one is executing -- please report "
            "this as a bug");
    }
  }
  auto action = CoroutineProcess::Create(context, std::move(coroutine), rng);
  Activation* const top = action->Thread().TopActivation();
  roots_.Adopt(std::move(action));
  const ProcedureRunUnderWay<kKeepsStatistics> counted(context.procedure);
  top->Run(*this);
}

void Runtime::CallAction(
    const ExecutionContext& context, base::FunctionRef<void()> body,
    DrawRng rng) {
  CalledProcess action(context, rng);
  const ProcedureRunUnderWay<kKeepsStatistics> counted(context.procedure);
  action.Run(*this, body);
}

void Runtime::RegisterFinal(RegisteredFinal registered) {
  finals_.push_back(std::move(registered));
}

void Runtime::QueueStart(support::StartKind kind, Schedulable* top) {
  // The region set is an ordered scale's two halves, so its first region says
  // which set it is.
  StartingTurns& starting =
      top->Context().regions.active == program_starting_.regions.active
          ? program_starting_
          : design_starting_;
  top->Queue(starting.turns.at(TurnOf(kind)));
}

void Runtime::StartFrom(StartingTurns& starting, std::size_t turn) {
  if (turn == starting.turns.size()) {
    return;
  }
  event_queue_.Current()[starting.regions.active].PlaceAll(
      starting.turns.at(turn));
  // The Inactive region is reached once the Active one is empty (LRM 4.4.2.3),
  // which is when every process of this turn has run to its first wait, and
  // the same holds of their duals (LRM 4.4.2.7).
  Submit(now_, starting.regions.inactive, [this, &starting, turn] {
    StartFrom(starting, turn + 1);
  });
}

auto Runtime::ProgramOf(const Scope& program) -> ProgramThreads& {
  // Made with the program's first initial procedure, from which the program
  // keeps the run open (LRM 24.3); one with none is never made.
  return programs_.try_emplace(&program).first->second;
}

void Runtime::ProgramEnded() {
  // LRM 24.3: the implicit `$finish` has no call and no place, so it prints
  // nothing, and the run ends as one that runs out of work does. It ends a
  // simulation that is still running; once the simulation has ended there is
  // nothing left for it to end, so a final procedure that ends the last program
  // leaves the others to run (LRM 9.2.3).
  if (std::holds_alternative<Running>(state_) &&
      std::ranges::all_of(
          std::views::values(programs_), &ProgramThreads::AllRootsEnded)) {
    RequestSimulationEnd();
  }
}

auto Runtime::Namespaces() const
    -> std::span<const abi::ScopeDeclarations* const> {
  return namespaces_;
}

void Runtime::RegisterNamespace(
    const abi::ScopeDeclarations& scope_declarations) {
  if (names_ != nullptr) {
    throw InternalError(
        "Runtime::RegisterNamespace: a namespace was registered after a name "
        "was looked up -- please report this as a bug");
  }
  namespaces_.push_back(&scope_declarations);
}

auto Runtime::Names() -> NameLookup& {
  if (names_ == nullptr) {
    names_ = std::make_unique<NameLookup>(namespaces_);
  }
  return *names_;
}

auto Runtime::ClaimNamespaceInitialization(std::string_view name) -> bool {
  return initialized_namespaces_.emplace(name).second;
}

auto Runtime::NamespaceSeeds(std::string_view name) -> InitializationRng& {
  return namespace_seeds_.try_emplace(std::string{name}, seed_).first->second;
}

void Runtime::EnterStaticInit(
    const ExecutionContext& context, InitializationRng& seeds) {
  InstallNoThreadRun(
      NoThreadContext{.context = context, .generator = seeds.Split()}, &seeds);
}

void Runtime::EnterNoThread(const NoThreadContext& taken) {
  InstallNoThreadRun(taken, nullptr);
}

auto Runner::State() -> RunningState& {
  switch (kind_) {
    case RunnerKind::kCoroutineThread:
      return static_cast<CoroutineThread&>(*this).State();
    case RunnerKind::kReaction:
      return static_cast<Reaction&>(*this).State();
    case RunnerKind::kCalledProcess:
      return static_cast<CalledProcess&>(*this).State();
    case RunnerKind::kNoThreadRun:
      return static_cast<NoThreadRun&>(*this).State();
  }
  std::unreachable();
}

auto Runner::Context() const noexcept -> ExecutionContext {
  switch (kind_) {
    case RunnerKind::kCoroutineThread:
      return static_cast<const CoroutineThread&>(*this).Context();
    case RunnerKind::kReaction:
      return static_cast<const Reaction&>(*this).Context();
    case RunnerKind::kCalledProcess:
      return static_cast<const CalledProcess&>(*this).Context();
    case RunnerKind::kNoThreadRun:
      return static_cast<const NoThreadRun&>(*this).Context();
  }
  std::unreachable();
}

// Code on no thread runs as no process.
auto Runner::ProcessIfMade() -> RuntimeProcess* {
  switch (kind_) {
    case RunnerKind::kCoroutineThread:
      return static_cast<CoroutineThread&>(*this).ProcessIfMade();
    case RunnerKind::kReaction:
      return static_cast<Reaction&>(*this).ProcessIfMade();
    case RunnerKind::kCalledProcess:
      return static_cast<CalledProcess&>(*this).ProcessIfMade();
    case RunnerKind::kNoThreadRun:
      return nullptr;
  }
  std::unreachable();
}

auto Runner::Process() -> RuntimeProcess* {
  switch (kind_) {
    case RunnerKind::kCoroutineThread:
      return static_cast<CoroutineThread&>(*this).Process();
    case RunnerKind::kReaction:
      return static_cast<Reaction&>(*this).Process();
    case RunnerKind::kCalledProcess:
      return static_cast<CalledProcess&>(*this).Process();
    case RunnerKind::kNoThreadRun:
      return nullptr;
  }
  std::unreachable();
}

auto Runner::OwnActivation() -> CancellableActivation* {
  switch (kind_) {
    case RunnerKind::kCoroutineThread:
      return static_cast<CoroutineThread&>(*this).OwnActivation();
    case RunnerKind::kReaction:
      return static_cast<Reaction&>(*this).OwnActivation();
    case RunnerKind::kCalledProcess:
    case RunnerKind::kNoThreadRun:
      return nullptr;
  }
  std::unreachable();
}

NoThreadRun::~NoThreadRun() = default;

void Runtime::InstallNoThreadRun(
    const NoThreadContext& taken, InitializationRng* objects_from) {
  no_thread_runs_.emplace_back(
      taken.generator, objects_from, taken.context, RunningExecution());
  running_.store(&no_thread_runs_.back(), std::memory_order_release);
}

auto Runtime::RunningContext() const -> ExecutionContext {
  const Runner* const running = RunningExecution();
  if (running == nullptr) [[unlikely]] {
    NothingRunning();
  }
  return running->Context();
}

void Runtime::NothingRunning() {
  throw InternalError(
      "Runtime: generated code runs only inside a process or on no thread, "
      "and neither is running");
}

auto Runtime::KeepProcedure(const ProcedureContext& procedure) -> ProcedureRef {
  if constexpr (kKeepsStatistics) {
    TheKeptWork().Keep(procedure);
  }
  return ProcedureRef(procedures_.emplace_back(procedure));
}

auto Runtime::ProcedureOfAction(
    Scope* scope, base::SourceLocation written_at,
    const abi::ProcedureDescription* description) -> ProcedureRef {
  const std::tuple key{
      static_cast<const Scope*>(scope), written_at.Line(), written_at.Column(),
      std::string_view{written_at.File()}, description};
  const auto found = action_procedures_.find(key);
  if (found != action_procedures_.end()) return found->second;
  const ProcedureRef made = KeepProcedure(
      ProcedureContext{
          .id = NextProcedureId(),
          .scope = scope,
          .written_at = written_at,
          .description = description});
  action_procedures_.emplace(key, made);
  return made;
}

void Runtime::LeaveNoThread() {
  running_.store(no_thread_runs_.back().Displaced(), std::memory_order_release);
  no_thread_runs_.pop_back();
}

auto Runtime::LaterSlotAt(SimTime when) -> TimeSlot& {
  if (when <= now_) [[unlikely]] {
    NoLaterSlotAtOrBeforeNow();
  }
  return event_queue_.Later(when);
}

void Runtime::ActOnDumpWindowEdgesUpTo(SimTime next) {
  while (dumps_.NextWindowEdge() < next) {
    now_ = dumps_.NextWindowEdge();
    RunAsLanding(*this, [this] { dumps_.ActOnWindowEdges(); });
    if (!std::holds_alternative<Running>(state_)) {
      return;
    }
  }
  now_ = next;
  dumps_.ActOnWindowEdgesAsTheStepEnds();
}

auto Runtime::AdvanceToNextSlot() -> bool {
  const std::optional<SimTime> next = event_queue_.MoveToEarliest();
  if (!next.has_value()) {
    return false;
  }
  if (dumps_.NextWindowEdge() <= *next) [[unlikely]] {
    ActOnDumpWindowEdgesUpTo(*next);
    if (!std::holds_alternative<Running>(state_)) {
      return true;
    }
  }
  now_ = *next;
  event_queue_.Current()[support::Region::kPreActive].PlaceAll(
      due_at_next_slot_);
  if (!next_observed_effects_.Empty()) {
    observed_effects_due_.Append(next_observed_effects_);
    // A region's effects run ahead of its executions, a clock's among them, so
    // these wait for the end of the pass.
    event_queue_.Current()[support::Region::kObserved].EffectsToKeep().Emplace(
        [this] { pass_.at_end.Append(observed_effects_due_); });
  }
  BeginCountingEvents();
  clocked_.Settle(*this);
  if (order_.IsStale()) [[unlikely]] {
    WaitForEveryInput();
    order_.Rank(reactions_);
    clocked_.TakeRanks();
  }
  return true;
}

auto Runtime::RunsLaterInThisSlot(support::Region region) const -> bool {
  if (slot_given_up_) return false;
  switch (phase_) {
    // The time-zero slot runs only where nothing asked the run to end first.
    case Phase::kBringingUp:
      return std::holds_alternative<Running>(state_);
    case Phase::kInPreActive:
      return region != support::Region::kPreponed;
    case Phase::kRunningRegions:
      return region != support::Region::kPreponed &&
             region != support::Region::kPreActive;
    case Phase::kInPostponed:
      return region == support::Region::kPostponed;
    case Phase::kOver:
      return false;
  }
  throw InternalError("Runtime::RunsLaterInThisSlot: unknown phase");
}

auto Runtime::CanSchedule(SimTime at, support::Region region) const -> bool {
  return at > now_ ? TimeMovesOn() : RunsLaterInThisSlot(region);
}

// Only the slots the run will still run: no later one once it has been asked
// to end, and not the one under way once that was given up.
auto Runtime::TimeQueues() const -> std::vector<SimTime> {
  std::vector<SimTime> times;
  // What a pass holds is still the slot's, and ahead of read-only
  // synchronization unless the pass is the Postponed region's own (LRM 37.81).
  const bool pass_holds = phase_ != Phase::kInPostponed && !pass_.Empty();
  if (!slot_given_up_ &&
      (pass_holds ||
       event_queue_.Current()
           .FirstHolding(
               {support::Region::kPreponed, support::Region::kPrePostponed})
           .has_value())) {
    times.push_back(now_);
  }
  if (!TimeMovesOn()) return times;
  const std::vector<SimTime> later = event_queue_.LaterTimesHolding();
  times.insert(times.end(), later.begin(), later.end());
  return times;
}

void Runtime::ScheduleAtNextSlot(Timer& timer) {
  timer.Unlink();
  due_at_next_slot_.PushBack(timer);
}

auto Runtime::Callbacks() -> VpiCallbacks& {
  if (callbacks_ == nullptr) {
    callbacks_ = std::make_unique<VpiCallbacks>(*this);
  }
  return *callbacks_;
}

void Runtime::ExecuteTimeSlot() {
  if constexpr (kKeepsStatistics) {
    TheKeptWork().SlotBegins();
  }
  using support::Region;
  TimeSlot& slot = event_queue_.Current();
  // LRM 4.5 executes one region at a time: Preponed, then Pre-Active, each
  // until it is empty, and what is placed in Pre-Active while it runs runs
  // there too (LRM 38.36.2); then the active region set until it is empty,
  // then the reactive one, and the two again while either holds anything -- so
  // what the reactive set schedules into the active one waits until the
  // reactive set is empty -- and Pre-Postponed once both are, where what it
  // places is run in the slot as well; then Postponed, where what is placed
  // while it runs, a final deferred assertion's action among it, runs too (LRM
  // 16.4.1). Each pass runs the earliest region holding work of the execution
  // under way; once none does, the next execution is the one LRM 4.5 takes
  // from there, and a slot whose every region is unmarked has nothing left to
  // execute. A slot begins with the active region set unless Preponed or
  // Pre-Active is marked, so it costs the regions it uses.
  //
  // What a region produces lands back in the slot, so the earliest one holding
  // anything is looked for again after each pass. Between two passes nothing
  // of the design is running, which is where a signal a callback traps is
  // called back (LRM 38.36.3), before the next region is chosen, since what the
  // callback writes may fill an earlier one.
  //
  // What a process in the active region would have run for by now is asked of
  // when that region was last empty. It is empty where the active region set
  // goes on to a later region, and may be as any execution ends. An execution
  // other than the active set's may find it empty between two of its passes and
  // go on writing, so there it is asked only at the end, where the active set
  // is taken next with nothing there but what would have been woken.
  for (std::optional<Execution> executing =
           slot.MayHold({Region::kPreponed, Region::kPreActive})
               ? Execution::kPreponed
               : Execution::kActive;
       executing.has_value(); executing = NextExecution(*executing, slot)) {
    phase_ = PhaseDuring(*executing);
    const RegionRange runs = RegionsRun(*executing);
    while (true) {
      if (callbacks_ != nullptr) {
        CallBackTrappedSignals();
      }
      const std::optional<Region> region = slot.FirstPending(runs);
      if (!region.has_value()) {
        break;
      }
      if (*executing == Execution::kActive && *region != Region::kActive) {
        active_region_last_empty_ = ChangesTold();
      }
      if (!CountEventToCheck() || TakeEventOrGiveUpSlot()) [[likely]] {
        RunRegion(*region, runs.First());
      }
      if (slot_given_up_) [[unlikely]] {
        phase_ = Phase::kRunningRegions;
        return;
      }
    }
    if (!slot.FirstHolding({Region::kActive, Region::kActive}).has_value()) {
      active_region_last_empty_ = ChangesTold();
    }
  }
  phase_ = Phase::kRunningRegions;
  if (std::holds_alternative<Running>(state_) && !slot.Empty()) {
    // LRM 4.4.2.9.
    slot_given_up_ = true;
    ReportDesignFailure(
        base::kNoSourceLocation,
        base::DiagMessage(
            "the postponed region scheduled work back into the time slot that "
            "ends with it"));
  }
}

void Runtime::RunRegion(support::Region region, support::Region executed) {
  RegionQueue& queue = event_queue_.Current()[region];
  if constexpr (kKeepsStatistics) {
    TheKeptWork().PassBegins(region, executed);
  }
  // LRM 4.5 runs Preponed, Pre-Active, Active, Reactive, Pre-Postponed and
  // Postponed where they stand until each is empty, so an execution placed in
  // one while it runs runs in the same pass, and a chain of processes each
  // waking the next settles in one pass however long it is. The events of every
  // other region it moves into Active or Reactive as a whole, so what is placed
  // in such a region meanwhile waits for the next move: the pass takes the
  // executions the region holds as it begins, as it takes its timers and
  // effects. That is what puts a process resumed by a second `#0` behind the
  // Active work its first one woke (LRM 4.4.2.3), and what makes a pass of
  // Re-NBA one iteration of the reference loop through it (LRM 14.16.2).
  RunQueue* runs_from = &queue.Executions();
  if (region != executed) {
    pass_.executions.Append(queue.Executions());
    runs_from = &pass_.executions;
  }
  pass_.runs_from = runs_from;
  queue.BeginPass(pass_.timers, pass_.effects);
  if (!pass_.effects.Empty()) {
    RunEffects(region);
  }
  if (!pass_.timers.Empty()) {
    FireTimers(region);
  }
  if (!runs_from->Empty()) {
    RunExecutions(region, *runs_from);
  }
  // What was kept for the end of this pass runs once everything the pass ran
  // has, in the order it was kept, before anything the pass left in the slot.
  while (!slot_given_up_ && !pass_.at_end.Empty()) {
    pass_.effects.Append(pass_.at_end);
    RunEffects(region);
  }
  pass_.runs_from = &pass_.executions;
}

// LRM 4.6: nonblocking updates are performed in the order they were placed. A
// deferred effect -- a nonblocking update, a report maturing, an assertion's
// action -- runs with no activation holding it, so each runs as a landing of
// its own: a run-time error it raises is reported and the region goes on to the
// effects after it.
//
// What a deferred body entered to run on no thread ends with the effect running
// it, however the effect returns.
void Runtime::RunEffects(support::Region region) {
  pass_.effects.Drain([this, region](ProcedureRef made_by, const auto& effect) {
    if constexpr (kKeepsStatistics) {
      ++TheKeptWork().WorkOf(region).deferred_effects_run;
    }
    {
      const RunningAnEffect running(procedure_in_force_, made_by);
      const NoThreadRunsScope ends(*this);
      RunAsLanding(*this, effect);
    }
    EndEventExecution();
  });
}

// A timer comes off its queue as it fires, so arming it again from what the
// firing wakes queues a new event rather than moving this one. What it does
// runs with no activation holding it, as a deferred effect does, so it is a
// landing of its own too. One its owners share is kept until it has fired,
// whatever it lets go of.
void Runtime::FireTimers(support::Region region) {
  while (Timer* const fired = pass_.timers.PopFront()) {
    if constexpr (kKeepsStatistics) {
      ++TheKeptWork().WorkOf(region).timers_fired;
    }
    {
      const std::shared_ptr<Timer> kept = fired->KeepWhileFiring();
      const RunningAnEffect running(procedure_in_force_, fired->BoundBy());
      RunAsLanding(*this, [fired] { fired->Fire(); });
    }
    EndEventExecution();
  }
}

void Runtime::TakeHints(
    const abi::ProcessDefinition& definition, void* object,
    const std::shared_ptr<RuntimeProcess>& process) {
  if (definition.summary == nullptr) {
    return;
  }
  order_.AddCoroutine(
      NumberOf(process->Context().procedure), process, definition.summary,
      object);
}

void Runtime::MarkReactionOrderStale() noexcept {
  order_.MarkStale();
}

void Runtime::WaitForEveryInput() {
  away_from_inputs_.ForEach([this](DemandedWaits& waits) {
    waits.Waiting().WaitForEveryInput(
        *this, WaitsAgainBecause::kEveryWaitWasRead);
  });
}

// What unwinds out of an evaluation of a reaction's pass alone ends that
// reaction (LRM 9.6.2, 20.10), and the region goes on with the rest. The
// handler for it stands once around the loop rather than around each
// evaluation, so an evaluation is a call of the pass with nothing beside it: an
// unwind leaves the loop, the reaction it left lands, and the loop is entered
// again where it was.
void Runtime::RunExecutions(support::Region region, RunQueue& runs_from) {
  Reaction* evaluating = nullptr;
  const auto run_one = [&](Schedulable& scheduled) {
    if constexpr (kKeepsStatistics) {
      KeptWork& kept = TheKeptWork();
      RegionWork& work = kept.WorkOf(region);
      ++work.executions_run;
      if (scheduled.Rank() != 0) {
        ++work.executions_run_by_rank;
      }
      if (kept.RunsAgain(scheduled)) {
        ++work.executions_run_again;
      }
    }
    const ProcedureRunUnderWay<kKeepsStatistics> counted(scheduled);
    RunExecution<kKeepsStatistics>(scheduled, evaluating);
  };
  // Whether a checked execution runs. Where an ending stops the design no
  // process resumes after it. Deferred effects the slot already holds still
  // run, and the final procedures are called through their own path. Where the
  // slot is at its limit nothing more of it runs at all. Nothing else is asked
  // of what runs: an execution that stopped to wait arranged its own way back
  // before it gave up control, and one that ended already woke what awaits it
  // and its parent's `wait fork` (LRM 9.3.2, 9.7, 9.6.1).
  const auto runs_checked = [&](Schedulable& scheduled) -> bool {
    running_.store(nullptr, std::memory_order_release);
    if (!std::holds_alternative<Running>(state_) || !TakeEventOrGiveUpSlot()) {
      return false;
    }
    // A procedure is noted as it runs, since its run may be the one that keeps
    // the slot going.
    const ExecutionContext context = scheduled.Context();
    noted_runs_.ran.push_back(context.procedure);
    noted_runs_.ran_per_change_combinational_logic |=
        context.RunsCombinationalLogicPerChange();
    switch (scheduled.Kind()) {
      case SchedulableKind::kClockedEdge: {
        auto note = [&](const ClockedProcess& process) {
          noted_runs_.ran.push_back(process.reaction->Procedure());
        };
        static_cast<ClockedEdge&>(scheduled).ForEachToRun(
            base::FunctionRef<void(ClockedProcess&)>(note));
        break;
      }
      case SchedulableKind::kActivation:
      case SchedulableKind::kReaction:
      case SchedulableKind::kCarriedDrives:
      case SchedulableKind::kFanout:
        break;
    }
    return true;
  };
  auto run_executions = [&] {
    while (Schedulable* const scheduled = runs_from.PopFront()) {
      if (CountEventToCheck() && !runs_checked(*scheduled)) [[unlikely]] {
        if (slot_given_up_) {
          return;
        }
        continue;
      }
      run_one(*scheduled);
    }
  };
  const base::FunctionRef<void()> run(run_executions);
  while (true) {
    const std::expected<void, Unwound> ran = CatchUnwind(run);
    running_.store(nullptr, std::memory_order_release);
    if (ran.has_value()) {
      break;
    }
    if (evaluating == nullptr) {
      ResumeUnwind(ran.error());
    }
    LandEvaluation(evaluating, ran.error());
  }
}

void Runtime::LandEvaluation(Reaction*& evaluating, const Unwound& unwound) {
  running_.store(nullptr, std::memory_order_release);
  std::exchange(evaluating, nullptr)->LandUnwound(*this, unwound);
  evaluation_alone_.LetGoOfWhatItMade();
  EndEventExecution();
}

void Runtime::CallBackTrappedSignals() {
  for (const int signal : SignalWatcher::TakeNoted()) {
    callbacks_->Signalled(signal);
  }
}

// What expiry runs belongs to the execution too, and dropping an original can
// let an object expire, so ending the interval and telling expiry go in turn
// until neither has anything left.
void Runtime::EndEventExecution() {
  while (!interval_accumulators_.Empty() || !expired_.Empty()) {
    EndInterval();
    TellExpired();
  }
}

// What is told moves out of the list first, so an object expiring while the
// waits are told -- by what a wake runs at the occurrence -- is told in the
// next round, and a wait ending meanwhile takes its membership off whichever
// list holds it.
void Runtime::TellExpired() {
  while (!expired_.Empty()) {
    IntrusiveHList<WaitMembership> telling;
    telling.Append(expired_);
    WakeParkedOn(telling);
  }
}

namespace {

// One final procedure's own facts in force on the thread calling it, and the
// run charged to it, for as long as the call lasts, whichever way it is left.
class InFinalProcedure {
 public:
  InFinalProcedure(CoroutineThread& thread, const ExecutionContext& context)
      : thread_(&thread),
        left_(thread.EnterProcedure(context)),
        counted_(context.procedure) {
  }
  ~InFinalProcedure() {
    thread_->LeaveProcedure(left_);
  }

  InFinalProcedure(const InFinalProcedure&) = delete;
  auto operator=(const InFinalProcedure&) -> InFinalProcedure& = delete;
  InFinalProcedure(InFinalProcedure&&) = delete;
  auto operator=(InFinalProcedure&&) -> InFinalProcedure& = delete;

 private:
  CoroutineThread* thread_;
  ExecutionContext left_;
  ProcedureRunUnderWay<kKeepsStatistics> counted_;
};

}  // namespace

void Runtime::ExecuteFinalProcedures() {
  // The thread exists only for the calls, so it is made once the simulation
  // has ended. It is no static process (LRM Annex P) and no thread created it,
  // so LRM 18.14.1 says nothing of its generator; it is split from the root's
  // initialization RNG, last of all, which moves no draw made before.
  Scope& root = design_->Root();
  auto thread = CoroutineProcess::Create(
      ExecutionContext{.creator = ThreadCreator::kAnotherConstruct},
      CallingFinalProcedures(), root.InitializationSeeds().Split());
  Activation* const top = thread->Thread().TopActivation();
  AdoptProcess(std::move(thread));
  top->Run(*this);
}

auto Runtime::CallingFinalProcedures() -> Coroutine<void> {
  CoroutineThread& thread = RunningThread();
  const std::uint64_t requests_before = end_requests_;
  for (RegisteredFinal& registered : finals_) {
    {
      // Each call is a landing: whatever leaves the procedure -- a `$finish`,
      // or a run-time error, reported in the procedure's own scope -- stops
      // there.
      const InFinalProcedure in_it(thread, registered.context);
      RunAsLanding(*this, registered.call);
    }
    // LRM 9.2.3: a `$finish` reached inside a final procedure ends the
    // simulation immediately, so the ones still registered do not run, and a
    // limit of the tool met there stops the run. The request is what says so,
    // however the procedure itself came to an end.
    if (end_requests_ != requests_before) {
      break;
    }
  }
  co_return;
}

namespace {

// What an execution runs in: the procedure it runs, the region set the
// definition of the instance whose code it evaluates runs in (LRM 24.3.1), and
// what created its thread. It belongs to no program; an initial procedure of
// one is made a member where it registers.
auto ContextIn(ProcedureRef procedure, Scope* runs_as, ThreadCreator creator)
    -> ExecutionContext {
  return ExecutionContext{
      .procedure = procedure,
      .regions = RegionsOf(runs_as->Definition().Execution()),
      .creator = creator};
}

// A continuous assignment's driver is a thread of its own (LRM 10.3) that no
// procedure created, and what runs a clocking block's sampling or what a
// clocking event has evaluated is no procedure at all; every other kind that
// starts at time zero is an initial or always procedure (LRM 9.2).
auto CreatorOf(support::StartKind kind) noexcept -> ThreadCreator {
  switch (kind) {
    case support::StartKind::kAlwaysWaitingFirst:
    case support::StartKind::kInitialProcedure:
    case support::StartKind::kAlwaysExecutingFirst:
    case support::StartKind::kTriggeredProcedure:
      return ThreadCreator::kInitialOrAlwaysProcedure;
    case support::StartKind::kContinuousDriver:
    case support::StartKind::kObserver:
    case support::StartKind::kClockingEventEvaluator:
      return ThreadCreator::kAnotherConstruct;
  }
  std::unreachable();
}

// The program a static process of `kind` created by the text of
// `unit_instance` is a root of: the program instance whose initial procedure
// it is, which keeps it and every thread it starts (LRM 24.3, 24.7); none for
// every other.
auto ProgramRootedIn(Runtime& rt, support::StartKind kind, Scope& unit_instance)
    -> ProgramThreads* {
  switch (kind) {
    case support::StartKind::kInitialProcedure:
      switch (unit_instance.Definition().Execution()) {
        case support::ScopeExecution::kDesign:
          return nullptr;
        case support::ScopeExecution::kProgram:
          return &rt.ProgramOf(unit_instance);
      }
      std::unreachable();
    case support::StartKind::kObserver:
    case support::StartKind::kClockingEventEvaluator:
    case support::StartKind::kAlwaysWaitingFirst:
    case support::StartKind::kContinuousDriver:
    case support::StartKind::kAlwaysExecutingFirst:
    case support::StartKind::kTriggeredProcedure:
      return nullptr;
  }
  std::unreachable();
}

// What the process `definition` states, written at `written_at`, runs in.
auto StaticContextOf(
    Runtime& rt, const abi::ProcessDefinition& definition,
    base::SourceLocation written_at, Scope* owning_scope, Scope* unit_instance,
    Scope* runs_as) -> ExecutionContext {
  const support::StartKind kind = definition.Kind();
  return StaticProcessContext(
      kind,
      rt.KeepProcedure(
          ProcedureContext{
              .id = rt.NextProcedureId(),
              .scope = owning_scope,
              .written_at = written_at,
              .description = definition.description,
              .evaluates_a_clocking_event =
                  support::EvaluatesAClockingEvent(kind)}),
      runs_as->Definition().Execution(),
      ProgramRootedIn(rt, kind, *unit_instance));
}

}  // namespace

auto StaticProcessContext(
    support::StartKind kind, ProcedureRef procedure,
    support::ScopeExecution runs_in, ProgramThreads* program) noexcept
    -> ExecutionContext {
  const ExecutionContext context{
      .procedure = procedure,
      .regions = RegionsOf(runs_in),
      .wake = WakePlacementOf(kind),
      .creator = CreatorOf(kind)};
  switch (kind) {
    case support::StartKind::kInitialProcedure:
      return program != nullptr ? context.InProgram(*program) : context;
    case support::StartKind::kObserver:
    case support::StartKind::kClockingEventEvaluator:
    case support::StartKind::kAlwaysWaitingFirst:
    case support::StartKind::kContinuousDriver:
    case support::StartKind::kAlwaysExecutingFirst:
    case support::StartKind::kTriggeredProcedure:
      return context;
  }
  std::unreachable();
}

void RegisterCoroutine(
    Scope* owning_scope, Scope* unit_instance, Scope* runs_as,
    const abi::ProcessDefinition* definition, base::SourceLocation written_at,
    Coroutine<void> coroutine) {
  Runtime& rt = AsRuntime(CurrentRuntime());
  const ExecutionContext context = StaticContextOf(
      rt, *definition, written_at, owning_scope, unit_instance, runs_as);
  auto process = CoroutineProcess::Create(
      context, std::move(coroutine),
      unit_instance->InitializationSeeds().Split());
  if (CancellableActivation* const own =
          ActivationIn(*definition, owning_scope)) {
    process->Thread().Execute(*own);
  }
  rt.TakeHints(*definition, owning_scope, process);
  CountWaitingOnEvery(context.procedure, definition->WhyItWaitsOnEveryInput());
  rt.QueueStart(definition->Kind(), process->Thread().TopActivation());
  if (context.program != nullptr) {
    context.program->AdoptRoot(std::move(process));
    return;
  }
  rt.AdoptProcess(std::move(process));
}

// A reaction is seeded as the process it is when it is created, whether or not
// it ever draws, so that every process created after it is seeded as it would
// be (LRM 18.14.1). It is kept by the run; a program's root needs its process
// from the start, which the program keeps.
void RegisterReaction(
    Scope* owning_scope, Scope* unit_instance, Scope* runs_as,
    base::SourceLocation written_at, const abi::ReactionDefinition* reaction) {
  Runtime& rt = AsRuntime(CurrentRuntime());
  const support::ScopeExecution runs_in = runs_as->Definition().Execution();
  const SplitSeed seed = unit_instance->InitializationSeeds().SplitToSeed();
  if (!reaction->joined.Entries().empty()) {
    rt.RegisterJoined(
        *reaction,
        ProcedureContext{
            .id = rt.NextProcedureId(),
            .scope = owning_scope,
            .written_at = written_at},
        runs_in, seed);
    return;
  }
  const support::StartKind kind = reaction->process->Kind();
  ProgramThreads* const program = ProgramRootedIn(rt, kind, *unit_instance);
  Reaction& made = rt.AdoptReaction(
      *reaction,
      ProcedureContext{
          .id = rt.NextProcedureId(),
          .scope = owning_scope,
          .written_at = written_at},
      runs_in, program, seed);
  if (CancellableActivation* const own = made.OwnActivation()) {
    own->execution = &made;
  }
  rt.QueueStart(kind, &made);
  if (program != nullptr) {
    program->AdoptRoot(made.MakeProcess());
  }
}

void SeedUnregisteredProcess(Scope* unit_instance) {
  unit_instance->InitializationSeeds().DiscardSplitSeed();
}

void Exit(RuntimeEffects& runtime, base::SourceLocation at) {
  ProgramThreads* const program = AsRuntime(runtime).RunningContext().program;
  if (program == nullptr) {
    // LRM 24.7.
    const base::SourceLocationScope bound(at);
    runtime.Diagnostic().Report(
        Severity::kWarning,
        base::DiagMessage(
            "'$exit' is ignored, since this thread does not originate in an "
            "initial procedure of a program"));
    return;
  }
  program->Exit(runtime);
}

void RegisterFinalProcedure(
    Scope* owning_scope, Scope* unit_instance,
    OwnedClosure<support::EffectSignature> call,
    base::SourceLocation written_at,
    const abi::ProcedureDescription* description) {
  Runtime& rt = AsRuntime(CurrentRuntime());
  const ProcedureRef procedure = rt.KeepProcedure(
      ProcedureContext{
          .id = rt.NextProcedureId(),
          .scope = owning_scope,
          .written_at = written_at,
          .description = description});
  CountWaitingOnEvery(procedure, support::WaitsOnEveryInput::kHasNoSingleList);
  rt.RegisterFinal(
      RegisteredFinal{
          .context = ContextIn(
              procedure, unit_instance, ThreadCreator::kAnotherConstruct),
          .call = std::move(call)});
}

namespace {

// What a concurrent assertion's action runs in, and the generator it draws
// from.
struct ActionStart {
  ExecutionContext context;
  DrawRng generator;
};

// An action due in the Reactive region is reached inside the code on no thread
// that the attempt's settling handed over, which carries the context of the
// execution that decided it and the generator handed over to it there (LRM
// 18.14): no thread creates the action, so it runs in that context and draws
// from that generator, as a deferred assertion's action does. Where a clocking
// event's process decided it, which decides for every assertion under the
// event, it is the assertion's own procedure, so a report names the assertion.
// At the end of the run nothing decides it but the finished trace, whose
// settling is the run's own work and hands no generator over, so it is that
// procedure too, drawing from the next of its instance's initialization RNG,
// the actions there running in the order their assertions registered (LRM
// 18.14.1).
auto ActionStartIn(
    Runtime& rt, Scope* owning_scope, Scope* unit_instance,
    base::SourceLocation written_at,
    const abi::ProcedureDescription* description) -> ActionStart {
  Runner* const handed = rt.RunningExecution();
  if (handed == nullptr) {
    throw InternalError(
        "ActionStartIn: an action starts where nothing decided it -- please "
        "report this as a bug");
  }
  switch (handed->Kind()) {
    case RunnerKind::kNoThreadRun: {
      ExecutionContext context = handed->Context();
      const ProcedureContext decided_by = ProcedureOf(context.procedure);
      if (decided_by.id == kNoProcedure.id) {
        return ActionStart{
            .context = ContextIn(
                rt.ProcedureOfAction(owning_scope, written_at, description),
                unit_instance, ThreadCreator::kAnotherConstruct),
            .generator = unit_instance->InitializationSeeds().Split()};
      }
      if (decided_by.evaluates_a_clocking_event) {
        context.procedure =
            rt.ProcedureOfAction(owning_scope, written_at, description);
      }
      return ActionStart{
          .context = context, .generator = handed->State().generator.Get()};
    }
    case RunnerKind::kCoroutineThread:
    case RunnerKind::kReaction:
    case RunnerKind::kCalledProcess:
      break;
  }
  throw InternalError(
      "ActionStartIn: an action starts from the region it is due in, between "
      "executions, and one is executing -- please report this as a bug");
}

}  // namespace

void StartAssertionAction(
    Scope* owning_scope, Scope* unit_instance, Coroutine<void> coroutine,
    base::SourceLocation written_at,
    const abi::ProcedureDescription* description) {
  Runtime& rt = AsRuntime(CurrentRuntime());
  const ActionStart start =
      ActionStartIn(rt, owning_scope, unit_instance, written_at, description);
  rt.StartAction(start.context, std::move(coroutine), start.generator);
}

void CallAssertionAction(
    Scope* owning_scope, Scope* unit_instance,
    base::FunctionRef<support::EffectSignature> body,
    base::SourceLocation written_at,
    const abi::ProcedureDescription* description) {
  Runtime& rt = AsRuntime(CurrentRuntime());
  const ActionStart start =
      ActionStartIn(rt, owning_scope, unit_instance, written_at, description);
  rt.CallAction(start.context, body, start.generator);
}

void EnterScopeStaticInit(RuntimeEffects& runtime, Scope* unit_instance) {
  AsRuntime(runtime).EnterStaticInit(
      ExecutionContext{
          .procedure = ProcedureRef::InitializationOf(*unit_instance),
          .creator = ThreadCreator::kAnotherConstruct},
      unit_instance->InitializationSeeds());
}

void EnterNamespaceStaticInit(RuntimeEffects& runtime, const char* name) {
  Runtime& rt = AsRuntime(runtime);
  rt.EnterStaticInit(
      ExecutionContext{.creator = ThreadCreator::kAnotherConstruct},
      rt.NamespaceSeeds(name));
}

auto ClaimNamespaceInitialization(RuntimeEffects& runtime, const char* name)
    -> std::int64_t {
  return AsRuntime(runtime).ClaimNamespaceInitialization(name) ? 1 : 0;
}

void RegisterNamespace(
    RuntimeEffects& runtime, const abi::ScopeDeclarations* scope_declarations) {
  AsRuntime(runtime).RegisterNamespace(*scope_declarations);
}

auto DesignRoot(RuntimeEffects& runtime) -> Scope* {
  return &AsRuntime(runtime).DesignRoot();
}

void LeaveStaticInit(RuntimeEffects& runtime) {
  AsRuntime(runtime).LeaveNoThread();
}

}  // namespace lyra::runtime
