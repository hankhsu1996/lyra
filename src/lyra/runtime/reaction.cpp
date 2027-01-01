#include "lyra/runtime/reaction.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <iterator>
#include <limits>
#include <memory>
#include <optional>
#include <ranges>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/base/function_ref.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/access_report.hpp"
#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/clocked_processes.hpp"
#include "lyra/runtime/demanded_waits.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/run_work.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/runtime_process.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/scope.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/value_change_wait.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/combinational_updates.hpp"
#include "lyra/support/read_set.hpp"
#include "lyra/support/region.hpp"
#include "lyra/support/scope_execution.hpp"
#include "lyra/support/start_kind.hpp"
#include "lyra/support/waits_on_every_input.hpp"

namespace lyra::runtime {

namespace {

// `waiting` waits from here on at the wait of `construct` on `triggers`, told
// of the writes of each place as `told` says. What it watches is new, so the
// order the reactions run in is ranked again.
void WaitsAt(
    Reaction& waiting, ReactionWait construct, WritesTold told,
    std::span<const Trigger> triggers) {
  Runtime& runtime = AsRuntime(CurrentRuntime());
  const std::span<WaitMembership> watched =
      runtime.ReactionMemberships(triggers.size());
  for (auto&& [membership, trigger] : std::views::zip(watched, triggers)) {
    EnrolOnPlace(membership, Observer(&waiting), told, trigger);
  }
  waiting.WaitAt(construct, watched);
  if constexpr (kKeepsStatistics) {
    auto state_inputs = [triggers](ProcedureWork& work) {
      work.waits_from = work.inputs.size();
      std::ranges::transform(
          triggers, std::back_inserter(work.inputs),
          [](const Trigger& trigger) {
            return InputWork{
                .place = trigger.Place(),
                .on_a_part = trigger.part.run.has_value() ||
                             trigger.part.path != trigger.Place().Path()};
          });
    };
    TheKeptWork().ForEachWorkOf(
        waiting, base::FunctionRef<void(ProcedureWork&)>(state_inputs));
  }
  runtime.MarkReactionOrderStale();
  // The entries of a list the source writes are its reads in their order; one
  // read off a record says which of the record's reads it stands for.
  switch (construct) {
    case ReactionWait::kEventControl:
      for (std::size_t i = 0; i < watched.size(); ++i) {
        watched[i].reads = support::ReadSet::Of(i);
      }
      waiting.MayLeaveInputs(triggers, watched);
      runtime.Clocked().Consider(waiting, triggers, watched);
      break;
    case ReactionWait::kContinuous:
    case ReactionWait::kImplicitListPerChange:
    case ReactionWait::kImplicitListPerInterval:
      for (auto&& [membership, trigger] : std::views::zip(watched, triggers)) {
        membership.reads = trigger.reads;
      }
      waiting.MayLeaveInputs(triggers, watched);
      break;
  }
}

[[noreturn]] [[gnu::cold]] [[gnu::noinline]] void HoldsNoStateNow() {
  throw InternalError(
      "Reaction::State: what is in force for a reaction is held only while it "
      "executes -- please report this as a bug");
}

}  // namespace

ReactionEvaluation::ReactionEvaluation(Runtime& runtime) noexcept
    : runtime_(&runtime), outer_(runtime.innermost_evaluation_) {
  runtime.innermost_evaluation_ = this;
}

ReactionEvaluation::~ReactionEvaluation() {
  runtime_->innermost_evaluation_ = outer_;
}

void ReactionEvaluation::Made(std::shared_ptr<RuntimeProcess> made) {
  state_.generator.DrawFrom(made->Generator());
  made_ = std::move(made);
}

auto GeneratorInForce::GeneratorOf(Reaction& reaction) -> DrawRng& {
  return reaction.Generator();
}

Reaction::Reaction(
    const abi::ReactionDefinition& definition,
    const ProcedureContext& procedure, support::ScopeExecution runs_in,
    ProgramThreads* program, SplitSeed seed)
    : Schedulable(SchedulableKind::kReaction),
      ProcessExecution(RunnerKind::kReaction),
      procedure_(static_cast<std::uint32_t>(procedure.id.value)),
      runs_in_(runs_in),
      placement_on_wake_(WakePlacementOf(definition.process->Kind())),
      definition_(&definition),
      scope_(procedure.scope),
      on_demand_(seed, ExtensionAtStart(definition, procedure, program, seed)) {
}

Reaction::~Reaction() {
  EndWait();
}

auto Reaction::ExtensionAtStart(
    const abi::ReactionDefinition& definition,
    const ProcedureContext& procedure, ProgramThreads* program, SplitSeed seed)
    -> std::unique_ptr<Extension> {
  const bool written_apart = definition.process->written_at == nullptr;
  if (program == nullptr && !written_apart) {
    return nullptr;
  }
  auto made = std::make_unique<Extension>(seed);
  made->program = program;
  if (written_apart) {
    made->written_at = procedure.written_at;
  }
  return made;
}

// Its definition states none only where a bind directive wrote it apart for
// each object, and then the reaction holds its own from the start.
auto Reaction::WrittenAt() const noexcept -> base::SourceLocation {
  if (const base::SourceLocation::Impl* const shared =
          definition_->process->written_at) {
    return base::SourceLocation(shared);
  }
  const Extension* const extension = on_demand_.IfMade();
  return extension != nullptr ? extension->written_at : base::SourceLocation{};
}

auto Reaction::Context() const noexcept -> ExecutionContext {
  const Extension* const extension = on_demand_.IfMade();
  ExecutionContext context = StaticProcessContext(
      definition_->process->Kind(), ProcedureRef(*this), runs_in_,
      extension != nullptr ? extension->program : nullptr);
  context.combinational_updates = Dialect();
  return context;
}

namespace {

// The procedure of `scope` numbered `id` that `definition` defines, written at
// `written_at`.
auto ProcedureDefinedBy(
    const abi::ProcessDefinition& definition, ProcedureId id, Scope* scope,
    base::SourceLocation written_at) noexcept -> ProcedureContext {
  return {
      .id = id,
      .scope = scope,
      .written_at = written_at,
      .description = definition.description,
      .evaluates_a_clocking_event = EvaluatesAClockingEvent(definition.Kind())};
}

}  // namespace

auto Reaction::AsProcedure() const noexcept -> ProcedureContext {
  return ProcedureDefinedBy(
      *definition_->process, ProcedureNumber(), scope_, WrittenAt());
}

void Reaction::ForEachProcedure(
    base::FunctionRef<void(const ProcedureContext&)> visit) const {
  if (!RunsSeveralAsOne()) {
    visit(AsProcedure());
    return;
  }
  ProcedureId id = ProcedureNumber();
  for (const abi::JoinedProcess& process : definition_->joined.Entries()) {
    const abi::ProcessDefinition& alone = *process.alone->process;
    visit(ProcedureDefinedBy(
        alone, id, scope_, base::SourceLocation(alone.written_at)));
    ++id.value;
  }
}

void Reaction::CallEachPassCharged() {
  auto process = definition_->joined.Entries().begin();
  auto call_charged = [&](const ProcedureContext& procedure) {
    const ProcedureRunUnderWay<true> counted{ProcedureRef(procedure)};
    process->alone->pass(scope_);
    ++process;
  };
  ForEachProcedure(
      base::FunctionRef<void(const ProcedureContext&)>(call_charged));
}

auto Reaction::OwnActivation() const -> CancellableActivation* {
  return ActivationIn(*definition_->process, scope_);
}

// Each kind a reference names keeps its tag in the two bits its alignment
// leaves clear.
static_assert(alignof(Reaction) >= 4);
static_assert(alignof(ProcedureContext) >= 4);
static_assert(alignof(Scope) >= 4);

auto ProcedureOf(ProcedureRef procedure) noexcept -> ProcedureContext {
  return std::visit(
      Overloaded{
          [](const Reaction* reaction) { return reaction->AsProcedure(); },
          [](const ProcedureContext* kept) { return *kept; },
          [](Scope* initialized) {
            return ProcedureContext{
                .id = kNoProcedure.id, .scope = initialized};
          }},
      procedure.Get());
}

auto Reaction::Watched() const noexcept -> std::span<WaitMembership> {
  if (watched_ == nullptr) {
    return {};
  }
  std::size_t count = 1;
  while (!std::next(watched_, static_cast<std::ptrdiff_t>(count - 1))
              ->last_in_its_row) {
    ++count;
  }
  return {watched_, count};
}

// Each membership leaves the place it is enrolled on and lets go of what it
// held, and stays a membership, since the storage it lies in lasts the run.
void Reaction::EndWait() noexcept {
  for (WaitMembership& membership : Watched()) {
    std::destroy_at(&membership);
    std::construct_at(&membership);
  }
  watched_ = nullptr;
}

// The memberships lie in a row, which the last of them ends; a wait on
// nothing has no row.
void Reaction::WaitAt(
    ReactionWait construct, std::span<WaitMembership> watched) {
  if (!progress_.SetUp() || progress_.Wait().has_value()) {
    throw InternalError(
        "Reaction::WaitAt: a reaction is given its wait once -- please report "
        "this as a bug");
  }
  progress_.WaitAt(construct);
  if (!watched.empty()) {
    watched.back().last_in_its_row = true;
    watched_ = watched.data();
  }
  KeepWhatRunsIt();
}

void Reaction::MayLeaveInputs(
    std::span<const Trigger> triggers, std::span<WaitMembership> watched) {
  const std::span<const abi::JoinedProcess> joined =
      definition_->joined.Entries();
  const abi::ProcessDefinition& process = *definition_->process;
  const bool may_be_asked =
      process.demanded != nullptr ||
      std::ranges::any_of(joined, [](const abi::JoinedProcess& each) {
        return each.alone->process->demanded != nullptr;
      });
  if (!may_be_asked) {
    return;
  }
  if (process.summary == nullptr) {
    throw InternalError(
        "Reaction::MayLeaveInputs: a process that says what its result rests "
        "on does not say what it writes -- please report this as a bug");
  }
  if (RegionWokenIn() != support::Region::kActive) {
    CountWhyItWaitsOnEvery(support::WaitsOnEveryInput::kRunsInReactiveRegions);
    return;
  }
  auto waits = std::make_unique<DemandedWaits>(
      *this, joined, triggers, watched,
      AccessReport::PartsOfVariablesWritten(*process.summary, scope_));
  if (!waits->MayLeaveAny()) {
    CountWhyItWaitsOnEvery(support::WaitsOnEveryInput::kWaitsOnPartsAlone);
    return;
  }
  on_demand_.Get().demanded_waits = std::move(waits);
  KeepWhatRunsIt();
}

void Reaction::CountWhyItWaitsOnEvery(
    std::optional<support::WaitsOnEveryInput> found) const {
  if constexpr (kKeepsStatistics) {
    auto joined = definition_->joined.Entries().begin();
    auto count = [&](ProcedureWork& work) {
      const abi::ProcessDefinition& process = RunsSeveralAsOne()
                                                  ? *(joined++)->alone->process
                                                  : *definition_->process;
      // One that left an input with those it ran with has not waited on every
      // one throughout.
      if (work.stopped_waiting > 0) {
        return;
      }
      work.waits_on_every_input =
          process.demanded != nullptr
              ? found
              : std::optional(process.WhyItWaitsOnEveryInput());
    };
    TheKeptWork().ForEachWorkOf(
        *this, base::FunctionRef<void(ProcedureWork&)>(count));
  }
}

void Reaction::CountAsked(std::size_t which) const {
  if constexpr (kKeepsStatistics) {
    auto count = [&, at = std::size_t{0}](ProcedureWork& work) mutable {
      if (at++ == which) {
        ++work.asked;
      }
    };
    TheKeptWork().ForEachWorkOf(
        *this, base::FunctionRef<void(ProcedureWork&)>(count));
  }
}

void Reaction::CountWokenThrough(const WaitMembership& membership) const {
  if constexpr (kKeepsStatistics) {
    const auto position = static_cast<std::size_t>(
        std::distance<const WaitMembership*>(watched_, &membership));
    auto count = [position](ProcedureWork& work) {
      ++work.inputs.at(work.waits_from + position).woken;
    };
    TheKeptWork().ForEachWorkOf(
        *this, base::FunctionRef<void(ProcedureWork&)>(count));
  }
}

void Reaction::CountWaitingAgain(WaitsAgainBecause why) const {
  if constexpr (kKeepsStatistics) {
    auto count = [why](ProcedureWork& work) {
      ++work.waited_again.at(std::to_underlying(why));
    };
    TheKeptWork().ForEachWorkOf(
        *this, base::FunctionRef<void(ProcedureWork&)>(count));
  }
}

auto Reaction::WaitsItMayLeave() const noexcept -> DemandedWaits* {
  const Extension* const extension = on_demand_.IfMade();
  return extension != nullptr ? extension->demanded_waits.get() : nullptr;
}

void Reaction::WaitForEveryInput(
    RuntimeEffects& effects, WaitsAgainBecause why) {
  DemandedWaits* const waits = WaitsItMayLeave();
  if (waits == nullptr || !waits->Linked()) {
    return;
  }
  CountWaitingAgain(why);
  WaitMembership* const passed_by =
      waits->LeftAndChangedSince(AsRuntime(effects).ActiveRegionLastEmpty());
  waits->Unlink();
  StartCountingWastedRuns();
  KeepWhatRunsIt();
  waits->WaitForEveryInput();
  if (passed_by != nullptr) {
    passed_by->reached_since_asked = true;
    Reached(effects, *passed_by);
  }
}

// What it writes itself reaches the part it writes either way, so only a change
// another makes says that being told of the part alone is worth its cost.
void Reaction::OutputChanged(
    RuntimeEffects& effects, const WaitMembership& told) {
  DemandedWaits& waits = *WaitsItMayLeave();
  const Observable& variable = waits.VariableOf(told);
  const bool by_another = effects.RunningExecution() != this;
  if (by_another) {
    waits.NarrowToPartsOf(variable);
  }
  WaitForEveryInput(
      effects, by_another ? WaitsAgainBecause::kAnotherWroteItsOutput
                          : WaitsAgainBecause::kItChangedSomething);
}

void Reaction::WaitForWhatIsDemanded(RuntimeEffects& effects) {
  DemandedWaits& waits = *WaitsItMayLeave();
  const bool was_away = waits.Linked();
  const support::ReadSet demanded = [&] {
    if (RunsSeveralAsOne()) {
      return waits.DemandedByJoined(effects.ChangesTold());
    }
    CountAsked(0);
    return support::ReadSet::FromNumber(definition_->process->demanded(scope_));
  }();
  const bool away = waits.WaitFor(demanded);
  if (away == was_away) {
    return;
  }
  if (away) {
    if constexpr (kKeepsStatistics) {
      // One never asked itself leaves an input with those it runs with.
      auto count = [](ProcedureWork& work) {
        ++work.stopped_waiting;
        work.waits_on_every_input = std::nullopt;
      };
      TheKeptWork().ForEachWorkOf(
          *this, base::FunctionRef<void(ProcedureWork&)>(count));
    }
    AsRuntime(effects).AwayFromInputs().PushBack(waits);
    waits.BeginBeingAway(WastedRuns(), effects.ChangesTold());
  } else {
    CountWaitingAgain(WaitsAgainBecause::kItsResultRestsOnEvery);
    waits.Unlink();
    StartCountingWastedRuns();
  }
  KeepWhatRunsIt();
}

void Reaction::AskAgainWhereAwayPays(RuntimeEffects& effects) {
  DemandedWaits& waits = *WaitsItMayLeave();
  if (waits.PaysAfterWastedRun(effects.ChangesTold())) {
    WaitForWhatIsDemanded(effects);
    return;
  }
  CountWaitingAgain(WaitsAgainBecause::kBeingAwayDidNotPay);
  // The count goes on, so that leaving again waits for twice as many wasted
  // runs as this time.
  waits.Unlink();
  KeepWhatRunsIt();
  waits.WaitForEveryInput();
  waits.BeginWaitingForEvery(WastedRuns(), effects.ChangesTold());
}

auto Reaction::Wait() const -> ReactionWait {
  const std::optional<ReactionWait> construct = progress_.Wait();
  if (!construct.has_value()) {
    throw InternalError(
        "Reaction: a reaction reached its loop with no wait -- please report "
        "this as a bug");
  }
  return *construct;
}

// Resuming a process from an event control is a flush point, and so is an
// `always_comb` or `always_latch` resuming on a transition of what it reads; a
// continuous process is no procedure and resumes at neither (LRM 12.4.2.1).
auto Reaction::ResumesAtFlushPoint() const noexcept -> bool {
  const std::optional<ReactionWait> construct = progress_.Wait();
  if (!construct.has_value()) {
    return false;
  }
  switch (*construct) {
    case ReactionWait::kEventControl:
    case ReactionWait::kImplicitListPerChange:
    case ReactionWait::kImplicitListPerInterval:
      return true;
    case ReactionWait::kContinuous:
      return false;
  }
  std::unreachable();
}

auto Reaction::RunsAgainOnAChangeItMakes() const noexcept -> bool {
  const std::optional<ReactionWait> construct = progress_.Wait();
  if (!construct.has_value()) {
    return false;
  }
  switch (*construct) {
    case ReactionWait::kEventControl:
    case ReactionWait::kImplicitListPerChange:
    case ReactionWait::kImplicitListPerInterval:
      return false;
    case ReactionWait::kContinuous:
      return true;
  }
  std::unreachable();
}

auto Reaction::Dialect() const noexcept
    -> std::optional<support::CombinationalUpdates> {
  const std::optional<ReactionWait> construct = progress_.Wait();
  if (!construct.has_value()) {
    return std::nullopt;
  }
  switch (*construct) {
    case ReactionWait::kImplicitListPerChange:
      return support::CombinationalUpdates::kPerChange;
    case ReactionWait::kImplicitListPerInterval:
      return support::CombinationalUpdates::kPerInterval;
    case ReactionWait::kEventControl:
    case ReactionWait::kContinuous:
      return std::nullopt;
  }
  std::unreachable();
}

auto Reaction::EachEvaluationIsAnInterval() const noexcept -> bool {
  const std::optional<support::CombinationalUpdates> dialect = Dialect();
  if (!dialect.has_value()) {
    return false;
  }
  switch (*dialect) {
    case support::CombinationalUpdates::kPerInterval:
      return true;
    case support::CombinationalUpdates::kPerChange:
      return false;
  }
  std::unreachable();
}

void ReactionWaitsOn(void* reaction, std::span<const Trigger> triggers) {
  WaitsAt(
      *static_cast<Reaction*>(reaction), ReactionWait::kEventControl,
      WritesTold::kEach, triggers);
}

ReactionTable::~ReactionTable() {
  for (std::size_t page = 0; page < pages_.size(); ++page) {
    std::ranges::destroy(Made(page));
    std::allocator<Reaction>().deallocate(pages_[page], kPerPage);
  }
}

auto ReactionTable::Made(std::size_t page) const -> std::span<Reaction> {
  return {pages_[page], page + 1 == pages_.size() ? used_ : kPerPage};
}

auto ReactionTable::Add(
    const abi::ReactionDefinition& definition,
    const ProcedureContext& procedure, support::ScopeExecution runs_in,
    ProgramThreads* program, SplitSeed seed) -> Reaction& {
  if (procedure.id.value > std::numeric_limits<std::uint32_t>::max()) {
    throw InternalError(
        "ReactionTable::Add: a reaction is a static process, numbered as the "
        "run brings it up -- please report this as a bug");
  }
  if (pages_.empty() || used_ == kPerPage) {
    pages_.reserve(pages_.size() + 1);
    pages_.push_back(std::allocator<Reaction>().allocate(kPerPage));
    used_ = 0;
  }
  Reaction& made = *std::construct_at(
      &std::span(pages_.back(), kPerPage)[used_], definition, procedure,
      runs_in, program, seed);
  ++used_;
  return made;
}

auto ReactionTable::Memberships(std::size_t places)
    -> std::span<WaitMembership> {
  if (membership_pages_.empty() ||
      memberships_used_ + places > membership_pages_.back().size()) {
    membership_pages_.emplace_back(std::max(kMembershipsPerPage, places));
    memberships_used_ = 0;
  }
  const std::span<WaitMembership> taken =
      std::span{membership_pages_.back()}.subspan(memberships_used_, places);
  memberships_used_ += places;
  return taken;
}

void Reaction::KeepWhatRunsIt() {
  const bool is_its_pass = progress_.SetUp() && !HasEnded() &&
                           ProcessIfMade() == nullptr &&
                           !EachEvaluationIsAnInterval();
  if (!is_its_pass) {
    SetRunBy(RunsBy::kItsEntry);
    return;
  }
  const DemandedWaits* const waits = WaitsItMayLeave();
  if (waits == nullptr) {
    SetRunBy(RunsBy::kItsPass);
    return;
  }
  SetRunBy(
      waits->Linked() ? RunsBy::kItsPassThenAskedWhileAway
                      : RunsBy::kItsPassThenAsked);
}

void Reaction::LandUnwound(RuntimeEffects& effects, const Unwound& unwound) {
  const RunnerGuard running(effects, *this);
  Land(effects, unwound);
}

auto Reaction::RunQueued(RuntimeEffects& effects) -> bool {
  RuntimeProcess* const made = ProcessIfMade();
  // Only a process keeps deferred reports, and this has none until the
  // language asks for its process.
  if (made != nullptr && ResumesAtFlushPoint()) {
    made->FlushDeferredReports();
  }
  const std::uint64_t told_before = effects.ChangesTold();
  if (DemandedWaits* const waits = WaitsItMayLeave();
      waits != nullptr && waits->Linked()) {
    waits->BeginRunWhileAway(told_before);
  }
  disposition_ = Disposition::kExecuting;
  bool left = false;
  {
    ReactionEvaluation evaluation(AsRuntime(effects));
    evaluation.Begin(*this);
    const RunnerGuard running(effects, *this);
    const std::expected<bool, Unwound> returned = Evaluate();
    if (!returned.has_value()) {
      Land(effects, returned.error());
      left = true;
    } else if (*returned) {
      End(effects, false);
    } else {
      StopAtItsWait(effects);
      SettleAfterAnInterval(effects, told_before);
    }
  }
  KeepWhatRunsIt();
  return left;
}

void Reaction::SettleAfterAnInterval(
    RuntimeEffects& effects, std::uint64_t told_before) {
  const DemandedWaits* const waits = WaitsItMayLeave();
  if (waits == nullptr || !EachEvaluationIsAnInterval()) {
    return;
  }
  if (waits->Linked()) {
    SettleWhileAway(effects, told_before);
  } else {
    SettleWaitingForEvery(effects, told_before);
  }
}

void Reaction::WaitAsRecorded() {
  const abi::AccessSummary* const accesses = definition_->waits_on;
  switch (definition_->Wait()) {
    case support::RecordedWait::kContinuous:
      WaitsAt(
          *this, ReactionWait::kContinuous, WritesTold::kEach,
          AccessReport::ReadsOf(accesses, scope_).Reached());
      return;
    case support::RecordedWait::kImplicitListPerChange:
      WaitsAt(
          *this, ReactionWait::kImplicitListPerChange, WritesTold::kEach,
          AccessReport::ImplicitListOf(accesses, scope_).Reached());
      return;
    case support::RecordedWait::kImplicitListPerInterval:
      WaitsAt(
          *this, ReactionWait::kImplicitListPerInterval,
          WritesTold::kNetChangePerInterval,
          AccessReport::ImplicitListOf(accesses, scope_).Reached());
      return;
  }
  throw InternalError("Reaction::WaitAsRecorded: unknown RecordedWait");
}

auto Reaction::Evaluate() -> std::expected<bool, Unwound> {
  if (!progress_.SetUp()) {
    progress_.BeginSetup();
    if (definition_->setup != nullptr) {
      const std::expected<bool, Unwound> reaches_loop =
          CatchUnwind(definition_->setup, scope_, this);
      if (!reaches_loop.has_value()) {
        return std::unexpected(reaches_loop.error());
      }
      // A body that returns before its loop runs no pass.
      if (!*reaches_loop) {
        return true;
      }
    }
    if (definition_->waits_on != nullptr) {
      auto wait_as_recorded = [this] { WaitAsRecorded(); };
      const std::expected<void, Unwound> waits =
          CatchUnwind(base::FunctionRef<void()>(wait_as_recorded));
      if (!waits.has_value()) {
        return std::unexpected(waits.error());
      }
    }
    switch (definition_->Form()) {
      case support::ReactionForm::kRunsOnce:
        return true;
      case support::ReactionForm::kStopThenRun:
        return false;
      case support::ReactionForm::kRunThenStop:
        break;
    }
  }
  const std::expected<void, Unwound> ran = [&] {
    if constexpr (kKeepsStatistics) {
      auto call_pass = [this] { CallPass<true>(); };
      return CatchUnwind(base::FunctionRef<void()>(call_pass));
    }
    return CatchUnwind(definition_->pass, scope_);
  }();
  if (!ran.has_value()) {
    return std::unexpected(ran.error());
  }
  return false;
}

void Reaction::StopAtItsWait(RuntimeEffects& effects) {
  const ReachSinceWaitBegan reached = ReachedWhile(last_reached_while_);
  last_reached_while_ = Disposition::kBlocked;
  switch (reached) {
    case ReachSinceWaitBegan::kNone:
      // A wait nothing reached since it began has nothing to say as it begins
      // again, except where each evaluation is an interval, which beginning
      // the wait ends.
      if (!EachEvaluationIsAnInterval()) {
        disposition_ = Disposition::kBlocked;
        return;
      }
      break;
    case ReachSinceWaitBegan::kWhileNotExecuting:
    case ReachSinceWaitBegan::kWhileExecuting:
      break;
  }
  // Asked before this waits there -- while it still executes, or is still
  // stopped from outside -- so what beginning the wait tells, the net change
  // of an interval it ends, is no event for it (LRM 9.4.2).
  Stopping stopping(effects, *this, Regions(), reached);
  BeginItsWait(stopping);
  CarryOnAsPlaced(effects, stopping);
}

void Reaction::BeginItsWait(Stopping& stopping) const {
  switch (Wait()) {
    case ReactionWait::kEventControl:
    case ReactionWait::kImplicitListPerChange:
      BeginStandingWait(Watched(), stopping.WasReached(), stopping);
      return;
    case ReactionWait::kImplicitListPerInterval:
      BeginPerIntervalWait(Watched(), stopping.WasReached(), stopping);
      return;
    case ReactionWait::kContinuous:
      BeginContinuousWait(
          Watched(), stopping.WasReachedWhileExecuting(), stopping);
      return;
  }
}

void Reaction::CarryOnAsPlaced(
    RuntimeEffects& effects, const Stopping& stopping) {
  switch (stopping.Placed()) {
    case Stopping::Placement::kCarriesOn:
      Wake(effects);
      return;
    case Stopping::Placement::kInAQueue:
      disposition_ = Disposition::kRunnable;
      return;
    case Stopping::Placement::kUntilAnOccurrence:
      disposition_ = Disposition::kBlocked;
      return;
    case Stopping::Placement::kUnderAForeignCall:
      // A reaction's one wait is at the head of its body, and a call of a
      // foreign task is a wait of its own inside one.
      throw InternalError(
          "Reaction::CarryOnAsPlaced: a reaction waited on a foreign call -- "
          "please report this as a bug");
  }
}

void Reaction::Wake(RuntimeEffects& effects) {
  disposition_ = Disposition::kRunnable;
  effects.PlaceWoken(*this, placement_on_wake_, Regions());
}

void Reaction::WakeThrough(
    RuntimeEffects& effects, const WaitMembership& membership) {
  CountWokenThrough(membership);
  Wake(effects);
}

auto Reaction::ProcessIfMade() -> RuntimeProcess* {
  const Extension* const extension = on_demand_.IfMade();
  return extension != nullptr ? extension->process : nullptr;
}

auto Reaction::Generator() -> DrawRng& {
  Extension& extension = on_demand_.Get();
  if (extension.process != nullptr) {
    return extension.process->Generator();
  }
  return *extension.generator;
}

auto Reaction::Evaluation() const -> ReactionEvaluation* {
  switch (disposition_) {
    case Disposition::kExecuting:
      return AsRuntime(CurrentRuntime()).EvaluationOf(*this);
    case Disposition::kBlocked:
    case Disposition::kRunnable:
    case Disposition::kSuspendedBlocked:
    case Disposition::kSuspendedRunnable:
    case Disposition::kTerminal:
      break;
  }
  return nullptr;
}

auto Reaction::State() -> RunningState& {
  ReactionEvaluation* const evaluation = Evaluation();
  if (evaluation == nullptr) [[unlikely]] {
    HoldsNoStateNow();
  }
  return evaluation->State();
}

auto Reaction::MakeProcess() -> std::shared_ptr<RuntimeProcess> {
  if (HasEnded() || ProcessIfMade() != nullptr) {
    throw InternalError(
        "Reaction::MakeProcess: a reaction's process is made once, and "
        "before it ends -- please report this as a bug");
  }
  // Only what a body runs asks for its process, and one that says what its
  // result rests on runs nothing but assignments.
  if (WaitsItMayLeave() != nullptr) {
    throw InternalError(
        "Reaction::MakeProcess: a reaction that only assigns is asked for its "
        "process -- please report this as a bug");
  }
  // What holds its process may stop it or ask how it stands at any time.
  Runtime& runtime = AsRuntime(CurrentRuntime());
  runtime.Clocked().Release(runtime, *this);
  // The process takes over the generator, drawn from or not.
  std::shared_ptr<RuntimeProcess> made =
      RuntimeProcess::Create(*this, Generator());
  Extension& extension = on_demand_.Get();
  extension.generator.reset();
  extension.process = made.get();
  KeepWhatRunsIt();
  // From here on what it draws comes from the generator its process holds,
  // including the rest of an evaluation going on now, which holds the process
  // to its end.
  if (ReactionEvaluation* const evaluation = Evaluation()) {
    evaluation->Made(made);
  }
  return made;
}

auto Reaction::Process() -> RuntimeProcess* {
  if (HasEnded()) {
    throw InternalError(
        "Reaction::Process: a reaction that ended is asked for its "
        "process -- please report this as a bug");
  }
  if (ProcessIfMade() == nullptr) {
    AsRuntime(CurrentRuntime()).AdoptProcess(MakeProcess());
  }
  return ProcessIfMade();
}

void Reaction::End(RuntimeEffects& effects, bool killed) {
  RuntimeProcess* const made = ProcessIfMade();
  if (made == nullptr) {
    ReleaseExecution(effects);
    return;
  }
  made->Shared()->SettleTerminated(
      killed ? ProcessTerminationCause::kKilled
             : ProcessTerminationCause::kCompleted,
      effects);
}

void Reaction::Land(RuntimeEffects& effects, const Unwound& unwound) {
  End(effects, true);
  if (!unwound.control_effect) {
    ReportRaisedError(effects, unwound.raised);
  }
}

void Reaction::ReleaseExecution(RuntimeEffects& effects) {
  Schedulable::Unlink();
  disposition_ = Disposition::kTerminal;
  if (CancellableActivation* const own = OwnActivation()) {
    own->execution = nullptr;
  }
  AsRuntime(effects).Clocked().Forget(*this);
  EndWait();
  // Its process, where made, is released as it ends, and nothing evaluates it
  // again to draw.
  if (Extension* const extension = on_demand_.IfMade()) {
    extension->process = nullptr;
    extension->demanded_waits.reset();
  }
  KeepWhatRunsIt();
  // It writes nothing more, so it orders no reaction after it.
  AsRuntime(effects).MarkReactionOrderStale();
}

void Reaction::WaitBeforeItRuns() {
  progress_.BeginSetup();
  WaitAsRecorded();
}

// The processes have the numbers the run kept for them as it made this one, its
// own the first's. None of them can draw, so the seed says nothing.
void Reaction::TakeApart(Runtime& runtime) {
  // One away from an input that changed is due to run.
  WaitForEveryInput(runtime, WaitsAgainBecause::kItsProcessesRunApart);
  const bool due = [&] {
    switch (disposition_) {
      case Disposition::kBlocked:
        return false;
      case Disposition::kRunnable:
        return true;
      case Disposition::kExecuting:
      case Disposition::kSuspendedBlocked:
      case Disposition::kSuspendedRunnable:
      case Disposition::kTerminal:
        break;
    }
    throw InternalError(
        "Reaction::TakeApart: processes run as one only access storage, so "
        "nothing takes them apart while they run or stops them from outside -- "
        "please report this as a bug");
  }();
  ProcedureContext procedure = AsProcedure();
  for (const abi::JoinedProcess& process : definition_->joined.Entries()) {
    Reaction& alone = runtime.AdoptReaction(
        *process.alone, procedure, runs_in_, nullptr, SplitSeed{});
    ++procedure.id.value;
    if (due) {
      alone.QueueBefore(*this);
    } else {
      alone.WaitBeforeItRuns();
      alone.StopAtItsWait(runtime);
    }
  }
  ReleaseExecution(runtime);
}

void Reaction::StopFromOutside() {
  switch (disposition_) {
    case Disposition::kBlocked:
      // Told while it still listens there, so whatever that wakes, it is
      // stopped as it then stands: woken, it is stopped runnable (LRM 9.7).
      switch (Wait()) {
        case ReactionWait::kImplicitListPerInterval:
          SuspendPerIntervalWait();
          break;
        case ReactionWait::kEventControl:
        case ReactionWait::kImplicitListPerChange:
        case ReactionWait::kContinuous:
          break;
      }
      StopAsItStands();
      return;
    case Disposition::kRunnable:
      StopAsItStands();
      return;
    case Disposition::kExecuting:
    case Disposition::kSuspendedBlocked:
    case Disposition::kSuspendedRunnable:
    case Disposition::kTerminal:
      break;
  }
  throw InternalError(
      "Reaction::StopFromOutside: only a reaction that is blocked or "
      "runnable is stopped from outside -- please report this as a bug");
}

void Reaction::StopAsItStands() {
  switch (disposition_) {
    case Disposition::kBlocked:
      disposition_ = Disposition::kSuspendedBlocked;
      return;
    case Disposition::kRunnable:
      Schedulable::Unlink();
      disposition_ = Disposition::kSuspendedRunnable;
      return;
    case Disposition::kExecuting:
    case Disposition::kSuspendedBlocked:
    case Disposition::kSuspendedRunnable:
    case Disposition::kTerminal:
      break;
  }
  throw InternalError(
      "Reaction::StopAsItStands: a reaction stopped from outside was "
      "blocked or runnable -- please report this as a bug");
}

void Reaction::StartAgain(RuntimeEffects& effects, bool departure_due) {
  switch (disposition_) {
    case Disposition::kSuspendedRunnable:
      Wake(effects);
      return;
    case Disposition::kSuspendedBlocked:
      if (departure_due) {
        Wake(effects);
        return;
      }
      // Whatever moved while it was stopped is no occurrence its wait may
      // report, so the wait begins again as from a reach made while it was
      // stopped, each place measured from what it holds now (LRM 9.4.2, 9.7).
      last_reached_while_ = Disposition::kSuspendedBlocked;
      StopAtItsWait(effects);
      return;
    case Disposition::kBlocked:
    case Disposition::kRunnable:
    case Disposition::kExecuting:
    case Disposition::kTerminal:
      break;
  }
  throw InternalError(
      "Reaction::StartAgain: only a reaction stopped from outside is "
      "started again -- please report this as a bug");
}

void Reaction::TakeOffWhatRunsIt() noexcept {
  Schedulable::Unlink();
}

auto Reaction::HeldState() const -> const RunningState* {
  ReactionEvaluation* const evaluation = Evaluation();
  return evaluation != nullptr ? &evaluation->State() : nullptr;
}

auto Reaction::Activity() const -> ProcessExecutionState {
  if (!progress_.SetUp()) {
    return ProcessExecutionState::kCreated;
  }
  switch (disposition_) {
    case Disposition::kExecuting:
      return ProcessExecutionState::kRunning;
    case Disposition::kBlocked:
    case Disposition::kRunnable:
    case Disposition::kSuspendedBlocked:
    case Disposition::kSuspendedRunnable:
      return ProcessExecutionState::kWaiting;
    case Disposition::kTerminal:
      return ProcessExecutionState::kTerminated;
  }
  throw InternalError(
      "Reaction::Activity: a disposition that is none of its own -- please "
      "report this as a bug");
}

}  // namespace lyra::runtime
