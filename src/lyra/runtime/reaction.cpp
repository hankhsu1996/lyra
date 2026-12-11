#include "lyra/runtime/reaction.hpp"

#include <cstddef>
#include <cstdint>
#include <expected>
#include <functional>
#include <memory>
#include <new>
#include <numeric>
#include <span>
#include <variant>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/base/hash.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/keeps_statistics.hpp"
#include "lyra/runtime/reaction_group.hpp"
#include "lyra/runtime/region.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/run_work.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/runtime_process.hpp"
#include "lyra/runtime/time_slot.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/start_kind.hpp"

namespace lyra::runtime {

Reaction::Reaction(
    const abi::ReactionDefinition& definition, void* object, void* wait_storage,
    const ExecutionContext& context, DrawRng generator, RegionQueue* woken_into)
    : definition_(&definition),
      pass_(definition.pass),
      object_(object),
      wait_storage_(wait_storage),
      context_(context),
      woken_into_(woken_into),
      process_(NotAskedFor{.seeded = generator}),
      running_(std::get<NotAskedFor>(process_).seeded, nullptr, nullptr) {
}

Reaction::~Reaction() {
  EndWait();
}

void Reaction::EndWait() noexcept {
  if (wait_ != nullptr) {
    std::destroy_at(wait_);
    wait_ = nullptr;
  }
}

auto Reaction::Waited() const -> Awaiter& {
  if (wait_ == nullptr) {
    throw InternalError(
        "Reaction: a reaction reached its loop with no wait built -- please "
        "report this as a bug");
  }
  return *wait_;
}

void ReactionWaitBuilt(void* wait) {
  Runner* const running = current_runtime().RunningExecution();
  Reaction* const reaction =
      running != nullptr ? running->ToldDirectly() : nullptr;
  if (reaction == nullptr) {
    throw InternalError(
        "ReactionWaitBuilt: a reaction's wait is built by its setup, and no "
        "reaction runs -- please report this as a bug");
  }
  reaction->WaitBuilt(AwaiterAt(wait));
}

ReactionTable::~ReactionTable() {
  // Each reaction ends its wait, so the reactions end before the storage their
  // waits were built in is let go.
  pages_.clear();
  for (void* page : wait_pages_) {
    ::operator delete(page, std::align_val_t{kWaitPageAlignment});
  }
}

auto ReactionTable::Add(
    const abi::ReactionDefinition& definition, const void* instance,
    void* object, const ExecutionContext& context, DrawRng generator,
    RegionQueue* woken_into) -> Reaction& {
  void* const wait_storage =
      WaitStorage(definition.wait_size, definition.wait_alignment);
  if (pages_.empty() || used_ == kPerPage) {
    pages_.push_back(std::make_unique<Page>());
    used_ = 0;
  }
  Reaction& made = pages_.back()->at(used_++).emplace(
      definition, object, wait_storage, context, generator, woken_into);
  // A reaction its unit orders against others is woken through the group of
  // those its creating instance creates, where a wake places it in a queue; one
  // ordered against none states no order.
  if (definition.order != nullptr && woken_into != nullptr) {
    if (formed_) {
      throw InternalError(
          "ReactionTable::Add: a reaction is ranked after the groups were "
          "formed -- please report this as a bug");
    }
    joining_[GroupKey{
                 .instance = instance,
                 .order = definition.order,
                 .woken_into = woken_into}]
        .push_back(Joining{.reaction = &made, .rank = definition.rank});
  }
  return made;
}

auto ReactionTable::GroupKeyHash::operator()(const GroupKey& key) const noexcept
    -> std::size_t {
  std::size_t seed = std::hash<const void*>{}(key.instance);
  base::HashCombine(seed, std::hash<const void*>{}(key.order));
  base::HashCombine(seed, std::hash<const void*>{}(key.woken_into));
  return seed;
}

// A counting sort by rank, which keeps the reactions of one rank in the order
// they were added.
void ReactionTable::FormGroups() {
  formed_ = true;
  for (auto& [key, joined] : joining_) {
    std::vector<std::uint32_t> starts(key.order->ranks + 1, 0);
    for (const Joining& joining : joined) {
      if (joining.rank >= key.order->ranks) {
        throw InternalError(
            "ReactionTable::FormGroups: a reaction states a rank its unit's "
            "order does not give -- please report this as a bug");
      }
      ++starts.at(joining.rank + 1);
    }
    std::partial_sum(starts.begin(), starts.end(), starts.begin());
    std::vector<Reaction*> ordered(joined.size(), nullptr);
    for (const Joining& joining : joined) {
      ordered.at(starts.at(joining.rank)++) = joining.reaction;
    }
    ReactionGroup& group = groups_.emplace_back(
        static_cast<std::uint32_t>(ordered.size()), *key.woken_into);
    for (std::uint32_t position = 0; position < ordered.size(); ++position) {
      ordered.at(position)->WakeThrough(group, position);
    }
  }
  joining_.clear();
}

auto ReactionTable::WaitStorage(std::size_t size, std::size_t alignment)
    -> void* {
  if (size > kWaitPageBytes || alignment > kWaitPageAlignment) {
    throw InternalError(
        "ReactionTable: a reaction's wait is larger or more strictly aligned "
        "than any awaiter -- please report this as a bug");
  }
  std::size_t at = (wait_page_used_ + alignment - 1) / alignment * alignment;
  if (wait_pages_.empty() || at + size > kWaitPageBytes) {
    // Listed before it is taken, so a page taken is always one let go.
    wait_pages_.push_back(nullptr);
    wait_pages_.back() =
        ::operator new(kWaitPageBytes, std::align_val_t{kWaitPageAlignment});
    at = 0;
  }
  wait_page_used_ = at + size;
  return std::span{static_cast<std::byte*>(wait_pages_.back()), kWaitPageBytes}
      .subspan(at)
      .data();
}

auto Reaction::Context() const noexcept -> const ExecutionContext& {
  return context_;
}

void Reaction::KeepWhetherPassAlone() {
  const bool alone = set_up_ && std::holds_alternative<NotAskedFor>(process_) &&
                     !context_.RunsCombinationalLogicPerInterval();
  pass_alone = alone ? this : nullptr;
}

void Reaction::LandUnwound(RuntimeEffects& effects, const Unwound& unwound) {
  {
    const RunnerGuard running(effects, *this);
    Land(effects, unwound);
  }
  made_in_run_.reset();
}

auto Reaction::RunQueued(RuntimeEffects& effects) -> bool {
  RuntimeProcess* const made = ProcessIfMade();
  // Only a process keeps deferred reports, and this has none until the
  // language asks for its process.
  if (made != nullptr && resumes_at_flush_point_) {
    made->FlushDeferredReports();
  }
  disposition_ = Disposition::kExecuting;
  bool left = false;
  {
    const RunnerGuard running(effects, *this);
    const std::expected<bool, Unwound> returned = Evaluate();
    if (!returned.has_value()) {
      Land(effects, returned.error());
      left = true;
    } else if (*returned) {
      End(effects, false);
    } else {
      StopAtItsWait(effects);
    }
  }
  made_in_run_.reset();
  KeepWhetherPassAlone();
  return left;
}

auto Reaction::Evaluate() -> std::expected<bool, Unwound> {
  if (!set_up_) {
    set_up_ = true;
    const std::expected<bool, Unwound> reaches_loop =
        CatchUnwind(definition_->setup, object_, wait_storage_);
    if (!reaches_loop.has_value()) {
      return std::unexpected(reaches_loop.error());
    }
    // A body that returns before its loop runs no pass.
    if (!*reaches_loop) {
      return true;
    }
    switch (definition_->Form()) {
      case support::ReactionForm::kRunsOnce:
        return true;
      case support::ReactionForm::kStopThenRun:
      case support::ReactionForm::kRunThenStop:
        break;
    }
    resumes_at_flush_point_ = Waited().IsReportFlushPoint();
    switch (definition_->Form()) {
      case support::ReactionForm::kRunsOnce:
      case support::ReactionForm::kStopThenRun:
        return false;
      case support::ReactionForm::kRunThenStop:
        break;
    }
  }
  const std::expected<void, Unwound> ran = CatchUnwind(pass_, object_);
  if (!ran.has_value()) {
    return std::unexpected(ran.error());
  }
  return false;
}

void Reaction::StopAtItsWait(RuntimeEffects& effects) {
  const ReachSinceWaitBegan reached =
      last_reached_while_.transform(ReachedWhile)
          .value_or(ReachSinceWaitBegan::kNone);
  last_reached_while_.reset();
  switch (reached) {
    case ReachSinceWaitBegan::kNone:
      // A wait nothing reached since it began has nothing to say as it begins
      // again, except where each evaluation is an interval, which beginning
      // the wait ends.
      if (!context_.RunsCombinationalLogicPerInterval()) {
        disposition_ = Disposition::kBlocked;
        return;
      }
      break;
    case ReachSinceWaitBegan::kWhileNotExecuting:
    case ReachSinceWaitBegan::kWhileExecuting:
      break;
  }
  // Asked while this still executes, so what beginning the wait tells -- the
  // net change of an interval it ends -- is no event for it (LRM 9.4.2).
  Stopping stopping(effects, *this, context_.regions, reached);
  Waited().Stop(stopping);
  CarryOnAsPlaced(effects, stopping);
}

void Reaction::StopAgainAtItsWait(RuntimeEffects& effects) {
  Stopping stopping(effects, *this, context_.regions);
  Waited().StopAgain(stopping);
  CarryOnAsPlaced(effects, stopping);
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
  if (woken_through_ != nullptr) {
    WakeInItsGroup();
    return;
  }
  WakeIntoItsQueue(effects);
}

void Reaction::WakeIntoItsQueue(RuntimeEffects& effects) {
  disposition_ = Disposition::kRunnable;
  effects.PlaceWoken(*this, context_);
}

void Reaction::WakeInItsGroup() noexcept {
  disposition_ = Disposition::kRunnable;
  if constexpr (kKeepsStatistics) {
    ++TheKeptWork().counts.executions_woken;
  }
  woken_through_->Mark(place_in_group_);
}

void Reaction::WakeThrough(ReactionGroup& group, std::uint32_t position) {
  group.Join(*this, position);
  woken_through_ = &group;
  place_in_group_ = position;
}

auto Reaction::ProcessIfMade() -> RuntimeProcess* {
  const Made* made = std::get_if<Made>(&process_);
  return made != nullptr ? made->process : nullptr;
}

auto Reaction::State() -> RunningState& {
  switch (disposition_) {
    case Disposition::kExecuting:
      return running_;
    case Disposition::kBlocked:
    case Disposition::kRunnable:
    case Disposition::kSuspendedBlocked:
    case Disposition::kSuspendedRunnable:
    case Disposition::kTerminal:
      break;
  }
  throw InternalError(
      "Reaction::State: a reaction holds what is in force only while "
      "it executes -- please report this as a bug");
}

auto Reaction::Leaf() -> Activation* {
  return nullptr;
}

auto Reaction::ToldDirectly() -> Reaction* {
  return this;
}

auto Reaction::MakeProcess() -> std::shared_ptr<RuntimeProcess> {
  auto* asked = std::get_if<NotAskedFor>(&process_);
  if (asked == nullptr) {
    throw InternalError(
        "Reaction::MakeProcess: a reaction's process is made once, and "
        "before it ends -- please report this as a bug");
  }
  std::shared_ptr<RuntimeProcess> made =
      RuntimeProcess::Create(*this, asked->seeded);
  process_ = Made{.process = made.get()};
  KeepWhetherPassAlone();
  // From here on what it draws comes from the generator its process holds,
  // including the rest of an evaluation going on now, which holds the process
  // to its end.
  running_.generator = &made->Generator();
  if (HeldState() != nullptr) {
    made_in_run_ = made;
  }
  return made;
}

auto Reaction::Process() -> RuntimeProcess* {
  if (std::holds_alternative<NotAskedFor>(process_)) {
    AsRuntime(current_runtime()).AdoptProcess(MakeProcess());
  }
  RuntimeProcess* const made = ProcessIfMade();
  if (made == nullptr) {
    throw InternalError(
        "Reaction::Process: a reaction that ended is asked for its "
        "process -- please report this as a bug");
  }
  return made;
}

void Reaction::End(RuntimeEffects& effects, bool killed) {
  RuntimeProcess* const made = ProcessIfMade();
  if (made == nullptr) {
    ReleaseExecution();
    return;
  }
  // Ending the process tells what awaits it and what owns it, and one told may
  // drop every other hold on it, so it is held until its own release has been
  // decided. A run holds nothing: only a process that has terminated is
  // released, and this one terminates only here.
  const std::shared_ptr<RuntimeProcess> held = made->Shared();
  made->SettleTerminated(
      killed ? ProcessTerminationCause::kKilled
             : ProcessTerminationCause::kCompleted,
      effects);
  RuntimeProcess::ReleaseTerminatedLineage(*made);
}

void Reaction::Land(RuntimeEffects& effects, const Unwound& unwound) {
  End(effects, true);
  if (!unwound.control_effect) {
    ReportRaisedError(effects, unwound.raised);
  }
}

void Reaction::ReleaseExecution() {
  LeaveQueue();
  disposition_ = Disposition::kTerminal;
  EndWait();
  process_ = Ended{};
  KeepWhetherPassAlone();
}

void Reaction::StopFromOutside() {
  switch (disposition_) {
    case Disposition::kBlocked:
      // Told while it still listens there, so whatever that wakes, it is
      // stopped as it then stands: woken, it is stopped runnable (LRM 9.7).
      Waited().Suspending();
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
      LeaveQueue();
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
      // The wait is asked while this still listens for nothing, so what
      // asking it tells -- the net change of an interval it ends -- is no
      // event for this (LRM 9.4.2, 9.7).
      last_reached_while_.reset();
      StopAgainAtItsWait(effects);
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
  LeaveQueue();
}

auto Reaction::HasLiveForeignCall() const -> bool {
  return false;
}

auto Reaction::HeldState() const -> const RunningState* {
  switch (disposition_) {
    case Disposition::kExecuting:
      return &running_;
    case Disposition::kBlocked:
    case Disposition::kRunnable:
    case Disposition::kSuspendedBlocked:
    case Disposition::kSuspendedRunnable:
    case Disposition::kTerminal:
      break;
  }
  return nullptr;
}

auto Reaction::Activity() const -> ProcessExecutionState {
  if (!set_up_) {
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
