#include "lyra/runtime/reaction.hpp"

#include <expected>
#include <memory>
#include <variant>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/region.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/runtime_process.hpp"
#include "lyra/support/start_kind.hpp"

namespace lyra::runtime {

Reaction::Reaction(
    const abi::ReactionDefinition& definition, void* object,
    const ExecutionContext& context, DrawRng generator, RegionQueue* woken_into)
    : definition_(&definition),
      object_(object),
      context_(context),
      woken_into_(woken_into),
      process_(NotAskedFor{.seeded = generator}),
      running_(std::get<NotAskedFor>(process_).seeded, nullptr, nullptr) {
}

Reaction::~Reaction() = default;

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
  const std::shared_ptr<RuntimeProcess> held =
      made != nullptr ? made->Shared() : nullptr;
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
        CatchUnwind(definition_->setup, object_, &wait_);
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
    resumes_at_flush_point_ = wait_.Awaited().IsReportFlushPoint();
    switch (definition_->Form()) {
      case support::ReactionForm::kRunsOnce:
      case support::ReactionForm::kStopThenRun:
        return false;
      case support::ReactionForm::kRunThenStop:
        break;
    }
  }
  const std::expected<void, Unwound> ran =
      CatchUnwind(definition_->pass, object_, &wait_);
  if (!ran.has_value()) {
    return std::unexpected(ran.error());
  }
  return false;
}

void Reaction::StopAtItsWait(RuntimeEffects& effects) {
  // A wait nothing reached since it began has nothing to say as it begins
  // again, except where each evaluation is an interval, which beginning the
  // wait ends.
  if (!reached_since_wait_began_ &&
      !context_.RunsCombinationalLogicPerInterval()) {
    disposition_ = Disposition::kBlocked;
    return;
  }
  reached_since_wait_began_ = false;
  // Asked while this still executes, so what beginning the wait tells -- the
  // net change of an interval it ends -- is no event for it (LRM 9.4.2).
  CarryOnAs(effects, wait_.Awaited().Begin());
}

void Reaction::CarryOnAs(
    RuntimeEffects& effects, const Resumption& resumption) {
  std::visit(
      Overloaded{
          [&](const WithoutStopping&) { Wake(effects); },
          [&](const OnAnOccurrence&) { disposition_ = Disposition::kBlocked; },
          [&](const LaterInThisTimeStep& later) {
            disposition_ = Disposition::kRunnable;
            effects.Schedule(
                effects.Now(), context_.regions[later.region], this);
          },
          [](const AtTime&) {
            throw InternalError(
                "Reaction::CarryOnAs: a reaction's wait stands on storage, and "
                "waits for no time -- please report this as a bug");
          },
          [](const InRegion&) {
            throw InternalError(
                "Reaction::CarryOnAs: a reaction's wait stands on storage, and "
                "names no region -- please report this as a bug");
          }},
      resumption);
}

void Reaction::Wake(RuntimeEffects& effects) {
  disposition_ = Disposition::kRunnable;
  effects.PlaceWoken(*this, context_);
}

void Reaction::ReachedWhileNotBlocked() {
  switch (disposition_) {
    case Disposition::kRunnable:
    case Disposition::kExecuting:
    case Disposition::kSuspendedBlocked:
    case Disposition::kSuspendedRunnable:
      reached_since_wait_began_ = true;
      wait_.Awaited().ReachedWhileNotWaiting();
      return;
    case Disposition::kBlocked:
      throw InternalError(
          "Reaction::ReachedWhileNotBlocked: a blocked reaction was reached "
          "without being woken");
    case Disposition::kTerminal:
      return;
  }
  UnknownDisposition();
}

void Reaction::UnknownDisposition() {
  throw InternalError(
      "Reaction: a disposition that is none of its own -- please report this "
      "as a bug");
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
  queued.Unlink();
  disposition_ = Disposition::kTerminal;
  wait_ = Wait{};
  process_ = Ended{};
  KeepWhetherPassAlone();
}

void Reaction::StopFromOutside() {
  switch (disposition_) {
    case Disposition::kBlocked:
      // Told while it still listens there, so whatever that wakes, it is
      // stopped as it then stands: woken, it is stopped runnable (LRM 9.7).
      wait_.Awaited().Suspending();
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
      queued.Unlink();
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
      reached_since_wait_began_ = false;
      CarryOnAs(effects, wait_.Awaited().Resuming());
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
  queued.Unlink();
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
  UnknownDisposition();
}

}  // namespace lyra::runtime
