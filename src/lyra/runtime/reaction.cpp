#include "lyra/runtime/reaction.hpp"

#include <expected>
#include <memory>
#include <variant>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/runtime_process.hpp"
#include "lyra/support/start_kind.hpp"

namespace lyra::runtime {

Reaction::Reaction(
    const abi::ReactionDefinition& definition, void* object,
    const ExecutionContext& context, DrawRng generator)
    : definition_(&definition),
      object_(object),
      context_(context),
      process_(NotAskedFor{.seeded = generator}),
      state_(std::get<NotAskedFor>(process_).seeded, nullptr, nullptr) {
}

Reaction::~Reaction() = default;

auto Reaction::CarryOn(RuntimeEffects& effects) -> bool {
  if (running_) {
    throw InternalError(
        "Reaction::CarryOn: a reaction runs again while it runs -- please "
        "report this as a bug");
  }
  state_.generator = &Generator();
  running_ = true;
  bool left = false;
  {
    const RunnerGuard running(effects, *this);
    const std::expected<bool, Unwound> returned = CallParts(effects);
    if (!returned.has_value()) {
      Land(effects, returned.error());
      left = true;
    } else if (*returned) {
      End(effects, false);
    }
  }
  running_ = false;
  made_in_run_.reset();
  return left;
}

auto Reaction::Context() const noexcept -> const ExecutionContext& {
  return context_;
}

auto Reaction::ProcessIfMade() -> RuntimeProcess* {
  const Made* made = std::get_if<Made>(&process_);
  return made != nullptr ? made->process : nullptr;
}

auto Reaction::State() -> RunningState& {
  if (!running_) {
    throw InternalError(
        "Reaction::State: a reaction holds what is in force only while a part "
        "of it runs -- please report this as a bug");
  }
  return state_;
}

auto Reaction::Leaf() -> Activation* {
  return this;
}

auto Reaction::Generator() -> DrawRng& {
  return std::visit(
      Overloaded{
          [](NotAskedFor& asked) -> DrawRng& { return asked.seeded; },
          [](const Made& made) -> DrawRng& {
            return made.process->Generator();
          },
          [](const Ended&) -> DrawRng& {
            throw InternalError(
                "Reaction::Generator: a reaction that ended draws nothing -- "
                "please report this as a bug");
          }},
      process_);
}

auto Reaction::MakeProcess() -> std::shared_ptr<RuntimeProcess> {
  auto* asked = std::get_if<NotAskedFor>(&process_);
  if (asked == nullptr) {
    throw InternalError(
        "Reaction::MakeProcess: a reaction's process is made once, and before "
        "it ends -- please report this as a bug");
  }
  std::shared_ptr<RuntimeProcess> made =
      RuntimeProcess::Create(*this, asked->seeded);
  process_ = Made{.process = made.get()};
  // From here on what it draws comes from the generator its process holds,
  // including the rest of a run that is going on now, which holds the process
  // to its end.
  if (running_) {
    state_.generator = &made->Generator();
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
        "Reaction::Process: a reaction that ended is asked for its process -- "
        "please report this as a bug");
  }
  return made;
}

auto Reaction::CallParts(RuntimeEffects& effects)
    -> std::expected<bool, Unwound> {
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
      case support::ReactionForm::kRunThenStop:
        break;
      case support::ReactionForm::kStopThenRun:
        if (StopsAtItsWait(effects)) {
          return false;
        }
        break;
    }
  }
  while (true) {
    const std::expected<void, Unwound> ran =
        CatchUnwind(definition_->pass, object_, &wait_);
    if (!ran.has_value()) {
      return std::unexpected(ran.error());
    }
    if (StopsAtItsWait(effects)) {
      return false;
    }
  }
}

auto Reaction::StopsAtItsWait(RuntimeEffects& effects) -> bool {
  Awaiter& awaiter = wait_.Awaited();
  return RuntimeProcess::Arrange(effects, this, awaiter, awaiter.Begin());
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
  Withdraw();
  wait_ = Wait{};
  process_ = Ended{};
}

auto Reaction::HasLiveForeignCall() const -> bool {
  return false;
}

auto Reaction::HeldState() const -> const RunningState* {
  return running_ ? &state_ : nullptr;
}

auto Reaction::Activity() const -> ProcessExecutionState {
  if (!set_up_) {
    return ProcessExecutionState::kCreated;
  }
  return running_ ? ProcessExecutionState::kRunning
                  : ProcessExecutionState::kWaiting;
}

}  // namespace lyra::runtime
