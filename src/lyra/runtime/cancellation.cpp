#include "lyra/runtime/cancellation.hpp"

#include <algorithm>
#include <array>
#include <exception>
#include <expected>
#include <memory>
#include <optional>
#include <ranges>
#include <span>
#include <utility>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/base/function_ref.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/no_destructor.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/runtime_process.hpp"
#include "lyra/runtime/vpi_callbacks.hpp"
#include "lyra/value/value_type.hpp"

namespace lyra::runtime {

namespace {

// Visits each activation in force that stands inside `target` now, none where
// nothing said where it is written, since no execution ever enters it: a
// function's own scope, and one that a declared assertion's label names.
template <typename Visit>
void ForEachStandingInside(
    const CancellationTarget& target, const Visit& visit) {
  if (target.Body() == nullptr) return;
  target.Body()->Activations().ForEach([&](CancellableActivation& activation) {
    if (activation.execution == nullptr) return;
    const CancellationTarget* const at = *activation.position;
    if (at != nullptr && at->IsWithin(target)) visit(activation);
  });
}

// Visits each activation `running` is in, innermost first. Its own, where its
// process has one, is the outermost: everything else it is in, it called.
template <typename Visit>
void ForEachActivation(Runner& running, const Visit& visit) {
  for (CancellableActivation* activation = running.State().innermost;
       activation != nullptr; activation = activation->caller) {
    visit(*activation);
  }
  if (CancellableActivation* const own = running.OwnActivation()) {
    visit(*own);
  }
}

// Visits each target `activation` stands inside, innermost first.
template <typename Visit>
void ForEachTargetOf(
    const CancellableActivation& activation, const Visit& visit) {
  for (CancellationTarget* at = *activation.position; at != nullptr;
       at = at->Outer()) {
    visit(*at);
  }
}

// The outermost activation `running` is in with a target to leave, null where
// none has one. Leaving the target an activation is to leave also leaves
// everything it called.
auto OutermostLeaving(Runner& running) -> CancellableActivation* {
  CancellableActivation* outermost = nullptr;
  ForEachActivation(running, [&](CancellableActivation& activation) {
    if (activation.leaving != nullptr) outermost = &activation;
  });
  return outermost;
}

}  // namespace

void CancellationTarget::Place(
    CancellableBody* body, CancellationTarget* outer,
    bool outermost_of_process) noexcept {
  body_ = body;
  outer_ = outer;
  outermost_of_process_ = outermost_of_process;
}

auto CancellationTarget::IsWithin(const CancellationTarget& around) const
    -> bool {
  const CancellationTarget* at = this;
  while (at != nullptr && at != &around) {
    at = at->outer_;
  }
  return at != nullptr;
}

void CancellationTarget::HaveActivationsLeave(RuntimeEffects& effects) {
  // Waking the blocked executions that land past the target is the same act an
  // event trigger performs on what waits on it: a blocked execution would
  // otherwise never regain control -- a `wait` whose condition no longer
  // becomes true is the whole point -- and waking it takes it off the wait it
  // was parked on, so that wait cannot wake it a second time. An execution that
  // is running, already runnable, or stopped from outside is not blocked and
  // reaches the check on its own, when it next runs. One no process runs as is
  // running, since only a process stops.
  ForEachStandingInside(*this, [&](CancellableActivation& activation) {
    // Both are around where it stands, so one is around the other, and what an
    // earlier disable has it leave stays where that is the outer.
    if (activation.leaving == nullptr || activation.leaving->IsWithin(*this)) {
      activation.leaving = this;
    }
    Runner& execution = *activation.execution;
    execution.MarkDepartureMayBeDue();
    RuntimeProcess* const process = execution.ProcessIfMade();
    if (process == nullptr) return;
    if (Activation* blocked = process->BlockedLeaf()) {
      effects.Wake(blocked);
    }
  });
}

void CancellationTarget::EndWhatItStarted(RuntimeEffects& effects) {
  ++generation_;
  // A process started inside the target has nothing past it to regain control
  // for, so it is ended here. What it started was started inside too, so every
  // process to end is in the list, each after the one that started it, and is
  // ended before that one. Ending one takes it off the list, so they are
  // gathered first, and each is held until it has been ended.
  std::vector<std::shared_ptr<RuntimeProcess>> ended;
  started_inside_.ForEach([&](TargetMembership& member) {
    ended.push_back(member.process->Shared());
  });
  for (const std::shared_ptr<RuntimeProcess>& process :
       std::views::reverse(ended)) {
    process->KillAlone(effects);
  }
}

CancellableActivation::CancellableActivation() = default;
CancellableActivation::~CancellableActivation() = default;

void CancellableActivation::Enroll(
    CancellableBody* body, CancellationTarget** at) noexcept {
  position = at;
  body->Activations().PushBack(*this);
}

CancellableBody::CancellableBody() = default;
CancellableBody::~CancellableBody() = default;

auto ActivationIn(const abi::ProcessDefinition& definition, void* object)
    -> CancellableActivation* {
  return definition.has_activation != 0
             ? static_cast<CancellableActivation*>(
                   value::Offset(object, definition.activation_offset))
             : nullptr;
}

namespace {

[[noreturn]] [[gnu::cold]] [[gnu::noinline]] void CalledWithNothingRunning() {
  throw InternalError(
      "CancellableCall: a body holding a named block is called with nothing "
      "running it -- please report this as a bug");
}

}  // namespace

CancellableCall::CancellableCall(
    CancellableBody* body, CancellationTarget** at) {
  Runner* const running = current_runtime().RunningExecution();
  if (running == nullptr) [[unlikely]] {
    CalledWithNothingRunning();
  }
  Enroll(body, at);
  execution = running;
  caller = std::exchange(running->State().innermost, this);
}

CancellableCall::~CancellableCall() {
  // A call ends on every way out of it, and one of those ways runs with
  // nothing of the design executing: the frame of an execution still suspended
  // when the run ends is released where it stands. What the execution was in is
  // gone by then, with nothing left to consult it.
  if (RunningState* const running = current_runtime().TryRunning();
      running != nullptr && running->innermost == this) {
    running->innermost = caller;
  }
}

auto TargetsForReport(RuntimeEffects& effects, const CancellationTarget* label)
    -> ReportTargets {
  const auto as_it_stands = [](const CancellationTarget& target) {
    return CapturedTarget{.target = &target, .generation = target.Generation()};
  };
  ReportTargets targets;
  if (label != nullptr) targets.label = as_it_stands(*label);
  auto record = [&](CancellationTarget& target) {
    if (target.IsOutermostOfProcess()) targets.outermost = as_it_stands(target);
  };
  if (Runner* const running = effects.RunningExecution(); running != nullptr) {
    ForEachTargetAround(
        *running, base::FunctionRef<void(CancellationTarget&)>(record));
  }
  return targets;
}

void ForEachTargetAround(
    Runner& running, base::FunctionRef<void(CancellationTarget&)> visit) {
  ForEachActivation(running, [&](const CancellableActivation& activation) {
    ForEachTargetOf(activation, visit);
  });
}

auto LeavesATarget(Runner& running) -> bool {
  return OutermostLeaving(running) != nullptr;
}

namespace {

// The whole question, asked once something has marked that a departure may be
// due: one that is due is raised, and where none is, the mark is forgotten.
// Kept out of line so that what every point regaining control runs is only the
// look at the mark.
[[gnu::noinline]] void TakeMarkedDeparture(Runner& running) {
  if (RuntimeProcess* process = running.ProcessIfMade();
      process != nullptr && process->TerminationIsDue()) {
    RaiseUnclaimableEffect();
  }
  if (running.State().ended_the_run) {
    RaiseUnclaimableEffect();
  }
  if (CancellableActivation* const landing = OutermostLeaving(running);
      landing != nullptr) {
    if (*landing->position == nullptr ||
        !(*landing->position)->IsWithin(*landing->leaving)) {
      throw InternalError(
          "TakeMarkedDeparture: an execution is to leave a named block it no "
          "longer stands inside -- please report this as a bug");
    }
    throw ControlEffect{.landing = landing};
  }
  running.ForgetDepartureMark();
}

// Has what is running go on just past `target`, which `activation`, the one it
// is in, leaves. It regains control there, so whatever else it owes is raised:
// leaving a target further out, as a callback a `disable` made may have asked,
// or its own end.
void GoOnPast(
    RuntimeEffects& effects, CancellableActivation& activation,
    const CancellationTarget& target) {
  if (activation.leaving == &target) {
    activation.leaving = nullptr;
  }
  TakeDepartureIfDue(effects);
}

}  // namespace

void TakeDepartureIfDue(RuntimeEffects& effects) {
  if (Runner* running = effects.RunningExecution();
      running != nullptr && running->DepartureMayBeDue()) {
    TakeMarkedDeparture(*running);
  }
}

auto RegionLandsEffect(
    RuntimeEffects& effects, const ControlEffect& effect,
    CancellableActivation* activation, CancellationTarget* target) -> bool {
  if (effect.landing != activation || activation->leaving != target) {
    return false;
  }
  GoOnPast(effects, *activation, *target);
  return true;
}

auto RunningDepartureIsDue(RuntimeEffects& effects) -> bool {
  const RunningState* running = effects.TryRunning();
  return RunningIsDisabled(effects) ||
         (running != nullptr && running->ended_the_run);
}

auto RunningIsDisabled(RuntimeEffects& effects) -> bool {
  if (const RuntimeProcess* process = effects.RunningProcessIfMade();
      process != nullptr && process->TerminationIsDue()) {
    return true;
  }
  Runner* const running = effects.RunningExecution();
  return running != nullptr && LeavesATarget(*running);
}

void RecordRunningEndedTheRun(RuntimeEffects& effects) {
  if (Runner* running = effects.RunningExecution(); running != nullptr) {
    running->State().ended_the_run = true;
    running->MarkDepartureMayBeDue();
  }
}

void RaiseUnclaimableEffect() {
  throw ControlEffect{.landing = nullptr};
}

void RaiseDeclinedDeparture(ControlEffect effect) {
  throw ControlEffect{.landing = effect.landing};
}

auto ClassifyUnwind() -> Unwound {
  // The raise is caught here in the same breath, so nothing leaves this
  // function still unwinding.
  try {
    throw;
  } catch (const ControlEffect&) {
    return {true, std::current_exception()};
  } catch (...) {
    return {false, std::current_exception()};
  }
}

auto CatchUnwind(abi::ReactionSetup part, void* receiver, void* reaction)
    -> std::expected<bool, Unwound> {
  try {
    return part(receiver, reaction);
  } catch (...) {
    return std::unexpected(ClassifyUnwind());
  }
}

auto CatchUnwind(abi::ReactionPass part, void* receiver)
    -> std::expected<void, Unwound> {
  try {
    part(receiver);
    return {};
  } catch (...) {
    return std::unexpected(ClassifyUnwind());
  }
}

auto CatchUnwind(base::FunctionRef<void()> run)
    -> std::expected<void, Unwound> {
  try {
    run();
    return {};
  } catch (...) {
    return std::unexpected(ClassifyUnwind());
  }
}

void ResumeUnwind(const Unwound& unwound) {
  std::rethrow_exception(unwound.raised);
}

void SettleRaised(RuntimeEffects& effects, const std::exception_ptr& raised) {
  ReportRaisedError(effects, raised);
  RecordRunningEndedTheRun(effects);
}

auto ReceiveDeparture() -> ControlEffect {
  // Asked the same way as above, and for the same reason. Anything neither
  // arm names leaves by the same raise that asked, which carries it on
  // unchanged.
  try {
    throw;
  } catch (const ControlEffect& effect) {
    return effect;
  } catch (const std::exception&) {
    SettleRaised(current_runtime(), std::current_exception());
    return ControlEffect{.landing = nullptr};
  }
}

Unwound::Unwound(bool control_effect, std::exception_ptr raised)
    : control_effect(control_effect), raised(std::move(raised)) {
}
Unwound::Unwound(const Unwound&) = default;
auto Unwound::operator=(const Unwound&) -> Unwound& = default;
Unwound::Unwound(Unwound&&) noexcept = default;
auto Unwound::operator=(Unwound&&) noexcept -> Unwound& = default;
Unwound::~Unwound() = default;

CancellationTarget::CancellationTarget() = default;
CancellationTarget::~CancellationTarget() = default;

template union NoDestructor<CancellationTarget>;
template union NoDestructor<CancellableBody>;

namespace {

// The targets `running` is active in, outermost first: all it stands inside but
// one an earlier disable has it leave and whatever is inside that, which it
// executes no more though it has not left yet.
auto ActiveTargets(Runner& running) -> std::vector<CancellationTarget*> {
  std::vector<CancellationTarget*> active;
  ForEachActivation(running, [&](const CancellableActivation& activation) {
    ForEachTargetOf(activation, [&](CancellationTarget& target) {
      active.push_back(&target);
      if (activation.leaving == &target) active.clear();
    });
  });
  std::ranges::reverse(active);
  return active;
}

// The targets a `disable` ends (LRM 9.6.2), each once, gathered before it has
// anything leave, since one its execution has left is executed no more.
class EndedTargets {
 public:
  void Add(std::span<CancellationTarget* const> active) {
    for (CancellationTarget* const each : active) {
      if (!std::ranges::contains(ended_, each)) ended_.push_back(each);
    }
  }

  // `target`, and what the executions standing inside it have entered since, a
  // task down a chain of enables among them.
  void AddThoseOfExecutionsInside(CancellationTarget& target) {
    ForEachStandingInside(target, [&](CancellableActivation& activation) {
      // One already ending runs nothing a disable could end.
      Runner& execution = *activation.execution;
      if (const RuntimeProcess* const process = execution.ProcessIfMade();
          process != nullptr && process->TerminationIsDue()) {
        return;
      }
      const std::vector<CancellationTarget*> active = ActiveTargets(execution);
      Add({std::ranges::find(active, &target), active.end()});
    });
  }

  // `target` and what `activation`, which calls nothing now, has entered since.
  void AddThoseOf(
      const CancellableActivation& activation, CancellationTarget& target) {
    std::vector<CancellationTarget*> inside;
    ForEachTargetOf(
        activation, [&](CancellationTarget& each) { inside.push_back(&each); });
    std::ranges::reverse(inside);
    Add({std::ranges::find(inside, &target), inside.end()});
  }

  // `target`, where a process started inside it is to end, and every target
  // such a process has entered.
  void AddThoseOfWhatItStarted(CancellationTarget& target) {
    target.StartedInside().ForEach([&](TargetMembership& member) {
      if (member.process->TerminationIsDue()) return;
      Add(std::array{&target});
      if (Runner* const execution = member.process->ExecutionHoldingState()) {
        Add(ActiveTargets(*execution));
      }
    });
  }

  [[nodiscard]] auto Targets() const
      -> const std::vector<CancellationTarget*>& {
    return ended_;
  }

 private:
  std::vector<CancellationTarget*> ended_;
};

// Who is called back for each named block and task a `disable` ended, once they
// have been disabled and before the execution that disabled them goes on, which
// it may be about to leave (LRM 38.36.1 cbDisable), null where nobody is.
auto WatchingDisables(RuntimeEffects& effects) -> VpiCallbacks* {
  VpiCallbacks* const callbacks = AsRuntime(effects).CallbacksIfMade();
  return callbacks != nullptr && callbacks->WatchesDisables() ? callbacks
                                                              : nullptr;
}

// Ends every execution inside `target`, the disabling one included, which has
// yet to take its own departure.
void EndExecutionsInside(RuntimeEffects& effects, CancellationTarget& target) {
  VpiCallbacks* const watching = WatchingDisables(effects);
  EndedTargets ended;
  if (watching != nullptr) {
    ended.AddThoseOfExecutionsInside(target);
    ended.AddThoseOfWhatItStarted(target);
  }
  target.HaveActivationsLeave(effects);
  target.EndWhatItStarted(effects);
  if (watching != nullptr) watching->Disabled(ended.Targets());
}

}  // namespace

void Disable(RuntimeEffects& effects, CancellationTarget* target) {
  EndExecutionsInside(effects, *target);
  TakeDepartureIfDue(effects);
}

void DisableEnclosing(
    RuntimeEffects& effects, CancellationTarget* target,
    CancellableActivation* activation) {
  EndExecutionsInside(effects, *target);
  GoOnPast(effects, *activation, *target);
}

void DisableInCall(
    RuntimeEffects& effects, CancellationTarget* target,
    CancellableActivation* activation) {
  VpiCallbacks* const watching = WatchingDisables(effects);
  EndedTargets ended;
  if (watching != nullptr) {
    ended.AddThoseOf(*activation, *target);
    ended.AddThoseOfWhatItStarted(*target);
  }
  target->EndWhatItStarted(effects);
  if (watching != nullptr) watching->Disabled(ended.Targets());
  GoOnPast(effects, *activation, *target);
}

}  // namespace lyra::runtime
