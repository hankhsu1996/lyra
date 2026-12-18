#include "lyra/runtime/cancellation.hpp"

#include <algorithm>
#include <exception>
#include <memory>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/runtime_process.hpp"
#include "lyra/runtime/vpi_callbacks.hpp"

namespace lyra::runtime {

void CancellationTarget::Invalidate(RuntimeEffects& effects) {
  ++generation_;
  // Waking the blocked executions that land past the target is the same act an
  // event trigger performs on what waits on it: a blocked execution would
  // otherwise never regain control -- a `wait` whose condition no longer
  // becomes true is the whole point -- and waking it takes it off the wait it
  // was parked on, so that wait cannot wake it a second time. An execution that
  // is running, already runnable, or stopped from outside is not blocked and
  // reaches the check on its own, when it next runs.
  //
  // An activity enabled within the target has nothing past it to regain
  // control for, so it is ended here. Ending one releases its frame, which
  // leaves every target it is inside and may end its descendants, so the ones
  // to end are gathered first and each is held until it has been ended.
  std::vector<std::shared_ptr<RuntimeProcess>> ended;
  members_.ForEach([&](TargetMembership& member) {
    switch (member.origin) {
      case MembershipOrigin::kEntered:
        member.process->MarkDepartureMayBeDue();
        if (Activation* blocked = member.process->BlockedLeaf()) {
          effects.Wake(blocked);
        }
        return;
      case MembershipOrigin::kEnabledWithin:
        ended.push_back(member.process->Shared());
        return;
    }
    throw InternalError(
        "CancellationTarget::Invalidate: unknown membership origin");
  });
  for (const std::shared_ptr<RuntimeProcess>& process : ended) {
    RuntimeProcess::Kill(*process, effects);
  }
}

void EnterCancellationTarget(
    RuntimeEffects& effects, CancellationTarget* target) {
  RunningState& running = effects.Running();
  running.targets.Push(target);
  // A target finds what has no membership only through what it runs, so no
  // `disable` of it can mark what is running; what is running asks every time
  // instead, for as long as it is inside one.
  if (!running.targets.DisableTellsIt()) {
    effects.RunningExecution()->MarkDepartureMayBeDue();
  }
}

void LeaveCancellationTarget(
    RuntimeEffects& effects, CancellationTarget* target) {
  // A body's extent is left on every way out of it, and one of those ways runs
  // with nothing of the design executing: the frame of an execution still
  // suspended when the run ends is released where it stands, which runs the
  // cleanups it was holding open. There is nothing to withdraw the entry from
  // then, and nothing that could still consult it (LRM 9.6.2).
  if (RunningState* running = effects.TryRunning(); running != nullptr) {
    running->targets.Pop(target);
  }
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
  const RunningState& state = running.State();
  if (state.ended_the_run) {
    RaiseUnclaimableEffect();
  }
  if (CancellationTarget* target = state.targets.OutermostInvalidated();
      target != nullptr) {
    throw ControlEffect{.target = target};
  }
  if (state.targets.DisableTellsIt()) {
    running.ForgetDepartureMark();
  }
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
    CancellationTarget* target) -> bool {
  if (effect.target != target) {
    return false;
  }
  return !RunningDepartureIsDue(effects);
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
  const RunningState* running = effects.TryRunning();
  return running != nullptr &&
         running->targets.OutermostInvalidated() != nullptr;
}

void RecordRunningEndedTheRun(RuntimeEffects& effects) {
  if (Runner* running = effects.RunningExecution(); running != nullptr) {
    running->State().ended_the_run = true;
    running->MarkDepartureMayBeDue();
  }
}

void RaiseUnclaimableEffect() {
  throw ControlEffect{.target = nullptr};
}

void RaiseDeclinedDeparture(ControlEffect effect) {
  throw ControlEffect{.target = effect.target};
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
    return ControlEffect{.target = nullptr};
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

namespace {

// The targets a `disable` of `target` ends (LRM 9.6.2): `target` and every one
// entered within it by an execution still active inside it -- what is running,
// and each execution enrolled there -- a task down a chain of enables among
// them, each once; none where nothing active is inside `target`, which a
// `disable` of it then ends nothing of. An execution an earlier disable or a
// kill already ended is not active, though it has not left yet. Gathered
// before the disable takes anything off its targets.
auto EndedByDisabling(CancellationTarget& target, RuntimeEffects& effects)
    -> std::vector<CancellationTarget*> {
  std::vector<CancellationTarget*> ended;
  const auto add = [&](const EnclosingTargets& targets) {
    for (CancellationTarget* each : targets.EndedByDisabling(target)) {
      if (std::ranges::find(ended, each) == ended.end()) ended.push_back(each);
    }
  };
  if (const RunningState* running = effects.TryRunning(); running != nullptr) {
    add(running->targets);
  }
  target.Members().ForEach([&](TargetMembership& member) {
    // One already ending runs nothing a disable could end.
    if (member.process->TerminationIsDue()) return;
    if (const RunningState* held = member.process->HeldState()) {
      add(held->targets);
    }
  });
  return ended;
}

}  // namespace

void Disable(CancellationTarget* target, RuntimeEffects& effects) {
  // LRM 38.36.1 cbDisable: foreign code is called back for each named block
  // and task the disable ended, once they have been disabled and before the
  // execution that disabled them goes on, which it may be about to leave.
  VpiCallbacks* callbacks = AsRuntime(effects).CallbacksIfMade();
  const bool watched = callbacks != nullptr && callbacks->WatchesDisables();
  const std::vector<CancellationTarget*> ended =
      watched ? EndedByDisabling(*target, effects)
              : std::vector<CancellationTarget*>{};
  target->Invalidate(effects);
  if (watched) callbacks->Disabled(ended);
  TakeDepartureIfDue(effects);
}

}  // namespace lyra::runtime
