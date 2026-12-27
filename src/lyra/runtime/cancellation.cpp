#include "lyra/runtime/cancellation.hpp"

#include <algorithm>
#include <array>
#include <exception>
#include <memory>
#include <ranges>
#include <span>
#include <utility>
#include <vector>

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
  entered_.ForEach([&](TargetMembership& member) {
    member.process->MarkDepartureMayBeDue();
    if (Activation* blocked = member.process->BlockedLeaf()) {
      effects.Wake(blocked);
    }
  });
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

// The targets a `disable` of `target` ends (LRM 9.6.2), each once: `target`,
// where anything active is inside it, and every target active within it. Of
// what entered `target` those are the ones entered since, a task down a chain
// of enables among them; of a process started inside it, every one that process
// has entered. A target the starter had entered is not among them once the
// starter has left it, since it is executed no more (LRM 9.6.2). An execution
// an earlier disable or a kill already ended is not active, though it has not
// left yet. Gathered before the disable takes anything off its targets.
auto EndedByDisabling(CancellationTarget& target, RuntimeEffects& effects)
    -> std::vector<CancellationTarget*> {
  std::vector<CancellationTarget*> ended;
  const auto add = [&](std::span<CancellationTarget* const> active) {
    for (CancellationTarget* const each : active) {
      if (!std::ranges::contains(ended, each)) ended.push_back(each);
    }
  };
  const auto add_from_the_target = [&](const EnteredTargets& entered) {
    const std::vector<CancellationTarget*> active = entered.Active();
    add({std::ranges::find(active, &target), active.end()});
  };
  if (const RunningState* running = effects.TryRunning(); running != nullptr) {
    add_from_the_target(running->targets);
  }
  // One already ending runs nothing a disable could end.
  target.Entered().ForEach([&](TargetMembership& member) {
    if (member.process->TerminationIsDue()) return;
    if (const RunningState* held = member.process->HeldState()) {
      add_from_the_target(held->targets);
    }
  });
  target.StartedInside().ForEach([&](TargetMembership& member) {
    if (member.process->TerminationIsDue()) return;
    add(std::array{&target});
    if (const RunningState* held = member.process->HeldState()) {
      add(held->targets.Active());
    }
  });
  return ended;
}

}  // namespace

void Disable(RuntimeEffects& effects, CancellationTarget* target) {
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
