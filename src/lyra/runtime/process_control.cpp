#include "lyra/runtime/process_control.hpp"

#include <cstdint>
#include <string_view>
#include <utility>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/simulation_error.hpp"
#include "lyra/base/source_location.hpp"
#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/coroutine.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/runtime_process.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/object_ref.hpp"

namespace lyra::runtime {

namespace {

// The process node a reference names. A reference states which object it refers
// to and leaves what may be read through it to the program point holding it;
// every point here assumes the same class, so it is named once.
auto ProcessNodeOf(const value::ObjectRef& self) -> RuntimeProcess& {
  return *self.Object<RuntimeProcess>(base::SourceLocation{});
}

// The process node a reference names, where `method` may act on it: LRM 9.7
// restricts `kill()`, `await()`, `suspend()` and `resume()` to a process an
// initial or always procedure created, or a fork of one. Asked before anything
// else the method does, so a refused one waits for nothing and changes nothing.
auto ControlledProcessOf(const value::ObjectRef& self, std::string_view method)
    -> RuntimeProcess& {
  RuntimeProcess& target = ProcessNodeOf(self);
  if (!CreatedByInitialOrAlways(target.Creator())) {
    throw SimulationError(
        "'process::{}' applies only to a process an initial or always "
        "procedure created, or a fork of one",
        method);
  }
  return target;
}

}  // namespace

ProcessTerminationAwaiter::ProcessTerminationAwaiter(value::ObjectRef target)
    : StateAwaiter(OnResuming::kKeepsPendingReports, 1),
      target_(std::move(target)) {
  EnrolOn(target_.Get<RuntimeProcess>()->Termination());
}

ProcessTerminationAwaiter::~ProcessTerminationAwaiter() = default;

auto ProcessTerminationAwaiter::Holds() const -> bool {
  return target_.Get<RuntimeProcess>()->IsTerminated();
}

auto ProcessSelf(RuntimeEffects& runtime) -> value::ObjectRef {
  RuntimeProcess* const running = runtime.RunningProcess();
  if (running == nullptr) {
    return value::ObjectRef{};
  }
  return SelfHandle(running);
}

auto ProcessStatus(const value::ObjectRef& self, base::SourceLocation at)
    -> value::Int {
  const base::SourceLocationScope bound(at);
  const RuntimeProcess& node = ProcessNodeOf(self);
  const ProcessStatusCode code = [&] {
    // A process that ended the run runs nothing of the design again, whether
    // or not its frame has settled -- one that ended it in an exported task
    // waits on the foreign stack until the run's end releases it -- so it
    // reports having left its body, as one whose frame settled does.
    if (node.EndedTheRun()) {
      return ProcessStatusCode::kKilled;
    }
    switch (node.ExecutionState()) {
      case ProcessExecutionState::kCreated:
      case ProcessExecutionState::kRunning:
        return ProcessStatusCode::kRunning;
      case ProcessExecutionState::kWaiting:
        return ProcessStatusCode::kWaiting;
      case ProcessExecutionState::kSuspended:
        return ProcessStatusCode::kSuspended;
      case ProcessExecutionState::kTerminated:
        return node.TerminationCause() == ProcessTerminationCause::kKilled
                   ? ProcessStatusCode::kKilled
                   : ProcessStatusCode::kFinished;
    }
    throw InternalError("ProcessStatus: unknown process execution state");
  }();
  return value::Int::FromInt(static_cast<std::int32_t>(code));
}

void ProcessKill(
    const value::ObjectRef& self, RuntimeEffects& runtime,
    base::SourceLocation at) {
  const base::SourceLocationScope bound(at);
  RuntimeProcess::KillWithDescendants(
      {ControlledProcessOf(self, "kill").Shared()}, runtime);
  TakeDepartureIfDue(runtime);
}

auto ProcessAwait(
    const value::ObjectRef& self, RuntimeEffects& runtime,
    base::SourceLocation at) -> ProcessTerminationAwaiter {
  const base::SourceLocationScope bound(at);
  // The checks are here at the call, symmetric with `suspend`, so the wait
  // itself is pure readiness.
  if (&ControlledProcessOf(self, "await") == runtime.RunningProcessIfMade()) {
    // LRM 9.7.
    throw SimulationError(
        "'process::await' on the calling process is not allowed");
  }
  return ProcessTerminationAwaiter{self};
}

void ProcessSuspend(
    const value::ObjectRef& self, RuntimeEffects& runtime,
    base::SourceLocation at) {
  const base::SourceLocationScope bound(at);
  // The process's execution does the state transition and the detach;
  // nothing here schedules.
  RuntimeProcess& target = ControlledProcessOf(self, "suspend");
  // LRM 9.7. A process whose execution is under way is the one the call runs
  // in, even where the call is made from code run inside that execution as
  // though it made it -- a covergroup sampled on an event it triggers (LRM
  // 19.3).
  if (&target == runtime.RunningProcessIfMade() || target.IsExecuting()) {
    throw SimulationError(
        "'process::suspend' on the calling process is not allowed");
  }
  target.Suspend();
}

void ProcessResume(
    const value::ObjectRef& self, RuntimeEffects& runtime,
    base::SourceLocation at) {
  const base::SourceLocationScope bound(at);
  ControlledProcessOf(self, "resume").Resume(runtime);
}

}  // namespace lyra::runtime
