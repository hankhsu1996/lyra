#pragma once

#include <cstdint>

#include "lyra/base/source_location.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/object_ref.hpp"

namespace lyra::runtime {

// LRM 9.7 `process::state`, in declaration order: `status()` reports the
// process's state as one of these, and the underlying integer is what the
// SystemVerilog program compares against the enum members. The simulated
// program is what tells these apart, never Lyra, so it is not a dispatch set.
enum class ProcessStatusCode : std::int32_t {
  kFinished = 0,
  kRunning = 1,
  kWaiting = 2,
  kSuspended = 3,
  kKilled = 4,
};

// LRM 9.7 `process::self()`: a handle to the process making the call. A task or
// function runs in its caller's thread (LRM 9.5), so this returns the enclosing
// executing process, reached through the ambient execution context. Code that
// runs on no thread -- a declaration assignment, before any procedure starts
// (LRM 10.5), or a strobed write's argument (LRM 21.2.2) -- calls it as no
// process, and the handle it answers is null.
auto ProcessSelf(RuntimeEffects& runtime) -> value::ObjectRef;

// LRM 9.7 `process::status()`: the process's execution state projected onto the
// LRM `state` enum. The state lives on the persistent process node rather than
// the coroutine frame, so a process remains observable through a surviving
// handle after its body terminates. A terminated process reports FINISHED or
// KILLED by how it terminated -- the completion slot is gone by then, so the
// distinction is read from the node's persistent terminal cause.
auto ProcessStatus(const value::ObjectRef& self, base::SourceLocation at)
    -> value::Int;

// LRM 9.7 `process::kill()`: forcibly terminate the process and all its
// descendant subprocesses. Each terminated node is marked KILLED and its
// execution released, so nothing can resume it, and every process awaiting one
// is woken.
//
// Killing the calling process or one of its ancestors is a deferred,
// safe-boundary termination: a running process cannot release the execution it
// is running in, and that execution is somewhere in the killed subtree. Every
// off-path node (each parked at a safe boundary) is torn down synchronously,
// while the chain that owns the running execution is kept linked so it stays
// alive;
// the running process's own termination is requested (taken off whatever could
// wake it, cause recorded) and its body is unwound to the engine's resume
// boundary, where the terminal state is published and the retained chain
// released.
void ProcessKill(
    const value::ObjectRef& self, RuntimeEffects& runtime,
    base::SourceLocation at);

// Waiting for another process to terminate (LRM 9.7 `process::await`). It is
// enrolled on the target's termination before the target's state is first
// asked, so a termination landing between the two is the one the asking sees.
class ProcessTerminationAwaiter final : public StateAwaiter {
 public:
  // Awaiting another process (LRM 9.7) is a method call, not an event control
  // or a wait statement, so LRM 12.4.2.1 does not make resuming from it a
  // violation report flush point.
  explicit ProcessTerminationAwaiter(value::ObjectRef target);
  ProcessTerminationAwaiter(const ProcessTerminationAwaiter&) = delete;
  auto operator=(const ProcessTerminationAwaiter&)
      -> ProcessTerminationAwaiter& = delete;
  ProcessTerminationAwaiter(ProcessTerminationAwaiter&&) = delete;
  auto operator=(ProcessTerminationAwaiter&&)
      -> ProcessTerminationAwaiter& = delete;
  ~ProcessTerminationAwaiter() override;

 private:
  [[nodiscard]] auto Holds() const -> bool override;

  // Holds the target across the suspension: once it has ended, whoever started
  // it releases it, and this wait still reads it after that.
  value::ObjectRef target_;
};

// LRM 9.7 `process::await`: wait for another process to terminate, normally or
// forcibly. Termination is monotonic -- the target terminates once -- so
// waiting again after the caller was stopped is the same question asked afresh,
// and a target that has already terminated leaves nothing to wait for. It is an
// error to await the calling process, which cannot wait for its own
// termination.
auto ProcessAwait(
    const value::ObjectRef& self, RuntimeEffects& runtime,
    base::SourceLocation at) -> ProcessTerminationAwaiter;

// LRM 9.7 `process::suspend()`: pause a process. It is an error to suspend the
// calling process (a function cannot suspend its own execution). Suspending a
// process that is already suspended or terminated has no effect.
void ProcessSuspend(
    const value::ObjectRef& self, RuntimeEffects& runtime,
    base::SourceLocation at);

// LRM 9.7 `process::resume()`: restart a suspended process. A process that is
// not suspended is unaffected. Otherwise it waits again for the same thing it
// was waiting for, and runs in the current time step where that has already
// happened -- which is the whole of the clause, because a process that was
// runnable when it was stopped is one whose wait was already satisfied.
void ProcessResume(
    const value::ObjectRef& self, RuntimeEffects& runtime,
    base::SourceLocation at);

}  // namespace lyra::runtime
