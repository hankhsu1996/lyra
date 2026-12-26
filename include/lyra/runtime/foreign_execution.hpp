#pragma once

#include <memory>

#include "lyra/runtime/closure.hpp"
#include "lyra/runtime/coroutine.hpp"
#include "lyra/runtime/owned_call.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/runtime_process.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/callable_bounds.hpp"

namespace lyra::runtime {

// The execution vehicle that carries an activation's thread across a suspension
// when the scheduler cannot re-enter the activation's coroutine directly: its
// continuation is buried under a native call stack the runtime does not own (a
// DPI foreign task, LRM 35.5.1.1). Resuming re-enters that native stack on its
// own stack and lets it run on to its next suspension or its return, so the
// scheduler drives this vehicle instead of the coroutine handle.
class ForeignExecution {
 public:
  ForeignExecution() = default;
  ForeignExecution(const ForeignExecution&) = delete;
  auto operator=(const ForeignExecution&) -> ForeignExecution& = delete;
  ForeignExecution(ForeignExecution&&) = delete;
  auto operator=(ForeignExecution&&) -> ForeignExecution& = delete;
  // Defined in this class's own source file, because a class whose virtual
  // functions are all written in a header is emitted into every translation
  // unit that builds one.
  virtual ~ForeignExecution();

  // Re-enter the native stack this vehicle owns and run it on until it yields
  // again or returns. Returns to the caller either way; `IsDone` distinguishes
  // the two. The activation's coroutine is resumed from within that stack, not
  // by the caller.
  virtual void Resume() = 0;

  // Whether the foreign call has returned. False while it is suspended mid-call
  // with more to run; true once its entry has run to completion.
  [[nodiscard]] virtual auto IsDone() const -> bool = 0;
};

// Creates a foreign execution that runs `entry` -- the foreign call -- on its
// own stack. It does not start: the first `Resume` enters it. `entry` returning
// marks it done.
auto MakeForeignExecution(OwnedCall entry) -> std::unique_ptr<ForeignExecution>;

// Suspends the foreign execution currently running on this thread, handing
// control back to whoever last resumed it. Called from within the foreign call
// (the exported-task driver when its SV body suspends across the boundary); the
// matching `Resume` continues just past here. It is an error to call this with
// no foreign execution running on the thread.
void YieldForeignExecution();

// Whether foreign code now running is on a stack of its own, which an imported
// task's call is and an imported function's is not, so that it can wait there.
[[nodiscard]] auto ForeignExecutionIsRunning() -> bool;

// The thread whose foreign call is running on this host thread right now --
// the one that entered the current foreign execution. The exported-task
// driver, reached from foreign C with no engine handle, uses it to run the
// exported body in that thread (LRM 9.5). It is an error to call this outside
// a foreign call.
auto CurrentForeignThread() -> CoroutineThread&;

// Installs `thread` as the one whose foreign call is running, for the dynamic
// extent of a scope. The exported-task driver, given no engine handle by
// foreign C, reads it to run its body in that thread. The one it replaces is
// restored, so a nested foreign call unwinds to its caller's.
class ForeignThreadGuard {
 public:
  explicit ForeignThreadGuard(CoroutineThread& thread);
  ForeignThreadGuard(const ForeignThreadGuard&) = delete;
  auto operator=(const ForeignThreadGuard&) -> ForeignThreadGuard& = delete;
  ForeignThreadGuard(ForeignThreadGuard&&) = delete;
  auto operator=(ForeignThreadGuard&&) -> ForeignThreadGuard& = delete;
  ~ForeignThreadGuard();

 private:
  CoroutineThread* previous_thread_;
};

// Runs the execution `frame` names to its end on the stack the current foreign
// call is using, `frame` having been entered as its thread's innermost frame.
// That stack cannot be parked the way a coroutine is, so between two stretches
// of the body the vehicle yields to the scheduler (LRM 35.5.1.5), and when the
// scheduler drives it again the thread goes on where it stopped -- its
// innermost frame, which may be a task the body called. A body that consumes
// no simulation time is done on the first resume.
void DriveOnForeignStack(Activation& frame);

// The wait for a DPI import task's foreign call (LRM 35.5.2): `foreign_call` is
// made as the frame stops here, on a fiber, so that an exported task the call
// reaches can suspend across the boundary, and on the process the run is
// executing. A call that returns without consuming time lets the frame carry on
// at once; one that suspended leaves the frame under it, and what continues the
// frame then is the vehicle rather than an occurrence, because the call is on a
// stack of its own. Returning from a foreign call is no point LRM 12.4.2.1
// makes a flush point.
class ForeignTaskCallAwaiter final : public Awaiter {
 public:
  ForeignTaskCallAwaiter(
      RuntimeEffects& effects,
      OwnedClosure<support::EffectSignature> foreign_call);
  ForeignTaskCallAwaiter(const ForeignTaskCallAwaiter&) = delete;
  auto operator=(const ForeignTaskCallAwaiter&)
      -> ForeignTaskCallAwaiter& = delete;
  ForeignTaskCallAwaiter(ForeignTaskCallAwaiter&&) = delete;
  auto operator=(ForeignTaskCallAwaiter&&) -> ForeignTaskCallAwaiter& = delete;
  ~ForeignTaskCallAwaiter() override;

  void Stop(Stopping& stopping) override;

 private:
  RuntimeEffects* effects_;
  OwnedClosure<support::EffectSignature> foreign_call_;
};

auto ForeignTaskCall(
    RuntimeEffects& effects,
    OwnedClosure<support::EffectSignature> foreign_call)
    -> ForeignTaskCallAwaiter;

}  // namespace lyra::runtime
