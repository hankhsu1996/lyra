#include "lyra/runtime/runtime_process.hpp"

#include <coroutine>
#include <exception>
#include <memory>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/coroutine.hpp"
#include "lyra/runtime/foreign_execution.hpp"
#include "lyra/runtime/generated_call_scope.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/region.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/wait.hpp"

namespace lyra::runtime {

namespace {

// What `randomize()` asks of a process (LRM 18.6): it declares no random
// variable and states no constraint, and its hooks do nothing, as a class
// extending nothing that declares none of them has (LRM 9.7, 18.6.2).
constexpr abi::ClassObjectInfo kProcessRandomization{};

// The definition of a process, ended as the class `T` it was made as: one
// holding the thread that executes it, or one made for an execution held
// elsewhere.
template <typename T>
constexpr abi::ObjectDefinition kProcessObjectDefinition{
    .base = nullptr,
    .scope = nullptr,
    .class_object = &kProcessRandomization,
    .end = &EndObjectOf<T>,
    .interfaces = {},
    .methods = nullptr,
    .declaring_instance = nullptr,
    .interface_reaches = {}};

}  // namespace

ProcessExecution::ProcessExecution() = default;
ProcessExecution::~ProcessExecution() = default;

RuntimeProcess::RuntimeProcess(
    const abi::ObjectDefinition& definition, ProcessExecution& execution,
    DrawRng generator)
    : ClassObject(definition, generator), execution_(&execution) {
}

RuntimeProcess::~RuntimeProcess() = default;

auto RuntimeProcess::Create(ProcessExecution& execution, DrawRng generator)
    -> std::shared_ptr<RuntimeProcess> {
  std::unique_ptr<RuntimeProcess> created(new RuntimeProcess(
      kProcessObjectDefinition<RuntimeProcess>, execution, generator));
  // The process ends through the reference from here, which every holder of
  // it shares.
  return std::static_pointer_cast<RuntimeProcess>(
      created.release()->TakeCreatorsShare());
}

auto RuntimeProcess::Shared() -> std::shared_ptr<RuntimeProcess> {
  return std::static_pointer_cast<RuntimeProcess>(shared_from_this());
}

auto RuntimeProcess::EndedTheRun() const -> bool {
  const RunningState* const held = execution_->HeldState();
  return held != nullptr && held->ended_the_run;
}

auto RuntimeProcess::DepartureIsDue() const -> bool {
  const RunningState* const held = execution_->HeldState();
  return TerminationIsDue() ||
         (held != nullptr && (held->ended_the_run ||
                              held->targets.OutermostInvalidated() != nullptr));
}

auto CoroutineProcess::Create(
    ExecutionContext context, Coroutine<void> coroutine, DrawRng generator)
    -> std::shared_ptr<CoroutineProcess> {
  std::unique_ptr<CoroutineProcess> created(
      new CoroutineProcess(context, std::move(coroutine), generator));
  return std::static_pointer_cast<CoroutineProcess>(
      created.release()->TakeCreatorsShare());
}

// The thread is constructed after the process part, which only records where
// it will be.
CoroutineProcess::CoroutineProcess(
    ExecutionContext context, Coroutine<void> coroutine, DrawRng generator)
    : RuntimeProcess(
          kProcessObjectDefinition<CoroutineProcess>, thread_, generator),
      thread_(*this, context, std::move(coroutine)) {
}

CoroutineProcess::~CoroutineProcess() = default;

CoroutineThread::CoroutineThread(
    RuntimeProcess& process, ExecutionContext context,
    Coroutine<void> coroutine)
    : process_(&process),
      context_(context),
      coroutine_(std::move(coroutine)),
      running_(process.Generator(), nullptr, &process),
      // Before the body runs, the top frame is the active leaf (what the engine
      // schedules to start the thread); a wait moves the leaf inward.
      current_leaf_(coroutine_.Token()) {
  // Wire the promise's back-pointer so a frame can recover its thread from
  // itself, which is what a wait reads to find the thread the frame it parks
  // belongs to.
  coroutine_.BindThread(*this);
}

CoroutineThread::~CoroutineThread() {
  while (!foreign_calls_.empty()) {
    foreign_calls_.pop_back();
  }
}

auto CoroutineThread::TopActivation() const -> Activation* {
  return coroutine_.Token();
}

auto RuntimeProcess::Parent() const -> RuntimeProcess* {
  return owned_by_ != nullptr ? owned_by_->Parent() : nullptr;
}

auto RuntimeProcess::Arrange(
    RuntimeEffects& services, Activation* leaf, Awaiter& awaiter,
    const Resumption& resumption) -> bool {
  return std::visit(
      Overloaded{
          [](const WithoutStopping&) { return false; },
          [&](const OnAnOccurrence&) {
            leaf->ParkOn(awaiter);
            return true;
          },
          [&](const LaterInThisTimeStep& later) {
            leaf->ParkOn(awaiter);
            services.Schedule(
                services.Now(), leaf->Context().regions[later.region], leaf);
            return true;
          },
          [&](const InRegion& in) {
            leaf->ParkOn(awaiter);
            services.Schedule(in.when, in.region, leaf);
            return true;
          },
          [&](const AtTime& at) {
            // A time already reached leaves nothing to wait for.
            if (at.when <= services.Now()) {
              return false;
            }
            leaf->ParkOn(awaiter);
            services.Schedule(at.when, leaf->Context().regions.active, leaf);
            return true;
          }},
      resumption);
}

auto RuntimeProcess::BlockedLeaf() -> Activation* {
  Activation* const leaf = execution_->Leaf();
  if (leaf == nullptr || leaf->awaiter == nullptr ||
      ExecutionState() != ProcessExecutionState::kWaiting) {
    return nullptr;
  }
  return leaf;
}

auto CoroutineThread::PushActivation(Coroutine<void> nested) -> Activation* {
  nested_activations_.push_back(std::move(nested));
  Activation* const leaf = nested_activations_.back().Token();
  // A called task runs in its caller's thread (LRM 9.5), so it reaches the same
  // identity, lineage and disable membership as the body that called it.
  leaf->thread = this;
  EnterLeaf(leaf);
  return leaf;
}

void CoroutineThread::PopActivation() {
  LeaveLeaf();
  nested_activations_.pop_back();
}

void CoroutineThread::EnterLeaf(Activation* leaf) {
  outer_leaves_.push_back(current_leaf_);
  current_leaf_ = leaf;
}

void CoroutineThread::LeaveLeaf() {
  current_leaf_ = outer_leaves_.back();
  outer_leaves_.pop_back();
}

auto Activation::Context() const -> const ExecutionContext& {
  return Thread().Context();
}

void EnterActivation(Activation& leaf) {
  leaf.Thread().EnterLeaf(&leaf);
}

void LeaveActivation(Activation& leaf) {
  leaf.Thread().LeaveLeaf();
}

void EnterNestedActivation(
    Activation& nested, std::coroutine_handle<> continuation) {
  nested.continuation = continuation;
  nested.thread = &current_runtime().RunningThread();
  EnterActivation(nested);
}

auto CoroutineThread::TakeInnermostRaisedError() -> std::exception_ptr {
  return nested_activations_.back().Handle().promise().TakeRaisedError();
}

void RuntimeProcess::Suspend() {
  // A process on its way to terminating is handed control only so that it can
  // finish leaving; stopping it there would leave it never terminated. One that
  // ended the run runs nothing of the design again, so there is nothing to
  // stop.
  if (suspended_ || terminated_ || termination_requested_ || EndedTheRun()) {
    return;
  }
  execution_->StopFromOutside();
  suspended_ = true;
}

void RuntimeProcess::Resume(RuntimeEffects& effects) {
  if (!suspended_) {
    return;
  }
  suspended_ = false;
  execution_->StartAgain(effects, DepartureIsDue());
}

void CoroutineThread::StopFromOutside() {
  // The wait it is parked on is told first, while the process still listens
  // there, and whatever that wakes, the process is stopped as it then stands:
  // woken, it is stopped ready to run (LRM 9.7). Then the leaf comes off
  // whatever could resume it -- the awaiter it is parked on or the queue it
  // sits in. The awaiter itself stays, because starting the process again
  // waits for that same thing.
  if (Awaiter* awaiter = current_leaf_->awaiter) {
    awaiter->Suspending();
  }
  current_leaf_->Withdraw();
}

void CoroutineThread::StartAgain(RuntimeEffects& effects, bool departure_due) {
  // An activation names an awaiter exactly while it is blocked, so naming none
  // is how a process stopped while already runnable says that it has nothing
  // left to wait for.
  Awaiter* const awaiter = current_leaf_->awaiter;
  const bool waits_again =
      awaiter != nullptr && !departure_due &&
      RuntimeProcess::Arrange(
          effects, current_leaf_, *awaiter, awaiter->Resuming());
  if (!waits_again) {
    effects.Wake(current_leaf_);
  }
}

void CoroutineThread::TakeOffWhatRunsIt() noexcept {
  current_leaf_->Withdraw();
}

void RuntimeProcess::DisableDescendants(RuntimeEffects& services) {
  children_.EndAll(services, nullptr);
}

void RuntimeProcess::Dismantle(RuntimeEffects& services) {
  TerminateSubtreeKilled(services);
  if (IsReleasable()) {
    Release();
  }
}

void RuntimeProcess::SettleOrRequestKilled(RuntimeEffects& services) {
  if (terminated_) {
    return;
  }
  // An execution with a foreign call still to return cannot be torn down where
  // it stands: the frames between it and its own belong to another language,
  // and such a frame ends only by running. So it is asked to stop and handed
  // control once more instead -- it leaves at the gate its own body passes, its
  // foreign frames return of their own accord (LRM 35.9), and the terminal
  // state is published when the body finally settles.
  if (execution_->HasLiveForeignCall()) {
    RequestTermination(ProcessTerminationCause::kKilled);
    services.Wake(execution_->Leaf());
    return;
  }
  SettleTerminated(ProcessTerminationCause::kKilled, services);
}

void RuntimeProcess::TerminateSubtreeKilled(RuntimeEffects& services) {
  DisableDescendants(services);
  SettleOrRequestKilled(services);
}

void RuntimeProcess::TerminateSubtreeDeferringRunning(
    RuntimeProcess& running, RuntimeEffects& services) {
  // Off-path children are killed and dismantled synchronously; the one child on
  // the path down to `running` is kept and recursed into, so the chain that
  // owns `running` survives until `running` settles at its safe boundary.
  children_.EndAll(services, &running);
  if (this == &running) {
    RequestTermination(ProcessTerminationCause::kKilled);
    return;
  }
  SettleOrRequestKilled(services);
}

auto RuntimeProcess::IsSelfOrAncestorOf(const RuntimeProcess& other) const
    -> bool {
  for (const RuntimeProcess* node = &other; node != nullptr;
       node = node->Parent()) {
    if (node == this) {
      return true;
    }
  }
  return false;
}

auto RuntimeProcess::IsReleasable() const -> bool {
  return terminated_ && children_.Empty();
}

void RuntimeProcess::Release() {
  owned_place_.Unlink();
  owned_by_ = nullptr;
  const std::shared_ptr<RuntimeProcess> last = std::move(owned_place_.held);
}

void RuntimeProcess::Kill(RuntimeProcess& process, RuntimeEffects& services) {
  RuntimeProcess* const caller = services.RunningProcessIfMade();
  if (caller != nullptr && process.IsSelfOrAncestorOf(*caller)) {
    process.TerminateSubtreeDeferringRunning(*caller, services);
    return;
  }
  process.TerminateSubtreeKilled(services);
  ReleaseTerminatedLineage(process);
}

void RuntimeProcess::ReleaseTerminatedLineage(RuntimeProcess& process) {
  RuntimeProcess* node = &process;
  while (node != nullptr && node->owned_by_ != nullptr &&
         node->IsReleasable()) {
    RuntimeProcess* parent = node->Parent();
    node->Release();
    node = parent;
  }
}

auto CoroutineThread::DriveForeignVehicle(ForeignExecution& fe) -> bool {
  const ForeignThreadGuard guard(*this);
  // Foreign code reached from here may call back into generated code (LRM
  // 35.7) that keeps values across a park, so each stretch of the call names
  // the call's own store. The scope is one stretch of the call rather than the
  // whole of it, because the stack parks between two stretches and a scope open
  // across that would still be the innermost one while some other execution
  // ran. No generated body completes into it -- the call ends by the foreign
  // code returning -- so nothing settles a departure here.
  const GeneratedCallScope stretch(fe.Values(), nullptr);
  fe.Resume();
  return fe.IsDone();
}

auto CoroutineThread::EnterForeignExecution(
    std::unique_ptr<ForeignExecution> fe) -> bool {
  ForeignExecution& entered = *foreign_calls_.emplace_back(std::move(fe));
  if (DriveForeignVehicle(entered)) {
    foreign_calls_.pop_back();
    return true;
  }
  return false;
}

void RuntimeProcess::RequestTermination(ProcessTerminationCause cause) {
  if (terminated_ || termination_requested_) {
    return;
  }
  termination_requested_ = true;
  termination_cause_ = cause;
  // Take it off whatever could run it -- a wait or a run queue -- explicitly.
  // A frame is not destroyed here (it is still going to unwind), so nothing
  // would do it implicitly, and doing it now is what keeps a settled-later
  // frame un-nameable in between.
  execution_->TakeOffWhatRunsIt();
}

void RuntimeProcess::SettleTerminated(
    ProcessTerminationCause cause, RuntimeEffects& services) {
  terminated_ = true;
  termination_cause_ = cause;
  execution_->ReleaseExecution();
  services.WakeParkedOn(termination_, Change::Whole());
  if (owned_by_ == nullptr) {
    throw InternalError(
        "RuntimeProcess::SettleTerminated: a process that has just ended is "
        "kept by nothing -- please report this as a bug");
  }
  owned_by_->Ended(*this, services);
}

void CoroutineThread::ReleaseExecution() {
  // The frame is parked at its final suspend point (normal completion) or at
  // some blocking point (a kill), and holds the only copies of this
  // activation's automatic storage, so it is released with the terminal state
  // rather than pinned for as long as the node lives. Releasing it destroys the
  // frame, and with it every wait the frame held and its place in any queue --
  // so a killed process, parked anywhere, is left unable to resume. A branch
  // this body spawned may still be running, which is why the node itself stays
  // (LRM 9.6.3).
  //
  // A thread that had handed itself to a called activation holds that frame
  // too, and it is the innermost one -- so it, not the body below it, is what a
  // wait target can still name.
  //
  // Releasing a frame runs the cleanups it holds open, leaving the disable
  // targets it is inside among them, and those are this process's to leave
  // whoever is running when it is killed.
  const RunnerGuard releasing(current_runtime(), *this);
  nested_activations_.clear();
  coroutine_ = Coroutine<void>{};
  current_leaf_ = nullptr;
}

// Nothing of this activation is read once it has been resumed: a run that
// ends its process destroys the frame, and this activation with it.
auto Activation::Run(RuntimeEffects& effects) -> bool {
  // Taken before the resume, since this may be an enabled task's frame that is
  // destroyed as control returns up the enable chain.
  CoroutineThread& thread = Thread();
  RuntimeProcess& process = *thread.process_;
  const std::shared_ptr<RuntimeProcess> held = process.Shared();
  if (std::exchange(resumes_at_flush_point, false)) {
    process.FlushDeferredReports();
  }
  if (!thread.ResumeWith(effects, this)) {
    return false;
  }
  const bool left =
      process.TerminationCause() == ProcessTerminationCause::kKilled;
  RuntimeProcess::ReleaseTerminatedLineage(process);
  return left;
}

auto CoroutineThread::ResumeWith(
    RuntimeEffects& effects, Activation* activation) -> bool {
  if (process_->ExecutionState() == ProcessExecutionState::kTerminated) {
    throw InternalError(
        "CoroutineThread::ResumeWith: cannot resume terminated process");
  }
  if (activity_ == ProcessExecutionState::kRunning) {
    throw InternalError("CoroutineThread::ResumeWith: reentrant resume");
  }
  activity_ = ProcessExecutionState::kRunning;
  {
    // This thread is what runs for the extent of the resume -- its process
    // (LRM 9.5) and the scope a `%m` names (LRM 21.2.1.5) -- in place of
    // whatever ran before, which a nested foreign call that re-enters
    // generated code gets back on its way out.
    const RunnerGuard resume_guard(effects, *this);
    // A leaf that blocked under a foreign call is resumed by driving the
    // innermost call its thread has entered, which re-enters the native stack
    // and continues the coroutine from within; a leaf blocked on the runtime's
    // own stack is resumed directly by a symmetric transfer into its frame.
    if (HasLiveForeignCall()) {
      // A foreign call that returned goes on in the frame that made it, on the
      // stack that frame runs on -- the call before it, or, once the outermost
      // has returned, the runtime's own, where the frame is resumed directly. A
      // drive that does not return ended where a frame inside that call blocked
      // again.
      while (DriveForeignVehicle(*foreign_calls_.back())) {
        foreign_calls_.pop_back();
        if (!HasLiveForeignCall()) {
          current_leaf_->coroutine.resume();
          break;
        }
      }
    } else {
      activation->coroutine.resume();
    }
  }
  activity_ = ProcessExecutionState::kWaiting;
  if (!coroutine_.Done()) {
    return false;
  }
  // The body has settled and its completion slot says how. This frame is the
  // activation's landing, so a departure that reached it was claimed by no
  // region and ends the process here, reported KILLED (LRM 9.6.2, 9.7);
  // anything else ran out its body, which LRM 9.7 reports FINISHED.
  //
  // The outcome is read before the frame is released, so a process reaches its
  // terminal state and frees its frame on the same path a successful one does.
  // A raised error is reported only afterwards: acting on it first would skip
  // the rest of this resumption -- the activations this termination wakes, the
  // enclosing `wait fork` condition -- so the simulation would hang rather than
  // end. A control effect needs no such report; it has arrived where it was
  // going.
  auto& promise = coroutine_.Handle().promise();
  const bool cancelled = promise.WasCancelled();
  std::exception_ptr raised = promise.TakeRaisedError();
  process_->SettleTerminated(
      (cancelled || raised) ? ProcessTerminationCause::kKilled
                            : ProcessTerminationCause::kCompleted,
      effects);
  if (raised) {
    // The report is about this process, so it is made under this process's
    // identity even though its body has stopped: what a report says about where
    // in the design it was made is the scope the raising body belonged to.
    const RunnerGuard reporting(effects, *this);
    ReportRaisedError(effects, raised);
  }
  return true;
}

}  // namespace lyra::runtime
