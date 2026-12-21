#include "lyra/runtime/runtime_process.hpp"

#include <coroutine>
#include <exception>
#include <memory>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/coroutine.hpp"
#include "lyra/runtime/foreign_execution.hpp"
#include "lyra/runtime/object_ref.hpp"
#include "lyra/runtime/reaction.hpp"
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
    .run_time_class = nullptr,
    .link = nullptr,
    .initialize = nullptr};

}  // namespace

// Code on no thread is a runner that executes no process, so each entry below
// is asked only of the others. A called process is asked about only while its
// call is under way, and process control never acts on it, since no initial
// or always procedure creates it (LRM 9.7), so what stops or starts an
// execution from outside is never asked of it.

auto ProcessExecution::Activity() const -> ProcessExecutionState {
  switch (Kind()) {
    case RunnerKind::kCoroutineThread:
      return static_cast<const CoroutineThread&>(*this).Activity();
    case RunnerKind::kReaction:
      return static_cast<const Reaction&>(*this).Activity();
    case RunnerKind::kCalledProcess:
      return ProcessExecutionState::kRunning;
    case RunnerKind::kNoThreadRun:
      break;
  }
  std::unreachable();
}

// A reaction never stops: its evaluation is what stops it. A called process
// never stops at all.
auto ProcessExecution::Leaf() -> Activation* {
  switch (Kind()) {
    case RunnerKind::kCoroutineThread:
      return static_cast<CoroutineThread&>(*this).Leaf();
    case RunnerKind::kReaction:
    case RunnerKind::kCalledProcess:
      return nullptr;
    case RunnerKind::kNoThreadRun:
      break;
  }
  std::unreachable();
}

void ProcessExecution::ReleaseExecution(RuntimeEffects& effects) {
  switch (Kind()) {
    case RunnerKind::kCoroutineThread:
      static_cast<CoroutineThread&>(*this).ReleaseExecution(effects);
      return;
    case RunnerKind::kReaction:
      static_cast<Reaction&>(*this).ReleaseExecution(effects);
      return;
    case RunnerKind::kCalledProcess:
      static_cast<CalledProcess&>(*this).ReleaseExecution();
      return;
    case RunnerKind::kNoThreadRun:
      break;
  }
  std::unreachable();
}

void ProcessExecution::StopFromOutside() {
  switch (Kind()) {
    case RunnerKind::kCoroutineThread:
      static_cast<CoroutineThread&>(*this).StopFromOutside();
      return;
    case RunnerKind::kReaction:
      static_cast<Reaction&>(*this).StopFromOutside();
      return;
    case RunnerKind::kCalledProcess:
    case RunnerKind::kNoThreadRun:
      break;
  }
  std::unreachable();
}

void ProcessExecution::StartAgain(RuntimeEffects& effects, bool departure_due) {
  switch (Kind()) {
    case RunnerKind::kCoroutineThread:
      static_cast<CoroutineThread&>(*this).StartAgain(effects, departure_due);
      return;
    case RunnerKind::kReaction:
      static_cast<Reaction&>(*this).StartAgain(effects, departure_due);
      return;
    case RunnerKind::kCalledProcess:
    case RunnerKind::kNoThreadRun:
      break;
  }
  std::unreachable();
}

// Nothing runs a called process but the call already under way.
void ProcessExecution::TakeOffWhatRunsIt() noexcept {
  switch (Kind()) {
    case RunnerKind::kCoroutineThread:
      static_cast<CoroutineThread&>(*this).TakeOffWhatRunsIt();
      return;
    case RunnerKind::kReaction:
      static_cast<Reaction&>(*this).TakeOffWhatRunsIt();
      return;
    case RunnerKind::kCalledProcess:
      return;
    case RunnerKind::kNoThreadRun:
      break;
  }
  std::unreachable();
}

// An imported task's call is the foreign call that may stop, and only a body
// that can stop makes one, which neither a reaction's nor a called process's
// does.
auto ProcessExecution::HasLiveForeignCall() const -> bool {
  switch (Kind()) {
    case RunnerKind::kCoroutineThread:
      return static_cast<const CoroutineThread&>(*this).HasLiveForeignCall();
    case RunnerKind::kReaction:
    case RunnerKind::kCalledProcess:
      return false;
    case RunnerKind::kNoThreadRun:
      break;
  }
  std::unreachable();
}

auto ProcessExecution::HeldState() const -> const RunningState* {
  switch (Kind()) {
    case RunnerKind::kCoroutineThread:
      return static_cast<const CoroutineThread&>(*this).HeldState();
    case RunnerKind::kReaction:
      return static_cast<const Reaction&>(*this).HeldState();
    case RunnerKind::kCalledProcess:
      return static_cast<const CalledProcess&>(*this).HeldState();
    case RunnerKind::kNoThreadRun:
      break;
  }
  std::unreachable();
}

RuntimeProcess::RuntimeProcess(
    const abi::ObjectDefinition& definition, ProcessExecution& execution,
    DrawRng generator, ThreadCreator creator)
    : ClassObject(definition, generator),
      execution_(&execution),
      creator_(creator) {
}

RuntimeProcess::~RuntimeProcess() = default;

auto RuntimeProcess::Create(ProcessExecution& execution, DrawRng generator)
    -> std::shared_ptr<RuntimeProcess> {
  std::unique_ptr<RuntimeProcess> created(new RuntimeProcess(
      kProcessObjectDefinition<RuntimeProcess>, execution, generator,
      execution.Context().creator));
  // The process ends through the reference from here, which every holder of
  // it shares.
  return std::static_pointer_cast<RuntimeProcess>(
      created.release()->TakeCreatorsShare());
}

auto RuntimeProcess::Shared() -> std::shared_ptr<RuntimeProcess> {
  return std::static_pointer_cast<RuntimeProcess>(shared_from_this());
}

auto RuntimeProcess::EndedTheRun() const -> bool {
  if (terminated_) {
    return false;
  }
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
          kProcessObjectDefinition<CoroutineProcess>, thread_, generator,
          context.creator),
      thread_(*this, context, std::move(coroutine)) {
}

CoroutineProcess::~CoroutineProcess() = default;

CoroutineThread::CoroutineThread(
    RuntimeProcess& process, ExecutionContext context,
    Coroutine<void> coroutine)
    : ProcessExecution(RunnerKind::kCoroutineThread),
      process_(&process),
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

auto RuntimeProcess::BlockedLeaf() -> Activation* {
  Activation* const leaf = execution_->Leaf();
  if (leaf == nullptr || leaf->awaiter == nullptr ||
      ExecutionState() != ProcessExecutionState::kWaiting) {
    return nullptr;
  }
  return leaf;
}

void CoroutineThread::EnterLeaf(Activation* leaf) {
  outer_leaves_.push_back(current_leaf_);
  current_leaf_ = leaf;
}

void CoroutineThread::LeaveLeaf() {
  current_leaf_ = outer_leaves_.back();
  outer_leaves_.pop_back();
}

auto Activation::Context() const -> ExecutionContext {
  return Thread().Context();
}

void EnterActivation(Activation& leaf) {
  leaf.Thread().EnterLeaf(&leaf);
}

void LeaveActivation(Activation& leaf) {
  leaf.Thread().LeaveLeaf();
}

void EnterCalledActivation(Activation& called, const Activation& caller) {
  called.thread = caller.thread;
  EnterActivation(called);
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
  if (awaiter == nullptr || departure_due) {
    effects.Wake(current_leaf_);
    return;
  }
  Stopping stopping(effects, *current_leaf_, current_leaf_->Context().regions);
  awaiter->StopAgain(stopping);
  switch (stopping.Placed()) {
    case Stopping::Placement::kCarriesOn:
      effects.Wake(current_leaf_);
      return;
    case Stopping::Placement::kInAQueue:
    case Stopping::Placement::kUntilAnOccurrence:
      current_leaf_->ParkOn(*awaiter);
      return;
    case Stopping::Placement::kUnderAForeignCall:
      // A frame under a foreign call is parked on nothing, so nothing stopped
      // from outside is parked on that call's wait.
      throw InternalError(
          "CoroutineThread::StartAgain: a frame was parked on a foreign call's "
          "wait -- please report this as a bug");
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
  execution_->MarkDepartureMayBeDue();
  // Take it off whatever could run it -- a wait or a run queue -- explicitly.
  // A frame is not destroyed here (it is still going to unwind), so nothing
  // would do it implicitly, and doing it now is what keeps a settled-later
  // frame un-nameable in between.
  execution_->TakeOffWhatRunsIt();
}

void RuntimeProcess::SettleTerminated(
    ProcessTerminationCause cause, RuntimeEffects& services) {
  termination_cause_ = EndedTheRun() ? ProcessTerminationCause::kKilled : cause;
  terminated_ = true;
  execution_->ReleaseExecution(services);
  services.WakeParkedOn(termination_);
  if (owned_by_ == nullptr) {
    throw InternalError(
        "RuntimeProcess::SettleTerminated: a process that has just ended is "
        "kept by nothing -- please report this as a bug");
  }
  owned_by_->Ended(*this, services);
}

void CoroutineThread::ReleaseExecution(RuntimeEffects& effects) {
  // The frame is parked at its final suspend point (normal completion) or at
  // some blocking point (a kill), and holds the only copies of this
  // activation's automatic storage, so it is released with the terminal state
  // rather than pinned for as long as the node lives. Releasing it destroys the
  // frame, and with it every wait the frame held and its place in any queue --
  // so a killed process, parked anywhere, is left unable to resume. A branch
  // this body spawned may still be running, which is why the node itself stays
  // (LRM 9.6.3).
  //
  // Releasing a frame runs the cleanups it holds open, leaving the disable
  // targets it is inside among them, and those are this process's to leave
  // whoever is running when it is killed. A frame awaiting a called activation
  // holds it among those, so the innermost frame goes first, as a C++
  // coroutine's awaited task goes with the frame awaiting it.
  const RunnerGuard releasing(effects, *this);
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
  if (std::exchange(resumes_at_flush_point, false)) {
    process.FlushDeferredReports();
  }
  if (!thread.ResumeWith(effects, this)) {
    return false;
  }
  return thread.EndRunOut(effects);
}

namespace {

[[noreturn]] [[gnu::cold]] [[gnu::noinline]] void ResumedTerminated() {
  throw InternalError(
      "CoroutineThread::ResumeWith: cannot resume terminated process");
}

[[noreturn]] [[gnu::cold]] [[gnu::noinline]] void ResumedWhileRunning() {
  throw InternalError("CoroutineThread::ResumeWith: reentrant resume");
}

}  // namespace

auto CoroutineThread::ResumeWith(
    RuntimeEffects& effects, Activation* activation) -> bool {
  if (process_->IsTerminated()) [[unlikely]] {
    ResumedTerminated();
  }
  if (activity_ == ProcessExecutionState::kRunning) [[unlikely]] {
    ResumedWhileRunning();
  }
  activity_ = ProcessExecutionState::kRunning;
  {
    // This thread is what runs for the extent of the resume -- its process
    // (LRM 9.5) and the scope a `%m` names (LRM 21.2.1.5) -- in place of
    // whatever ran before, which a nested foreign call that re-enters
    // generated code gets back on its way out.
    const RunnerGuard resume_guard(effects, *this);
    // A leaf blocked on the runtime's own stack is resumed directly by a
    // symmetric transfer into its frame.
    if (HasLiveForeignCall()) {
      ResumeUnderForeignCall();
    } else {
      activation->coroutine.resume();
    }
  }
  activity_ = ProcessExecutionState::kWaiting;
  return coroutine_.Done();
}

void CoroutineThread::ResumeUnderForeignCall() {
  // A foreign call that returned goes on in the frame that made it, on the
  // stack that frame runs on -- the call before it, or, once the outermost has
  // returned, the runtime's own, where the frame is resumed directly. A drive
  // that does not return ended where a frame inside that call blocked again.
  while (DriveForeignVehicle(*foreign_calls_.back())) {
    foreign_calls_.pop_back();
    if (!HasLiveForeignCall()) {
      current_leaf_->coroutine.resume();
      break;
    }
  }
}

auto CoroutineThread::EndRunOut(RuntimeEffects& effects) -> bool {
  // Ending the process tells what awaits it and what owns it, and one told may
  // end other threads, whose release can reach this process and drop every
  // other hold on it -- the last initial procedure of a program ending ends
  // the program's other threads (LRM 24.3) -- so it is held until its own
  // release has been decided, and this thread, which it owns, with it.
  RuntimeProcess& process = *process_;
  const std::shared_ptr<RuntimeProcess> held = process.Shared();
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
  const bool killed = cancelled || raised;
  process.SettleTerminated(
      killed ? ProcessTerminationCause::kKilled
             : ProcessTerminationCause::kCompleted,
      effects);
  if (raised) {
    // The report is about this process, so it is made under this process's
    // identity even though its body has stopped: what a report says about where
    // in the design it was made is the scope the raising body belonged to.
    const RunnerGuard reporting(effects, *this);
    ReportRaisedError(effects, raised);
  }
  RuntimeProcess::ReleaseTerminatedLineage(process);
  return killed;
}

CalledProcess::CalledProcess(const ExecutionContext& context, DrawRng generator)
    : ProcessExecution(RunnerKind::kCalledProcess),
      context_(context),
      generator_(generator),
      state_(generator_, nullptr, nullptr) {
}

CalledProcess::~CalledProcess() = default;

// The body is one stretch, so one handler stands around it, as around a
// reaction's pass. A process made while it ran ends as the body did, and is
// held until its own release has been decided, since what its ending tells
// may drop every other hold on it. A raised error is reported only once the
// process has ended, as a thread's is, under this process's identity.
void CalledProcess::Run(
    RuntimeEffects& effects, base::FunctionRef<void()> body) {
  const RunnerGuard running(effects, *this);
  const std::expected<void, Unwound> ran = CatchUnwind(body);
  if (made_ != nullptr) {
    const std::shared_ptr<RuntimeProcess> held = made_->Shared();
    held->SettleTerminated(
        ran.has_value() ? ProcessTerminationCause::kCompleted
                        : ProcessTerminationCause::kKilled,
        effects);
    RuntimeProcess::ReleaseTerminatedLineage(*held);
  }
  if (!ran.has_value() && !ran.error().control_effect) {
    ReportRaisedError(effects, ran.error().raised);
  }
}

// The process takes over the generator, drawn from or not, and what runs
// draws from the one the process holds from then on, which its `srandom()`
// seeds (LRM 18.13.3).
auto CalledProcess::Process() -> RuntimeProcess* {
  if (made_ == nullptr) {
    std::shared_ptr<RuntimeProcess> made =
        RuntimeProcess::Create(*this, generator_);
    made_ = made.get();
    state_.generator.DrawFrom(made_->Generator());
    AsRuntime(current_runtime()).AdoptProcess(std::move(made));
  }
  return made_;
}

void CalledProcess::ReleaseExecution() {
  made_ = nullptr;
}

}  // namespace lyra::runtime
