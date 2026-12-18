#include "lyra/runtime/signal_watcher.hpp"

#include <atomic>
#include <csignal>
#include <cstddef>
#include <cstdint>
#include <cstdlib>
#include <mutex>
#include <optional>
#include <pthread.h>
#include <unistd.h>
#include <utility>
#include <vector>

#include "lyra/base/output_stream.hpp"
#include "lyra/runtime/diagnostic.hpp"
#include "lyra/runtime/file_table.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/value_dumps.hpp"
#include "lyra/runtime/wakeup.hpp"

namespace lyra::runtime {

namespace {

// Where the run's ending stands. One ending takes it, and each way of ending
// claims it by one exchange, so a stop, a crash, an exit and the run reaching
// its end never both act.
enum class Ending : std::uint8_t {
  // Nothing is ending the run.
  kNone,
  // A stop arrived and is on its way to the design's thread, or waits there
  // for the output operation standing to end.
  kStopRequested,
  // The design's output is cut, and the run's own thread is ending the run.
  kCut,
  // A crash -- a fault of an instruction, the checker's report, a request for
  // memory refused -- or C's `exit` on the design's thread is delivering on
  // the thread that met it.
  kDeliveringOnItsThread,
  // The run reached its end, or left it by a failure of the tool.
  kOver,
};

// Everything here is read inside a signal handler, which may read no object of
// a thread's own (C++ [support.signal]) and may use an atomic only where it
// takes no lock.
static_assert(std::atomic<Ending>::is_always_lock_free);
static_assert(std::atomic<pthread_t>::is_always_lock_free);

auto TheEnding() noexcept -> std::atomic<Ending>& {
  static constinit std::atomic<Ending> ending = Ending::kNone;
  return ending;
}

// The watcher a signal arriving now is about. A handler is handed nothing but
// the signal's number, so the run it speaks for is found here.
auto Watching() noexcept -> std::atomic<SignalWatcher*>& {
  static constinit std::atomic<SignalWatcher*> watcher = nullptr;
  return watcher;
}

// The thread running the design, which takes every stop.
auto DesignThread() noexcept -> std::atomic<pthread_t>& {
  static constinit std::atomic<pthread_t> thread{};
  return thread;
}

// The thread a crash or an exit delivers its ending on, once one does.
auto DeliveringThread() noexcept -> std::atomic<pthread_t>& {
  static constinit std::atomic<pthread_t> thread{};
  return thread;
}

// The stop another thread passed on to the design's thread, for the run's end
// to take where the copy it sent never came.
auto RequestedStop() noexcept -> std::atomic<int>& {
  static constinit std::atomic<int> signal = 0;
  return signal;
}

// What the design's thread marks for itself, read only by itself and by a
// handler interrupting it, each order between the two kept by a signal fence:
// how many output operations stand, and the stop that arrived while one did.
auto OperationsStanding() noexcept -> std::atomic<int>& {
  static constinit std::atomic<int> standing = 0;
  return standing;
}
auto StopArrivedDuringOperation() noexcept -> std::atomic<int>& {
  static constinit std::atomic<int> signal = 0;
  return signal;
}

// Whether the design's output is cut, asked by the design's thread, the only
// one that cuts it.
auto OutputIsCut() noexcept -> bool {
  switch (TheEnding().load(std::memory_order_relaxed)) {
    case Ending::kCut:
      return true;
    case Ending::kNone:
    case Ending::kStopRequested:
    case Ending::kDeliveringOnItsThread:
    case Ending::kOver:
      return false;
  }
  std::unreachable();
}

// Where the design was when its output was cut, and by which signal. Written by
// the design's thread before the ending says it is cut, and read by the run's
// own thread only after.
struct Cut {
  DiagnosticDispatcher::Context where;
  int signal = 0;
};
auto TheCut() noexcept -> Cut& {
  static constinit Cut cut;
  return cut;
}

// The trapped signals that arrived and have not been called back yet, one bit
// each by number.
auto Noted() noexcept -> std::atomic<std::uint64_t>& {
  static constinit std::atomic<std::uint64_t> noted = 0;
  return noted;
}

// `pthread_equal` is not among the functions a signal handler may call, so the
// two identities are compared as the integers they are on every system Lyra
// runs on; where one were not, this would not compile.
auto OnTheDesignThread() noexcept -> bool {
  return ::pthread_self() == DesignThread().load();
}

// Whether a stop reaching the design's thread, which found the ending at
// `found`, is the first stop: one that requested the ending itself, or the
// copy the thread it reached sent here, which nothing has noted yet.
auto IsTheFirstStop(Ending found) noexcept -> bool {
  switch (found) {
    case Ending::kNone:
      return true;
    case Ending::kStopRequested:
      return StopArrivedDuringOperation().load(std::memory_order_relaxed) == 0;
    case Ending::kCut:
    case Ending::kDeliveringOnItsThread:
    case Ending::kOver:
      return false;
  }
  std::unreachable();
}

// Whether a stop holds the ending at `found` and has not cut the design's
// output yet.
auto AStopAwaitsTheCut(Ending found) noexcept -> bool {
  switch (found) {
    case Ending::kStopRequested:
      return true;
    case Ending::kNone:
    case Ending::kCut:
    case Ending::kDeliveringOnItsThread:
    case Ending::kOver:
      return false;
  }
  std::unreachable();
}

// Whether a crash or an exit may still take the ending where it stands at
// `found`: nothing holds it, or a stop that has not cut the design's output
// yet.
auto MayTakeOnItsThread(Ending found) noexcept -> bool {
  switch (found) {
    case Ending::kNone:
    case Ending::kStopRequested:
      return true;
    case Ending::kCut:
    case Ending::kDeliveringOnItsThread:
    case Ending::kOver:
      return false;
  }
  std::unreachable();
}

// Whether a crash or an exit on another thread holds the ending at `found`.
// The one that took it names its thread before it delivers anything, so a
// thread that finds the ending taken before the name is written is another
// thread, and is not the one named. The identities are compared as integers,
// since `pthread_equal` is not among the calls a handler may make.
auto AnotherThreadDeliversTheEnding(Ending found) noexcept -> bool {
  switch (found) {
    case Ending::kDeliveringOnItsThread:
      return DeliveringThread().load() != ::pthread_self();
    case Ending::kNone:
    case Ending::kStopRequested:
    case Ending::kCut:
    case Ending::kOver:
      return false;
  }
  std::unreachable();
}

// Ends the process by the signal's own action, on the calling thread, whatever
// handler stood and whatever held the signal. Where the action does not end it
// -- the signal was ignored from elsewhere meanwhile -- it exits as a shell
// reports a process the signal ended.
[[noreturn]] void EndBy(int signal) noexcept {
  struct sigaction own_action{};
  own_action.sa_handler = SIG_DFL;
  ::sigemptyset(&own_action.sa_mask);
  ::sigaction(signal, &own_action, nullptr);
  sigset_t held{};
  ::sigemptyset(&held);
  ::sigaddset(&held, signal);
  ::pthread_sigmask(SIG_UNBLOCK, &held, nullptr);
  ::raise(signal);
  ::_exit(128 + signal);
}

// A signal reporting a fault of the instruction that raised it: returning from
// its handler raises it again, so no program carries on past one.
auto ReportsAFault(int signal) -> bool {
  return signal == SIGSEGV || signal == SIGBUS || signal == SIGFPE ||
         signal == SIGILL;
}

// Whether a crash or an exit on the calling thread holds the run's ending,
// having taken it where it may. One on another thread meeting the ending so
// held waits here, and the waiting thread holds no signal, so a stop from
// outside still ends the process while the first ending runs.
auto TakesTheEndingOnThisThread() noexcept -> bool {
  Ending ending = TheEnding().load();
  while (MayTakeOnItsThread(ending)) {
    if (TheEnding().compare_exchange_weak(
            ending, Ending::kDeliveringOnItsThread)) {
      DeliveringThread().store(::pthread_self());
      return true;
    }
  }
  if (AnotherThreadDeliversTheEnding(ending)) {
    sigset_t nothing{};
    ::sigemptyset(&nothing);
    while (true) {
      ::sigsuspend(&nothing);
    }
  }
  return false;
}

// What a crash or an exit delivers of what the run had finished. The dumps are
// finished around the files' hand-over as a stop's ending finishes them, and
// for the same reason.
void DeliverOnThisThread() noexcept {
  BeginFinishingDumps();
  DeliverFinishedFiles();
  AwaitFinishedDumps();
}

}  // namespace

SignalWatcher::SignalWatcher(Runtime& run) : run_(&run) {
  run.signals_ = this;
  DesignThread().store(::pthread_self());
  OperationsStanding().store(0);
  StopArrivedDuringOperation().store(0);
  RequestedStop().store(0);
  TheEnding().store(Ending::kNone);
  Watching().store(this);
  // C's `exit` calls a function as often as it was registered, so one
  // registration serves every run of the process, asking where the ending
  // stands rather than which run stands.
  static std::once_flag at_exit;
  std::call_once(at_exit, [] { std::atexit(&SignalWatcher::EndForAnExit); });
  auto to_ending = Wakeup::Open();
  if (!to_ending.has_value()) {
    return;
  }
  to_ending_.emplace(*std::move(to_ending));
  pthread_t ending_thread{};
  if (::pthread_create(&ending_thread, nullptr, AwaitTheCut, this) != 0) {
    to_ending_.reset();
    return;
  }
  // Named as the system lists the process's threads, as a dump's writer is,
  // here rather than by the thread itself, so the name stands before the run
  // goes on.
  ::pthread_setname_np(ending_thread, "lyra ending");
  ending_thread_ = ending_thread;
  for (std::size_t i = 0; i < kStopSignals.size(); ++i) {
    struct sigaction standing{};
    if (sigaction(kStopSignals.at(i), nullptr, &standing) != 0 ||
        standing.sa_handler == SIG_IGN) {
      continue;
    }
    // Not restarted: a stop that arrives while the design's thread waits in a
    // system call -- a write nobody reads -- returns it to the operation
    // waiting, which then decides whether to go on. Each stop signal is held
    // while either one's handler runs, so the two never interleave.
    struct sigaction stop{};
    stop.sa_handler = &SignalWatcher::Stop;
    ::sigemptyset(&stop.sa_mask);
    for (const int held : kStopSignals) {
      ::sigaddset(&stop.sa_mask, held);
    }
    if (sigaction(kStopSignals.at(i), &stop, nullptr) == 0) {
      displaced_.at(i) = standing;
    }
  }
}

SignalWatcher::~SignalWatcher() {
  Ending none = Ending::kNone;
  if (!TheEnding().compare_exchange_strong(none, Ending::kOver)) {
    // A stop or a crash holds the ending, and ends the process. This thread
    // waits for it with the stops held, so a copy of a stop still on its way
    // here is not taken for a second stop, and takes here a stop whose copy
    // never comes -- discarded on its way, where the signal was ignored
    // meanwhile -- since the design's output stands whole between operations.
    sigset_t stops{};
    ::sigemptyset(&stops);
    for (const int stop : kStopSignals) {
      ::sigaddset(&stops, stop);
    }
    ::pthread_sigmask(SIG_BLOCK, &stops, nullptr);
    if (AStopAwaitsTheCut(TheEnding().load())) {
      TakeTheCut(RequestedStop().load());
    }
    while (true) {
      ::sigsuspend(&stops);
    }
  }
  if (ending_thread_.has_value()) {
    to_ending_->CloseForGood();
    ::pthread_join(*ending_thread_, nullptr);
  }
  for (std::size_t signal = 0; signal < kTrappable; ++signal) {
    if (trapping_.at(signal) > 0 && before_trapped_.at(signal)) {
      sigaction(
          static_cast<int>(signal), &*before_trapped_.at(signal), nullptr);
    }
  }
  for (std::size_t i = 0; i < kStopSignals.size(); ++i) {
    if (displaced_.at(i)) {
      sigaction(kStopSignals.at(i), &*displaced_.at(i), nullptr);
    }
  }
  run_->signals_ = nullptr;
  // A second run constructed in the same process before this one ended has
  // taken the handler's attention; it keeps it.
  SignalWatcher* expected = this;
  Watching().compare_exchange_strong(expected, nullptr);
}

auto SignalWatcher::Watch(int signal) -> bool {
  if (signal <= 0 || static_cast<std::size_t>(signal) >= kTrappable ||
      ReportsAFault(signal)) {
    return false;
  }
  int& trapping = trapping_.at(static_cast<std::size_t>(signal));
  if (trapping == 0) {
    struct sigaction note{};
    note.sa_handler = &SignalWatcher::Note;
    note.sa_flags = SA_RESTART;
    sigemptyset(&note.sa_mask);
    struct sigaction before{};
    if (sigaction(signal, &note, &before) != 0) {
      return false;
    }
    before_trapped_.at(static_cast<std::size_t>(signal)) = before;
  }
  ++trapping;
  return true;
}

void SignalWatcher::Unwatch(int signal) {
  int& trapping = trapping_.at(static_cast<std::size_t>(signal));
  if (--trapping > 0) return;
  std::optional<struct sigaction>& before =
      before_trapped_.at(static_cast<std::size_t>(signal));
  if (before) sigaction(signal, &*before, nullptr);
  before.reset();
}

auto SignalWatcher::TakeNoted() -> std::vector<int> {
  std::vector<int> signals;
  const std::uint64_t noted = Noted().exchange(0);
  for (std::size_t signal = 0; signal < kTrappable; ++signal) {
    if ((noted & (std::uint64_t{1} << signal)) != 0) {
      signals.push_back(static_cast<int>(signal));
    }
  }
  return signals;
}

void SignalWatcher::Note(int signal) {
  Noted().fetch_or(std::uint64_t{1} << static_cast<unsigned>(signal));
}

// A signal handler: only what POSIX lists as async-signal-safe is called here
// and in the cut it may take -- no allocation, no stream, no formatting
// library.
void SignalWatcher::Stop(int signal) {
  if (!OnTheDesignThread()) {
    // The first stop is the design's thread's to take; any later one, or one
    // after the run is over, ends the process now.
    RequestedStop().store(signal);
    Ending none = Ending::kNone;
    if (!TheEnding().compare_exchange_strong(none, Ending::kStopRequested)) {
      EndBy(signal);
    }
    ::pthread_kill(DesignThread().load(), signal);
    return;
  }
  Ending ending = Ending::kNone;
  if (!TheEnding().compare_exchange_strong(ending, Ending::kStopRequested) &&
      !IsTheFirstStop(ending)) {
    EndBy(signal);
  }
  if (OperationsStanding().load(std::memory_order_relaxed) > 0) {
    StopArrivedDuringOperation().store(signal, std::memory_order_relaxed);
    return;
  }
  TakeTheCut(signal);
}

void SignalWatcher::TakeTheCut(int signal) noexcept {
  const SignalWatcher* watcher = Watching().load();
  TheCut() = {.where = watcher->run_->ReportContext(), .signal = signal};
  Ending requested = Ending::kStopRequested;
  if (!TheEnding().compare_exchange_strong(
          requested, Ending::kCut, std::memory_order_release)) {
    // A crash took the ending first, and ends the process.
    return;
  }
  watcher->to_ending_->Wake();
}

auto SignalWatcher::AwaitTheCut(void* self) -> void* {
  static_cast<const SignalWatcher*>(self)->to_ending_->Await();
  switch (TheEnding().load(std::memory_order_acquire)) {
    case Ending::kCut:
      EndAtTheCut();
    case Ending::kNone:
    case Ending::kStopRequested:
    case Ending::kDeliveringOnItsThread:
    case Ending::kOver:
      // Woken by the run's own end, with no cut to end at.
      return nullptr;
  }
  std::unreachable();
}

// The dumps' writers are asked first and waited on last: a descriptor nobody
// reads -- standard output piped to a reader that has stopped -- can hold the
// files' hand-over without end, and the writers finish meanwhile, while a dump
// given up is named after what the design wrote before it. What foreign code
// left in a file's C stream follows what the file holds: where both hold bytes,
// a stop left the file's on the way into foreign code, which wrote the
// stream's after.
void SignalWatcher::EndAtTheCut() noexcept {
  const Cut& cut = TheCut();
  BeginFinishingDumps(cut.where.time);
  DeliverFinishedFiles();
  DeliverForeignOutput();
  AwaitFinishedDumps();
  base::DescriptorOutputStream out(STDERR_FILENO);
  PrintReport(
      out, cut.where.written_at, "note", "interrupted",
      ContextNoteOf(cut.where), {});
  out.Flush();
  EndBy(cut.signal);
}

// A crash is placed where the procedure running then is written, as a report
// the run makes for no operation is, and never at a place bound when it struck:
// an operation that asks for storage and cannot otherwise fail the design
// binds none, so which refusals had one would be an accident of the operation,
// and a stack runs out under whichever call met its end. Only the design's
// thread runs a procedure, and only it may read which one.
void SignalWatcher::EndForACrash(std::optional<CrashReport> why) noexcept {
  const bool holds_the_ending = TakesTheEndingOnThisThread();
  if (holds_the_ending) {
    DeliverOnThisThread();
  }
  if (!why.has_value()) {
    return;
  }
  const SignalWatcher* watcher = holds_the_ending ? Watching().load() : nullptr;
  std::optional<DiagnosticDispatcher::Context> where;
  if (watcher != nullptr) {
    where =
        OnTheDesignThread()
            ? watcher->run_->ReportContext()
            : DiagnosticDispatcher::Context{.time = watcher->run_->now_.load()};
  }
  base::DescriptorOutputStream out(STDERR_FILENO);
  PrintReport(
      out, where.value_or(DiagnosticDispatcher::Context{}).written_at, "error",
      why->message, where.transform(ContextNoteOf), why->notes);
}

// C's `exit` calls this before it drains its own streams, foreign code's among
// them, so what a file holds reaches it ahead of what foreign code wrote
// after, as a stop's ending orders the two. The run's own end calls `exit`
// too, and finds the ending already over.
//
// Only an exit on the design's thread delivers: there no output operation
// stands, since none calls foreign code. One on another thread would hand a
// file over while the design's thread goes on writing it, and the design
// would then hand the same bytes over again.
void SignalWatcher::EndForAnExit() noexcept {
  if (OnTheDesignThread() && TakesTheEndingOnThisThread()) {
    DeliverOnThisThread();
  }
}

OutputOperation::OutputOperation() noexcept
    : output_cut_(StandAndReadTheCut()) {
}

// Marked as standing before the cut is read, so a stop arriving between the two
// waits for this operation rather than cutting what it then does.
auto OutputOperation::StandAndReadTheCut() noexcept -> bool {
  OperationsStanding().store(
      OperationsStanding().load(std::memory_order_relaxed) + 1,
      std::memory_order_relaxed);
  std::atomic_signal_fence(std::memory_order_seq_cst);
  return OutputIsCut();
}

OutputOperation::~OutputOperation() {
  std::atomic_signal_fence(std::memory_order_seq_cst);
  const int standing = OperationsStanding().load(std::memory_order_relaxed) - 1;
  OperationsStanding().store(standing, std::memory_order_relaxed);
  std::atomic_signal_fence(std::memory_order_seq_cst);
  if (standing > 0) {
    return;
  }
  const int arrived =
      StopArrivedDuringOperation().load(std::memory_order_relaxed);
  if (arrived != 0 && !OutputIsCut()) {
    SignalWatcher::TakeTheCut(arrived);
  }
}

auto OutputOperation::StopWaiting() noexcept -> bool {
  return StopArrivedDuringOperation().load(std::memory_order_relaxed) != 0;
}

}  // namespace lyra::runtime
