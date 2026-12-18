#pragma once

#include <array>
#include <csignal>
#include <cstddef>
#include <optional>
#include <pthread.h>
#include <span>
#include <string_view>
#include <vector>

#include "lyra/runtime/wakeup.hpp"

namespace lyra::runtime {

class Runtime;

// The signals that stop a run from outside: the keyboard's interrupt and a
// request to terminate.
inline constexpr std::array kStopSignals{SIGINT, SIGTERM};

// The signal the run keeps for itself, by which an ending on another thread
// asks the design's thread to let go of its output. Go keeps the same one to
// stop a thread where it may be stopped, for the reasons that hold here: a
// debugger passes it on by default, and almost no program uses it for what it
// means, data out of band on a socket. One the run did not send is passed on
// to whatever handler foreign code installed before the run, as Go passes on
// one its runtime did not want. Unlike Go's, it interrupts a system call the
// design's thread is waiting in, since a write nobody reads is among the
// waits the design's thread has to leave to let go of its output.
inline constexpr int kLetGoSignal = SIGURG;

// For as long as one stands, it is the run's one owner of the signals the
// process is sent, and of foreign code's `exit`.
//
// A run stopped from outside -- by the keyboard's interrupt or by a request to
// terminate -- ends where the design was when the stop reached it: each file
// holds what the design's finished output calls wrote to it, each dump holds
// every time step it recorded and ends at that time, and the run says, as any
// report of it does, where the procedure running then is written, its scope and
// the time. It then ends as the signal would have ended it, and no final
// procedure runs, since the simulation did not reach its end (LRM 9.2.3). A
// procedure that never stops to wait is legal text (LRM 9.2.2.1, 12.7.6) and
// cannot be told from one that is only taking long, so the run never decides
// for itself that it is stuck. Whoever is waiting on it decides, and this is
// what they are told when they do; a second stop ends the process at once,
// whatever the first one's ending is still waiting on. A signal the program
// was started with ignored stays ignored, which is how a job put in the
// background is kept clear of the keyboard.
//
// The stop is taken by the thread running the design, whichever thread the
// system delivered it to, and only between two of its output operations
// (`OutputOperation`): there the design's output is cut, so the time, the
// place and what every file and dump holds are read at one point, and nothing
// the design does from then on reaches a file. What the ending then waits on
// -- a dump's thread, a descriptor -- is waited on by a thread of the run's
// own, so it is never something the design's thread held when the stop came.
//
// A crash or an `exit` on a thread foreign code started ends the run while the
// design's thread goes on running, so the design's output is that thread's
// until it lets go of it, which it does between two of its output operations as
// it does for a stop. The ending asks it to by `kLetGoSignal`, and delivers
// once it has, waiting for it only while it runs: a design's thread that stops
// running before it lets go -- waiting on a lock the crash holds, or with every
// signal held off it -- lets go of nothing, and the ending delivers nothing,
// since a file or a dump it held may be half changed. Where it lets go is
// where the ending ends each dump, as a stop's cut is.
//
// A signal foreign code asked to be called back for (LRM 38.36.3) is instead
// trapped: the handler only notes it, and the run calls the callbacks at its
// next safe point, between two region passes. While any such callback stands
// the signal is theirs, a stop signal's report included, and once none does it
// is handled as it was before. A signal the system lets no program catch, one
// that reports a fault of the instruction that raised it, which no program can
// carry on past, and the one the run keeps for itself are none foreign code can
// be called back for.
class SignalWatcher {
 public:
  explicit SignalWatcher(Runtime& run);
  // The run is over. Where a stop, a crash or an exit is ending it instead,
  // this never returns, since what ends it ends the process; a stop still on
  // its way to the design's thread is taken here, and the output is let go of
  // here for an ending on another thread asking for it.
  ~SignalWatcher();

  SignalWatcher(const SignalWatcher&) = delete;
  auto operator=(const SignalWatcher&) -> SignalWatcher& = delete;
  SignalWatcher(SignalWatcher&&) = delete;
  auto operator=(SignalWatcher&&) -> SignalWatcher& = delete;

  // Traps `signal` for a callback, answering false where it cannot be.
  auto Watch(int signal) -> bool;
  // A callback trapping `signal` ended.
  void Unwatch(int signal);

  // The signals noted since this was last asked, each once.
  static auto TakeNoted() -> std::vector<int>;

  // What a crash says of why the process ends: its message, and the notes
  // that follow the line saying where and when.
  struct CrashReport {
    std::string_view message;
    std::span<const std::string_view> notes;
  };

  // What a crash on the calling thread does before the process ends -- a fault
  // of an instruction, the checker's report, a request for memory refused.
  //
  // A crash takes the run's ending, unless one already holds it: another
  // crash or an exit, a stop that has cut the design's output, or the run's
  // own end. A stop not yet taken gives way, its report replaced by the
  // crash's. A crash holding the ending delivers what the run had finished:
  // each file's finished bytes, and each dump's recorded time steps, the file
  // ended where the run was, wherever its writer can still end it. On a thread
  // other than the design's, it delivers once the design's thread has let go
  // of its output, and nothing where it never does. A crash on another
  // thread meeting a crash's or an exit's ending waits on its thread
  // for that ending to end the process, and never returns: ending it its own
  // way would cut off what the first is delivering. A crash on the thread
  // whose ending it meets -- a fault inside that ending, or a report another
  // handler makes once that ending has handed the fault back -- is not let in,
  // and ends the process its own way.
  //
  // Then `why`, where the crash says one, is said as any report of the run is:
  // placed where the procedure running on this thread is written, its scope
  // and the time as a note. Only a crash holding the ending reads the run,
  // since the run's end waits for that crash and for no other; one that meets
  // an ending already held says `why` alone, and one on a thread running no
  // procedure names the time alone.
  //
  // It asks for no memory and calls nothing a signal handler may not; work
  // that is, a dump's thread does.
  static void EndForACrash(std::optional<CrashReport> why) noexcept;

 private:
  friend class OutputOperation;

  // What C's `exit` does before the process ends -- foreign code ending the
  // run, with or without asking for `$finish` first, which is carried out
  // only once its call returns (LRM 38.4). On any thread it takes the ending
  // and delivers what the run had finished as a crash does. It says nothing,
  // as `exit` says nothing; the status is the caller's.
  static void EndForAnExit() noexcept;
  static void Stop(int signal);
  static void LetGo(int signal, siginfo_t* info, void* context);
  static void Note(int signal);
  // Whether the crash or the exit holding the ending, on the calling thread,
  // has the design's output once it asks for it: the design's thread lets go
  // of it there and then, and is otherwise asked to and waited for while it is
  // worth waiting for.
  static auto AwaitTheDesignsOutput() noexcept -> bool;
  // What the design's thread does once no output operation stands and an
  // ending has asked for its output: it notes where it stands, cuts the
  // output, and gives it to that ending -- to the run's own thread for a stop,
  // which it wakes, and to a crash or an exit otherwise.
  static void LetGoOfTheOutput(int signal) noexcept;
  // What the run's own thread does: wait until a cut is taken, then end the
  // run as the cut says.
  static auto AwaitTheCut(void* self) -> void*;
  [[noreturn]] static void EndAtTheCut() noexcept;

  // The signals a callback can trap, by number, which a word of bits holds.
  static constexpr std::size_t kTrappable = 64;

  Runtime* run_;
  // What each stop signal did before this stood, for the ones it took over,
  // and what the signal the run keeps for itself did, which is passed each
  // one the run did not send.
  std::array<std::optional<struct sigaction>, kStopSignals.size()> displaced_;
  struct sigaction let_go_displaced_{};
  // How many callbacks trap each signal, and what it did before the first.
  std::array<int, kTrappable> trapping_{};
  std::array<std::optional<struct sigaction>, kTrappable> before_trapped_;
  // The thread that ends the run once a cut is taken, and what wakes it; none
  // where the system would not give them, and then a stop ends the process by
  // the signal's own action.
  std::optional<Wakeup> to_ending_;
  std::optional<pthread_t> ending_thread_;
};

// One output operation of the design: a write, a read, a change of the table
// of files, a command to a dump, the recording of a time step. Every such
// operation of the thread running the design stands inside one, the outermost
// deciding: an ending asking for the design's output while one stands -- a
// stop, or a crash or an exit on another thread -- is given it as the
// operation ends, so an ending never finds a file, a table or a dump half
// changed.
//
// Once the design's thread has let go of its output, an operation does
// nothing, which each asks `OutputCut` to learn: what the design writes from
// then on reaches no file, a file it opens is refused, and a command it asks
// the host to run (LRM 20.17.1) is not run.
class OutputOperation {
 public:
  OutputOperation() noexcept;
  ~OutputOperation();
  OutputOperation(const OutputOperation&) = delete;
  auto operator=(const OutputOperation&) -> OutputOperation& = delete;
  OutputOperation(OutputOperation&&) = delete;
  auto operator=(OutputOperation&&) -> OutputOperation& = delete;

  [[nodiscard]] auto OutputCut() const noexcept -> bool {
    return output_cut_;
  }

  // Whether the operation should leave what it waits on now, rather than
  // finish it: an ending asked for the output while it stood. An operation
  // that may wait without end -- a write to a pipe nobody reads -- asks this
  // before it waits and whenever a signal interrupts the wait, keeps what it
  // has not done, and leaves.
  [[nodiscard]] static auto StopWaiting() noexcept -> bool;

 private:
  static auto StandAndReadTheCut() noexcept -> bool;

  bool output_cut_;
};

}  // namespace lyra::runtime
