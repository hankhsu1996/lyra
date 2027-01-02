#pragma once

#include <cstdint>

#include "lyra/runtime/intrusive_list.hpp"

namespace lyra::runtime {

class ProcedureRef;
class RuntimeEffects;
struct ExecutionContext;

// What a queued item is: the activation of a coroutine frame, a reaction, the
// carried drives of the run taking their turn together, those of one object
// giving their targets what it holds, or the processes that wait together for
// an edge of a clock taking theirs.
enum class SchedulableKind : std::uint8_t {
  kActivation,
  kReaction,
  kCarriedDrives,
  kFanout,
  kClockedEdge,
};

// How the engine runs one: through the entry every kind has, which does for a
// reaction whatever its evaluation needs around it; or, a reaction
// whose evaluation is a call of its pass and nothing else, by making that call
// itself -- alone, or, where the reaction can say what its result rests on,
// asking it that after a call that changed nothing, one that had left some of
// its inputs waiting for every one again after a call that changed something.
enum class RunsBy : std::uint8_t {
  kItsEntry,
  kItsPass,
  kItsPassThenAsked,
  kItsPassThenAskedWhileAway,
};

// What a region's queue holds and the engine runs once it takes it off: an
// activation, resumed where it stopped, a reaction, evaluated again from the
// start of its body, or work of the run's own -- the carried drives' turn, the
// update of what one object is given to, or the turn of a clock's processes.
// All sit in one queue, and the order they were placed in is the order they run
// in whatever kind each is, but for an update, which is placed ahead of all
// that is not one, and what the order of the reactions ranks, which a pass runs
// once the queue is empty. The engine runs each through the one entry below,
// except a reaction whose evaluation is a call of its pass and nothing else --
// nearly every evaluation there is -- which it makes itself, as a kernel calls
// a process that never suspends directly and dispatches only those that do.
//
// It is a node of the scheduler queue, delay slot or end-of-run list it sits
// in, and it is in at most one at a time. The kinds are few and fixed, and
// one sits in every coroutine frame and stands for every static process, so it
// states which it is in a byte rather than through a table of functions, as an
// LLVM value states its subclass; each entry below is a switch over that byte.
class Schedulable : public IntrusiveListNode {
 public:
  Schedulable(const Schedulable&) = delete;
  auto operator=(const Schedulable&) -> Schedulable& = delete;
  Schedulable(Schedulable&&) = delete;
  auto operator=(Schedulable&&) -> Schedulable& = delete;

  [[nodiscard]] auto Kind() const noexcept -> SchedulableKind {
    return kind_;
  }

  // Which a reaction keeps as what decides it changes, so the engine asks it
  // with no call.
  [[nodiscard]] auto RunBy() const noexcept -> RunsBy {
    return run_by_;
  }

  // What it runs in: its region set, its procedure, what created its thread.
  [[nodiscard]] auto Context() const -> ExecutionContext;
  // Its procedure alone.
  [[nodiscard]] auto Procedure() const -> ProcedureRef;

  // Runs it, once the engine has taken it off the queue it sat in, answering
  // whether it was left -- ended by a departure or an error rather than
  // stopping or running out its body.
  auto RunQueued(RuntimeEffects& effects) -> bool;

  // The same, for one woken inside the occurrence it waited for, or started
  // where it is reached, which nothing outside it names: what left it is an
  // error it met, already reported, which ended the run, and it was met where
  // what made the occurrence stands, so that leaves the same way. An
  // occurrence the scheduler itself carries out, with nothing running, stops
  // nothing more.
  void RunAtTheOccurrence(RuntimeEffects& effects);

  // Puts it in `queue`, to run when the queue does, taking it out of the one
  // it sat in.
  void Queue(IntrusiveList<Schedulable>& queue) noexcept;

  // Puts it, in no queue, right before `at` in the queue `at` sits in, to run
  // in its place there.
  void QueueBefore(Schedulable& at) noexcept;

  // Where a pass takes it among what its queue holds: zero, where it was
  // placed, for all but what the order of the reactions ranks. Held
  // here, so taking it off the queue is what reads it.
  [[nodiscard]] auto Rank() const noexcept -> std::uint32_t {
    return rank_;
  }
  void SetRank(std::uint32_t rank) noexcept {
    rank_ = rank;
  }

 protected:
  // Defined in this class's own source file, as an activation's members are:
  // every frame a unit states constructs and destroys one. Nothing is ever
  // destroyed through this class, since whatever holds one holds what it is.
  explicit Schedulable(SchedulableKind kind);
  ~Schedulable();

  // Held here rather than in the reaction, beside the kind, where it takes no
  // byte of its own.
  void SetRunBy(RunsBy run_by) noexcept {
    run_by_ = run_by;
  }

  // How many times in a row a run of it changed nothing, as a reaction counts
  // them to know when to ask what its result rests on, up to the most there is
  // room for, past which counting one answers false. Held here for the same
  // reason.
  auto CountWastedRun() noexcept -> bool {
    constexpr std::uint8_t kMost = (1U << kWastedRunBits) - 1;
    if (wasted_runs_ == kMost) {
      return false;
    }
    ++wasted_runs_;
    return true;
  }
  void StartCountingWastedRuns() noexcept {
    wasted_runs_ = 0;
  }
  [[nodiscard]] auto WastedRuns() const noexcept -> std::uint8_t {
    return wasted_runs_;
  }

 private:
  static constexpr int kWastedRunBits = 6;

  std::uint32_t rank_ = 0;
  SchedulableKind kind_;
  // The two share a byte, which is all there is room for beside the kind.
  RunsBy run_by_ : 2 = RunsBy::kItsEntry;
  std::uint8_t wasted_runs_ : kWastedRunBits = 0;
};

}  // namespace lyra::runtime
