#pragma once

#include <variant>

#include "lyra/runtime/intrusive_list.hpp"

namespace lyra::runtime {

class Reaction;
class ReactionGroup;
class RuntimeEffects;
class Schedulable;
struct ExecutionContext;

// What a region's queue holds, in the one order the engine takes it off: an
// execution, or the place a group of reactions takes there as the first of its
// reactions is woken, where the engine runs a pass of the group. A group so
// runs at the turn its first woken reaction would have had alone, and ordering
// the reactions of a group moves nothing outside it, as a set of futures polled
// as one task holds the place in its executor's queue that its first woken
// member gave it.
//
// It is a node of the scheduler queue, start turn or held list it sits in, and
// it is in at most one at a time.
class QueueEntry : public IntrusiveListNode<QueueEntry> {
 public:
  using Queued = std::variant<Schedulable*, ReactionGroup*>;

  explicit QueueEntry(Queued what) noexcept : what_(what) {
  }

  [[nodiscard]] auto What() const noexcept -> const Queued& {
    return what_;
  }

 private:
  Queued what_;
};

// What a region's queue holds and the engine runs once it takes it off: an
// activation, resumed where it stopped, or a reaction, evaluated again from
// the start of its body. Both sit in one queue, so the order they were
// placed in is the order they run in whatever kind each is. The engine runs
// each through the one entry below, except a reaction whose evaluation is a
// call of its pass and nothing else -- nearly every evaluation there is --
// which it makes itself, as a kernel calls a process that never suspends
// directly and dispatches only those that do.
class Schedulable : public QueueEntry {
 public:
  // Defined in this class's own source file, as an activation's members are:
  // every frame a unit states constructs and destroys one.
  Schedulable();
  Schedulable(const Schedulable&) = delete;
  auto operator=(const Schedulable&) -> Schedulable& = delete;
  Schedulable(Schedulable&&) = delete;
  auto operator=(Schedulable&&) -> Schedulable& = delete;
  virtual ~Schedulable();

  // What it runs in: its region set, its procedure, what created its thread.
  [[nodiscard]] virtual auto Context() const -> const ExecutionContext& = 0;

  // Runs it, once the engine has taken it off the queue it sat in, answering
  // whether it was left -- ended by a departure or an error rather than
  // stopping or running out its body.
  virtual auto RunQueued(RuntimeEffects& effects) -> bool = 0;

  // The same, for one woken inside the occurrence it waited for, or started
  // where it is reached, which nothing outside it names: what left it is an
  // error it met, already reported, which ended the run, and it was met where
  // what made the occurrence stands, so that leaves the same way. An
  // occurrence the scheduler itself carries out, with nothing running, stops
  // nothing more.
  void RunAtTheOccurrence(RuntimeEffects& effects);

  // Puts it in `queue`, to run when the queue does, taking it out of the one
  // it sat in.
  void Queue(IntrusiveList<QueueEntry>& queue) noexcept;

  // The reaction this is, while an evaluation of it is a call of its pass
  // alone; none otherwise. Kept by the reaction as what decides it changes, so
  // the engine asks it with no call.
  Reaction* pass_alone = nullptr;
};

}  // namespace lyra::runtime
