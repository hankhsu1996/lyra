#pragma once

#include <cstdint>

#include "lyra/runtime/intrusive_list.hpp"

namespace lyra::runtime {

class Reaction;
class RuntimeEffects;
class Schedulable;
struct ExecutionContext;

// A schedulable's place in a queue the scheduler drains, as a node of that
// queue's list.
struct QueuePlace : IntrusiveListNode<QueuePlace> {
  // Null on the sentinel a list embeds to close its ring.
  Schedulable* scheduled = nullptr;
};

// What a region's queue holds and the engine runs once it takes it off: an
// activation, resumed where it stopped, or a reaction, evaluated again from
// the start of its body. Both sit in one queue, so the order they were
// placed in is the order they run in whatever kind each is. The engine runs
// each through the one entry below, except a reaction whose evaluation is a
// call of its pass and nothing else -- nearly every evaluation there is --
// which it makes itself, as a kernel calls a process that never suspends
// directly and dispatches only those that do.
class Schedulable {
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
  void Queue(IntrusiveList<QueuePlace>& queue) noexcept;

  // Its place in the scheduler queue, delay slot or end-of-run list it sits
  // in. It is in at most one at a time.
  QueuePlace queued;

  // The reaction this is, while an evaluation of it is a call of its pass
  // alone; none otherwise. Kept by the reaction as what decides it changes, so
  // the engine asks it with no call.
  Reaction* pass_alone = nullptr;

  // The pass of a region it last ran in, counted over the whole run. A region
  // runs until nothing is left in it (LRM 4.5), and one placed there again
  // after it ran in that pass waits for the next, so processes that keep
  // waking each other still move the slot from pass to pass, where the bound
  // on a slot's passes stops them.
  std::uint64_t ran_in_pass = 0;
};

}  // namespace lyra::runtime
