#pragma once

#include <cstdint>

#include "lyra/runtime/intrusive_list.hpp"

namespace lyra::runtime {

class Reaction;
class RuntimeEffects;
struct ExecutionContext;

// What a region's queue holds and the engine runs once it takes it off: an
// activation, resumed where it stopped, a reaction, evaluated again from the
// start of its body, or work of the run's own. All sit in one queue, so the
// order they were placed in is the order they run in whatever kind each is, but
// for a reaction the order of the reactions ranks, which a pass runs once the
// queue is empty. The engine runs each through the one entry below, except a
// reaction whose evaluation is a call of its pass and nothing else -- nearly
// every evaluation there is -- which it makes itself, as a kernel calls a
// process that never suspends directly and dispatches only those that do.
//
// It is a node of the scheduler queue, delay slot or end-of-run list it sits
// in, and it is in at most one at a time.
class Schedulable : public IntrusiveListNode<Schedulable> {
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
  void Queue(IntrusiveList<Schedulable>& queue) noexcept;

  // The reaction this is, while an evaluation of it is a call of its pass
  // alone; none otherwise. Kept by the reaction as what decides it changes, so
  // the engine asks it with no call.
  Reaction* pass_alone = nullptr;
  // Where a pass takes it among what its queue holds: zero, where it was
  // placed, for all but a reaction the order of the reactions ranks. Held
  // here, so taking it off the queue is what reads it.
  std::uint32_t rank = 0;
};

}  // namespace lyra::runtime
