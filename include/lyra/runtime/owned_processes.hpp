#pragma once

#include <memory>
#include <vector>

#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/wait.hpp"

namespace lyra::runtime {

class RuntimeEffects;
class RuntimeProcess;

// A process's place among those its owner reaches. Until the process ends the
// place holds it there; from then on only what else refers to it does, and the
// place goes with it.
struct OwnedPlace : IntrusiveListNode<OwnedPlace> {
  explicit OwnedPlace(RuntimeProcess& process) : process(&process) {
  }

  RuntimeProcess* process;
  std::shared_ptr<RuntimeProcess> held;
};

// The processes one owner reaches: what a process started (LRM 9.5), a
// program's initial procedures (LRM 24.3), or, for the runtime, every other
// process no process started. Ending a process reaches the descendants of a
// child that already terminated (LRM 9.6.3, 9.7), so what a process started
// passes to its owner once that process is gone. A process a handle names (LRM
// 9.7) is not gone when it ends: it stays here while anything is reached
// through it.
class OwnedProcesses {
 public:
  OwnedProcesses() = default;
  OwnedProcesses(const OwnedProcesses&) = delete;
  auto operator=(const OwnedProcesses&) -> OwnedProcesses& = delete;
  // Non-movable: each process points back at the set that reaches it.
  OwnedProcesses(OwnedProcesses&&) = delete;
  auto operator=(OwnedProcesses&&) -> OwnedProcesses& = delete;
  // Lets go of every process reached from here, one after another, which
  // destroys those nothing else holds.
  ~OwnedProcesses();

  // Holds `process`, which the owner just started.
  void Adopt(std::shared_ptr<RuntimeProcess> process);

  // Reaches from here on what `gone` did, the set of a process that is going.
  void TakeOver(OwnedProcesses& gone) noexcept;

  // `process`, one of these, has terminated and is held here no longer; the
  // caller holds it. Where it is the last to end of those the owner itself
  // started, what waits for that is told (LRM 9.6.1, 24.3).
  void Ended(RuntimeProcess& process, RuntimeEffects& effects);

  // Whether every process the owner itself started has ended, whatever those
  // started in turn (LRM 9.6.1).
  [[nodiscard]] auto AllEnded() const -> bool {
    return started_.Empty();
  }

  // Whether no process is reached from here.
  [[nodiscard]] auto Empty() const -> bool {
    return started_.Empty() && inherited_.Empty() && ended_.Empty();
  }

  // What a `wait fork` of the owner enrols on (LRM 9.6.1), and what a program
  // observes its initial procedures by (LRM 24.3): told each time the last
  // process the owner itself started ends.
  [[nodiscard]] auto AllEndedCondition() -> IntrusiveHList<WaitMembership>& {
    return all_ended_;
  }

  // Ends every process reached from here, as a kill of each does (LRM 9.6.3,
  // 9.7, 24.3).
  void EndAll(RuntimeEffects& effects);

  // Adds each process of this set to `reached`.
  void AppendTo(std::vector<std::shared_ptr<RuntimeProcess>>& reached);

 private:
  // Takes one of these off the set, null where there is none.
  [[nodiscard]] auto PopFirst() noexcept -> OwnedPlace*;

  // Those alive that the owner started.
  IntrusiveHList<OwnedPlace> started_;
  // Those alive that processes since gone did, which a `wait fork` of the
  // owner does not wait for.
  IntrusiveHList<OwnedPlace> inherited_;
  // Those that ended with something still reached through them.
  IntrusiveHList<OwnedPlace> ended_;
  IntrusiveHList<WaitMembership> all_ended_;
};

}  // namespace lyra::runtime
