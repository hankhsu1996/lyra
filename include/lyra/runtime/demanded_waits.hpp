#pragma once

#include <cstdint>
#include <span>
#include <vector>

#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/read_set.hpp"

namespace lyra::runtime {

class Observable;
class Reaction;

// The waits of a reaction whose body only works out what it writes from what
// it reads, and which its definition can ask what that rests on now. Where the
// body would write again what is there, a change of an input the result does
// not rest on has it write the same once more, so the reaction leaves its wait
// on such an input once a change of it has run it for nothing, and takes it up
// again as the result comes to rest on it. An input that has not moved is left
// waited for, since a wait nothing reaches costs nothing and leaving it does:
// so each wait left stands for a run that was wasted, however often what the
// result rests on moves.
//
// That holds only while what it wrote stands. So while it is away from an
// input it is told of a change of each variable it writes, whoever makes it,
// and then waits for every input again without running, as it would have stood
// had it never left. It is linked in the run's list of those away exactly
// while it is.
//
// A member may come to name other storage while a wait through it is left. It
// then holds there what it held where it was, so nothing was missed, and the
// wait is taken up again where the member names by then.
class DemandedWaits : public IntrusiveListNode {
 public:
  // Those of `reaction`, which waits on `triggers`, each enrolled as the one
  // of `watched` beside it, and writes the variables `outputs`.
  DemandedWaits(
      Reaction& reaction, std::span<const Trigger> triggers,
      std::span<WaitMembership> watched, std::span<const WatchedPlace> outputs);
  DemandedWaits(const DemandedWaits&) = delete;
  auto operator=(const DemandedWaits&) -> DemandedWaits& = delete;
  DemandedWaits(DemandedWaits&&) = delete;
  auto operator=(DemandedWaits&&) -> DemandedWaits& = delete;
  ~DemandedWaits() = default;

  // The reaction whose waits they are.
  [[nodiscard]] auto Waiting() const -> Reaction& {
    return *reaction_;
  }

  // Whether there is a wait it may ever leave.
  [[nodiscard]] auto MayLeaveAny() const -> bool {
    return !inputs_.empty();
  }

  // Waits again for each input `demanded` holds, and leaves the wait on each
  // other one that reached the reaction since this was last asked, where it
  // may. Answers whether it is then away from any.
  [[nodiscard]] auto WaitFor(support::ReadSet demanded) -> bool;
  // Waits for every input again, and is told of nothing it writes.
  void WaitForEveryInput();

  // What asking costs, counted in runs of the body it is asked of: the body
  // once more, and leaving a wait and taking it up again, which for a small
  // body cost more than the body does.
  static constexpr std::uint8_t kRunsAskingCosts = 4;

  // Being away has to pay for itself. A run that changes nothing costs, while
  // it is away, the asking after it as well, which reads what the body reads,
  // so those have to come that much less often than they did while it waited
  // for every input. The runs that leaving saves are never seen, which is why
  // the two are compared as rates, against the changes the whole design told
  // meanwhile, of which there are few where little happens.
  //
  // `told` is how many of those there have been so far, and `wasted` how many
  // runs in a row changed nothing before the stretch that begins. One of
  // waiting for every input begins at the first such run, and anew where it
  // comes back because being away did not pay.
  void BeginWaitingForEvery(std::uint8_t wasted, std::uint64_t told);
  void BeginBeingAway(std::uint8_t wasted, std::uint64_t told);
  // Counts one more such run while it is away, and answers whether being away
  // still pays.
  [[nodiscard]] auto PaysAfterWastedRun(std::uint64_t told) -> bool;

 private:
  // A membership and the place it is of, all of what which it waits for while
  // it is enrolled.
  struct OnPlace {
    WatchedPlace place;
    WaitMembership* membership = nullptr;
  };

  // Enrols the membership on all of what its place names now.
  static void EnrolOnTheWhole(const OnPlace& waiting);

  // Whether the wait on `input` may be left: the place is all of a variable,
  // and so is each place it writes, whose changes it then has to be told of.
  [[nodiscard]] auto MayLeave(const OnPlace& input) const -> bool;
  void BeToldOfOutputs();
  void StopBeingToldOfOutputs();

  Reaction* reaction_;
  // Each wait for any change of all of what its place names, which are those it
  // may leave.
  std::vector<OnPlace> inputs_;
  // What is told of each variable it writes, and that variable. A net is not
  // among them: what the reaction gives one is its own driver's, which nothing
  // else changes.
  std::vector<WaitMembership> told_of_outputs_;
  std::vector<OnPlace> outputs_;
  // The runs that changed nothing in a stretch of time, and how many changes
  // the design told in it.
  struct Waste {
    std::uint64_t runs = 0;
    std::uint64_t told = 0;
  };
  // That of the last stretch it waited for every input, and how many such runs
  // came since it left.
  Waste waiting_for_every_;
  std::uint64_t wasted_while_away_ = 0;
  // Where the stretch it is in began: how many runs in a row had changed
  // nothing, and how many changes the design had told.
  Waste stretch_began_;
};

}  // namespace lyra::runtime
