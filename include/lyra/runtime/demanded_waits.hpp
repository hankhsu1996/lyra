#pragma once

#include <cstddef>
#include <cstdint>
#include <span>
#include <utility>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/runtime/access_report.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/read_set.hpp"

namespace lyra::runtime {

class Observable;
class Reaction;

// What had a reaction that was away from some input wait for every one again.
enum class WaitsAgainBecause : std::uint8_t {
  kItChangedSomething,
  kAnotherWroteItsOutput,
  kItsResultRestsOnEvery,
  // The inputs it still waited for went on running it for nothing, each run
  // costing the asking after it as well.
  kBeingAwayDidNotPay,
  // The places every reaction waits on were read off its waits, as ranking the
  // reactions does.
  kEveryWaitWasRead,
  // The processes it runs as one run each by itself from here on.
  kItsProcessesRunApart,
};
inline constexpr std::size_t kWaitsAgainCount =
    std::to_underlying(WaitsAgainBecause::kItsProcessesRunApart) + 1;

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
// input it is told of a change of each part it writes, whoever makes it, and
// then waits for every input again. Had it never left, it would still be queued
// where an input it left has changed and its turn has not come since, so it is
// queued then, and what overwrote its output is written over again. Its turn
// has come where it ran, or where the region it is queued in has been empty
// (LRM 4.5). For that, a place it leaves its wait on keeps when the wait would
// last have been told of a change.
// It is linked in the run's list of those away exactly while it is.
//
// Salsa finds a stale result the same way: each input holds the revision it
// last changed at, and each result the one it was last verified at.
//
// Being told of all of a variable gives the same answers and costs a write of
// the variable nothing, where being told of a part has each write find which
// bits moved. But where processes write a part each, the write of one then
// brings back all the others. So the reaction is told of all of a variable
// until a change another execution made has reached it that way, and of the
// parts it writes of that variable from then on.
//
// A member may come to name other storage while a wait through it is left. It
// then holds there what it held where it was, and that storage goes on keeping
// when it changed, so nothing was missed, and the wait is taken up again where
// the member names by then.
class DemandedWaits : public IntrusiveListNode {
 public:
  // Those of `reaction`, which runs `joined` as one where it holds any, waits
  // on `triggers`, each enrolled as the one of `watched` beside it, and writes
  // the parts `outputs` of variables.
  DemandedWaits(
      Reaction& reaction, std::span<const abi::JoinedProcess> joined,
      std::span<const Trigger> triggers, std::span<WaitMembership> watched,
      std::vector<AccessReport::PartOfVariable> outputs);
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

  // Which inputs the results of the processes running as one rest on, the
  // design having told `told` changes and none of them being due to run. That
  // is what the result of any of them does, one resting on what another writes
  // resting on what that one does.
  //
  // An answer stands until an input in it changes, so a process is asked
  // again only then. Two of them may each have inputs it can leave at values
  // the other has none at -- a latch open while a clock is low, and a gate of
  // that clock -- and asking both each time would leave none for good. rustc
  // keeps a query's result the same way, as long as all it was worked out from
  // stands, the results of other queries among that.
  [[nodiscard]] auto DemandedByJoined(std::uint64_t told) -> support::ReadSet;
  // Waits again for each input `demanded` holds, and leaves the wait on each
  // other one that reached the reaction since this was last asked, where it
  // may. Answers whether it is then away from any.
  [[nodiscard]] auto WaitFor(support::ReadSet demanded) -> bool;
  // Waits for every input again, and is told of nothing it writes.
  void WaitForEveryInput();
  // The variable that `told`, one of those it is told of what it writes
  // through, tells of a change of.
  [[nodiscard]] auto VariableOf(const WaitMembership& told) const
      -> const Observable&;
  // Has it be told, from the next time it leaves an input, of the parts it
  // writes of `variable` and no longer of all of it.
  void NarrowToPartsOf(const Observable& variable);
  // The reaction, away from some input, begins a run, the design having told
  // `told` changes.
  void BeginRunWhileAway(std::uint64_t told) {
    told_as_last_run_began_ = told;
  }
  // A wait it has left on an input that changed both since its last run began
  // and since the design had told `turn_came` changes, when its turn last came
  // whether or not it was queued; none where no such input did. All of them run
  // one reaction, so any one stands for the rest.
  [[nodiscard]] auto LeftAndChangedSince(std::uint64_t turn_came) const
      -> WaitMembership*;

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
  // A membership and the place it waits for any change of all of.
  struct OnPlace {
    WatchedPlace place;
    WaitMembership* membership = nullptr;
  };

  // One of the processes running as one, which inputs its result was last said
  // to rest on, and how many changes the design had told by then. It rests on
  // every input until it is asked.
  struct Answer {
    const abi::JoinedProcess* process = nullptr;
    support::ReadSet rests_on = support::ReadSet::Every();
    std::uint64_t told = 0;
  };
  // An input, as the reads it stands for, and where it lies.
  struct ReadAt {
    support::ReadSet reads = support::ReadSet::None();
    WatchedPlace place;
  };

  // Enrols the membership on all of what its place names now.
  static void EnrolOnTheWhole(
      const WatchedPlace& place, WaitMembership& membership);

  // Whether the wait on `input` may be left: the place is all of a variable,
  // and each part it writes lies in one that tells of a change.
  [[nodiscard]] auto MayLeave(const OnPlace& input) const -> bool;
  void BeToldOfOutputs();
  void StopBeingToldOfOutputs();

  Reaction* reaction_;
  // Each wait for any change of all of what its place names, which are those it
  // may leave.
  std::vector<OnPlace> inputs_;
  // The processes it runs as one, and every input of theirs; none where it is
  // one process.
  std::vector<Answer> answers_;
  std::vector<ReadAt> read_at_;
  // Each part of a variable it writes, and beside it what is told of a change
  // of that. A net is not among them: what the reaction gives one is its own
  // driver's, which nothing else changes.
  std::vector<AccessReport::PartOfVariable> outputs_;
  std::vector<WaitMembership> told_of_outputs_;
  // How many changes the design told in the last stretch it waited for every
  // input, and how many of its runs in that stretch changed nothing.
  std::uint64_t told_waiting_for_every_ = 0;
  std::uint8_t wasted_waiting_for_every_ = 0;
  // Where the stretch it is in began: how many runs in a row had changed
  // nothing, and how many changes the design had told.
  std::uint8_t wasted_as_stretch_began_ = 0;
  std::uint64_t told_as_stretch_began_ = 0;
  // How many runs changed nothing since it left.
  std::uint64_t wasted_while_away_ = 0;
  // How many changes the design had told as its last run began, while it is
  // away.
  std::uint64_t told_as_last_run_began_ = 0;
};

}  // namespace lyra::runtime
