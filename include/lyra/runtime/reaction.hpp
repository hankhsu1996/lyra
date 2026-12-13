#pragma once

#include <array>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <memory>
#include <optional>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/runtime/cancellation.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime_process.hpp"
#include "lyra/runtime/schedulable.hpp"
#include "lyra/runtime/time_slot.hpp"
#include "lyra/runtime/wait.hpp"

namespace lyra::runtime {

class RuntimeEffects;

// A reaction: a static process whose body stops only at the head of its loop
// (LRM 4.9.1, Annex P), each evaluation of which runs the loop's body from its
// start. It needs a lasting identity and an evaluation the scheduler can
// queue, and no continuation, since it always carries on from the start of its
// body; so it is no activation, and nothing of it is a frame. It holds what
// never changes once its setup has run -- the code of its parts, the object
// they run on, its region set, and the wait its setup builds in the storage the
// run keeps for it, which stands for its whole life and tells this process
// directly -- its generator (LRM 18.14.1), and one disposition: blocked on
// that wait, runnable, executing, stopped from outside, or terminated. Its
// first evaluation calls the setup, and the first pass too where its loop runs
// before it stops; each one after it calls a pass, a plain call returning
// before the evaluation does; the evaluation is what stops it at its wait
// again.
//
// What the language may ask of it as a process -- `process::self()`, the
// parent of a process it forks, the pass its deferred reports belong to,
// process control (LRM 9.7, 9.5, 12.4.2.1) -- is answered by its process, which
// is made the first time it is asked for. Making it creates nothing the
// language can see: it only gives an existing process its object, which from
// then on holds its generator, and which process control acts on through it.
//
// What runs is published as a runner, and the engine's loop publishes a
// reaction as each evaluation of its pass alone begins, so its runner is its
// first base: publishing it stores the address the loop holds.
class Reaction final : public ProcessExecution, public Schedulable {
 public:
  // `woken_into` is the queue a wake places it in, as `context` places what is
  // woken; none where a wake runs it at the occurrence instead. `wait_storage`
  // is where its setup builds its wait, as large as the definition states.
  Reaction(
      const abi::ReactionDefinition& definition, void* object,
      void* wait_storage, const ExecutionContext& context, DrawRng generator,
      RegionQueue* woken_into);
  Reaction(const Reaction&) = delete;
  auto operator=(const Reaction&) -> Reaction& = delete;
  Reaction(Reaction&&) = delete;
  auto operator=(Reaction&&) -> Reaction& = delete;
  ~Reaction() override;

  [[nodiscard]] auto Context() const noexcept
      -> const ExecutionContext& override;

  // Taken off its queue, it is evaluated: its pending deferred reports are
  // withdrawn first where its wait is a flush point and it has a process to
  // keep them (LRM 12.4.2.1, 16.4.2), since every evaluation after the first
  // resumes it from that wait.
  auto RunQueued(RuntimeEffects& effects) -> bool override;

  // The same, where an evaluation is a call of its pass and nothing else,
  // which is the whole of what nearly every evaluation costs. Defined where
  // the runtime is whole, so the engine's loop calls the pass itself, having
  // published this as what runs. What unwinds out of the pass leaves this too,
  // to a handler of the engine's standing around the loop, which lands it
  // here; `evaluating` names this while the pass runs and only then, so the
  // handler lands what left the pass and nothing the stop after it raises.
  void RunPassAlone(RuntimeEffects& effects, Reaction*& evaluating);
  void LandUnwound(RuntimeEffects& effects, const Unwound& unwound);

  // Whether the pass just run asked for its process, which is then held to
  // the evaluation's end, and lets go of it there, with nothing running: the
  // evaluation's own ending may drop every other hold on it.
  [[nodiscard]] auto HoldsWhatItsRunMade() const noexcept -> bool {
    return made_in_run_ != nullptr;
  }
  void LetGoOfWhatItsRunMade() noexcept {
    made_in_run_.reset();
  }

  // An occurrence reached `membership`, one of its wait's. Blocked, it is
  // woken where the occurrence is an event for that wait (LRM 9.4.2), and
  // placed as its context places what is woken. Otherwise nothing is placed --
  // one already runnable reads the change as it runs, and one stopped from
  // outside listens for nothing (LRM 9.7) -- and how it stood is noted for its
  // next stop, where its wait decides what the reach calls for.
  void Reached(RuntimeEffects& effects, const WaitMembership& membership) {
    switch (disposition_) {
      case Disposition::kBlocked:
        if (ReachingIsAnEvent(membership)) {
          Wake(effects);
        }
        return;
      case Disposition::kRunnable:
      case Disposition::kExecuting:
      case Disposition::kSuspendedBlocked:
      case Disposition::kSuspendedRunnable:
      case Disposition::kTerminal:
        last_reached_while_ = disposition_;
        return;
    }
    std::unreachable();
  }

  // The same through a membership that being reached alone wakes it through,
  // which then asks nothing of the occurrence or of the runtime. The reactions
  // one occurrence wakes this way are woken into one queue, and are placed
  // there through `woken` in turn; a blocked one is queued nowhere, so placing
  // it asks nothing of where it sat. Answers whether it woke.
  auto ReachedAlone(IntrusiveList<Schedulable>::BackInserter& woken) -> bool {
    switch (disposition_) {
      case Disposition::kBlocked:
        disposition_ = Disposition::kRunnable;
        woken.Push(*this);
        return true;
      case Disposition::kRunnable:
      case Disposition::kExecuting:
      case Disposition::kSuspendedBlocked:
      case Disposition::kSuspendedRunnable:
      case Disposition::kTerminal:
        last_reached_while_ = disposition_;
        return false;
    }
    std::unreachable();
  }

  // The queue a wake places it in, of one a wake places in a queue.
  [[nodiscard]] auto WokenInto() const noexcept -> RegionQueue& {
    return *woken_into_;
  }

  // Where a pass of its region takes it among the reactions woken there
  // (`ReactionOrder`): zero where it stays where it was placed.
  [[nodiscard]] auto Rank() const noexcept -> std::uint32_t {
    return rank_;
  }
  void SetRank(std::uint32_t rank) noexcept {
    rank_ = rank;
  }

  // Its number among the nodes of the graph the order ranks over, which the
  // order believes only where the node of that number is this reaction, so a
  // number left by an earlier ranking needs no clearing.
  [[nodiscard]] auto OrderNode() const noexcept -> std::uint32_t {
    return order_node_;
  }
  void SetOrderNode(std::uint32_t node) noexcept {
    order_node_ = node;
  }

  // How many places its wait watches, none before its setup builds one.
  [[nodiscard]] auto PlacesWatched() const noexcept -> std::size_t;

  // Whether it has ended, after which nothing runs it again.
  [[nodiscard]] auto HasEnded() const noexcept -> bool {
    return disposition_ == Disposition::kTerminal;
  }

  // Whether being reached through a membership `observation` decides for is
  // all that wakes it there, and a wake places it in a queue: what a
  // membership answers once as it is enrolled.
  [[nodiscard]] auto WokenByReachingAlone(
      const Observation& observation) const noexcept -> bool {
    return woken_into_ != nullptr && observation.DecidesNothing();
  }

  // Wakes it as an occurrence reaching such a membership does where it is
  // blocked, which asks nothing that calls out. Answers whether it did; where
  // it did not, nothing of it changed, and the occurrence is told it as every
  // other is.
  auto WakeIfBlocked() -> bool {
    switch (disposition_) {
      case Disposition::kBlocked:
        disposition_ = Disposition::kRunnable;
        woken_into_->Place(*this);
        return true;
      case Disposition::kRunnable:
      case Disposition::kExecuting:
      case Disposition::kSuspendedBlocked:
      case Disposition::kSuspendedRunnable:
      case Disposition::kTerminal:
        return false;
    }
    std::unreachable();
  }

  // Asked only while it executes, which holds what is in force for the run.
  [[nodiscard]] auto State() -> RunningState& override;
  // It never stops: its evaluation is what stops it.
  [[nodiscard]] auto Leaf() -> Activation* override;
  [[nodiscard]] auto ProcessIfMade() -> RuntimeProcess* override;
  // Its process, made now where it has none, and kept by the run.
  [[nodiscard]] auto Process() -> RuntimeProcess* override;
  // The wait its setup builds tells this process.
  [[nodiscard]] auto ToldDirectly() -> Reaction* override;
  void SetCombinationalUpdates(support::CombinationalUpdates updates) override {
    context_.combinational_updates = updates;
    KeepWhetherPassAlone();
  }

  // Its process, made now and handed to whoever is to keep it: an initial
  // procedure of a program is one of the program's roots (LRM 24.3).
  [[nodiscard]] auto MakeProcess() -> std::shared_ptr<RuntimeProcess>;

  // Its setup has built its wait, which it holds from here on and ends with
  // its execution.
  void WaitBuilt(Awaiter& wait) noexcept {
    wait_ = &wait;
  }

  // Nothing of it runs again, the wait it held ends, and what it writes no
  // longer orders the reactions.
  void ReleaseExecution(RuntimeEffects& effects) override;
  // Blocked, its wait is told it stops listening; runnable, it leaves its
  // queue.
  void StopFromOutside() override;
  // Stopped runnable, or owed a departure, it is queued; stopped blocked, its
  // wait is asked afresh (LRM 9.7).
  void StartAgain(RuntimeEffects& effects, bool departure_due) override;
  void TakeOffWhatRunsIt() noexcept override;
  // An imported task's call is the foreign call that may stop, and only a body
  // that can stop makes one.
  [[nodiscard]] auto HasLiveForeignCall() const -> bool override;
  // Nothing of a pass outlives it, so only an evaluation holds any.
  [[nodiscard]] auto HeldState() const -> const RunningState* override;
  [[nodiscard]] auto Activity() const -> ProcessExecutionState override;

 private:
  // How it takes part in execution, the one authoritative state of it. Its
  // wait, its queue place and its being in force agree with it: only a blocked
  // one is woken, only a runnable one sits in a queue, only an executing one is
  // what runs. Stopped from outside, it keeps which of the first two it was,
  // since starting it again restores that (LRM 9.7).
  enum class Disposition : std::uint8_t {
    kBlocked,
    kRunnable,
    kExecuting,
    kSuspendedBlocked,
    kSuspendedRunnable,
    kTerminal,
  };

  // Its process, as far as the language has asked for it: not yet, the
  // reaction holding the generator it was seeded with; made, the process
  // holding it from then on; or ended with the reaction, after which nothing
  // asks.
  struct NotAskedFor {
    DrawRng seeded;
  };
  struct Made {
    RuntimeProcess* process;
  };
  struct Ended {};

  // What a reach that did not wake it, made while it stood as `disposition`,
  // calls for at its next stop: while it executes, the change may have followed
  // its reading, whoever made it (LRM 4.9.1); queued or stopped from outside,
  // it came before the evaluation that reads it. Blocked, it waits there and
  // its wait measures the reach as it comes, and ended, it stops nowhere
  // again, so neither calls for anything.
  [[nodiscard]] static constexpr auto ReachedWhile(Disposition disposition)
      -> ReachSinceWaitBegan {
    switch (disposition) {
      case Disposition::kExecuting:
        return ReachSinceWaitBegan::kWhileExecuting;
      case Disposition::kRunnable:
      case Disposition::kSuspendedBlocked:
      case Disposition::kSuspendedRunnable:
        return ReachSinceWaitBegan::kWhileNotExecuting;
      case Disposition::kBlocked:
      case Disposition::kTerminal:
        return ReachSinceWaitBegan::kNone;
    }
    std::unreachable();
  }

  // Made runnable and placed as its context places what is woken: an event on
  // its wait, a change made while it executed calling for another evaluation,
  // or being started again (LRM 4.9.1, 9.7).
  void Wake(RuntimeEffects& effects);

  // Keeps whether an evaluation is a call of its pass and nothing else: its
  // setup has run, no process keeps deferred reports for it or has to be held
  // through the evaluation, and its updates are told as each lands rather than
  // once an interval ends. Asked again wherever one of those changes.
  void KeepWhetherPassAlone();

  // Calls the setup where it has not run, and then the first pass where the
  // loop runs before it stops; a pass alone otherwise. Answers whether the
  // body returned -- it runs once, or returned before its loop -- or what left
  // it.
  auto Evaluate() -> std::expected<bool, Unwound>;

  // Stops at its wait once its evaluation is over, as its body's loop stops
  // at the head: blocked there, or queued again where its wait says a change
  // made while it executed calls for another evaluation (LRM 4.9.1).
  void StopAtItsWait(RuntimeEffects& effects);

  // Stopped from outside as it stands now, blocked or runnable, keeping which.
  void StopAsItStands();

  // Stops at its wait again once started again after being stopped from
  // outside, which asks its construct afresh (LRM 9.7).
  void StopAgainAtItsWait(RuntimeEffects& effects);

  // Carries on as its wait placed it: at once, queued to run again, or
  // blocked until an occurrence wakes it.
  void CarryOnAsPlaced(RuntimeEffects& effects, const Stopping& stopping);

  // Its body ran its last statement: its process, where made, settles that
  // way (LRM 9.7), and nothing runs it again.
  void End(RuntimeEffects& effects, bool killed);

  // Left from inside a part, as a body is left (LRM 9.6.2, 9.7): it ends there,
  // and an error that left it is reported once it has, under its procedure.
  void Land(RuntimeEffects& effects, const Unwound& unwound);

  // Ends its wait, and every membership the wait made, where its setup built
  // one.
  void EndWait() noexcept;

  // Its wait, which a reaction reaching its loop has built.
  [[nodiscard]] auto Waited() const -> Awaiter&;

  const abi::ReactionDefinition* definition_;
  // Its definition's pass, held beside the object it is called on, since every
  // evaluation but the first calls it and nothing else of the definition.
  abi::ReactionPass pass_;
  void* object_;
  void* wait_storage_;
  // The wait its setup built in that storage; none before the setup builds it,
  // or once it has ended.
  Awaiter* wait_ = nullptr;
  ExecutionContext context_;
  // The current slot's queue of the region its context wakes it into, which
  // lasts the whole run, so a wake writes there directly. None where it is
  // run at the occurrence instead.
  RegionQueue* woken_into_;
  std::variant<NotAskedFor, Made, Ended> process_;
  // What is in force while it executes. An evaluation leaves it as it found it
  // -- every target entered is left, every foreign call returns, an
  // evaluation of a waited expression ends before the part does -- so one
  // serves every evaluation, and is in force only while one goes on.
  RunningState running_;
  // Its process where an evaluation made it, held to the evaluation's end as
  // one made before is, since the evaluation's own ending may drop every other
  // hold on it.
  std::shared_ptr<RuntimeProcess> made_in_run_;
  std::uint32_t rank_ = 0;
  std::uint32_t order_node_ = 0;
  // Queued to start, as every static process is (LRM Annex P).
  Disposition disposition_ = Disposition::kRunnable;
  bool set_up_ = false;
  // Fixed once the setup has built the wait. Whether resuming from it is a
  // report flush point (LRM 12.4.2.1, 16.4.2).
  bool resumes_at_flush_point_ = false;
  // How it stood the last time an occurrence reached its wait while it was not
  // blocked there, since the wait began; none where nothing has. It is told
  // directly, so the wait never is, and noting how it stood is all such a
  // reach does; the wait is handed what the note calls for as it next stops.
  // Within one wait it executes, if at all, last before it stops, so the last
  // reach says the most. Nothing has measured a baseline before the first
  // stop, which is as though something had reached it while it was queued.
  std::optional<Disposition> last_reached_while_ = Disposition::kRunnable;
};

// The running reaction's setup built its wait at `wait`, in the storage the run
// keeps for it.
void ReactionWaitBuilt(void* wait);

// Every reaction of the run and the storage of each one's wait, each in
// storage that never moves, made a page at a time so that a design of millions
// of them makes no allocation for each. They live for the run, as static
// processes do.
class ReactionTable {
 public:
  ReactionTable() = default;
  ReactionTable(const ReactionTable&) = delete;
  auto operator=(const ReactionTable&) -> ReactionTable& = delete;
  ReactionTable(ReactionTable&&) = delete;
  auto operator=(ReactionTable&&) -> ReactionTable& = delete;
  ~ReactionTable();

  auto Add(
      const abi::ReactionDefinition& definition, void* object,
      const ExecutionContext& context, DrawRng generator,
      RegionQueue* woken_into) -> Reaction&;

 private:
  static constexpr std::size_t kPerPage = 256;
  using Page = std::array<std::optional<Reaction>, kPerPage>;
  // The bytes a page of waits' storage holds, and the alignment it starts at,
  // which no awaiter's exceeds.
  static constexpr std::size_t kWaitPageBytes = 16384;
  static constexpr std::size_t kWaitPageAlignment = 16;

  // `size` bytes at a multiple of `alignment` for a wait, from the last page
  // where they fit there.
  auto WaitStorage(std::size_t size, std::size_t alignment) -> void*;

  std::vector<void*> wait_pages_;
  // How many bytes of the last page of waits' storage are taken.
  std::size_t wait_page_used_ = 0;
  std::vector<std::unique_ptr<Page>> pages_;
  // How many reactions the last page holds.
  std::size_t used_ = 0;
};

}  // namespace lyra::runtime
