#pragma once

#include <cstdint>
#include <exception>
#include <expected>
#include <list>
#include <optional>
#include <utility>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/base/function_ref.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/no_destructor.hpp"

namespace lyra::runtime {

class RuntimeEffects;
class RuntimeProcess;

// A process's being inside a disable target (LRM 9.6.2), as a node of one of
// the target's lists. The process's record of the target owns it, so it stands
// for exactly as long as the process is inside.
struct TargetMembership : IntrusiveListNode<TargetMembership> {
  RuntimeProcess* process = nullptr;
};

// The cancellation state of a procedural scope (LRM 9.6.2
// `disable`). It is a reusable cancellation token: one monotonic
// generation plus the processes currently inside the target, which are of two
// kinds. An execution that entered the target captures the current generation;
// where it regains control it compares its captured generation against the
// current one, and a mismatch means it was disabled while away. `disable`
// advances the generation and wakes every one of them that is blocked so each
// reaches that comparison. A process started inside the target is an activity
// enabled within it: nothing of it lies past the target, so there is nothing
// for it to reach, and `disable` ends it where it stands. The generation is a
// counter rather than a one-shot flag because the same target is re-entered
// under one static identity (a reentrant task, an `always`); an entry after a
// disable captures the newer generation and is unaffected, which a boolean
// could not express.
//
// This is the cancellation token of async runtimes, made reusable. There is one
// per thing that replicates the scope -- a module instance, and nothing at all
// for a class method or a package subroutine, where one serves the whole class
// or the whole program -- and it is shared by every concurrent execution inside
// the target, so it outlives any single execution and is stored as a cell of
// whatever owns it. It is not an execution scope: it owns no
// activation's lifetime, and the memberships it holds are owned by the
// processes inside it, exactly as an event's are owned by what waits on it.
// Where a runtime with a separate token factory would have two objects, this is
// one, and it is named for what a `disable` names -- the word the LRM uses.
//
// Two things a reader arriving from those runtimes will look for and not find,
// both deliberate. A cancellation reaches an execution by polling and not by a
// callback: it is reconciled where the execution regains control, because a
// simulated process cannot be made to run arbitrary code partway through a
// statement of the design; an execution the cancellation ends instead runs
// nothing of the design on its way out, so it is ended at once, as `kill` ends
// one. And there is one strength of cancellation rather
// than three -- `disable` ends its target's extent outright, and the language
// offers no partial form there would be anything to honour.
class CancellationTarget {
 public:
  // Defined in the library: whatever replicates a scope constructs and destroys
  // one, and a definition written here would be compiled again by every unit
  // that does.
  CancellationTarget();
  CancellationTarget(const CancellationTarget&) = delete;
  auto operator=(const CancellationTarget&) -> CancellationTarget& = delete;
  CancellationTarget(CancellationTarget&&) = delete;
  auto operator=(CancellationTarget&&) -> CancellationTarget& = delete;
  ~CancellationTarget();

  [[nodiscard]] auto Generation() const -> std::uint64_t {
    return generation_;
  }

  // The processes that entered it. A target is something an execution can be
  // waiting on: while blocked inside it, the execution waits for the target not
  // to be disabled, alongside whatever else it waits for. A process enrols here
  // for as long as it is inside, as a wait enrols on what it watches for as
  // long as it stands.
  [[nodiscard]] auto Entered() -> IntrusiveList<TargetMembership>& {
    return entered_;
  }

  // The processes started inside it, each enrolled from when it is made until
  // it terminates, whatever has since become of the one that started it.
  [[nodiscard]] auto StartedInside() -> IntrusiveList<TargetMembership>& {
    return started_inside_;
  }

  // LRM 9.6.2 `disable`: end the current generation, wake every execution
  // blocked inside the target that entered it, so each reconciles against the
  // new generation where it regains control and resumes past it, and end every
  // process started inside it, as `kill` ends one (LRM 9.7).
  void Invalidate(RuntimeEffects& effects);

 private:
  std::uint64_t generation_ = 0;
  IntrusiveList<TargetMembership> entered_;
  IntrusiveList<TargetMembership> started_inside_;
};

// The holder a target of static storage duration is declared as, already
// compiled in the library: the one target of a class method or a package
// subroutine is such a target, in every program that has one.
extern template union NoDestructor<CancellationTarget>;

// A disable target together with the generation it carried when something
// recorded it (LRM 9.6.2). Whatever recorded it holds only while the two still
// agree: a `disable` advances the generation, and every record taken before it
// stops holding at once, without the target keeping any set of them. Recording
// it is what makes the relation answerable by a frame that does not know which
// target it is holding, and by an effect that outlives the statement that
// created it.
struct CapturedTarget {
  CancellationTarget* target;
  std::uint64_t generation;

  [[nodiscard]] auto Holds() const -> bool {
    return target->Generation() == generation;
  }
};

// The targets a deferred report queued by a process that has entered some
// records (LRM 16.4.4). Two of them can withdraw it and no other can: the
// innermost, which is how a `disable` names one assertion, since a statement
// label is a named block (LRM 16.3); and the outermost, whose disable is the
// flush of the process's whole queue. Disabling a target between them cancels
// nothing, so nothing between them is recorded, and nor is one the process was
// started inside, which is no scope of that process. Where it entered one
// alone, that is both.
struct ReportTargets {
  CapturedTarget outermost;
  CapturedTarget innermost;

  [[nodiscard]] auto Hold() const -> bool {
    return outermost.Holds() && innermost.Holds();
  }
};

// The disable targets the frames of what is running have entered and not left,
// outermost first, each entry of a target entered again on its own (LRM 9.6.2).
// A process is found through each by a membership the target holds, so that a
// `disable` from elsewhere wakes it; a reaction's run, a process whose body is
// called to its end, and code that runs on no thread hold none, since none of
// them stops while inside one, so only what they run can disable a target they
// are inside.
class EnteredTargets {
 public:
  // `owner` is the process inside them, or null for a reaction's run, a
  // process whose body is called to its end, and code on no thread.
  explicit EnteredTargets(RuntimeProcess* owner) : owner_(owner) {
  }
  EnteredTargets(const EnteredTargets&) = delete;
  auto operator=(const EnteredTargets&) -> EnteredTargets& = delete;
  EnteredTargets(EnteredTargets&&) = delete;
  auto operator=(EnteredTargets&&) -> EnteredTargets& = delete;
  ~EnteredTargets() = default;

  // Whether every `disable` that can reach what is running tells it so: a
  // process's targets find it through a membership, and what has entered none
  // is reached by none. Anything else is found only by asking every time.
  [[nodiscard]] auto DisableTellsIt() const -> bool {
    return owner_ != nullptr || entries_.empty();
  }

  // Enter `target`: until it is left, a `disable` of it reaches what is
  // running, which resumes past it, and a check finds it among the targets
  // what is running is inside.
  void Push(CancellationTarget* target) {
    entries_.emplace_back(
        CapturedTarget{.target = target, .generation = target->Generation()},
        owner_);
  }

  // Leave `target`. Reached on every exit path out of it, including one
  // already leaving under an effect, so it never raises: raising from there
  // would end the program rather than report anything.
  void Pop(CancellationTarget* target) noexcept {
    if (!entries_.empty() && entries_.back().captured.target == target) {
      entries_.pop_back();
    }
  }

  // Visits the target of each entry.
  template <class Fn>
  void ForEach(Fn fn) const {
    for (const Entry& entered : entries_) {
      fn(entered.captured.target);
    }
  }

  // The outermost target disabled since it was entered, or null when none has
  // been. Outermost wins because leaving a target also leaves every target
  // nested within it.
  [[nodiscard]] auto OutermostInvalidated() const -> CancellationTarget* {
    for (const Entry& entered : entries_) {
      if (!entered.captured.Holds()) {
        return entered.captured.target;
      }
    }
    return nullptr;
  }

  // The targets still being executed, outermost first: every one up to the
  // first disabled since it was entered. What that disable ended is executed no
  // more, though it has not left yet.
  [[nodiscard]] auto Active() const -> std::vector<CancellationTarget*> {
    std::vector<CancellationTarget*> active;
    for (const Entry& entered : entries_) {
      if (!entered.captured.Holds()) break;
      active.push_back(entered.captured.target);
    }
    return active;
  }

  // The targets a deferred report queued now records, none where none is
  // entered.
  [[nodiscard]] auto ForReport() const -> std::optional<ReportTargets> {
    if (entries_.empty()) return std::nullopt;
    return ReportTargets{
        .outermost = entries_.front().captured,
        .innermost = entries_.back().captured};
  }

 private:
  // One target, the generation it captured, and for a process the membership
  // that stands on the target for as long as this record does.
  struct Entry {
    Entry(CapturedTarget captured, RuntimeProcess* owner) : captured(captured) {
      if (owner == nullptr) {
        return;
      }
      membership.process = owner;
      captured.target->Entered().PushBack(membership);
    }

    CapturedTarget captured;
    TargetMembership membership;
  };

  RuntimeProcess* owner_;
  // Each on its own because a target's list points at the membership it
  // holds.
  std::list<Entry> entries_;
};

// The control effect that leaves an execution. It is transport, not a report:
// the execution it leaves is not in error. It travels outward until a region
// naming its target consumes it and continues past that target; a called task
// merely passes it on. An effect no region can claim runs out the whole body,
// and the activation settles as cancelled -- reported as KILLED (LRM 9.7).
//
// `target` says which region may claim it. A `disable` names the target it
// disabled (LRM 9.6.2). A `kill`, a `disable` of a target the execution was
// started within, a task that ends the run, and a run-time error a landing has
// received name nothing: no region can match `nullptr`, so the effect is
// unclaimable by construction and the activation is the only thing it can end.
// One type covers every form because they differ only in whether anyone is
// allowed to catch them.
//
// It deliberately does not derive from `std::exception`: an effect that escapes
// its owner is a compiler defect, and staying outside that hierarchy keeps it
// from being absorbed by a boundary meant for user-facing errors.
struct ControlEffect {
  CancellationTarget* target;
};

// Raises the unclaimable form: the execution ends here and now, with no region
// able to intercept it (`kill`, LRM 9.7; a `disable` of a target the execution
// was started within, LRM 9.6.2; a task that ends the run, LRM 20.2). Call only
// after the termination has been recorded.
[[noreturn]] void RaiseUnclaimableEffect();

// Raises again the departure a handler received and declines, so a handler
// further out tests the target it names (LRM 9.6.2). What is raised is the
// departure as received, which for a run-time error is the one it became.
[[noreturn]] void RaiseDeclinedDeparture(ControlEffect effect);

// What came out of a body that did not return: a control effect, or a run-time
// error. A body left by unwinding delivers the two identically, so one shape
// carries either.
//
// Its special members are the library's: a unit whose frames settle an outcome
// copies and destroys one, and a definition written here would be compiled
// again by each such unit.
struct Unwound {
  Unwound(bool control_effect, std::exception_ptr raised);
  Unwound(const Unwound&);
  auto operator=(const Unwound&) -> Unwound&;
  Unwound(Unwound&&) noexcept;
  auto operator=(Unwound&&) noexcept -> Unwound&;
  ~Unwound();

  // False for a run-time error. A frame that is not the landing carries either
  // outward unchanged; only a landing acts on which it was.
  bool control_effect;
  std::exception_ptr raised;
};

// Answers which of the two just unwound. It has to be asked rather than looked
// at: while an exception is being handled its type is knowable only by raising
// it again into a handler, and once it is put away as an `exception_ptr` even
// that is gone. Asking here keeps the effect's type named in the one place that
// raises it, so nowhere else has to name it to know what it was looking at.
//
// Call only while an exception is being handled -- for an activation, the one
// place it settles without having returned.
[[nodiscard]] auto ClassifyUnwind() -> Unwound;

// Calls `part`, a part of a body that runs to its end each time it is
// triggered, as a body is run: what the part answers, or, where it was left by
// unwinding, what left it, received there as a frame's promise receives what
// leaves the body it drives.
[[nodiscard]] auto CatchUnwind(
    abi::ReactionSetup part, void* receiver, void* reaction)
    -> std::expected<bool, Unwound>;
[[nodiscard]] auto CatchUnwind(abi::ReactionPass part, void* receiver)
    -> std::expected<void, Unwound>;

// Runs `run`, a stretch of the engine's own that calls many parts, answering
// what left it where one of them was left by unwinding. The handler stands
// once around the whole stretch, so each part it calls is a plain call; the
// stretch keeps whatever says which part was left, and is entered again to go
// on past it.
[[nodiscard]] auto CatchUnwind(base::FunctionRef<void()> run)
    -> std::expected<void, Unwound>;

// Unwinds on with what `unwound` carries, for a handler that caught what it
// does not own.
[[noreturn]] void ResumeUnwind(const Unwound& unwound);

// Makes a raised error the ending it is (LRM 20.10): reports it, ends the run,
// and records that what is running ended it. A design's error is the fatal
// report and the run ends as `$fatal` ends it; a limit of the tool, or a
// failure of it, ends the run without the design's final procedures. What
// remains is the departure, which the caller states the way its own frame
// leaves.
void SettleRaised(RuntimeEffects& effects, const std::exception_ptr& raised);

// What a handler received, as the control effect it now carries. A handler
// receives whatever unwinds into it: a control effect is carried as it is, and
// a run-time error is settled here and carried on as the departure no region
// may claim, so it is reported once, by the first handler it reaches, and
// every cleanup it passes after that runs as for any departure. Anything else
// -- the release of a suspended stack, which passes every frame running what
// each owes -- is raised again from here, unchanged, so a handler names no
// raised type.
//
// Call only while an exception is being handled, as above.
[[nodiscard]] auto ReceiveDeparture() -> ControlEffect;

// Runs `stretch`, a stretch of the design's code that is settled where it ends
// rather than by an activation running it, as its own landing, which settles it
// the way an activation's landing settles a body: a departure no region claimed
// ends it there, and a run-time error that left it is settled, and either way
// the caller carries on. A claimable departure never arrives here: it names a
// region the departing execution is inside, and that region claims it first.
template <typename Stretch>
void RunAsLanding(RuntimeEffects& effects, Stretch&& stretch) {
  try {
    std::forward<Stretch>(stretch)();
  } catch (const ControlEffect& effect) {
    if (effect.target != nullptr) {
      throw InternalError(
          "RunAsLanding: a departure a region owns left every region");
    }
  } catch (const std::exception&) {
    SettleRaised(effects, std::current_exception());
  }
}

// The two ends of what is running being inside a target (LRM 9.6.2). Entering
// captures the target's current generation and records what is running as
// inside it, so a `disable` of the target reaches it, which then resumes past
// it, and a check finds the target among the ones it is inside; leaving
// withdraws that. The two bracket the target's extent, and the extent's ways
// out are the caller's to enumerate.
void EnterCancellationTarget(
    RuntimeEffects& effects, CancellationTarget* target);
void LeaveCancellationTarget(
    RuntimeEffects& effects, CancellationTarget* target);

// LRM 9.6.2, 9.7, 20.2: raises the departure owed to what is running, if one
// is. Reached where an execution can next run a user statement -- a leaf wait
// resuming, a foreign call returning (LRM 35.9), and the `disable` statement
// itself -- so no execution runs a statement it has been told not to. The
// outermost invalidated target wins, because leaving it also leaves
// everything nested in it; a termination, and the run's end, name no target,
// because nothing may continue past either.
void TakeDepartureIfDue(RuntimeEffects& effects);

// LRM 9.6.2, 9.7: whether a departure is owed to what is running -- it is
// disabled, or it ended the run (LRM 20.2). Where nothing runs, none is owed.
[[nodiscard]] auto RunningDepartureIsDue(RuntimeEffects& effects) -> bool;

// LRM 35.9: whether what is running is disabled -- a target it is inside was
// disabled, or its process was terminated (`disable fork`, `kill`, `$exit`),
// which LRM 9.7 counts with a disable -- so a foreign frame beneath it is in
// the disabled state and is held to the protocol. Ending the run is not among
// these: the run does not go on past it, so nothing asks the foreign side to
// cooperate. Where nothing runs, nothing is disabled.
[[nodiscard]] auto RunningIsDisabled(RuntimeEffects& effects) -> bool;

// Records that what is running ended the run, so it leaves at the next point
// that asks and nothing of the design runs in it again (LRM 20.2). Where
// nothing runs, there is nothing to record.
void RecordRunningEndedTheRun(RuntimeEffects& effects);

// Whether a region of `target` lands the effect it is holding (LRM 9.6.2),
// asked once the region has left its own extent: true when the effect names
// `target` and the execution then owes no further departure, so execution
// resumes past the region. A departure still owed -- the execution is inside
// the same target further out, as a reentrant task's earlier activation is, or
// its own termination is due -- means the region is not where the `disable`
// lands, and it raises the effect again for the one that is (LRM 9.6.2: every
// activation of a disabled task is disabled). The region acts on the answer
// itself.
auto RegionLandsEffect(
    RuntimeEffects& effects, const ControlEffect& effect,
    CancellationTarget* target) -> bool;

// LRM 9.6.2 `disable`: invalidate the target, which wakes or ends each
// execution inside it, then raise the effect in the disabling execution itself
// when it is inside the target too -- which is what makes a self-disable leave
// immediately rather than at some later boundary.
void Disable(RuntimeEffects& effects, CancellationTarget* target);

}  // namespace lyra::runtime
