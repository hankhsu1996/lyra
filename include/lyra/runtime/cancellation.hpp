#pragma once

#include <cstdint>
#include <exception>
#include <expected>
#include <optional>
#include <utility>

#include "lyra/abi/records.hpp"
#include "lyra/base/function_ref.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/runtime/intrusive_list.hpp"
#include "lyra/runtime/no_destructor.hpp"

namespace lyra::runtime {

struct CancellableActivation;
class CancellableBody;
class Runner;
class RuntimeEffects;
class RuntimeProcess;

// A process's having been started inside a disable target (LRM 9.6.2), as a
// node of the target's list. The process's record of the target owns it, so it
// stands from when the process is made until it terminates.
struct TargetMembership : IntrusiveListNode<TargetMembership> {
  RuntimeProcess* process = nullptr;
};

// A procedural scope a `disable` can name (LRM 9.6.2): a named block, a named
// fork or a task. There is one per thing that replicates the scope -- a module
// instance, and nothing at all for a class method or a package subroutine,
// where one serves the whole class or the whole program -- and it is shared by
// every execution of the scope, so it outlives any of them and is a cell of
// whatever owns it.
//
// It says where the scope is written: the body holding it and the scope around
// it there. Who stands inside it is for the body's activations to answer, each
// of which knows where it is, so entering a scope tells the scope nothing.
//
// Its generation advances with each `disable`, so something that recorded it
// and outlives the statement that did learns of every disable since. It is a
// counter rather than a flag because the scope is entered again under the one
// identity, and a disable leaves a later entry unaffected.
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

  // Where the scope is written: in `body`, directly inside `outer`, which is
  // null where no such scope is around it in the code one activation runs. A
  // statement run as an activation of its own, as a branch of a fork is, is
  // inside no scope around it. `outermost_of_process` is whether it is the
  // outermost scope of the process executing it, which one inside an unnamed
  // scope is not though `outer` is null, and nor is one of a subroutine.
  void Place(
      CancellableBody* body, CancellationTarget* outer,
      bool outermost_of_process) noexcept;

  [[nodiscard]] auto Generation() const -> std::uint64_t {
    return generation_;
  }
  [[nodiscard]] auto Body() const -> CancellableBody* {
    return body_;
  }
  [[nodiscard]] auto Outer() const -> CancellationTarget* {
    return outer_;
  }
  [[nodiscard]] auto IsOutermostOfProcess() const -> bool {
    return outermost_of_process_;
  }

  // Whether it is `around` or is written inside it, however deep.
  [[nodiscard]] auto IsWithin(const CancellationTarget& around) const -> bool;

  // The processes started inside it, each enrolled from when it is made until
  // it terminates, whatever has since become of the one that started it.
  [[nodiscard]] auto StartedInside() -> IntrusiveList<TargetMembership>& {
    return started_inside_;
  }

  // LRM 9.6.2 `disable`: has every activation standing inside it leave it, a
  // blocked one woken so that it does.
  void HaveActivationsLeave(RuntimeEffects& effects);

  // Ends what else a `disable` of it ends: every process started inside it, as
  // `kill` ends one (LRM 9.7), and whatever recorded its generation.
  void EndWhatItStarted(RuntimeEffects& effects);

 private:
  std::uint64_t generation_ = 0;
  CancellableBody* body_ = nullptr;
  CancellationTarget* outer_ = nullptr;
  bool outermost_of_process_ = false;
  IntrusiveList<TargetMembership> started_inside_;
};

// The holder a target of static storage duration is declared as, already
// compiled in the library: the one target of a class method or a package
// subroutine is such a target, in every program that has one.
extern template union NoDestructor<CancellationTarget>;

// One activation of a body that holds disable targets, as far as a `disable`
// has to find it and move it: the frame registration a structured exception
// handler links once per function, whose state the function's code then sets by
// plain stores. `position` is that state, a variable of the activation's own
// naming the innermost target it stands inside, none outside every one, which
// the body's code assigns as it enters and leaves each; it lies outside this
// because the body names it as any variable of its own.
//
// An activation leaves one target at a time, so `leaving` with the activation
// is the whole of a departure to a target.
struct CancellableActivation : IntrusiveListNode<CancellableActivation> {
  CancellableActivation();
  CancellableActivation(const CancellableActivation&) = delete;
  auto operator=(const CancellableActivation&)
      -> CancellableActivation& = delete;
  CancellableActivation(CancellableActivation&&) = delete;
  auto operator=(CancellableActivation&&) -> CancellableActivation& = delete;
  ~CancellableActivation();

  // Makes it an activation of `body`, whose position is `at`.
  void Enroll(CancellableBody* body, CancellationTarget** at) noexcept;

  CancellationTarget** position = nullptr;
  // The outermost target disabled that it stands inside and has yet to leave;
  // none where it is to leave none.
  CancellationTarget* leaving = nullptr;
  // The activation the execution was in when it called this one, none for the
  // first.
  CancellableActivation* caller = nullptr;
  // What executes it; none before its process is registered and once that has
  // ended, when it stands inside nothing whatever its position still says.
  Runner* execution = nullptr;
};

// The activations of one body: a static process's, which stands from when its
// instance is built, and each call or start of anything else, for as long as
// that lasts. There is one per body holding a disable target, beside its
// targets, and it is how a `disable` finds who may stand inside one without
// asking anything that runs other code.
class CancellableBody {
 public:
  CancellableBody();
  CancellableBody(const CancellableBody&) = delete;
  auto operator=(const CancellableBody&) -> CancellableBody& = delete;
  CancellableBody(CancellableBody&&) = delete;
  auto operator=(CancellableBody&&) -> CancellableBody& = delete;
  ~CancellableBody();

  [[nodiscard]] auto Activations() -> IntrusiveList<CancellableActivation>& {
    return activations_;
  }

 private:
  IntrusiveList<CancellableActivation> activations_;
};

extern template union NoDestructor<CancellableBody>;

// The activation of a static process's body the instance `object` keeps, where
// the process, compiled as `definition`, has one.
[[nodiscard]] auto ActivationIn(
    const abi::ProcessDefinition& definition, void* object)
    -> CancellableActivation*;

// The activation a call of a body is, for the extent of the call: the
// execution making the call is in it until it returns, however it does. A
// branch of a fork and an action run as an execution of its own are calls in
// this sense, the first their execution makes.
class CancellableCall : public CancellableActivation {
 public:
  CancellableCall(CancellableBody* body, CancellationTarget** at);
  CancellableCall(const CancellableCall&) = delete;
  auto operator=(const CancellableCall&) -> CancellableCall& = delete;
  CancellableCall(CancellableCall&&) = delete;
  auto operator=(CancellableCall&&) -> CancellableCall& = delete;
  ~CancellableCall();
};

// A disable target together with the generation it carried when something
// recorded it (LRM 9.6.2). Whatever recorded it holds only while the two still
// agree: a `disable` advances the generation, and every record taken before it
// stops holding at once, without the target keeping any set of them.
struct CapturedTarget {
  const CancellationTarget* target;
  std::uint64_t generation;

  [[nodiscard]] auto Holds() const -> bool {
    return target->Generation() == generation;
  }
};

// The targets whose disable withdraws a pending report of an assertion (LRM
// 16.4.4, 16.14.6.4), each absent where the source gives it no name: the
// assertion's label, which is how a `disable` names one assertion, and the
// outermost scope of the process that queued it, whose disable is the flush of
// that process's whole queue. Disabling any other target cancels nothing, so
// none is recorded.
struct ReportTargets {
  std::optional<CapturedTarget> label;
  std::optional<CapturedTarget> outermost;

  [[nodiscard]] auto Hold() const -> bool {
    return (!label.has_value() || label->Holds()) &&
           (!outermost.has_value() || outermost->Holds());
  }
};

// The targets a report queued now by what is running records, for an assertion
// whose label is `label`, null where it has none.
[[nodiscard]] auto TargetsForReport(
    RuntimeEffects& effects, const CancellationTarget* label) -> ReportTargets;

// Visits every target `running` stands inside, innermost first: those of the
// activation it is in, then those of the one that called it, and so on out. One
// a body called from itself stands inside is visited for each activation.
void ForEachTargetAround(
    Runner& running, base::FunctionRef<void(CancellationTarget&)> visit);

// Whether an activation `running` is in has a target to leave.
[[nodiscard]] auto LeavesATarget(Runner& running) -> bool;

// The control effect that leaves an execution. It is transport, not a report:
// the execution it leaves is not in error. It travels outward until the
// activation it names consumes it at the region of the target that activation
// is leaving, and continues past that target; a called task merely passes it
// on. An effect no region can claim runs out the whole body, and the activation
// settles as cancelled -- reported as KILLED (LRM 9.7).
//
// `landing` says which activation may claim it: a `disable` names the
// outermost it reached (LRM 9.6.2). A `kill`, a `disable` of a target the
// execution was started within, a task that ends the run, and a run-time error
// a landing has received name none, so the effect is unclaimable by
// construction and the execution is the only thing it can end. One type covers
// every form because they differ only in whether anyone is allowed to catch
// them.
//
// It deliberately does not derive from `std::exception`: an effect that escapes
// its owner is a compiler defect, and staying outside that hierarchy keeps it
// from being absorbed by a boundary meant for user-facing errors.
struct ControlEffect {
  CancellableActivation* landing;
};

// Raises the unclaimable form: the execution ends here and now, with no region
// able to intercept it (`kill`, LRM 9.7; a `disable` of a target the execution
// was started within, LRM 9.6.2; a task that ends the run, LRM 20.2). Call only
// after the termination has been recorded.
[[noreturn]] void RaiseUnclaimableEffect();

// Raises again the departure a handler received and declines, so a handler
// further out asks whether it lands there (LRM 9.6.2). What is raised is the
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
// the caller carries on. A claimable departure never arrives here: it names an
// activation of the departing execution, a region of which claims it first.
template <typename Stretch>
void RunAsLanding(RuntimeEffects& effects, Stretch&& stretch) {
  try {
    std::forward<Stretch>(stretch)();
  } catch (const ControlEffect& effect) {
    if (effect.landing != nullptr) {
      throw InternalError(
          "RunAsLanding: a departure a region owns left every region");
    }
  } catch (const std::exception&) {
    SettleRaised(effects, std::current_exception());
  }
}

// LRM 9.6.2, 9.7, 20.2: raises the departure owed to what is running, if one
// is. Reached where an execution can next run a user statement -- a leaf wait
// resuming, a foreign call returning (LRM 35.9), and the `disable` statement
// itself -- so no execution runs a statement it has been told not to. A
// termination, and the run's end, name no landing, because nothing may continue
// past either; otherwise the outermost activation with a target to leave is the
// landing, because leaving that target also leaves everything called inside it.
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

// Whether the region of `target` in `activation` lands the effect it is holding
// (LRM 9.6.2), asked once the activation stands outside the target again: it
// does where the effect names `activation` and `target` is what that was to
// leave, and execution then resumes past the region. Landing is where the
// execution regains control, so a departure still owed there -- its termination
// came due on the way -- is raised from here.
auto RegionLandsEffect(
    RuntimeEffects& effects, const ControlEffect& effect,
    CancellableActivation* activation, CancellationTarget* target) -> bool;

// LRM 9.6.2 `disable`: invalidate the target, then raise the departure of the
// disabling execution itself where it stands inside the target too -- which is
// what makes a self-disable leave immediately rather than at some later
// boundary.
void Disable(RuntimeEffects& effects, CancellationTarget* target);

// The same where the statement is written inside the target, in the code
// `activation` runs: it returns where the disabling execution lands past that
// very extent, which the code around the statement then jumps past, and raises
// every other departure.
void DisableEnclosing(
    RuntimeEffects& effects, CancellationTarget* target,
    CancellableActivation* activation);

// The same where that code runs as a function call, which `activation` is: it
// ends the target for that call alone. A function never waits, so the only
// others standing inside are the calls around this one of a recursive function,
// which LRM 9.6.2 leaves undefined, and a call comes to one value whether it is
// evaluated here or as a constant (LRM 13.4.3).
void DisableInCall(
    RuntimeEffects& effects, CancellationTarget* target,
    CancellableActivation* activation);

}  // namespace lyra::runtime
