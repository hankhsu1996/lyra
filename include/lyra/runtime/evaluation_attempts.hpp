#pragma once

#include <cstddef>
#include <cstdint>
#include <new>
#include <optional>
#include <span>
#include <variant>
#include <vector>

#include "lyra/base/time.hpp"
#include "lyra/runtime/attempt_evaluation.hpp"
#include "lyra/runtime/closure.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/timer.hpp"
#include "lyra/support/callable_bounds.hpp"
#include "lyra/support/property_answer.hpp"
#include "lyra/support/property_program.hpp"

namespace lyra::runtime {

class AssertionControl;
class RuntimeEffects;
class EvaluationAttempts;

// One evaluation attempt of a property (LRM 16.14.1, 16.17): the closure it
// was made from, and the evaluation it carries.
//
// The closure is generated code bound to the values the attempt was made
// with -- what a procedural assertion saved where it was queued (LRM
// 16.14.6.1), and nothing for every other placement -- and it holds the
// attempt's local variable contexts, so whatever reads either is a call of it
// (`support::AttemptEvent`). The evaluation is the library's, run over the
// property's program, and asks the closure for each Boolean and assignment.
class EvaluationAttempt {
 public:
  // The closure as the library holds it, called with the event, what the event
  // asks of, the context that acts on and the second context it names.
  using Closure = OwnedClosure<support::AttemptClosureSignature>;

  // An attempt of `property` keeping `allowed`, what its control allowed as it
  // began (LRM 20.11).
  EvaluationAttempt(
      Closure closure, const PreparedProperty& property, std::uint64_t allowed);

  EvaluationAttempt(const EvaluationAttempt&) = delete;
  auto operator=(const EvaluationAttempt&) -> EvaluationAttempt& = delete;
  EvaluationAttempt(EvaluationAttempt&&) noexcept = default;
  auto operator=(EvaluationAttempt&&) noexcept -> EvaluationAttempt& = default;
  ~EvaluationAttempt() = default;

  // What the closure answers when called for `event`, asked of `asked` on
  // `context`, with `other` the second context an event names.
  auto Call(
      support::AttemptEvent event, std::uint64_t asked = 0,
      std::uint64_t context = 0, std::uint64_t other = 0) -> std::uint64_t;

  // A tick of the leading clock, read by `attempts`, which answers a
  // condition every attempt reads alike once for all of them.
  void Tick(EvaluationAttempts& attempts);

  // The time step moved since the last tick: an asynchronous abort reads its
  // condition (LRM 16.12.14).
  void TestAborts(EvaluationAttempts& attempts);

  // Whether no continuation of the trace can change the attempt's answer.
  [[nodiscard]] auto Settled() const -> bool;

  // Whether the attempt holds as its answer stands, which is what a finished
  // trace says of one still in flight (Annex F.5.3.1).
  [[nodiscard]] auto Holds() const -> bool;

  // Whether the statement the attempt's answer selects may run, as its control
  // allowed when it began and by whether a success was vacuous (LRM 20.11,
  // 16.14.8).
  [[nodiscard]] auto ActionRuns() const -> bool;

  // Whether the outcome the attempt's answer is, success vacuous or not or
  // failure, is among `outcomes`, a set of `support::kAssertion*` outcome bits.
  [[nodiscard]] auto AnswerIsAmong(std::uint64_t outcomes) const -> bool;

 private:
  Closure closure_;
  AttemptEvaluation evaluation_;
  std::uint64_t allowed_;
};

// Every attempt of one property still in flight, and those matured but not yet
// begun. A concurrent assertion begins an attempt wherever its enabling
// condition holds at a tick of its clock and each carries its own result, so
// what is held here is a list of attempts and never one merged state: two
// attempts that reach their answers at the same tick owe two actions. An
// expect statement begins one, and its process waits for that one's answer.
//
// An attempt matures where its closure is made here: where a procedural
// assertion's pending instance matures (LRM 16.14.6), at every tick of a static
// assertion's clock, which LRM 16.14.5 makes the same statement reached in an
// `always` procedure, and where an expect is reached, which begins its one
// attempt at the next tick (LRM 16.17). This storage alone knows whether the
// current time step has ticked, which decides whether the attempt begins now
// or waits for the next tick (LRM 16.14.6).
//
// The property's program is given at installation and decoded once; every
// attempt runs it. A condition that reads no local variable and no saved value
// is the same for every attempt at one tick, so it is asked of one attempt's
// closure and its answer kept for the rest of that tick.
class EvaluationAttempts {
 public:
  EvaluationAttempts() = default;

  // Non-movable for the reason every member storage is: a place resolves to
  // this address, so it has to stay put once anything has named it.
  EvaluationAttempts(const EvaluationAttempts&) = delete;
  auto operator=(const EvaluationAttempts&) -> EvaluationAttempts& = delete;
  EvaluationAttempts(EvaluationAttempts&&) = delete;
  auto operator=(EvaluationAttempts&&) -> EvaluationAttempts& = delete;
  ~EvaluationAttempts() = default;

  // Fixes the property's program, as the machine integers the design carries
  // it in, the control whose state decides whether an attempt begins and which
  // statement its outcome may run (LRM 20.11), which reaches these attempts
  // again to abort them, and `outcomes_with_statement`, the outcomes the
  // assertion has a statement for as `support::kAssertion*` bits: a pass
  // statement the source wrote, and a fail statement or the tool's own report
  // in its place (LRM 16.14.1). An outcome with none starts nothing, so no
  // Reactive region runs for it.
  //
  // Registering here is what puts the answers of attempts the run ends in the
  // middle of before the design's `final` procedures, which read what those
  // statements wrote.
  void Install(
      RuntimeEffects& effects, std::span<const std::int64_t> program,
      AssertionControl* control, std::uint64_t outcomes_with_statement);

  // Fixes the same for the one attempt of an expect statement, whose process
  // reads the answer itself (LRM 16.17): nothing runs when it settles and
  // nothing is owed when the run ends, since a process still waiting then
  // never goes on. `control` decides which arm an answer may run; nothing
  // turns an expect off or aborts it (LRM 20.11).
  void Hold(
      std::span<const std::int64_t> program, const AssertionControl* control);

  // Hands out storage for one attempt's closure, which the code making it
  // builds in place and commits.
  [[nodiscard]] auto Allocate(std::size_t size, std::size_t alignment) const
      -> void*;

  // The closure made in what `Allocate` handed out has matured.
  void Commit(void* made);

  // The attempt `closure` begins has matured: it begins at the tick of the
  // leading clock in this time step, or where that has not come, at the next
  // one (LRM 16.14.6, 16.17).
  void Mature(EvaluationAttempt::Closure closure);

  // A tick of the leading clock: every matured attempt begins where checking is
  // on now (LRM 20.11), and every attempt is evaluated at it. One whose disable
  // condition holds is discarded: a disabled attempt is neither a success nor a
  // failure and runs no statement (LRM 16.12, 16.14.1).
  void Tick();

  // What the disable condition reads changed between ticks: every attempt
  // whose condition holds is aborted, settling nothing and running no
  // statement (LRM 16.12). One matured is no attempt yet and is kept.
  void TestDisable();

  // What an asynchronous abort condition of an installed assertion reads
  // changed: its attempts read the condition as the next time step samples
  // it, before anything of that step runs (LRM 16.12.14). A held attempt's
  // wait arranges that moment itself, as it does each tick.
  void AbortConditionChanged();

  // Every attempt in flight reads its asynchronous abort conditions as this
  // time step samples them, and settles where one holds (LRM 16.12.14).
  void TestAborts();

  // Aborts every attempt in flight, a Kill (LRM 20.11). One matured is no
  // attempt yet and is kept; it begins only where checking is on when its tick
  // comes.
  void Discard();

  // What the held attempt has come to, as a `support::AttemptAnswer`.
  [[nodiscard]] auto Answer() const -> std::uint64_t;

  // Whether the arm the held attempt's answer selects may run.
  [[nodiscard]] auto ActionRuns() const -> bool;

  // The run is over, so no tick will settle what is left. An attempt's last
  // answer is what the finished trace says (Annex F.5.3.1): it succeeded where
  // that answer holds, and failed otherwise.
  void SettleAtEndOfRun();

  // Whether `condition` holds for `attempt` on `context` at this moment. One
  // every attempt reads alike is asked of the first attempt to ask it since
  // the moment began, and its answer kept for the rest.
  auto ConditionHolds(
      EvaluationAttempt& attempt, support::ConditionId condition,
      ContextId context) -> bool;

 private:
  // Where the storage stands: before the design activates it, nothing is known
  // of the property or whose control decides. Once activated, what an answered
  // attempt does depends on the placement. An installed assertion starts the
  // statement its answer selects in the Reactive region of now (LRM 16.14.1),
  // and its control reaches these attempts again to abort them; a held attempt
  // keeps its answer for the process waiting on it, and its control only
  // decides which arm may run.
  struct Uninstalled {};
  struct Installed {
    RuntimeEffects* effects;
    const AssertionControl* control;
    std::uint64_t outcomes_with_statement;
  };
  struct Held {
    support::AttemptAnswer answer;
    bool action_runs;
    const AssertionControl* control;
  };

  // What installing and holding share: the program, decoded and prepared once.
  void Activate(std::span<const std::int64_t> program);
  void RequireInstalled() const;
  // The control of an activated storage.
  [[nodiscard]] auto Control() const -> const AssertionControl&;
  void Open(EvaluationAttempt::Closure closure);
  // Evaluates the attempts from `first` on at this tick.
  void Evaluate(std::size_t first);
  // A new moment the shared conditions are read at.
  void ForgetSharedConditions();
  void Conclude(EvaluationAttempt attempt);
  void ConcludeDisabled();

  PreparedProperty property_;
  std::vector<EvaluationAttempt> attempts_;
  // The matured assertion queue (LRM 16.14.6): the closures that wait for a
  // tick.
  std::vector<EvaluationAttempt::Closure> matured_;
  // The time step the clock last ticked in.
  std::optional<SimTime> ticked_at_;
  // Each shared condition's answer at this moment, where one was asked: 0 or
  // 1, or none.
  std::vector<std::optional<bool>> shared_answers_;
  // What a change of an installed assertion's asynchronous abort condition
  // schedules, bound to the procedure installing the storage, and while it is
  // pending, what the abort test runs in, taken where the change was told.
  Timer aborting_;
  std::optional<NoThreadContext> aborts_run_in_;
  std::variant<Uninstalled, Installed, Held> state_;
};

}  // namespace lyra::runtime

// The allocation functions a placement new-expression making an attempt's
// closure in the attempts it begins finds by its argument (LRM 16.14.6).
[[nodiscard]] auto operator new(
    std::size_t size, lyra::runtime::EvaluationAttempts* attempts) -> void*;
[[nodiscard]] auto operator new(
    std::size_t size, std::align_val_t alignment,
    lyra::runtime::EvaluationAttempts* attempts) -> void*;
