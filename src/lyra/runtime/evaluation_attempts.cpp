#include "lyra/runtime/evaluation_attempts.hpp"

#include <cstddef>
#include <cstdint>
#include <new>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/runtime/assertion_control.hpp"
#include "lyra/runtime/attempt_evaluation.hpp"
#include "lyra/runtime/closure.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/support/assertion_control.hpp"
#include "lyra/support/property_answer.hpp"
#include "lyra/support/property_program.hpp"
#include "lyra/support/region.hpp"

namespace lyra::runtime {

namespace {

// The statement an attempt's answer selects, as the event its closure
// starts it at.
auto SelectedBy(bool holds) -> support::AttemptEvent {
  return holds ? support::AttemptEvent::kSucceeded
               : support::AttemptEvent::kFailed;
}

// What the evaluation of one attempt asks, answered by the attempt's closure,
// or for a condition every attempt reads alike, by what the attempts kept of
// it at this moment. The closure takes every number as a machine word.
class AttemptHost final : public PropertyHost {
 public:
  AttemptHost(EvaluationAttempt& attempt, EvaluationAttempts& attempts)
      : attempt_(&attempt), attempts_(&attempts) {
  }

  auto Holds(support::ConditionId condition, ContextId context)
      -> bool override {
    return attempts_->ConditionHolds(*attempt_, condition, context);
  }
  void Act(
      support::ActionId action, ContextId context, ContextId other) override {
    attempt_->Call(
        support::AttemptEvent::kAction, action.value, context.value,
        other.value);
  }
  void StartContext(ContextId context) override {
    attempt_->Call(support::AttemptEvent::kContextStart, 0, context.value);
  }
  void CopyContext(ContextId from, ContextId to) override {
    attempt_->Call(
        support::AttemptEvent::kContextCopy, 0, to.value, from.value);
  }
  auto SameContext(support::LiveLocalsId live, ContextId lhs, ContextId rhs)
      -> bool override {
    return attempt_->Call(
               support::AttemptEvent::kContextSame, live.value, lhs.value,
               rhs.value) != 0;
  }

 private:
  EvaluationAttempt* attempt_;
  EvaluationAttempts* attempts_;
};

}  // namespace

EvaluationAttempt::EvaluationAttempt(
    Closure closure, const PreparedProperty& property, std::uint64_t allowed)
    : closure_(std::move(closure)), evaluation_(property), allowed_(allowed) {
}

auto EvaluationAttempt::Call(
    support::AttemptEvent event, std::uint64_t asked, std::uint64_t context,
    std::uint64_t other) -> std::uint64_t {
  return closure_(static_cast<std::uint64_t>(event), asked, context, other);
}

void EvaluationAttempt::Tick(EvaluationAttempts& attempts) {
  AttemptHost host(*this, attempts);
  evaluation_.Tick(host);
}

void EvaluationAttempt::TestAborts(EvaluationAttempts& attempts) {
  AttemptHost host(*this, attempts);
  evaluation_.TestAborts(host);
}

auto EvaluationAttempt::Settled() const -> bool {
  return support::IsSettled(evaluation_.Outcome().answer);
}

auto EvaluationAttempt::Holds() const -> bool {
  return support::HoldsAsItStands(evaluation_.Outcome().answer);
}

auto EvaluationAttempt::ActionRuns() const -> bool {
  // A success runs the pass statement where passing that way was allowed,
  // vacuously or not (LRM 16.14.8), and a failure the fail statement where
  // failing was.
  return AnswerIsAmong(allowed_);
}

auto EvaluationAttempt::AnswerIsAmong(std::uint64_t outcomes) const -> bool {
  if (!Holds()) {
    return (outcomes & support::kAssertionFails) != 0;
  }
  return (outcomes & (evaluation_.Outcome().nonvacuous
                          ? support::kAssertionPassesNonvacuously
                          : support::kAssertionPassesVacuously)) != 0;
}

void EvaluationAttempts::Activate(std::span<const std::int64_t> program) {
  property_ = Prepare(support::DecodePropertyProgram(program));
}

void EvaluationAttempts::Install(
    RuntimeEffects& effects, std::span<const std::int64_t> program,
    AssertionControl* control, std::uint64_t outcomes_with_statement) {
  Activate(program);
  aborting_.Bind([this] {
    const NoThreadContext taken = *std::exchange(aborts_run_in_, std::nullopt);
    taken.Enter();
    TestAborts();
  });
  state_ = Installed{
      .effects = &effects,
      .control = control,
      .outcomes_with_statement = outcomes_with_statement};
  control->Watch(*this);
  effects.RegisterConcurrentAssertion(*this);
}

void EvaluationAttempts::Hold(
    std::span<const std::int64_t> program, const AssertionControl* control) {
  Activate(program);
  state_ = Held{
      .answer = support::AttemptAnswer::kPending,
      .action_runs = false,
      .control = control};
}

auto EvaluationAttempts::Allocate(std::size_t size, std::size_t alignment) const
    -> void* {
  RequireInstalled();
  // A closure's storage is given back by whatever ends its box, which
  // frees it as storage of the default alignment.
  if (alignment > __STDCPP_DEFAULT_NEW_ALIGNMENT__) {
    throw InternalError(
        "EvaluationAttempts::Allocate: an attempt's closure asks more "
        "alignment than the storage it is given back as has");
  }
  return ::operator new(size);
}

void EvaluationAttempts::Commit(void* made) {
  Mature(EvaluationAttempt::Closure(static_cast<ClosureValue*>(made)));
}

void EvaluationAttempts::Mature(EvaluationAttempt::Closure closure) {
  RequireInstalled();
  if (ticked_at_ != current_runtime().Now()) {
    matured_.push_back(std::move(closure));
    return;
  }
  // This time step's tick has come, so the attempt begins at it, evaluated
  // over the same sampled values every other attempt was.
  const std::size_t first = attempts_.size();
  Open(std::move(closure));
  Evaluate(first);
}

void EvaluationAttempts::Open(EvaluationAttempt::Closure closure) {
  // LRM 20.11: with checking off no attempt begins; the attempt keeps what its
  // control allowed as it began.
  const std::uint64_t allowed = Control().Allowed();
  if ((allowed & support::kAssertionChecks) == 0) {
    return;
  }
  attempts_.emplace_back(std::move(closure), property_, allowed);
}

void EvaluationAttempts::Tick() {
  RequireInstalled();
  ticked_at_ = current_runtime().Now();
  ForgetSharedConditions();
  std::vector<EvaluationAttempt::Closure> matured = std::move(matured_);
  matured_.clear();
  for (EvaluationAttempt::Closure& closure : matured) {
    Open(std::move(closure));
  }
  Evaluate(0);
}

void EvaluationAttempts::Evaluate(std::size_t first) {
  // The attempts still in flight are moved down over those that left, so a
  // tick allocates nothing.
  std::size_t kept = first;
  for (std::size_t index = first; index < attempts_.size(); ++index) {
    EvaluationAttempt& attempt = attempts_[index];
    if (attempt.Call(support::AttemptEvent::kDisableTest) != 0) {
      ConcludeDisabled();
      continue;
    }
    attempt.Tick(*this);
    if (attempt.Settled()) {
      Conclude(std::move(attempt));
      continue;
    }
    if (kept != index) attempts_[kept] = std::move(attempt);
    ++kept;
  }
  attempts_.erase(
      attempts_.begin() + static_cast<std::ptrdiff_t>(kept), attempts_.end());
}

void EvaluationAttempts::AbortConditionChanged() {
  const auto* installed = std::get_if<Installed>(&state_);
  if (installed == nullptr) {
    throw InternalError(
        "EvaluationAttempts::AbortConditionChanged: only an installed "
        "assertion's watcher reports a change of an abort condition");
  }
  if (aborts_run_in_.has_value()) return;
  Runtime& run = AsRuntime(current_runtime());
  if (!run.CanSchedule(run.Now() + 1, support::Region::kPreActive)) return;
  // The conditions are read on no thread, as a tick reads them (LRM 16.5).
  aborts_run_in_ = TakeNoThreadContext(*installed->effects);
  run.ScheduleAtNextSlot(aborting_);
}

void EvaluationAttempts::TestAborts() {
  RequireInstalled();
  ForgetSharedConditions();
  std::size_t kept = 0;
  for (std::size_t index = 0; index < attempts_.size(); ++index) {
    EvaluationAttempt& attempt = attempts_[index];
    attempt.TestAborts(*this);
    if (attempt.Settled()) {
      Conclude(std::move(attempt));
      continue;
    }
    if (kept != index) attempts_[kept] = std::move(attempt);
    ++kept;
  }
  attempts_.erase(
      attempts_.begin() + static_cast<std::ptrdiff_t>(kept), attempts_.end());
}

auto EvaluationAttempts::ConditionHolds(
    EvaluationAttempt& attempt, support::ConditionId condition,
    ContextId context) -> bool {
  if (!property_.program.shared_conditions.at(condition.value)) {
    return attempt.Call(
               support::AttemptEvent::kCondition, condition.value,
               context.value) != 0;
  }
  std::optional<bool>& answer = shared_answers_.at(condition.value);
  if (!answer.has_value()) {
    answer =
        attempt.Call(support::AttemptEvent::kCondition, condition.value) != 0;
  }
  return *answer;
}

void EvaluationAttempts::ForgetSharedConditions() {
  shared_answers_.assign(
      property_.program.shared_conditions.size(), std::nullopt);
}

void EvaluationAttempts::Conclude(EvaluationAttempt attempt) {
  const bool holds = attempt.Holds();
  const bool runs = attempt.ActionRuns();
  std::visit(
      Overloaded{
          [&](const Installed& installed) {
            if (!runs ||
                !attempt.AnswerIsAmong(installed.outcomes_with_statement)) {
              return;
            }
            const support::AttemptEvent event = SelectedBy(holds);
            // LRM 16.14.1: the statement runs in the Reactive region, as an
            // execution of no lineage drawing from what the tick deciding it
            // hands over.
            installed.effects->Submit(
                installed.effects->Now(), support::Region::kReactive,
                [answered = std::move(attempt), event,
                 taken = TakeNoThreadContext(*installed.effects)]() mutable {
                  taken.Enter();
                  answered.Call(event);
                });
          },
          [&](Held& held) {
            held.answer = holds ? support::AttemptAnswer::kHolds
                                : support::AttemptAnswer::kFails;
            held.action_runs = runs;
          },
          [](const Uninstalled&) {
            throw InternalError(
                "EvaluationAttempts::Conclude: an attempt settled before the "
                "design activated its storage");
          }},
      state_);
}

void EvaluationAttempts::TestDisable() {
  RequireInstalled();
  std::erase_if(attempts_, [this](EvaluationAttempt& attempt) {
    if (attempt.Call(support::AttemptEvent::kDisableTest) == 0) {
      return false;
    }
    ConcludeDisabled();
    return true;
  });
}

void EvaluationAttempts::ConcludeDisabled() {
  // A held attempt that is disabled answers nothing, so its process is never
  // woken (LRM 16.12, 16.17).
  if (auto* held = std::get_if<Held>(&state_)) {
    held->answer = support::AttemptAnswer::kDisabled;
  }
}

void EvaluationAttempts::Discard() {
  attempts_.clear();
}

auto EvaluationAttempts::Answer() const -> std::uint64_t {
  RequireInstalled();
  const auto* held = std::get_if<Held>(&state_);
  if (held == nullptr) {
    throw InternalError(
        "EvaluationAttempts::Answer: an installed assertion starts the "
        "statements its answers select, and has no answer to read");
  }
  return static_cast<std::uint64_t>(held->answer);
}

auto EvaluationAttempts::ActionRuns() const -> bool {
  RequireInstalled();
  const auto* held = std::get_if<Held>(&state_);
  if (held == nullptr) {
    throw InternalError(
        "EvaluationAttempts::ActionRuns: an installed assertion starts the "
        "statements its answers select, and has no answer to read");
  }
  return held->action_runs;
}

void EvaluationAttempts::SettleAtEndOfRun() {
  RequireInstalled();
  if (!std::holds_alternative<Installed>(state_)) {
    throw InternalError(
        "EvaluationAttempts::SettleAtEndOfRun: a held attempt is never "
        "registered for the end of the run");
  }
  std::vector<EvaluationAttempt> attempts = std::move(attempts_);
  attempts_.clear();
  matured_.clear();
  for (EvaluationAttempt& attempt : attempts) {
    if (attempt.ActionRuns()) {
      attempt.Call(SelectedBy(attempt.Holds()));
    }
  }
}

void EvaluationAttempts::RequireInstalled() const {
  if (std::holds_alternative<Uninstalled>(state_)) {
    throw InternalError(
        "EvaluationAttempts: an assertion was reached before the design "
        "activated it, so nothing here knows the property it evaluates");
  }
}

auto EvaluationAttempts::Control() const -> const AssertionControl& {
  return *std::visit(
      Overloaded{
          [](const Installed& installed) { return installed.control; },
          [](const Held& held) { return held.control; },
          [](const Uninstalled&) -> const AssertionControl* {
            throw InternalError(
                "EvaluationAttempts: an assertion was reached before the "
                "design activated it, so no control decides what it may do");
          }},
      state_);
}

}  // namespace lyra::runtime

auto operator new(std::size_t size, lyra::runtime::EvaluationAttempts* attempts)
    -> void* {
  return attempts->Allocate(size, __STDCPP_DEFAULT_NEW_ALIGNMENT__);
}

auto operator new(
    std::size_t size, std::align_val_t alignment,
    lyra::runtime::EvaluationAttempts* attempts) -> void* {
  return attempts->Allocate(size, static_cast<std::size_t>(alignment));
}
