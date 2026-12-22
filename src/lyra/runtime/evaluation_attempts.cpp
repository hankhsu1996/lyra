#include "lyra/runtime/evaluation_attempts.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <memory>
#include <new>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/retain_mut.hpp"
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

// Whether the statement an answer selects may run, as the control allowed
// when the attempt began and by whether a success was vacuous (LRM 20.11,
// 16.14.8): a success runs the pass statement where passing that way was
// allowed, and a failure the fail statement where failing was.
auto SelectedStatementRuns(std::uint64_t allowed, bool holds, bool nonvacuous)
    -> bool {
  if (!holds) return (allowed & support::kAssertionFails) != 0;
  return (allowed & (nonvacuous ? support::kAssertionPassesNonvacuously
                                : support::kAssertionPassesVacuously)) != 0;
}

// What an attempt of a one-tick property comes to: whether it succeeded, and
// whether the statement its answer selects may run.
struct OneTickConclusion {
  bool holds;
  bool runs;
};

auto ConclusionOf(support::OneTickOutcome outcome, std::uint64_t allowed)
    -> OneTickConclusion {
  switch (outcome) {
    case support::OneTickOutcome::kFails:
      return {
          .holds = false, .runs = SelectedStatementRuns(allowed, false, false)};
    case support::OneTickOutcome::kHoldsVacuously:
      return {
          .holds = true, .runs = SelectedStatementRuns(allowed, true, false)};
    case support::OneTickOutcome::kHoldsNonvacuously:
      return {
          .holds = true, .runs = SelectedStatementRuns(allowed, true, true)};
  }
  std::unreachable();
}

// Every tick of every assertion tests what these fail on, so each failure is
// called rather than built where it is tested.
[[noreturn]] [[gnu::cold]] [[gnu::noinline]] void ReachedBeforeActivation() {
  throw InternalError(
      "EvaluationAttempts: an assertion was reached before the design "
      "activated it, so nothing here knows the property it evaluates or the "
      "control deciding what it may do");
}

[[noreturn]] [[gnu::cold]] [[gnu::noinline]] void BeganBeforeBinding() {
  throw InternalError(
      "EvaluationAttempts: an attempt with no evaluator of its own began "
      "before its procedure bound the assertion's");
}

[[noreturn]] [[gnu::cold]] [[gnu::noinline]] void QueuedAsAnObligation() {
  throw InternalError(
      "EvaluationAttempts: an attempt with an evaluator of its own began where "
      "every attempt is an obligation of the one its static assertion bound");
}

// What the evaluation of one attempt asks, answered by its evaluator's closure,
// or for a condition every attempt reads alike, by what the attempts kept of
// it at this moment. The closure takes every number as a machine word.
class AttemptHost final : public PropertyHost {
 public:
  AttemptHost(Evaluator& evaluator, EvaluationAttempts& attempts)
      : evaluator_(&evaluator), attempts_(&attempts) {
  }

  auto Holds(support::ConditionId condition, ContextId context)
      -> bool override {
    return attempts_->ConditionHolds(*evaluator_, condition, context);
  }
  void Act(
      support::ActionId action, ContextId context, ContextId other) override {
    evaluator_->Run(
        support::AttemptEvent::kAction, action.value, context.value,
        other.value);
  }
  void StartContext(ContextId context) override {
    evaluator_->Run(support::AttemptEvent::kContextStart, 0, context.value);
  }
  void CopyContext(ContextId from, ContextId to) override {
    evaluator_->Run(
        support::AttemptEvent::kContextCopy, 0, to.value, from.value);
  }
  auto SameContext(support::LiveLocalsId live, ContextId lhs, ContextId rhs)
      -> bool override {
    return evaluator_->Answer(
               support::AttemptEvent::kContextSame, live.value, lhs.value,
               rhs.value) != 0;
  }

 private:
  Evaluator* evaluator_;
  EvaluationAttempts* attempts_;
};

}  // namespace

// Every Boolean is one every attempt reads alike, since an obligation's
// property declares no local variable, so it is asked as one attempt's would
// be; an attempt concluded is reported as one with an evaluation is.
class EvaluationAttempts::ObligationAnswers final : public ObligationHost {
 public:
  ObligationAnswers(Evaluator& evaluator, EvaluationAttempts& attempts)
      : evaluator_(&evaluator), attempts_(&attempts) {
  }

  auto Holds(support::ConditionId condition) -> bool override {
    return attempts_->ConditionHolds(
        *evaluator_, condition, ContextId{.value = 0});
  }
  void Concluded(bool holds, bool nonvacuous, std::uint64_t allowed) override {
    attempts_->Report(
        std::nullopt, holds, SelectedStatementRuns(allowed, holds, nonvacuous));
  }

 private:
  Evaluator* evaluator_;
  EvaluationAttempts* attempts_;
};

void ClosureRecycler::EndAndRecycle::operator()(
    ClosureValue* closure) const noexcept {
  closure->End();
  recycler->Deallocate(closure);
}

ClosureRecycler::~ClosureRecycler() {
  while (free_ != nullptr) {
    FreeBlock* const block = std::exchange(free_, free_->next);
    ::operator delete(block);
  }
}

auto ClosureRecycler::Allocate(std::size_t size) -> void* {
  if (size_ == 0) size_ = size;
  if (size != size_) {
    throw InternalError(
        "ClosureRecycler::Allocate: one assertion's attempt closures are of "
        "more than one size");
  }
  if (free_ == nullptr) {
    return ::operator new(std::max(size, sizeof(FreeBlock)));
  }
  return std::exchange(free_, free_->next);
}

void ClosureRecycler::Deallocate(void* block) noexcept {
  free_ = std::construct_at(
      static_cast<FreeBlock*>(block), FreeBlock{.next = free_});
}

auto Evaluator::Answer(
    support::AttemptEvent event, std::uint64_t asked, std::uint64_t context,
    std::uint64_t other) const -> std::uint64_t {
  return detail::DefinitionAt<support::AttemptClosureSignature>(*closure).call(
      closure.get(), static_cast<std::uint64_t>(event), asked, context, other);
}

void Evaluator::Run(
    support::AttemptEvent event, std::uint64_t asked, std::uint64_t context,
    std::uint64_t other) const {
  detail::DefinitionAt<support::AttemptClosureSignature>(*closure).call(
      closure.get(), static_cast<std::uint64_t>(event), asked, context, other);
}

EvaluationAttempt::EvaluationAttempt(
    std::optional<Evaluator> own, AttemptEvaluation evaluation,
    std::uint64_t allowed)
    : own_(std::move(own)),
      evaluation_(std::move(evaluation)),
      allowed_(allowed) {
}

void EvaluationAttempt::Step(
    Evaluator& evaluator, EvaluationAttempts& attempts) {
  AttemptHost host(evaluator, attempts);
  evaluation_.Step(host, attempts.Contexts(), attempts.Clocks());
}

void EvaluationAttempt::TestAborts(
    Evaluator& evaluator, EvaluationAttempts& attempts) {
  AttemptHost host(evaluator, attempts);
  evaluation_.TestAborts(host, attempts.Contexts());
}

auto EvaluationAttempt::DueAtNextStep() const -> bool {
  return evaluation_.DueAtNextStep();
}

auto EvaluationAttempt::Settled() const -> bool {
  return support::IsSettled(evaluation_.Outcome().answer);
}

auto EvaluationAttempt::Holds() const -> bool {
  return support::HoldsAsItStands(evaluation_.Outcome().answer);
}

auto EvaluationAttempt::ActionRuns() const -> bool {
  return SelectedStatementRuns(
      allowed_, Holds(), evaluation_.Outcome().nonvacuous);
}

auto EvaluationAttempt::IntoParts() && -> Parts {
  return Parts{.own = std::move(own_), .evaluation = std::move(evaluation_)};
}

void EvaluationAttempts::Activate(
    std::span<const std::int64_t> program, LocalContexts* contexts) {
  property_ = Prepare(support::DecodePropertyProgram(program));
  shared_answers_.assign(
      property_.program.shared_conditions.size(), std::nullopt);
  contexts_ = property_.program.has_context ? ContextNumbering(*contexts)
                                            : ContextNumbering();
  clocks_ = PropertyClocks(property_.program.clock_count);
  reads_between_ticks_ =
      !HasOneClock() &&
      std::ranges::any_of(
          property_.program.properties, [](const support::PropertyNode& node) {
            const auto* abort = std::get_if<support::AbortProperty>(&node);
            return abort != nullptr && !abort->clock.has_value();
          });
  if (support::IsOneTickProperty(property_.program)) {
    carried_.emplace<OneTickChecks>();
  } else {
    carried_.emplace<InFlightEvaluations>();
  }
}

void EvaluationAttempts::Install(
    RuntimeEffects& effects, std::span<const std::int64_t> program,
    AssertionControl* control, std::uint64_t acting_outcomes,
    LocalContexts* contexts) {
  Activate(program, contexts);
  // The slot has come, and its Observed region evaluates properties: once
  // every clock ticking in that pass has.
  next_slot_.Bind([this, &effects] {
    effects.ObservedEffects()->Emplace(
        [this, &effects,
         taken = *std::exchange(next_slot_runs_in_, std::nullopt)] {
          StepAtPassEnd(effects, taken);
        });
  });
  state_ = Installed{
      .effects = &effects,
      .control = control,
      .acting_outcomes = acting_outcomes,
      .bound = std::nullopt};
  control->Watch(*this);
  effects.RegisterConcurrentAssertion(*this);
}

void EvaluationAttempts::Hold(
    std::span<const std::int64_t> program, const AssertionControl* control,
    LocalContexts* contexts) {
  Activate(program, contexts);
  state_ = Held{
      .answer = support::AttemptAnswer::kPending,
      .action_runs = false,
      .control = control};
}

auto EvaluationAttempts::Allocate(std::size_t size, std::size_t alignment)
    -> void* {
  // Every closure one statement makes is of one type, so every block is of its
  // closure's size.
  RequireInstalled();
  if (alignment > __STDCPP_DEFAULT_NEW_ALIGNMENT__) {
    throw InternalError(
        "EvaluationAttempts::Allocate: an attempt's closure asks more "
        "alignment than the storage's blocks have");
  }
  return recycler_.Allocate(size);
}

void EvaluationAttempts::Commit(void* made) {
  Mature(EvaluatorOver(static_cast<ClosureValue*>(made)));
}

void EvaluationAttempts::Bind(
    OwnedClosure<support::AttemptClosureSignature> box) {
  auto* installed = std::get_if<Installed>(&state_);
  if (installed == nullptr) {
    throw InternalError(
        "EvaluationAttempts::Bind: only an installed assertion's procedure "
        "binds the evaluator its attempts share");
  }
  installed->bound.emplace(EvaluatorOver(std::move(box).IntoRaw()));
  // Every attempt is now the bound evaluator's, so where each is one
  // obligation, the attempts are carried as that. A one-tick property is none.
  if (const std::optional<support::Obligation> each =
          support::ObligationOf(property_.program)) {
    carried_.emplace<PendingObligations>(*each);
  }
}

auto EvaluationAttempts::EvaluatorOver(ClosureValue* closure) -> Evaluator {
  return Evaluator{
      .closure = Evaluator::Closure(
          closure, ClosureRecycler::EndAndRecycle{.recycler = &recycler_}),
      .queued_in = std::nullopt};
}

auto EvaluationAttempts::BoundEvaluator() -> Evaluator* {
  auto* installed = std::get_if<Installed>(&state_);
  return installed != nullptr && installed->bound.has_value()
             ? &*installed->bound
             : nullptr;
}

void EvaluationAttempts::Mature(Evaluator own) {
  RequireInstalled();
  if (const auto* installed = std::get_if<Installed>(&state_);
      installed != nullptr && installed->acting_outcomes != 0) {
    own.queued_in = TakeNoThreadContext(*installed->effects);
  }
  // Where the end of this pass is to evaluate the property, one maturing
  // before then begins there, if the leading clock has ticked by it.
  if (step_due_ || !LeadingClockTicksNow()) {
    matured_.push_back(std::move(own));
    return;
  }
  // The leading clock's tick of this time step has come, so the attempt begins
  // at it, evaluated over the same sampled values every other attempt was, and
  // its disable condition as it stands now.
  shared_disabled_.reset();
  Begin(std::move(own));
}

auto EvaluationAttempts::LeadingClockTicksNow() const -> bool {
  return stepped_at_ == current_runtime().Now() &&
         clocks_.TicksNow(support::kLeadingClock);
}

void EvaluationAttempts::Begin(std::optional<Evaluator> own) {
  // LRM 20.11: with checking off no attempt begins; the attempt keeps what its
  // control allowed as it began, of the outcomes whose statement does
  // anything, so an outcome whose statement does nothing starts nothing.
  const std::uint64_t allowed = Control().Allowed();
  if ((allowed & support::kAssertionChecks) == 0) {
    return;
  }
  std::visit(
      Overloaded{
          [&](const OneTickChecks&) {
            CheckOneTick(std::move(own), allowed & ActingOutcomes());
          },
          [&](InFlightEvaluations& in_flight) {
            BeginEvaluation(
                in_flight, std::move(own), allowed & ActingOutcomes());
          },
          [](const PendingObligations&) { QueuedAsAnObligation(); }},
      carried_);
}

void EvaluationAttempts::CheckOneTick(
    std::optional<Evaluator> own, std::uint64_t allowed) {
  Evaluator& evaluator = EvaluatorOf(own.has_value() ? &*own : nullptr);
  if (Disabled(evaluator)) {
    ReportDisabled();
    return;
  }
  const OneTickConclusion concluded = ConclusionOf(
      static_cast<support::OneTickOutcome>(
          evaluator.Answer(support::AttemptEvent::kOneTickOutcome)),
      allowed);
  Report(std::move(own), concluded.holds, concluded.runs);
}

void EvaluationAttempts::BeginEvaluation(
    InFlightEvaluations& in_flight, std::optional<Evaluator> own,
    std::uint64_t allowed) {
  if (in_flight.idle.empty()) in_flight.idle.emplace_back(property_);
  EvaluationAttempt attempt(
      std::move(own), std::move(in_flight.idle.back()), allowed);
  in_flight.idle.pop_back();
  if (Advance(in_flight, attempt)) {
    in_flight.attempts.push_back(std::move(attempt));
  }
}

auto EvaluationAttempts::EvaluatorOf(Evaluator* own) -> Evaluator& {
  if (own != nullptr) return *own;
  Evaluator* bound = BoundEvaluator();
  if (bound == nullptr) BeganBeforeBinding();
  return *bound;
}

void EvaluationAttempts::Tick(std::uint64_t clock) {
  ReachThisStep();
  clocks_.Tick(support::ClockId{static_cast<std::uint32_t>(clock)});
  std::visit(
      Overloaded{
          [&](const Installed& installed) {
            if (HasOneClock()) {
              TakeStep();
              return;
            }
            StepAtPassEnd(
                *installed.effects, TakeNoThreadContext(*installed.effects));
          },
          [](const Held&) {},
          [](const Uninstalled&) { ReachedBeforeActivation(); }},
      state_);
}

void EvaluationAttempts::Step() {
  if (HasOneClock() && stepped_at_ != current_runtime().Now()) {
    TestAborts();
    return;
  }
  ReachThisStep();
  TakeStep();
}

auto EvaluationAttempts::DueAtNextStep() const -> bool {
  if (!reads_between_ticks_) return false;
  const auto* in_flight = std::get_if<InFlightEvaluations>(&carried_);
  return in_flight != nullptr &&
         std::ranges::any_of(
             in_flight->attempts, [](const EvaluationAttempt& attempt) {
               return attempt.DueAtNextStep();
             });
}

auto EvaluationAttempts::HasOneClock() const -> bool {
  return property_.program.clock_count == 1;
}

void EvaluationAttempts::ReachThisStep() {
  const SimTime now = current_runtime().Now();
  if (stepped_at_ == now) return;
  stepped_at_ = now;
  clocks_.BeginStep();
}

void EvaluationAttempts::StepAtPassEnd(
    RuntimeEffects& effects, const NoThreadContext& taken) {
  if (step_due_) return;
  step_due_ = true;
  effects.PassEndEffects()->Emplace([this, taken] {
    step_due_ = false;
    taken.Enter();
    Step();
  });
}

void EvaluationAttempts::StepAtNextSlot(RuntimeEffects& effects) {
  if (next_slot_runs_in_.has_value()) return;
  Runtime& run = AsRuntime(current_runtime());
  if (!run.CanSchedule(run.Now() + 1, support::Region::kPreActive)) return;
  // The property is evaluated on no thread, as at a tick (LRM 16.5).
  next_slot_runs_in_ = TakeNoThreadContext(effects);
  run.ScheduleAtNextSlot(next_slot_);
}

void EvaluationAttempts::TakeStep() {
  RequireInstalled();
  ForgetSharedConditions();
  shared_disabled_.reset();
  // The bound evaluator's attempts begin one to a tick of the leading clock.
  const bool leading_ticks = clocks_.TicksNow(support::kLeadingClock);
  const bool begins_bound =
      leading_ticks &&
      std::exchange(bound_began_at_, clocks_.StepNow()) != clocks_.StepNow();
  const auto begin_attempts = [&] {
    if (leading_ticks) BeginMatured();
    if (begins_bound && BoundEvaluator() != nullptr) Begin(std::nullopt);
  };
  std::visit(
      Overloaded{
          [&](const OneTickChecks&) { begin_attempts(); },
          // The attempts in flight are evaluated before those beginning now,
          // as they began earlier.
          [&](InFlightEvaluations& in_flight) {
            Evaluate(in_flight);
            begin_attempts();
          },
          // Every attempt is the bound evaluator's, so none ever matured.
          [&](PendingObligations& obligations) {
            if (begins_bound) TickObligations(obligations);
          }},
      carried_);
  if (const auto* installed = std::get_if<Installed>(&state_);
      installed != nullptr && DueAtNextStep()) {
    StepAtNextSlot(*installed->effects);
  }
}

void EvaluationAttempts::BeginMatured() {
  for (Evaluator& own : matured_) Begin(std::move(own));
  matured_.clear();
}

void EvaluationAttempts::Evaluate(InFlightEvaluations& in_flight) {
  base::RetainMut(
      in_flight.attempts, [this, &in_flight](EvaluationAttempt& attempt) {
        return Advance(in_flight, attempt);
      });
}

void EvaluationAttempts::TickObligations(PendingObligations& obligations) {
  Evaluator& bound = EvaluatorOf(nullptr);
  // A disabled attempt concludes nothing (LRM 16.12), and every attempt reads
  // the disable condition alike, the one beginning now included.
  if (Disabled(bound)) {
    obligations.Withdraw();
    return;
  }
  // LRM 20.11: with checking off no attempt begins.
  const std::uint64_t allowed = Control().Allowed();
  ObligationAnswers answers(bound, *this);
  obligations.Tick(
      answers, (allowed & support::kAssertionChecks) != 0
                   ? std::optional(allowed & ActingOutcomes())
                   : std::nullopt);
}

auto EvaluationAttempts::Advance(
    InFlightEvaluations& in_flight, EvaluationAttempt& attempt) -> bool {
  Evaluator& evaluator = EvaluatorOf(attempt.OwnEvaluator());
  if (Disabled(evaluator)) {
    ConcludeDisabled(in_flight, std::move(attempt));
    return false;
  }
  attempt.Step(evaluator, *this);
  if (!attempt.Settled()) return true;
  Conclude(in_flight, std::move(attempt));
  return false;
}

void EvaluationAttempts::AbortConditionChanged() {
  const auto* installed = std::get_if<Installed>(&state_);
  if (installed == nullptr) {
    throw InternalError(
        "EvaluationAttempts::AbortConditionChanged: only an installed "
        "assertion's watcher reports a change of an abort condition");
  }
  StepAtNextSlot(*installed->effects);
}

void EvaluationAttempts::TestAborts() {
  RequireInstalled();
  ForgetSharedConditions();
  // Only a property an evaluation runs has an abort operator to test.
  std::visit(
      Overloaded{
          [](const OneTickChecks&) {},
          [&](InFlightEvaluations& in_flight) {
            base::RetainMut(
                in_flight.attempts, [&](EvaluationAttempt& attempt) {
                  attempt.TestAborts(
                      EvaluatorOf(attempt.OwnEvaluator()), *this);
                  if (!attempt.Settled()) return true;
                  Conclude(in_flight, std::move(attempt));
                  return false;
                });
          },
          [](const PendingObligations&) {}},
      carried_);
}

auto EvaluationAttempts::ConditionHolds(
    Evaluator& evaluator, support::ConditionId condition, ContextId context)
    -> bool {
  if (!property_.program.shared_conditions.at(condition.value)) {
    return evaluator.Answer(
               support::AttemptEvent::kCondition, condition.value,
               context.value) != 0;
  }
  std::optional<bool>& answer = shared_answers_.at(condition.value);
  if (!answer.has_value()) {
    answer = evaluator.Answer(
                 support::AttemptEvent::kCondition, condition.value) != 0;
  }
  return *answer;
}

void EvaluationAttempts::ForgetSharedConditions() {
  std::ranges::fill(shared_answers_, std::nullopt);
}

auto EvaluationAttempts::Disabled(Evaluator& evaluator) -> bool {
  if (!property_.program.shared_disable) {
    return evaluator.Answer(support::AttemptEvent::kDisableTest) != 0;
  }
  if (!shared_disabled_.has_value()) {
    shared_disabled_ =
        evaluator.Answer(support::AttemptEvent::kDisableTest) != 0;
  }
  return *shared_disabled_;
}

void EvaluationAttempts::Conclude(
    InFlightEvaluations& in_flight, EvaluationAttempt attempt) {
  const bool holds = attempt.Holds();
  const bool runs = attempt.ActionRuns();
  Report(Recycle(in_flight, std::move(attempt)), holds, runs);
}

void EvaluationAttempts::Report(
    std::optional<Evaluator> own, bool holds, bool runs) {
  std::visit(
      Overloaded{
          [&](const Installed& installed) {
            if (!runs) return;
            if (selected_.empty()) {
              installed.effects->Submit(
                  installed.effects->Now(), support::Region::kReactive,
                  [this] { StartSelected(); });
            }
            const NoThreadContext taken =
                own.has_value() && own->queued_in.has_value()
                    ? *own->queued_in
                    : TakeNoThreadContext(*installed.effects);
            selected_.push_back(
                SelectedStatement{
                    .own = std::move(own),
                    .event = SelectedBy(holds),
                    .taken = taken});
          },
          [&](Held& held) {
            held.answer = holds ? support::AttemptAnswer::kHolds
                                : support::AttemptAnswer::kFails;
            held.action_runs = runs;
          },
          [](const Uninstalled&) { ReachedBeforeActivation(); }},
      state_);
}

void EvaluationAttempts::StartSelected() {
  // One selected while these start is started after them, by this pass, so
  // the list is read by position as it grows.
  std::size_t next = 0;
  while (next < selected_.size()) {
    SelectedStatement statement = std::move(selected_[next++]);
    statement.taken.Enter();
    EvaluatorOf(statement.own.has_value() ? &*statement.own : nullptr)
        .Run(statement.event);
  }
  selected_.clear();
}

void EvaluationAttempts::TestDisable() {
  RequireInstalled();
  shared_disabled_.reset();
  std::visit(
      Overloaded{
          [](const OneTickChecks&) {},
          [&](InFlightEvaluations& in_flight) {
            base::RetainMut(
                in_flight.attempts, [&](EvaluationAttempt& attempt) {
                  if (!Disabled(EvaluatorOf(attempt.OwnEvaluator()))) {
                    return true;
                  }
                  ConcludeDisabled(in_flight, std::move(attempt));
                  return false;
                });
          },
          [&](PendingObligations& obligations) {
            if (Disabled(EvaluatorOf(nullptr))) obligations.Withdraw();
          }},
      carried_);
}

void EvaluationAttempts::ConcludeDisabled(
    InFlightEvaluations& in_flight, EvaluationAttempt attempt) {
  Recycle(in_flight, std::move(attempt));
  ReportDisabled();
}

void EvaluationAttempts::ReportDisabled() {
  // A held attempt that is disabled answers nothing, so its process is never
  // woken (LRM 16.12, 16.17).
  if (auto* held = std::get_if<Held>(&state_)) {
    held->answer = support::AttemptAnswer::kDisabled;
  }
}

auto EvaluationAttempts::Recycle(
    InFlightEvaluations& in_flight, EvaluationAttempt attempt)
    -> std::optional<Evaluator> {
  EvaluationAttempt::Parts parts = std::move(attempt).IntoParts();
  parts.evaluation.Restart(contexts_);
  in_flight.idle.push_back(std::move(parts.evaluation));
  return std::move(parts.own);
}

void EvaluationAttempts::Discard() {
  std::visit(
      Overloaded{
          [](const OneTickChecks&) {},
          [&](InFlightEvaluations& in_flight) {
            for (EvaluationAttempt& attempt : in_flight.attempts) {
              Recycle(in_flight, std::move(attempt));
            }
            in_flight.attempts.clear();
          },
          [](PendingObligations& obligations) { obligations.Withdraw(); }},
      carried_);
}

void EvaluationAttempts::Release() {
  auto* held = std::get_if<Held>(&state_);
  if (held == nullptr) {
    throw InternalError(
        "EvaluationAttempts::Release: only a held attempt is released by the "
        "process waiting on it");
  }
  Discard();
  matured_.clear();
  // The next attempt held here matures where another process reaches the
  // statement, and begins at the first tick this storage hears after that
  // (LRM 16.17), never at one heard for this attempt.
  stepped_at_.reset();
  ForgetSharedConditions();
  shared_disabled_.reset();
  held->answer = support::AttemptAnswer::kPending;
  held->action_runs = false;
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
  matured_.clear();
  // Time moved on past the last step, so what was due at the next one began
  // there, though no clock ticked at it.
  const bool one_more_step =
      !HasOneClock() && stepped_at_ != current_runtime().Now();
  if (one_more_step) {
    ReachThisStep();
    ForgetSharedConditions();
  }
  std::visit(
      Overloaded{
          [](const OneTickChecks&) {},
          [&](InFlightEvaluations& in_flight) {
            std::vector<EvaluationAttempt> attempts =
                std::move(in_flight.attempts);
            in_flight.attempts.clear();
            for (EvaluationAttempt& attempt : attempts) {
              if (one_more_step) {
                attempt.Step(EvaluatorOf(attempt.OwnEvaluator()), *this);
              }
              if (attempt.ActionRuns()) {
                EvaluatorOf(attempt.OwnEvaluator())
                    .Run(SelectedBy(attempt.Holds()));
              }
            }
          },
          [&](PendingObligations& obligations) {
            Evaluator& bound = EvaluatorOf(nullptr);
            obligations.Finish(
                [&](bool holds, bool nonvacuous, std::uint64_t allowed) {
                  if (SelectedStatementRuns(allowed, holds, nonvacuous)) {
                    bound.Run(SelectedBy(holds));
                  }
                });
          }},
      carried_);
}

void EvaluationAttempts::RequireInstalled() const {
  if (std::holds_alternative<Uninstalled>(state_)) ReachedBeforeActivation();
}

auto EvaluationAttempts::ActingOutcomes() const -> std::uint64_t {
  return std::visit(
      Overloaded{
          [](const Installed& installed) { return installed.acting_outcomes; },
          // An expect's arms are its process's, which reads whether the one
          // its answer selects may run.
          [](const Held&) {
            return support::kAssertionPasses | support::kAssertionFails;
          },
          [](const Uninstalled&) -> std::uint64_t {
            ReachedBeforeActivation();
          }},
      state_);
}

auto EvaluationAttempts::Control() const -> const AssertionControl& {
  return *std::visit(
      Overloaded{
          [](const Installed& installed) { return installed.control; },
          [](const Held& held) { return held.control; },
          [](const Uninstalled&) -> const AssertionControl* {
            ReachedBeforeActivation();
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
