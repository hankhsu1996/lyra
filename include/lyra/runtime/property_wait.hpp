#pragma once

#include <cstddef>
#include <cstdint>
#include <memory>
#include <new>
#include <span>
#include <vector>

#include "lyra/runtime/attempt_evaluation.hpp"
#include "lyra/runtime/evaluation_attempts.hpp"
#include "lyra/runtime/timer.hpp"
#include "lyra/runtime/trigger.hpp"
#include "lyra/runtime/wait.hpp"

namespace lyra::runtime {

class AssertionControl;
class RuntimeEffects;

// An evaluation of the one attempt an expect statement starts as it is reached
// (LRM 16.17), told of what it advances on while the process that reached the
// statement waits: an occurrence of one of the property's clocking events is a
// tick of that clock, which the Observed region of the time step it happened in
// evaluates the property at (LRM 16.5), together with every other clock that
// ticked in it, and each change to what a condition tested between ticks reads
// is one more moment the disable condition is tested at, in the Active region
// after it (LRM 16.12), and makes the next time step, which samples the change,
// one more the property is evaluated at (LRM 16.12.14). None wakes anyone; the
// process is woken once, by the answer, which lands it after the Observed
// region that settled it.
//
// It serves one reach at a time and is kept by the statement between reaches,
// so the program is decoded and prepared once, as this is built, and what a
// reach leaves -- its attempt's evaluation, the block its closure lay in, the
// room for its memberships -- is what the next reach uses.
class PropertyEvaluation {
 public:
  // An evaluation of `program`, under the statement's `control`, numbering its
  // local variable contexts in `contexts`, the pool of the body the statement
  // is written in.
  PropertyEvaluation(
      std::span<const std::int64_t> program, const AssertionControl* control,
      LocalContexts* contexts);

  PropertyEvaluation(const PropertyEvaluation&) = delete;
  auto operator=(const PropertyEvaluation&) -> PropertyEvaluation& = delete;
  // Non-movable: the places it watches point at its memberships.
  PropertyEvaluation(PropertyEvaluation&&) = delete;
  auto operator=(PropertyEvaluation&&) -> PropertyEvaluation& = delete;
  ~PropertyEvaluation() = default;

  // A reach begins, whose process waits at `waiting`: watches each place of
  // `clocks` and of `read_between_ticks` from what it holds now, the leaves
  // laid out in one array or each where its builder left it. The leaf of
  // `clocks` at one position is of the clocking event of the property's clock
  // `clock_of_leaf` names at it. The attempt matures as its closure is
  // committed to `Attempts()`, and its first evaluation is at the next tick of
  // the leading clock (LRM 16.17).
  void Begin(
      RuntimeEffects& effects, std::span<const Trigger> clocks,
      std::span<const std::int64_t> clock_of_leaf,
      std::span<const Trigger> read_between_ticks, Awaiter& waiting);
  void Begin(
      RuntimeEffects& effects, std::span<const Trigger* const> clocks,
      std::span<const std::int64_t> clock_of_leaf,
      std::span<const Trigger* const> read_between_ticks, Awaiter& waiting);

  // The reach is over, answered or not: nothing it watched or queued is left,
  // and its attempt ends wherever it stands.
  void End();

  // An occurrence reached one of the places this watches.
  void Reached(const WaitMembership& membership);

  [[nodiscard]] auto Attempts() -> EvaluationAttempts& {
    return attempts_;
  }

  // Whether the attempt has succeeded or failed.
  [[nodiscard]] auto Answered() const -> bool;

  // Whether the disable condition held: the evaluation answers nothing, so
  // nothing is evaluated again and the process is never woken (LRM 16.12,
  // 16.17).
  [[nodiscard]] auto Disabled() const -> bool;

 private:
  // Makes room for `places` memberships, of which the first are the clocks',
  // each of the clock `clock_of_leaf` names at its position, for the reach
  // beginning to wait at `waiting`.
  void Arrange(
      RuntimeEffects& effects, std::size_t places,
      std::span<const std::int64_t> clock_of_leaf, Awaiter& waiting);
  void Watch(const Trigger& trigger);
  // Each place watched is watched from what it holds now.
  void Observe();
  void Step();
  // Evaluates the property at the next time step, whether or not a clock ticks
  // at it.
  void StepAtNextSlot();
  void Test();
  void Settled();

  RuntimeEffects* effects_ = nullptr;
  // The wait of the reach this serves, none between reaches.
  Awaiter* waiting_ = nullptr;
  EvaluationAttempts attempts_;
  // One block, replaced only while none is enrolled and a reach watches more
  // places than any before it, because the places watched point at these.
  std::vector<WaitMembership> memberships_;
  std::size_t watched_ = 0;
  // The clock each of the memberships, from the first, is of, as many as there
  // are of clocks, which is what tells a tick from a change a condition tested
  // between ticks reads.
  std::vector<std::uint64_t> clock_of_;
  Timer stepping_;
  Timer testing_;
  Timer next_slot_;
  bool next_slot_pending_ = false;
};

// The evaluations one expect statement keeps between reaches, as a
// regular-expression engine keeps the scratch of its searches in a pool: a
// reach takes one that is free, and one is built only where none is, so the
// statement holds as many as were ever in use at once -- one per process
// waiting at it together -- and a later reach allocates nothing.
class PropertyEvaluationPool {
 public:
  PropertyEvaluationPool() = default;
  PropertyEvaluationPool(const PropertyEvaluationPool&) = delete;
  auto operator=(const PropertyEvaluationPool&)
      -> PropertyEvaluationPool& = delete;
  // Non-movable for the reason every member storage is: a place resolves to
  // this address.
  PropertyEvaluationPool(PropertyEvaluationPool&&) = delete;
  auto operator=(PropertyEvaluationPool&&) -> PropertyEvaluationPool& = delete;
  ~PropertyEvaluationPool() = default;

  // An evaluation for one reach, of `program` under `control` numbering its
  // contexts in `contexts`, which only an evaluation built here reads.
  [[nodiscard]] auto Take(
      std::span<const std::int64_t> program, const AssertionControl* control,
      LocalContexts* contexts) -> std::unique_ptr<PropertyEvaluation>;

  // The reach `evaluation` served is over.
  void Give(std::unique_ptr<PropertyEvaluation> evaluation);

 private:
  std::vector<std::unique_ptr<PropertyEvaluation>> free_;
};

// The wait an expect statement stops at, holding an evaluation of its property
// for the one reach, taken from the statement's pool and given back as the
// wait ends, and woken by the evaluation's answer alone. The attempt's closure
// is code of the waiting body that reads its frame, made in the evaluation's
// blocks once this exists and kept no longer than this. LRM 12.4.2.1 names an
// event control and a wait statement as the points a process flushes its
// violation reports at, and an expect is neither.
class PropertyEvaluationAwaiter final : public Awaiter {
 public:
  template <class Leaf>
  PropertyEvaluationAwaiter(
      RuntimeEffects& effects, std::span<Leaf> clocks,
      std::span<const std::int64_t> clock_of_leaf,
      std::span<Leaf> read_between_ticks, PropertyEvaluationPool& pool,
      std::span<const std::int64_t> program, const AssertionControl* control,
      LocalContexts* contexts)
      : Awaiter(OnResuming::kKeepsPendingReports),
        pool_(&pool),
        evaluation_(pool.Take(program, control, contexts)) {
    evaluation_->Begin(
        effects, clocks, clock_of_leaf, read_between_ticks, *this);
  }
  PropertyEvaluationAwaiter(const PropertyEvaluationAwaiter&) = delete;
  auto operator=(const PropertyEvaluationAwaiter&)
      -> PropertyEvaluationAwaiter& = delete;
  PropertyEvaluationAwaiter(PropertyEvaluationAwaiter&&) = delete;
  auto operator=(PropertyEvaluationAwaiter&&)
      -> PropertyEvaluationAwaiter& = delete;
  ~PropertyEvaluationAwaiter() override;

  // The attempt the evaluation holds.
  [[nodiscard]] auto Attempts() -> EvaluationAttempts*;

  // A block of the evaluation for the attempt's closure, which the waiting
  // body builds in place and binds.
  [[nodiscard]] auto Allocate(std::size_t size, std::size_t alignment) -> void*;

  // The closure made in what `Allocate` handed out is the attempt's, which
  // has matured.
  void Bind(void* made);

  // The process carries on where the evaluation has answered, and otherwise
  // waits for the answer.
  void Stop(Stopping& stopping) override;

 private:
  PropertyEvaluationPool* pool_;
  std::unique_ptr<PropertyEvaluation> evaluation_;
};

// The wait of an expect statement whose property is `program`, under the
// statement's `control`, holding an evaluation of `pool`, the statement's, and
// numbering its local variable contexts in `contexts`, the pool of the body it
// is written in. The leaves are read here and not kept, laid out in one array
// or each where its builder left it, those of `clocks` each of the clock
// `clock_of_leaf` names at its position.
auto WaitOnPropertyEvaluation(
    RuntimeEffects& effects, std::span<const Trigger> clocks,
    std::span<const std::int64_t> clock_of_leaf,
    std::span<const Trigger> read_between_ticks, PropertyEvaluationPool* pool,
    std::span<const std::int64_t> program, const AssertionControl* control,
    LocalContexts* contexts) -> PropertyEvaluationAwaiter;
auto WaitOnPropertyEvaluation(
    RuntimeEffects& effects, std::span<const Trigger* const> clocks,
    std::span<const std::int64_t> clock_of_leaf,
    std::span<const Trigger* const> read_between_ticks,
    PropertyEvaluationPool* pool, std::span<const std::int64_t> program,
    const AssertionControl* control, LocalContexts* contexts)
    -> PropertyEvaluationAwaiter;

}  // namespace lyra::runtime

// The allocation functions a placement new-expression making the closure of
// the attempt an expect statement's wait holds finds by its argument.
[[nodiscard]] auto operator new(
    std::size_t size, lyra::runtime::PropertyEvaluationAwaiter* wait) -> void*;
[[nodiscard]] auto operator new(
    std::size_t size, std::align_val_t alignment,
    lyra::runtime::PropertyEvaluationAwaiter* wait) -> void*;
