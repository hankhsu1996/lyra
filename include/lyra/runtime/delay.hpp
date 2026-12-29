#pragma once

#include <cstdint>
#include <variant>

#include "lyra/base/time.hpp"
#include "lyra/runtime/region.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/real.hpp"

namespace lyra::runtime {

// The steps of `precision_power` a delay written as an integral expression
// waits. The value counts time units, and a whole number of units is already a
// whole number of precision steps, so LRM 3.14.1 rounding has nothing to
// remove here. LRM 9.4.1 gives two results meanings of their own instead of
// rejecting them: an unknown or high-impedance value is no delay, and a
// negative value is its own bits read as an unsigned integer the width of a
// time variable, which is the widest wait the language can name.
auto DelayTicks(
    const value::ConstIntegralView& duration, std::int64_t unit_power,
    std::int64_t precision_power) -> SimDuration;

template <value::IntegralValue T>
auto DelayTicks(
    const T& duration, std::int64_t unit_power, std::int64_t precision_power)
    -> SimDuration {
  return DelayTicks(duration.AsWords().View(), unit_power, precision_power);
}

// The same for a delay written as a real expression, which unlike an integral
// one can name a fraction of a time unit finer than the precision records. LRM
// 3.14.1 rounds it to the precision, halves away from zero, so an element whose
// unit is 1ns and whose precision is 100ps waits 2.8ns when asked for 2.75. The
// steps are counted in the language's own reals, so a delay waits as many of
// them as the design would count for itself, whatever machine runs it.
//
// LRM 9.4.1 answers a negative delay by reading its bits as an unsigned
// integer, and a real has no bits to read that way. What the rule achieves is a
// wait no simulation reaches, so any amount that rounds below zero -- and any
// value with no finite magnitude at all -- gets that wait directly.
auto DelayTicksReal(
    const value::Real& duration, std::int64_t unit_power,
    std::int64_t precision_power) -> SimDuration;

// The absolute simulation time a delay of `ticks` steps of `precision_power`
// reaches. The scope's steps become ticks of the global time precision before
// they are added, since a design may declare several precisions and the run
// counts in the smallest it states (LRM 3.14.3).
auto DelayDeadline(
    RuntimeEffects& runtime, SimDuration ticks, std::int8_t precision_power)
    -> SimTime;

// The moment an amount `duration` of a scope's time unit reaches from now, read
// and rounded as a delay control's amount is (LRM 9.4.1, 3.14.1), for an
// integral amount and for a real one.
auto DeadlineAfterAmount(
    RuntimeEffects& runtime, const value::ConstIntegralView& duration,
    std::int64_t unit_power, std::int64_t precision_power) -> SimTime;
auto DeadlineAfterRealAmount(
    RuntimeEffects& runtime, const value::Real& duration,
    std::int64_t unit_power, std::int64_t precision_power) -> SimTime;

// Where a delay of `ticks` steps of `precision_power` from now is due. A delay
// of no steps is an explicit `#0`, due later in this time step in the Inactive
// region of the region set it is placed in (LRM 4.4.2.3, 4.4.2.7); any other is
// due at its deadline, in that set's Active region (LRM 4.4.2.2, 24.3.1). A
// process stopped at a delay and a propagation a continuous assignment's delay
// schedules (LRM 10.3.3) are due there alike.
struct DueLaterInThisTimeStep {
  RegionInSet region;
};
struct DueAtDeadline {
  SimTime deadline;
};
using DelayDue = std::variant<DueLaterInThisTimeStep, DueAtDeadline>;
auto DueAfter(
    RuntimeEffects& runtime, SimDuration ticks, std::int8_t precision_power)
    -> DelayDue;

// LRM 28.16 Table 28-9: the delay a change of a scalar net to `changed_to`
// takes, given rise, fall and turn-off delays. It depends on the value changed
// to alone: 1 takes the rise delay, 0 the fall delay, z the turn-off delay, and
// x the least of the three. Given only two, the turn-off delay is the lesser of
// them, which the caller passes.
auto ScalarPropagationDelay(
    const value::ConstIntegralView& changed_to, SimDuration rise,
    SimDuration fall, SimDuration turn_off) -> SimDuration;

template <value::IntegralValue T>
auto ScalarPropagationDelay(
    const T& changed_to, SimDuration rise, SimDuration fall,
    SimDuration turn_off) -> SimDuration {
  return ScalarPropagationDelay(
      changed_to.AsWords().View(), rise, fall, turn_off);
}

// LRM 10.3.3: the same for a vector net, read over the whole value. A change
// to all zeros takes the fall delay, to all z the turn-off delay, and every
// other change the rise delay.
auto VectorPropagationDelay(
    const value::ConstIntegralView& changed_to, SimDuration rise,
    SimDuration fall, SimDuration turn_off) -> SimDuration;

template <value::IntegralValue T>
auto VectorPropagationDelay(
    const T& changed_to, SimDuration rise, SimDuration fall,
    SimDuration turn_off) -> SimDuration {
  return VectorPropagationDelay(
      changed_to.AsWords().View(), rise, fall, turn_off);
}

// Waiting for a moment in simulation time. What is kept is the moment, not the
// amount of time left to it, which is what LRM 9.7 asks for when a process
// stopped part-way through a delay is started again: it goes on waiting for
// that same moment, and where the moment has passed it continues at once.
//
// LRM 4.4.2.3: a delay of no steps is an explicit `#0`, which waits in the
// inactive region of the current time slot so that active work already pending
// finishes first, and started again after being stopped, its time has already
// come. Which of the two a delay is, is known only once its amount is, so one
// awaiter holds either. The engine does not know about delays as a category --
// it only sees an activation arriving in a region at the right time.
class DelayAwaiter final : public Awaiter {
 public:
  // A delay waits for time, not for a condition, so resuming from it is not a
  // flush point (LRM 12.4.2.1): a report raised before the delay stays
  // pending. Waiting for no time is still waiting for time.
  explicit DelayAwaiter(DelayDue due)
      : Awaiter(OnResuming::kKeepsPendingReports), due_(due) {
  }
  DelayAwaiter(const DelayAwaiter&) = delete;
  auto operator=(const DelayAwaiter&) -> DelayAwaiter& = delete;
  DelayAwaiter(DelayAwaiter&&) = delete;
  auto operator=(DelayAwaiter&&) -> DelayAwaiter& = delete;
  ~DelayAwaiter() override;

  void Stop(Stopping& stopping) override;
  void StopAgain(Stopping& stopping) override;

 private:
  DelayDue due_;
};

// The two entries differ only in how the amount the design wrote becomes a
// count of steps. Each is built at its stop, where the amount is known, and
// the moment is taken from when it is built. An integral amount of any type is
// read through its planes.
auto Delay(
    RuntimeEffects& runtime, const value::ConstIntegralView& duration,
    std::int64_t unit_power, std::int64_t precision_power) -> DelayAwaiter;

template <value::IntegralValue T>
auto Delay(
    RuntimeEffects& runtime, const T& duration, std::int64_t unit_power,
    std::int64_t precision_power) -> DelayAwaiter {
  return Delay(runtime, duration.AsWords().View(), unit_power, precision_power);
}

auto DelayReal(
    RuntimeEffects& runtime, const value::Real& duration,
    std::int64_t unit_power, std::int64_t precision_power) -> DelayAwaiter;

}  // namespace lyra::runtime
