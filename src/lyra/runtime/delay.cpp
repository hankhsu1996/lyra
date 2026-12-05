#include "lyra/runtime/delay.hpp"

#include <algorithm>
#include <cmath>
#include <cstddef>
#include <cstdint>
#include <limits>
#include <variant>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/region.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/sim_time.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/real.hpp"

namespace lyra::runtime {

namespace {

// Adds a duration to a time, capping rather than wrapping: a deadline past the
// end of the time axis has to stay past it, or the longest wait the language
// can name comes back round as an imminent one.
auto DeadlineAfter(SimTime now, SimDuration duration) noexcept -> SimTime {
  if (now > std::numeric_limits<SimTime>::max() - duration) {
    return std::numeric_limits<SimTime>::max();
  }
  return now + duration;
}

// The moment `steps` of 10^`unit_power` seconds from now reach, in a scope
// whose precision is 10^`precision_power`. Every delay's deadline is found
// here.
auto DeadlineAfterSteps(
    RuntimeEffects& runtime, SimDuration steps, std::int8_t unit_power,
    std::int8_t precision_power) -> SimTime {
  return DeadlineAfter(
      runtime.Now(), runtime.TicksOf(steps, unit_power, precision_power));
}

// A delay of some time: the process resumes at the deadline it was given, and
// started again after being stopped it still resumes there -- or at once, where
// the deadline has passed meanwhile (LRM 9.7).
class DelayAwaiter final : public Awaiter {
 public:
  // A delay waits for time, not for a condition, so resuming from it is not a
  // flush point (LRM 12.4.2.1): a report raised before the delay stays pending.
  explicit DelayAwaiter(SimTime deadline)
      : Awaiter(OnResuming::kKeepsPendingReports), deadline_(deadline) {
  }

  void Stop(Stopping& stopping) override {
    stopping.At(deadline_);
  }

 private:
  SimTime deadline_;
};

// A `#0` delay: the process gives way to everything already active in this
// time step and resumes later in it (LRM 4.4.2.3, 9.4.1). Started again after
// being stopped, its time has already come.
class ZeroDelayAwaiter final : public Awaiter {
 public:
  // Waiting for no time is still waiting for time (LRM 12.4.2.1).
  explicit ZeroDelayAwaiter(DueLaterInThisTimeStep due)
      : Awaiter(OnResuming::kKeepsPendingReports), region_(due.region) {
  }

  void Stop(Stopping& stopping) override {
    stopping.LaterInThisTimeStep(region_);
  }

  void StopAgain(Stopping& stopping) override {
    stopping.CarriesOn();
  }

 private:
  RegionInSet region_;
};

// Where a delay of `steps` of 10^`unit_power` seconds from now is due, in a
// scope whose precision is 10^`precision_power`.
auto DueAfterSteps(
    RuntimeEffects& runtime, SimDuration steps, std::int8_t unit_power,
    std::int8_t precision_power) -> DelayDue {
  if (steps == 0) {
    return DueLaterInThisTimeStep{.region = RegionInSet::kInactive};
  }
  return DueAtDeadline{
      .deadline =
          DeadlineAfterSteps(runtime, steps, unit_power, precision_power)};
}

// A wait of `steps` of 10^`unit_power` seconds from now, which both delay
// entries build.
auto DelayFor(
    RuntimeEffects& runtime, SimDuration steps, std::int8_t unit_power,
    std::int8_t precision_power) -> Wait {
  return std::visit(
      Overloaded{
          [](DueLaterInThisTimeStep due) {
            return MakeWait<ZeroDelayAwaiter>(due);
          },
          [](DueAtDeadline due) {
            return MakeWait<DelayAwaiter>(due.deadline);
          }},
      DueAfterSteps(runtime, steps, unit_power, precision_power));
}

// The time units a delay written as an integral expression counts, read as
// LRM 9.4.1 reads them: an unknown or high-impedance value is no delay.
auto UnitsOf(const value::ConstIntegralView& duration) -> SimDuration {
  if (value::HasUnknown(duration)) {
    return 0;
  }
  return static_cast<SimDuration>(value::ToInt64(duration));
}

// Whether every one of `bits`' positions holds the scalar whose planes are
// `value_bit` and `unknown_bit`.
auto EveryBitIs(
    const value::ConstIntegralView& bits, bool value_bit, bool unknown_bit)
    -> bool {
  const std::size_t words = value::WordCountForBits(bits.width);
  for (std::size_t i = 0; i < words; ++i) {
    const std::uint64_t mask = value::ValidBitsMask(i, bits.width);
    const std::uint64_t value_word = value::WordAt(bits.value, i) & mask;
    const std::uint64_t unknown_word =
        bits.IsFourState() ? value::WordAt(bits.unknown, i) & mask : 0;
    if (value_word != (value_bit ? mask : 0) ||
        unknown_word != (unknown_bit ? mask : 0)) {
      return false;
    }
  }
  return true;
}

}  // namespace

auto DelayTicks(
    const value::ConstIntegralView& duration, std::int64_t unit_power,
    std::int64_t precision_power) -> SimDuration {
  return MultiplyByPowerOfTen(
      UnitsOf(duration), static_cast<int>(unit_power - precision_power));
}

auto DelayTicksReal(
    const value::Real& duration, std::int64_t unit_power,
    std::int64_t precision_power) -> SimDuration {
  constexpr auto kWidest = std::numeric_limits<SimDuration>::max();
  const auto units = static_cast<long double>(duration.Value());
  if (!std::isfinite(units)) {
    return kWidest;
  }
  const long double factor =
      std::pow(10.0L, static_cast<long double>(unit_power - precision_power));
  const long double steps = std::roundl(units * factor);
  if (steps < 0.0L) {
    return kWidest;
  }
  if (steps >= static_cast<long double>(kWidest)) {
    return kWidest;
  }
  return static_cast<SimDuration>(steps);
}

auto DelayDeadline(
    RuntimeEffects& runtime, SimDuration ticks, std::int8_t precision_power)
    -> SimTime {
  return DeadlineAfterSteps(runtime, ticks, precision_power, precision_power);
}

auto DeadlineAfterAmount(
    RuntimeEffects& runtime, const value::ConstIntegralView& duration,
    std::int64_t unit_power, std::int64_t precision_power) -> SimTime {
  return DeadlineAfterSteps(
      runtime, UnitsOf(duration), static_cast<std::int8_t>(unit_power),
      static_cast<std::int8_t>(precision_power));
}

auto DeadlineAfterRealAmount(
    RuntimeEffects& runtime, const value::Real& duration,
    std::int64_t unit_power, std::int64_t precision_power) -> SimTime {
  const auto unit = static_cast<std::int8_t>(unit_power);
  const auto precision = static_cast<std::int8_t>(precision_power);
  return DelayDeadline(
      runtime, DelayTicksReal(duration, unit, precision), precision);
}

auto DueAfter(
    RuntimeEffects& runtime, SimDuration ticks, std::int8_t precision_power)
    -> DelayDue {
  return DueAfterSteps(runtime, ticks, precision_power, precision_power);
}

auto ScalarPropagationDelay(
    const value::ConstIntegralView& changed_to, SimDuration rise,
    SimDuration fall, SimDuration turn_off) -> SimDuration {
  switch (value::ScalarAt(changed_to, 0)) {
    case value::FourStateBit::kOne:
      return rise;
    case value::FourStateBit::kZero:
      return fall;
    case value::FourStateBit::kHighImpedance:
      return turn_off;
    case value::FourStateBit::kUnknown:
      return std::min({rise, fall, turn_off});
  }
  throw InternalError("ScalarPropagationDelay: a scalar is one of four");
}

auto VectorPropagationDelay(
    const value::ConstIntegralView& changed_to, SimDuration rise,
    SimDuration fall, SimDuration turn_off) -> SimDuration {
  if (EveryBitIs(changed_to, false, false)) {
    return fall;
  }
  if (EveryBitIs(changed_to, false, true)) {
    return turn_off;
  }
  return rise;
}

auto Delay(
    RuntimeEffects& runtime, const value::ConstIntegralView& duration,
    std::int64_t unit_power, std::int64_t precision_power) -> Wait {
  return DelayFor(
      runtime, UnitsOf(duration), static_cast<std::int8_t>(unit_power),
      static_cast<std::int8_t>(precision_power));
}

auto DelayReal(
    RuntimeEffects& runtime, const value::Real& duration,
    std::int64_t unit_power, std::int64_t precision_power) -> Wait {
  const auto precision = static_cast<std::int8_t>(precision_power);
  return DelayFor(
      runtime, DelayTicksReal(duration, unit_power, precision_power), precision,
      precision);
}

}  // namespace lyra::runtime
