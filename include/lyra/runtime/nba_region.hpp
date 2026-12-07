#pragma once

#include <cstdint>

#include "lyra/base/time.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/region.hpp"
#include "lyra/value/integral.hpp"
#include "lyra/value/real.hpp"

namespace lyra::runtime {

// The NBA region of this time step, in the region set the process runs in. A
// region boundary inside one update is not a construct LRM 12.4.2.1 names as a
// point where a process flushes its violation reports.
class NbaRegionAwaiter final : public Awaiter {
 public:
  NbaRegionAwaiter() : Awaiter(OnResuming::kKeepsPendingReports) {
  }
  NbaRegionAwaiter(const NbaRegionAwaiter&) = delete;
  auto operator=(const NbaRegionAwaiter&) -> NbaRegionAwaiter& = delete;
  NbaRegionAwaiter(NbaRegionAwaiter&&) = delete;
  auto operator=(NbaRegionAwaiter&&) -> NbaRegionAwaiter& = delete;
  ~NbaRegionAwaiter() override;

  void Stop(Stopping& stopping) override;
};

// A region the construct names itself, at a time it names, whatever region set
// the process runs in; no flush point either.
class NamedRegionAwaiter final : public Awaiter {
 public:
  NamedRegionAwaiter(support::Region region, SimTime when)
      : Awaiter(OnResuming::kKeepsPendingReports),
        region_(region),
        when_(when) {
  }
  NamedRegionAwaiter(const NamedRegionAwaiter&) = delete;
  auto operator=(const NamedRegionAwaiter&) -> NamedRegionAwaiter& = delete;
  NamedRegionAwaiter(NamedRegionAwaiter&&) = delete;
  auto operator=(NamedRegionAwaiter&&) -> NamedRegionAwaiter& = delete;
  ~NamedRegionAwaiter() override;

  void Stop(Stopping& stopping) override;

 private:
  support::Region region_;
  SimTime when_;
};

// Waiting for this time slot's NBA region, which is where a nonblocking update
// is due (LRM 4.4.2.4). The placement names the slot rather than an instant, so
// waiting again is the same placement made afresh.
//
// Only the execution carrying an event-controlled update reaches the region
// this way, and only because the slot is unknown until the event has happened
// (LRM 9.4.5): an update whose slot is settled where the statement is reached
// hands the region a closure and waits for nothing.
auto ResumeInNbaRegion() -> NbaRegionAwaiter;

// Waiting for `region` itself, a position of `support::Region`, of the slot
// `duration` from now names, whichever region set the waiting thread runs in:
// where a construct the standard names the region of goes on, as a synchronous
// drive lands in Re-NBA once its clocking event has matured it and its output
// skew has passed, a drive made by design code and one made by a program alike
// (LRM 14.4, 14.16). `duration` is read as a delay control's amount (LRM
// 9.4.1), and an amount of none names this slot.
auto ResumeInRegionAfter(
    RuntimeEffects& runtime, std::int64_t region,
    const value::ConstIntegralView& duration, std::int64_t unit_power,
    std::int64_t precision_power) -> NamedRegionAwaiter;

template <value::IntegralValue T>
auto ResumeInRegionAfter(
    RuntimeEffects& runtime, std::int64_t region, const T& duration,
    std::int64_t unit_power, std::int64_t precision_power)
    -> NamedRegionAwaiter {
  return ResumeInRegionAfter(
      runtime, region, duration.AsWords().View(), unit_power, precision_power);
}

auto ResumeInRegionAfterReal(
    RuntimeEffects& runtime, std::int64_t region, const value::Real& duration,
    std::int64_t unit_power, std::int64_t precision_power)
    -> NamedRegionAwaiter;

}  // namespace lyra::runtime
