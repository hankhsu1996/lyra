#include "lyra/runtime/nba_region.hpp"

#include <cstdint>

#include "lyra/base/time.hpp"
#include "lyra/runtime/delay.hpp"
#include "lyra/runtime/region.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/support/region.hpp"

namespace lyra::runtime {

namespace {

// The NBA region of this time step, in the region set the process runs in. A
// region boundary inside one update is not a construct LRM 12.4.2.1 names as a
// point where a process flushes its violation reports.
class NbaRegionAwaiter final : public Awaiter {
 public:
  NbaRegionAwaiter() : Awaiter(OnResuming::kKeepsPendingReports) {
  }

  void Stop(Stopping& stopping) override {
    stopping.LaterInThisTimeStep(RegionInSet::kNba);
  }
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

  void Stop(Stopping& stopping) override {
    stopping.InRegion(region_, when_);
  }

 private:
  support::Region region_;
  SimTime when_;
};

}  // namespace

auto ResumeInNbaRegion() -> Wait {
  return MakeWait<NbaRegionAwaiter>();
}

auto ResumeInRegionAfter(
    RuntimeEffects& runtime, std::int64_t region,
    const value::ConstIntegralView& duration, std::int64_t unit_power,
    std::int64_t precision_power) -> Wait {
  return MakeWait<NamedRegionAwaiter>(
      RegionOperand(region),
      DeadlineAfterAmount(runtime, duration, unit_power, precision_power));
}

auto ResumeInRegionAfterReal(
    RuntimeEffects& runtime, std::int64_t region, const value::Real& duration,
    std::int64_t unit_power, std::int64_t precision_power) -> Wait {
  return MakeWait<NamedRegionAwaiter>(
      RegionOperand(region),
      DeadlineAfterRealAmount(runtime, duration, unit_power, precision_power));
}

}  // namespace lyra::runtime
