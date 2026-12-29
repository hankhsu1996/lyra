#include "lyra/runtime/named_region.hpp"

#include <cstdint>

#include "lyra/runtime/delay.hpp"
#include "lyra/runtime/region.hpp"
#include "lyra/runtime/wait.hpp"
#include "lyra/value/integral_words.hpp"
#include "lyra/value/real.hpp"

namespace lyra::runtime {

NamedRegionAwaiter::~NamedRegionAwaiter() = default;

void NamedRegionAwaiter::Stop(Stopping& stopping) {
  stopping.InRegion(region_, when_);
}

auto ResumeInRegionAfter(
    RuntimeEffects& runtime, std::int64_t region,
    const value::ConstIntegralView& duration, std::int64_t unit_power,
    std::int64_t precision_power) -> NamedRegionAwaiter {
  return NamedRegionAwaiter{
      RegionOperand(region),
      DeadlineAfterAmount(runtime, duration, unit_power, precision_power)};
}

auto ResumeInRegionAfterReal(
    RuntimeEffects& runtime, std::int64_t region, const value::Real& duration,
    std::int64_t unit_power, std::int64_t precision_power)
    -> NamedRegionAwaiter {
  return NamedRegionAwaiter{
      RegionOperand(region),
      DeadlineAfterRealAmount(runtime, duration, unit_power, precision_power)};
}

}  // namespace lyra::runtime
