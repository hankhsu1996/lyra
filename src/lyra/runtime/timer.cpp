#include "lyra/runtime/timer.hpp"

#include <cstdint>
#include <utility>
#include <variant>

#include "lyra/base/overloaded.hpp"
#include "lyra/base/time.hpp"
#include "lyra/runtime/delay.hpp"
#include "lyra/runtime/owned_call.hpp"
#include "lyra/runtime/region.hpp"
#include "lyra/runtime/running_state.hpp"
#include "lyra/runtime/runtime.hpp"
#include "lyra/runtime/runtime_effects.hpp"

namespace lyra::runtime {

Timer::Timer() {
  place_.timer = this;
}

Timer::~Timer() = default;

void Timer::Bind(OwnedCall fire) {
  fire_ = std::move(fire);
  bound_by_ = ProcedureMakingEffects();
}

void Timer::Arm(
    RuntimeEffects& effects, SimDuration ticks, std::int64_t precision_power) {
  place_.Unlink();
  // Armed by the drive it propagates, so it fires in that drive's region set.
  const RegionSet regions = AsRuntime(effects).RunningContext().regions;
  std::visit(
      Overloaded{
          [&](DueLaterInThisTimeStep due) {
            effects.Schedule(effects.Now(), regions[due.region], *this);
          },
          [&](DueAtDeadline due) {
            effects.Schedule(due.deadline, regions.active, *this);
          }},
      DueAfter(effects, ticks, static_cast<std::int8_t>(precision_power)));
}

void Timer::ArmNow(RuntimeEffects& effects, support::Region region) {
  place_.Unlink();
  effects.Schedule(effects.Now(), region, *this);
}

void Timer::Fire() {
  fire_();
}

}  // namespace lyra::runtime
