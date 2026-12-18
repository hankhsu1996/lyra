#include "lyra/runtime/random.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <span>
#include <utility>

#include "lyra/runtime/distribution.hpp"
#include "lyra/runtime/rng.hpp"
#include "lyra/runtime/runtime_effects.hpp"
#include "lyra/value/container_core.hpp"
#include "lyra/value/integral.hpp"

namespace lyra::runtime {

auto Urandom(RuntimeEffects& runtime) -> value::IntUnsigned {
  return value::IntUnsigned::FromInt(
      runtime.Running().generator.Get().NextValue());
}

auto UrandomSeeded(RuntimeEffects& runtime, std::int64_t seed)
    -> value::IntUnsigned {
  DrawRng& rng = runtime.Running().generator.Get();
  rng.Reseed(RandomSeed{static_cast<std::uint32_t>(seed)});
  return value::IntUnsigned::FromInt(rng.NextValue());
}

auto UrandomRange(
    RuntimeEffects& runtime, std::int64_t maxval, std::int64_t minval)
    -> value::IntUnsigned {
  const auto high = static_cast<std::uint32_t>(maxval);
  const auto low = static_cast<std::uint32_t>(minval);
  const std::uint32_t lower = std::min(high, low);
  const std::uint32_t upper = std::max(high, low);
  const std::uint64_t span = std::uint64_t{upper} - lower + 1;
  return value::IntUnsigned::FromInt(
      static_cast<std::uint32_t>(
          lower + DrawBelow(runtime.Running().generator.Get(), span)));
}

void ShufflePositions(value::DynamicArrayCore& order, RuntimeEffects& runtime) {
  const std::span positions(
      static_cast<std::uint64_t*>(order.data), order.count);
  DrawRng& rng = runtime.Running().generator.Get();
  for (std::size_t i = 0; i < positions.size(); ++i) {
    std::swap(positions[i], positions[DrawBelow(rng, i + 1)]);
  }
}

auto Random(RuntimeEffects& runtime) -> value::Int {
  return value::Int::FromInt(RandomDraw(runtime.UnseededRandomSeed()));
}

}  // namespace lyra::runtime
