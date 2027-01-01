#pragma once

#include <cstdint>

namespace lyra::support {

// Whether a build samples the design's covergroups (LRM 19). Shared vocabulary:
// a declaration states it, the command line selects it, and AST-to-HIR acts on
// it.
enum class CovergroupPolicy : std::uint8_t {
  kSample,
  // Run the design as it runs with every covergroup stopped as it is made and
  // never started again (LRM 19.8), and write no coverage database: the build
  // carries nothing only a sample evaluates, and everything a covergroup
  // declares stays.
  kSkip,
};

// Whether the build keeps every covergroup stopped for the whole run.
[[nodiscard]] auto CovergroupsStopped(CovergroupPolicy policy) -> bool;

}  // namespace lyra::support
