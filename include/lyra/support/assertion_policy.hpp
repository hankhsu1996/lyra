#pragma once

#include <cstdint>

namespace lyra::support {

// Whether a build checks the design's assertions (LRM 16). Shared vocabulary:
// a declaration states it, the command line selects it, and AST-to-HIR acts on
// it.
enum class AssertionPolicy : std::uint8_t {
  kCheck,
  // Run the design as it runs with every assertion `$assertoff` selects turned
  // off before time zero and never turned on again (LRM 20.11): the build
  // carries none of their checking, and everything they declare stays.
  kSkip,
};

// Whether the build turns off every assertion `$assertoff` selects, for the
// whole run -- the one question every consumer asks of the policy, so the
// policy is read here and nowhere else.
[[nodiscard]] auto AssertionsDisabled(AssertionPolicy policy) -> bool;

}  // namespace lyra::support
