#include "lyra/runtime/sampled_history.hpp"

#include "lyra/base/internal_error.hpp"

namespace lyra::runtime {

void SampledHistoryReachedBeforeActivation() {
  throw InternalError(
      "SampledHistory: a history was reached before the design activated it, "
      "so it holds no default sampled value to answer with");
}

void SampledHistoryReadBeyondItsDepth() {
  throw InternalError(
      "SampledHistory::At: a read reaches a tick this history was not "
      "declared deep enough to keep");
}

}  // namespace lyra::runtime
