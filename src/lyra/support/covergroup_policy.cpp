#include "lyra/support/covergroup_policy.hpp"

#include "lyra/base/internal_error.hpp"

namespace lyra::support {

auto CovergroupsStopped(CovergroupPolicy policy) -> bool {
  switch (policy) {
    case CovergroupPolicy::kSample:
      return false;
    case CovergroupPolicy::kSkip:
      return true;
  }
  throw InternalError("CovergroupsStopped: unknown covergroup policy");
}

}  // namespace lyra::support
