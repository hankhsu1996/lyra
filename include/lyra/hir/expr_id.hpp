#pragma once

#include "lyra/base/id.hpp"

namespace lyra::hir {

struct ExprIdTag {
  static constexpr bool kStableWithinBody = true;
};
using ExprId = base::Id<ExprIdTag>;

}  // namespace lyra::hir
