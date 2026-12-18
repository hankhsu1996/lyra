#pragma once

#include "lyra/base/id.hpp"

namespace lyra::hir {

// Identity of a DPI-C import (LRM 35.4) among its compilation unit's foreign
// imports. A bodyless external callable, distinct from a body-bearing
// structural subroutine.
struct ForeignImportIdTag {
  static constexpr bool kStableWithinBody = true;
};
using ForeignImportId = base::Id<ForeignImportIdTag>;

}  // namespace lyra::hir
