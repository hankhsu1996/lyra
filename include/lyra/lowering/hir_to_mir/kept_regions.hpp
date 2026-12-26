#pragma once

#include "lyra/lowering/hir_to_mir/attempts_layout.hpp"

namespace lyra::lowering::hir_to_mir {

// Finds the region of each part laid out in `layout`, once every table has all
// that is inside it. Throws where a part keeps something among what a part
// beside it does, which a region of either would then hold.
void FindRegions(AttemptsLayout& layout);

// The region of `clocked`, the wait for its clock included.
[[nodiscard]] auto RegionOf(
    const AttemptsLayout& layout, const ClockedSequence& clocked) -> KeptRegion;

}  // namespace lyra::lowering::hir_to_mir
