#pragma once

#include <optional>

#include "lyra/mir/callable_code.hpp"
#include "lyra/mir_transform/pass.hpp"

namespace lyra::mir_transform {

// Writes the parts of one packed variable that neighbouring statements write
// as one run of bits, as GCC's store merging widens stores standing next to
// each other, so what waits on the variable is told once. The parts lie apart
// and their positions are known before the program runs, so every bit that
// changed one at a time still changes; and the values are computed first, which
// gives each what it had where it stood, since a statement reading bits an
// earlier one wrote ends the group before it.
//
// Each of the writes is an update of its own (LRM 4.3), which a wait asking
// something of the variable as it changes could tell from one. Who waits is
// known only while the program runs, so the variable is asked first, and the
// statements run as they are written where it answers that they have to.
auto MergeWritesOnBody(
    const PassContext& context, const mir::CallableCode& code)
    -> std::optional<mir::CallableCode>;

}  // namespace lyra::mir_transform
