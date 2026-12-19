#pragma once

#include <optional>

#include "lyra/mir/callable_code.hpp"
#include "lyra/mir_transform/pass.hpp"

namespace lyra::mir_transform {

// Marks each write of a whole value made just before its execution stops: the
// body goes from the write to a stop reading and writing nothing on the way,
// and the wait it stops at always stops and takes a write made just before it
// as it would the same write made at the stop (LRM 9.4). A target naming the
// written storage then reads what a copy made at the stop would hold, so the
// write is made leaving that target as it is, where any other write detaches
// the target first. A write reached again with no stop between, and the end of
// a body, which may return to a caller, are never marked.
auto WritesBeforeAStopOnBody(
    const PassContext& context, const mir::CallableCode& code)
    -> std::optional<mir::CallableCode>;

}  // namespace lyra::mir_transform
