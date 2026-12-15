#pragma once

#include <optional>

#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/code_source.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir_transform/block_rebuild.hpp"
#include "lyra/mir_transform/pass.hpp"
#include "lyra/source/source_manager.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::mir_transform {

// Where `call`, which `code` makes at `call_at` and whose callee reports at its
// caller, was written, as `call` is handed it, added to `rebuild`: the location
// `code` was handed, where it reports at its caller itself, and otherwise the
// unit's constant for `call_at`, which then has to name a span of the source.
[[nodiscard]] auto BuildCallLocation(
    const mir::CompilationUnit& unit, const source::PresumedLocs& positions,
    const mir::CodeSource& at, const mir::CallableCode& code,
    const mir::CallExpr& call, source::SpanId call_at, BlockRebuild& rebuild)
    -> mir::ExprId;

// Hands every call of something that reports a failure of the design at its
// caller where the call was written, as its last argument: a runtime entry its
// declaration does not excuse, a body of the tool's own text, and a record's or
// a type's operation answering such an entry. It is the unit's constant for the
// call's own location, or, inside a body that reports at its caller, the one
// that body was handed, as rustc hands a `track_caller` callee the location of
// the call or the one its own caller handed it. It is stated here, once for
// every call, so that no site composing a call has to know which callees take
// one, and the verifier can hold every call to it.
auto StateCallerLocationsOnBody(
    const PassContext& context, const mir::CallableCode& code)
    -> std::optional<mir::CallableCode>;

}  // namespace lyra::mir_transform
