#pragma once

#include <optional>

#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::mir {

// Whether `call`, answering a value of `result`, hands over where the call
// was written, as its last argument: a runtime entry its declaration does not
// excuse, a body of the tool's own text -- a constructor included -- which
// reports at its caller rather than at its own lines (rustc's `track_caller`),
// and a record's or a type's own operation, which answers such an entry. The
// fact is the callee's, read off the entry's declaration or the body's code, so
// every call of it and the body itself agree.
[[nodiscard]] auto TakesCallerLocation(
    const CompilationUnit& unit, const CallExpr& call, TypeId result) -> bool;

// Whether `expr`, a node of `block`, stores a value whose type leaves what is
// stored to be held to the target's bounds, which drops what does not fit and
// reports that (LRM 7.10.5). An assignment takes its two values and nothing
// more, as a C++ `operator=` does, so where it was written is bound around it
// rather than handed to it.
[[nodiscard]] auto StoreMayDropElements(
    const CompilationUnit& unit, const Block& block, const Expr& expr) -> bool;

// The piece of source at which what `expr`, a node of `block`, does is
// reported: its own for a call that hands over where it was written, for an
// access checking the tag of a tagged union (LRM 11.9) and for one reaching an
// object through a class handle, which may be null (LRM 8.4), and the stored
// value's for a store that may drop elements. Nothing for a node that has no
// use for one.
[[nodiscard]] auto ReportSpan(
    const CompilationUnit& unit, const Block& block, const Expr& expr)
    -> std::optional<source::SpanId>;

}  // namespace lyra::mir
