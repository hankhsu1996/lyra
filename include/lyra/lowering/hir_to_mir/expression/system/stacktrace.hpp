#pragma once

#include <optional>
#include <string>

#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/stmt.hpp"

namespace lyra::lowering::hir_to_mir {

// `$stacktrace` called as a function (LRM 20.17.2): the SV `string` the
// runtime makes of the hierarchical name of the scope the call is written in
// and of where it is written. It reads where the call is and sequences
// nothing, so it is legal wherever a function call is and one template serves
// both pass classes.
template <ExprLowerer Lowerer>
[[nodiscard]] auto LowerStacktraceSystemSubroutineCall(
    const Lowerer& lowerer, const WalkFrame& frame) -> mir::Expr;

// `$stacktrace` called as a task (LRM 20.17.2): the same text, written to
// standard output as a line, as `$display` writes one.
[[nodiscard]] auto LowerStacktraceSystemSubroutineCallStmt(
    const ProcessLowerer& process, const WalkFrame& frame,
    std::optional<std::string> label) -> mir::Stmt;

}  // namespace lyra::lowering::hir_to_mir
