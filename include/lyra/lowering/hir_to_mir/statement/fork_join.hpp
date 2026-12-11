#pragma once

// Lowering of `fork ... join[_any|_none]` (LRM 9.3.2). Each branch is a
// closure built in the fork's scope, and every variable it names that a scope
// around it declares -- the fork's own block items among them -- is reached
// through that variable's own storage, which the scope and every branch share
// (LRM 6.21).

#include <optional>
#include <string>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/stmt.hpp"

namespace lyra::lowering::hir_to_mir {

auto LowerForkStmt(
    ProcessLowerer& process, WalkFrame frame, std::optional<std::string> label,
    const hir::ForkStmt& f) -> diag::Result<mir::Stmt>;

auto LowerWaitForkStmt(
    ProcessLowerer& process, WalkFrame frame, std::optional<std::string> label)
    -> diag::Result<mir::Stmt>;

auto LowerDisableForkStmt(
    ProcessLowerer& process, WalkFrame frame, std::optional<std::string> label)
    -> diag::Result<mir::Stmt>;

}  // namespace lyra::lowering::hir_to_mir
