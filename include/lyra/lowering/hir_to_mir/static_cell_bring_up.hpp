#pragma once

#include "lyra/hir/procedural_body.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

// Brings up a cell one body keeps past an activation in the phases
// `StorageBringUp` names: a statement's assertion control, described as it is
// built and registered for the control tasks to select (LRM 20.11), what its
// attempts keep from one tick to the next, and what a `disable` finds the
// executions standing inside a named block or a task by (LRM 9.6.2).
void BringUpStaticCell(
    ProcessLowerer& process, const hir::ProceduralBody& body,
    const StorageBringUp& bring_up, const StaticCellBinding& binding);

// Installs the table lying at `place`, a `table_type`, as `table` describes it,
// and every one inside it.
void InstallEvaluationTable(
    const mir::CompilationUnit& unit, const WalkFrame& frame, mir::ExprId place,
    mir::TypeId table_type, const EvaluationTableCell& table);

}  // namespace lyra::lowering::hir_to_mir
