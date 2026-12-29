#include "lyra/lowering/hir_to_mir/expression/system/stacktrace.hpp"

#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

template <ExprLowerer Lowerer>
auto LowerStacktraceSystemSubroutineCall(
    const Lowerer& lowerer, const WalkFrame& frame) -> mir::Expr {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  return mir::MakeCallExpr(
      mir::Direct{.target = support::BuiltinFn::kStacktrace},
      {BuildHierarchicalNameExpr(unit, frame)}, unit.builtins.string);
}

template auto LowerStacktraceSystemSubroutineCall(
    const ProcessLowerer&, const WalkFrame&) -> mir::Expr;
template auto LowerStacktraceSystemSubroutineCall(
    const StructuralScopeLowerer&, const WalkFrame&) -> mir::Expr;

auto LowerStacktraceSystemSubroutineCallStmt(
    const ProcessLowerer& process, const WalkFrame& frame) -> mir::Stmt {
  mir::Builder block = frame.Builder();
  const mir::ExprId text_id =
      block.Add(LowerStacktraceSystemSubroutineCall(process, frame));
  return mir::Stmt{
      .data = mir::ExprStmt{
          .expr = block.Add(
              BuildStdoutLineCallExpr(process.Owner(), block, text_id))}};
}

}  // namespace lyra::lowering::hir_to_mir
