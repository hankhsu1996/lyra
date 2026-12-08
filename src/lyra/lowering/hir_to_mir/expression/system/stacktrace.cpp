#include "lyra/lowering/hir_to_mir/expression/system/stacktrace.hpp"

#include <optional>
#include <string>
#include <utility>

#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

template <ExprLowerer Lowerer>
auto LowerStacktraceSystemSubroutineCall(
    const Lowerer& lowerer, const WalkFrame& frame) -> mir::Expr {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  return mir::Expr{
      .data =
          mir::CallExpr{
              .callee = mir::Direct{.target = support::BuiltinFn::kStacktrace},
              .arguments = {BuildHierarchicalNameExpr(unit, frame)}},
      .type = unit.builtins.string};
}

template auto LowerStacktraceSystemSubroutineCall(
    const ProcessLowerer&, const WalkFrame&) -> mir::Expr;
template auto LowerStacktraceSystemSubroutineCall(
    const StructuralScopeLowerer&, const WalkFrame&) -> mir::Expr;

auto LowerStacktraceSystemSubroutineCallStmt(
    const ProcessLowerer& process, const WalkFrame& frame,
    std::optional<std::string> label) -> mir::Stmt {
  mir::Builder block = frame.Builder();
  const mir::ExprId text_id =
      block.Add(LowerStacktraceSystemSubroutineCall(process, frame));
  return mir::Stmt{
      .label = std::move(label),
      .data = mir::ExprStmt{
          .expr = block.Add(
              BuildStdoutLineCallExpr(process.Owner(), block, text_id))}};
}

}  // namespace lyra::lowering::hir_to_mir
