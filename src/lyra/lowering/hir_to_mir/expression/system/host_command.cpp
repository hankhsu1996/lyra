#include "lyra/lowering/hir_to_mir/expression/system/host_command.hpp"

#include <expected>
#include <optional>
#include <utility>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/lowering/hir_to_mir/call_operands.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/operand.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"  // IWYU pragma: keep
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

template <ExprLowerer Lowerer>
auto LowerHostCommandSystemSubroutineCall(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& call)
    -> diag::Result<mir::Expr> {
  auto& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();

  const std::optional<hir::ExprId> command = OptionalOperand(call, 0);
  std::vector<mir::ExprId> args;
  if (command) {
    auto line = BuildStringOperand(lowerer, frame, *command);
    if (!line) return std::unexpected(std::move(line.error()));
    args.push_back(*line);
  }

  return mir::MakeRuntimeCall(
      unit, block,
      mir::Direct{
          .target = command ? support::BuiltinFn::kRunHostCommand
                            : support::BuiltinFn::kRunNullHostCommand},
      std::move(args), unit.builtins.int_type);
}

auto LowerHostCommandSystemSubroutineCallStmt(
    ProcessLowerer& process, WalkFrame frame, const hir::CallExpr& call)
    -> diag::Result<mir::Stmt> {
  auto run = LowerHostCommandSystemSubroutineCall(process, frame, call);
  if (!run) return std::unexpected(std::move(run.error()));
  return mir::Stmt{
      .data = mir::ExprStmt{.expr = frame.Builder().Add(*std::move(run))}};
}

template auto LowerHostCommandSystemSubroutineCall(
    ProcessLowerer&, WalkFrame, const hir::CallExpr&)
    -> diag::Result<mir::Expr>;
template auto LowerHostCommandSystemSubroutineCall(
    const StructuralScopeLowerer&, WalkFrame, const hir::CallExpr&)
    -> diag::Result<mir::Expr>;

}  // namespace lyra::lowering::hir_to_mir
