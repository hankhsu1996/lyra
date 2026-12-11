#include "lyra/lowering/hir_to_mir/expression/system/host_command.hpp"

#include <expected>
#include <optional>
#include <string>
#include <utility>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/lowering/hir_to_mir/call_operands.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/operand.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

auto LowerHostCommandSystemSubroutineCall(
    ProcessLowerer& process, WalkFrame frame, const hir::CallExpr& call)
    -> diag::Result<mir::Expr> {
  auto& unit = process.Owner().Unit();
  mir::Builder block = frame.Builder();

  const std::optional<hir::ExprId> command = OptionalOperand(call, 0);
  std::vector<mir::ExprId> args;
  if (command) {
    auto line = BuildStringOperand(process, frame, *command);
    if (!line) return std::unexpected(std::move(line.error()));
    // Only a form that actually runs a command reaches the engine, and only to
    // publish the design's own pending output before a child process can write
    // over it; the null command runs nothing and observes the host alone.
    args.push_back(
        block.Add(BuildCurrentRuntimeCallExpr(process.Owner().Unit())));
    args.push_back(*line);
  }

  return mir::Expr{
      .data =
          mir::CallExpr{
              .callee =
                  mir::Direct{
                      .target = command
                                    ? support::BuiltinFn::kRunHostCommand
                                    : support::BuiltinFn::kRunNullHostCommand},
              .arguments = std::move(args)},
      .type = unit.builtins.int_type};
}

auto LowerHostCommandSystemSubroutineCallStmt(
    ProcessLowerer& process, WalkFrame frame, std::optional<std::string> label,
    const hir::CallExpr& call) -> diag::Result<mir::Stmt> {
  auto run = LowerHostCommandSystemSubroutineCall(process, frame, call);
  if (!run) return std::unexpected(std::move(run.error()));
  return mir::Stmt{
      .label = std::move(label),
      .data = mir::ExprStmt{.expr = frame.Builder().Add(*std::move(run))}};
}

}  // namespace lyra::lowering::hir_to_mir
