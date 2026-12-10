#include "lyra/lowering/hir_to_mir/expression/system/timescale.hpp"

#include <cstddef>
#include <expected>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/source_span.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/lowering/hir_to_mir/call_operands.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/operand.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

auto LowerTimeFormatSystemSubroutineCall(
    ProcessLowerer& process, WalkFrame frame, const hir::CallExpr& call,
    diag::SourceSpan span) -> diag::Result<mir::Expr> {
  mir::Builder body = frame.Builder();
  const auto& args = call.arguments;
  if (!args.empty() && args.size() != 4) {
    // LRM 20.4.3.
    return diag::Fail(
        span, diag::DiagCode::kUnsupportedSubroutineArgument,
        "'$timeformat' takes either no arguments or exactly four");
  }

  const auto& unit = process.Owner().Unit();
  const mir::ExprId runtime_id =
      body.Add(BuildCurrentRuntimeCallExpr(process.Owner().Unit()));
  // Every argument but the suffix is a number the runtime keeps as its own
  // setting (LRM 20.4.3).
  constexpr std::size_t kSuffixPosition = 2;
  const std::vector<hir::ExprId> operands = RequiredOperands(call);
  std::vector<mir::ExprId> call_args;
  for (std::size_t i = 0; i < operands.size(); ++i) {
    auto value = i == kSuffixPosition
                     ? BuildStringOperand(process, frame, operands[i])
                     : BuildMachineIntOperand(process, frame, operands[i]);
    if (!value) return std::unexpected(std::move(value.error()));
    call_args.push_back(*value);
  }

  const support::BuiltinFn builtin = args.empty()
                                         ? support::BuiltinFn::kResetTimeFormat
                                         : support::BuiltinFn::kSetTimeFormat;
  return mir::Expr{
      .data =
          mir::CallExpr{
              .callee = mir::Direct{.target = builtin, .receiver = runtime_id},
              .arguments = std::move(call_args)},
      .type = unit.builtins.void_type};
}

auto LowerPrintTimescaleSystemSubroutineCall(
    ProcessLowerer& process, WalkFrame frame, const hir::CallExpr& call)
    -> diag::Result<mir::Expr> {
  mir::Builder body = frame.Builder();
  if (call.arguments.size() != 1 || !call.arguments.front().has_value()) {
    throw InternalError(
        "$printtimescale reaches MIR holding the line it writes, which the "
        "elaboration settles");
  }
  auto line = process.LowerExpr(
      process.HirBody().exprs.Get(*call.arguments.front()), frame);
  if (!line) return std::unexpected(std::move(line.error()));
  const mir::ExprId text_id = body.Add(*std::move(line));
  return BuildStdoutLineCallExpr(process.Owner(), body, text_id);
}

}  // namespace lyra::lowering::hir_to_mir
