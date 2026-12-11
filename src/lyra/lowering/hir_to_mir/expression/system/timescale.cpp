#include "lyra/lowering/hir_to_mir/expression/system/timescale.hpp"

#include <array>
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
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/call_operands.hpp"
#include "lyra/lowering/hir_to_mir/concatenation.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/operand.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/unit_object_access.hpp"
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

namespace {

// The name `$printtimescale` writes for the element it is about (LRM
// 20.4.2): an instance's path, which the run gives it, or the name the
// elaboration settled.
auto ElementName(
    ProcessLowerer& process, const WalkFrame& frame, hir::ExprId element)
    -> diag::Result<mir::ExprId> {
  const hir::RoutedObjectRef* instance =
      NamedInstance(process.HirBody().exprs.Get(element));
  if (instance == nullptr) return BuildStringOperand(process, frame, element);
  return BuildNameBelowInstanceExpr(
      process.Owner().Unit(), frame.Builder(),
      ScopeAtRouteEnd(process, frame, instance->id), "");
}

}  // namespace

auto LowerPrintTimescaleSystemSubroutineCall(
    ProcessLowerer& process, WalkFrame frame, const hir::CallExpr& call)
    -> diag::Result<mir::Expr> {
  const std::vector<hir::ExprId> operands = RequiredOperands(call);
  if (operands.size() != 2) {
    throw InternalError(
        "$printtimescale reaches MIR holding the element it names and the "
        "unit and precision the elaboration settles for it");
  }
  auto name = ElementName(process, frame, operands[0]);
  if (!name) return std::unexpected(std::move(name.error()));
  auto scale = BuildStringOperand(process, frame, operands[1]);
  if (!scale) return std::unexpected(std::move(scale.error()));
  const auto& unit = process.Owner().Unit();
  mir::Builder body = frame.Builder();
  const std::array<mir::ExprId, 4> parts{
      BuildStringValueExpr(unit, body, "Time scale of ("), *name,
      BuildStringValueExpr(unit, body, ") is "), *scale};
  return BuildStdoutLineCallExpr(
      process.Owner(), body, BuildStringJoin(unit, body, parts));
}

}  // namespace lyra::lowering::hir_to_mir
