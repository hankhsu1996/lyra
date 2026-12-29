#include "lyra/lowering/hir_to_mir/expression/system/stochastic_analysis.hpp"

#include <cstddef>
#include <cstdint>
#include <expected>
#include <optional>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/param_direction.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/call_operands.hpp"
#include "lyra/lowering/hir_to_mir/callee_interface.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/lvalue.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"  // IWYU pragma: keep
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"  // IWYU pragma: keep
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/system_subroutine.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// What one of these subroutines is declared as (LRM 20.15): how many `integer`
// inputs open its argument list, what it returns, where it is a function, and
// the types of the outputs that end the list.
struct Declaration {
  support::BuiltinFn entry;
  std::size_t inputs;
  std::optional<mir::TypeId> result;
  std::vector<mir::TypeId> outputs;
  // Whether what it answers may be a time, which is answered in the time unit
  // of the scope the call is written in.
  bool answers_a_time;
};

auto DeclarationOf(
    const mir::CompilationUnit& unit, support::StochasticAnalysisKind kind)
    -> Declaration {
  const mir::TypeId integer = unit.builtins.integer;
  const mir::TypeId status = unit.builtins.int_type;
  switch (kind) {
    case support::StochasticAnalysisKind::kInitialize:
      return {
          .entry = support::BuiltinFn::kJobQueueInitialize,
          .inputs = 3,
          .result = std::nullopt,
          .outputs = {status},
          .answers_a_time = false};
    case support::StochasticAnalysisKind::kAdd:
      return {
          .entry = support::BuiltinFn::kJobQueueAdd,
          .inputs = 3,
          .result = std::nullopt,
          .outputs = {status},
          .answers_a_time = false};
    case support::StochasticAnalysisKind::kRemove:
      return {
          .entry = support::BuiltinFn::kJobQueueRemove,
          .inputs = 1,
          .result = std::nullopt,
          .outputs = {integer, integer, status},
          .answers_a_time = false};
    case support::StochasticAnalysisKind::kFull:
      return {
          .entry = support::BuiltinFn::kJobQueueFull,
          .inputs = 1,
          .result = unit.builtins.int_type,
          .outputs = {status},
          .answers_a_time = false};
    case support::StochasticAnalysisKind::kExamine:
      return {
          .entry = support::BuiltinFn::kJobQueueExamine,
          .inputs = 2,
          .result = std::nullopt,
          .outputs = {unit.builtins.time, status},
          .answers_a_time = true};
  }
  throw InternalError("DeclarationOf: unknown StochasticAnalysisKind");
}

}  // namespace

template <ExprLowerer Lowerer>
auto LowerStochasticAnalysisSystemSubroutineCall(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& call,
    const support::StochasticAnalysisSystemSubroutineInfo& info)
    -> diag::Result<mir::Expr> {
  auto& unit_lowerer = lowerer.Owner();
  auto& unit = unit_lowerer.Unit();
  const auto& hir_exprs = lowerer.HirExprs();
  const Declaration declared = DeclarationOf(unit, info.kind);
  const std::vector<hir::ExprId> operands =
      RequiredOperands(call, declared.inputs + declared.outputs.size());

  BlockBuilder steps(frame);
  const WalkFrame& step_frame = steps.Frame();
  mir::Builder body = steps.Body();

  std::vector<mir::ExprId> arguments;
  for (std::size_t i = 0; i < declared.inputs; ++i) {
    auto input = lowerer.LowerExpr(hir_exprs.Get(operands[i]), step_frame);
    if (!input) return std::unexpected(std::move(input.error()));
    arguments.push_back(ConvertToType(
        unit, body, body.Add(*std::move(input)), unit.builtins.integer));
  }
  if (declared.answers_a_time) {
    arguments.push_back(
        mir::BuildMachineIntLiteral(
            unit, body,
            static_cast<std::int64_t>(lowerer.Resolution().unit_power)));
  }

  std::vector<CalleeFormal> formals;
  for (const mir::TypeId type : declared.outputs) {
    formals.push_back(
        {.direction = hir::ParamDirection::kOutput, .type = type});
  }
  const CompletionLayout layout =
      BuildCompletionLayout(formals, declared.result);
  const mir::TypeId payload = CompletionPayloadType(unit, layout.components);

  std::vector<CompletionWriteback> writebacks;
  for (std::size_t i = 0; i < layout.formals.size(); ++i) {
    auto target = LowerLvalue(
        lowerer, hir_exprs.Get(operands[declared.inputs + i]), step_frame);
    if (!target) return std::unexpected(std::move(target.error()));
    writebacks.push_back(
        {.target = *std::move(target),
         .component = *layout.formals[i].component,
         .type = layout.formals[i].type});
  }

  auto completion = BindCompletion(
      unit_lowerer, step_frame,
      mir::MakeRuntimeCall(
          unit, body, mir::Direct{.target = declared.entry},
          std::move(arguments), payload),
      payload, writebacks);
  if (!completion) return std::unexpected(std::move(completion.error()));
  if (!declared.result.has_value()) {
    return steps.Build(body.ReadLocal(*completion, payload));
  }
  return steps.Build(ProjectCompletionComponent(
      body, *completion, payload, kCompletionResult, *declared.result));
}

template auto LowerStochasticAnalysisSystemSubroutineCall(
    ProcessLowerer&, WalkFrame, const hir::CallExpr&,
    const support::StochasticAnalysisSystemSubroutineInfo&)
    -> diag::Result<mir::Expr>;
template auto LowerStochasticAnalysisSystemSubroutineCall(
    const StructuralScopeLowerer&, WalkFrame, const hir::CallExpr&,
    const support::StochasticAnalysisSystemSubroutineInfo&)
    -> diag::Result<mir::Expr>;

}  // namespace lyra::lowering::hir_to_mir
