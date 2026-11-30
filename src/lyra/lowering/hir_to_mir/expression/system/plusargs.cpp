#include "lyra/lowering/hir_to_mir/expression/system/plusargs.hpp"

#include <expected>
#include <span>
#include <utility>

#include "lyra/base/component_index.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/call_operands.hpp"
#include "lyra/lowering/hir_to_mir/callee_interface.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/condition.hpp"
#include "lyra/lowering/hir_to_mir/lvalue.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"  // IWYU pragma: keep
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"  // IWYU pragma: keep
#include "lyra/mir/builder.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/system_subroutine.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// Where `$value$plusargs`'s completion carries the converted value, after
// whether a plusarg matched.
constexpr base::ComponentIndex kConvertedValue{1};

template <ExprLowerer Lowerer>
auto LowerTestPlusargs(
    Lowerer& lowerer, WalkFrame frame, std::span<const hir::ExprId> operands)
    -> diag::Result<mir::Expr> {
  const auto& hir_exprs = lowerer.HirExprs();
  auto& unit = lowerer.Owner().Unit();
  mir::Builder body = frame.Builder();

  auto user_or = lowerer.LowerExpr(hir_exprs.Get(operands[0]), frame);
  if (!user_or) return std::unexpected(std::move(user_or.error()));
  const mir::ExprId raw_user_id = body.Add(*std::move(user_or));
  // A packed literal / integral variable is a legal user_string here
  // (LRM 21.6); the runtime signature is on SV `string`, so the operand
  // gets the value-layer conversion.
  const mir::ExprId user_id =
      ConvertToType(unit, body, raw_user_id, unit.builtins.string);
  const mir::ExprId runtime_id =
      body.Add(BuildCurrentRuntimeCallExpr(lowerer.Owner().Unit()));
  return mir::Expr{
      .data =
          mir::CallExpr{
              .callee =
                  mir::Direct{.target = support::BuiltinFn::kTestPlusargs},
              .arguments = {runtime_id, user_id}},
      .type = unit.builtins.int_type};
}

template <ExprLowerer Lowerer>
auto LowerValuePlusargs(
    Lowerer& lowerer, WalkFrame frame, std::span<const hir::ExprId> operands)
    -> diag::Result<mir::Expr> {
  const auto& hir_exprs = lowerer.HirExprs();
  auto& unit_lowerer = lowerer.Owner();
  auto& unit = unit_lowerer.Unit();

  // A match converts the plusarg's remainder, stores it in the caller's
  // variable and answers 1; a miss answers 0 and leaves the variable
  // unmodified, with no warning (LRM 21.6). Both are steps of one block
  // expression, so the call stands wherever the source wrote it.
  BlockBuilder steps(frame);
  mir::Builder body = steps.Body();
  const WalkFrame& step_frame = steps.Frame();

  auto user_or = lowerer.LowerExpr(hir_exprs.Get(operands[0]), step_frame);
  if (!user_or) return std::unexpected(std::move(user_or.error()));
  const mir::ExprId raw_user_id = body.Add(*std::move(user_or));
  // A packed literal / integral variable is a legal user_string here
  // (LRM 21.6); the runtime signature is on SV `string`, so the operand
  // gets the value-layer conversion.
  const mir::ExprId user_id =
      ConvertToType(unit, body, raw_user_id, unit.builtins.string);

  // A plusarg is converted into an integral variable at its type, whose size
  // decides whether the value is zero-padded or truncated, and into a string
  // as text, so each has an entry.
  const hir::Expr& target_hir = hir_exprs.Get(operands[1]);
  const mir::TypeId target_type = unit_lowerer.TranslateType(target_hir.type);
  const mir::Type& target = unit.types.Get(target_type);
  mir::Direct callee{.target = support::BuiltinFn::kValuePlusargsString};
  if (target.IsIntegral()) {
    callee = mir::Direct{
        .target = support::BuiltinFn::kValuePlusargs,
        .type_arguments = {target_type}};
  } else if (!target.IsDeclaredBy(support::LibraryDecl::kString)) {
    return diag::Fail(
        target_hir.span, diag::DiagCode::kUnsupportedSubroutineArgument,
        "a '$value$plusargs' variable other than an integral or string "
        "variable is not yet supported");
  }

  const mir::TypeId payload =
      CompletionPayloadType(unit, {unit.builtins.int_type, target_type});
  const mir::ExprId runtime_id =
      body.Add(BuildCurrentRuntimeCallExpr(unit_lowerer.Unit()));
  const mir::LocalId completion = steps.Bindings().DeclareAnonymous(payload);
  body.AppendStmt(
      mir::LocalDeclStmt{
          .target = completion,
          .init = body.Add(
              mir::Expr{
                  .data =
                      mir::CallExpr{
                          .callee = std::move(callee),
                          .arguments = {runtime_id, user_id}},
                  .type = payload})});

  // The variable is formed where it is stored, so a miss evaluates nothing it
  // names and allocates nothing it reaches (LRM 7.8.7).
  mir::Block stored;
  const WalkFrame stored_frame = step_frame.WithBlock(&stored);
  auto place_or = LowerLvalue(lowerer, target_hir, stored_frame);
  if (!place_or) return std::unexpected(std::move(place_or.error()));
  auto store = AppendStores(
      unit_lowerer, stored_frame, *place_or,
      ProjectCompletionComponent(
          stored_frame.Builder(), completion, payload, kConvertedValue,
          target_type));
  if (!store) return std::unexpected(std::move(store.error()));
  body.AppendIfThen(
      ReduceToCondition(
          unit, body,
          ProjectCompletionComponent(
              body, completion, payload, kCompletionResult,
              unit.builtins.int_type)),
      std::move(stored));

  return steps.Build(ProjectCompletionComponent(
      body, completion, payload, kCompletionResult, unit.builtins.int_type));
}

}  // namespace

template <ExprLowerer Lowerer>
auto LowerPlusargsSystemSubroutineCall(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& call,
    const support::PlusargsSystemSubroutineInfo& info)
    -> diag::Result<mir::Expr> {
  switch (info.kind) {
    case support::PlusargsKind::kTest: {
      // $test$plusargs(user_string) -- LRM 21.6.
      return LowerTestPlusargs(lowerer, frame, RequiredOperands(call, 1));
    }
    case support::PlusargsKind::kValue: {
      // $value$plusargs(user_string, variable) -- LRM 21.6.
      return LowerValuePlusargs(lowerer, frame, RequiredOperands(call, 2));
    }
  }
  throw InternalError(
      "LowerPlusargsSystemSubroutineCall: unknown PlusargsKind");
}

template auto LowerPlusargsSystemSubroutineCall(
    ProcessLowerer&, WalkFrame, const hir::CallExpr&,
    const support::PlusargsSystemSubroutineInfo&) -> diag::Result<mir::Expr>;
template auto LowerPlusargsSystemSubroutineCall(
    const StructuralScopeLowerer&, WalkFrame, const hir::CallExpr&,
    const support::PlusargsSystemSubroutineInfo&) -> diag::Result<mir::Expr>;

}  // namespace lyra::lowering::hir_to_mir
