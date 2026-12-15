#include "lyra/lowering/hir_to_mir/expression/system/sformat.hpp"

#include <cstddef>
#include <cstdint>
#include <expected>
#include <optional>
#include <string>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/call_operands.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/lvalue.hpp"
#include "lyra/lowering/hir_to_mir/print_items.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"  // IWYU pragma: keep
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/system_subroutine.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// What a format yields for a destination of type `destination`: for a string,
// the string its text makes, as a string literal assigned to one is (LRM
// 6.16); for any other type, the text, of which the destination keeps what a
// conversion keeps (LRM 5.9).
auto FormattedAsFor(const mir::CompilationUnit& unit, mir::TypeId destination)
    -> FormattedAs {
  return unit.types.Get(destination).IsDeclaredBy(support::LibraryDecl::kString)
             ? FormattedAs::kString
             : FormattedAs::kText;
}

template <ExprLowerer Lowerer>
auto BuildSFormatCallExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& call,
    const support::SFormatSystemSubroutineInfo& info, std::size_t arg_offset,
    FormattedAs as) -> diag::Result<mir::Expr> {
  // LRM 21.3.3: `$sformat` / `$sformatf` read one argument as the format
  // string and no other, while `$swrite` reads its list as the display tasks
  // do.
  if (info.expects_format_string) {
    return BuildFormatStringTextExpr(lowerer, frame, call, arg_offset, as);
  }

  auto items_or =
      BuildDisplayListPrintItems(lowerer, frame, call, info.radix, arg_offset);
  if (!items_or) return std::unexpected(std::move(items_or.error()));

  auto& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  const auto time_unit_power =
      static_cast<std::int64_t>(lowerer.Resolution().unit_power);
  const mir::ExprId items_array =
      block.Add(BuildPrintItemsArray(unit, block, *items_or, time_unit_power));

  return BuildFormatCallExpr(unit, block, items_array, as);
}

}  // namespace

template <ExprLowerer Lowerer>
auto LowerSFormatSystemSubroutineCall(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& call,
    const support::SFormatSystemSubroutineInfo& info)
    -> diag::Result<mir::Expr> {
  if (info.has_output_arg) {
    throw InternalError(
        "LowerSFormatSystemSubroutineCall: $sformat / $swrite reached "
        "expression-position lowering; slang's task binding should reject "
        "them outside statement position");
  }
  // LRM 21.3.3: `$sformatf` returns the text as a string, which holds no
  // zero character (LRM 6.16).
  return BuildSFormatCallExpr(
      lowerer, frame, call, info, 0, FormattedAs::kString);
}

auto LowerSFormatSystemSubroutineCallStmt(
    ProcessLowerer& process, WalkFrame frame, std::optional<std::string> label,
    const hir::CallExpr& call, const support::SFormatSystemSubroutineInfo& info)
    -> diag::Result<mir::Stmt> {
  const auto& hir_proc = process.HirBody();
  mir::Builder block = frame.Builder();

  if (!info.has_output_arg) {
    auto call_expr_or =
        BuildSFormatCallExpr(process, frame, call, info, 0, FormattedAs::kText);
    if (!call_expr_or) return std::unexpected(std::move(call_expr_or.error()));
    const mir::ExprId expr_id = block.Add(*std::move(call_expr_or));
    return mir::Stmt{
        .label = std::move(label), .data = mir::ExprStmt{.expr = expr_id}};
  }

  // $sformat / $swrite write into their first operand (LRM 21.3.3); the
  // format and its items follow.
  const std::vector<hir::ExprId> operands = RequiredLeadingOperands(call, 1);

  // Writing the text may take several steps, where what it is written to is
  // a join of destinations, so the statement is a block of them.
  BlockBuilder steps(frame);
  mir::Builder body = steps.Body();
  auto out_or =
      LowerLvalue(process, hir_proc.exprs.Get(operands[0]), steps.Frame());
  if (!out_or) return std::unexpected(std::move(out_or.error()));
  const mir::TypeId out_type =
      process.Owner().TranslateType(hir_proc.exprs.Get(operands[0]).type);

  auto call_expr_or = BuildSFormatCallExpr(
      process, steps.Frame(), call, info, 1,
      FormattedAsFor(process.Owner().Unit(), out_type));
  if (!call_expr_or) return std::unexpected(std::move(call_expr_or.error()));
  const mir::ExprId call_id = body.Add(*std::move(call_expr_or));

  // LRM 21.3.3: the formatted text reaches output_var under the LRM 5.9
  // string-literal assignment rules.
  const mir::ExprId value_id =
      ConvertToType(process.Owner().Unit(), body, call_id, out_type);

  auto stored = AppendStores(process.Owner(), steps.Frame(), *out_or, value_id);
  if (!stored) return std::unexpected(std::move(stored.error()));
  mir::Stmt stmt = steps.BuildStatement();
  stmt.label = std::move(label);
  return stmt;
}

template auto LowerSFormatSystemSubroutineCall(
    ProcessLowerer&, WalkFrame, const hir::CallExpr&,
    const support::SFormatSystemSubroutineInfo&) -> diag::Result<mir::Expr>;
template auto LowerSFormatSystemSubroutineCall(
    const StructuralScopeLowerer&, WalkFrame, const hir::CallExpr&,
    const support::SFormatSystemSubroutineInfo&) -> diag::Result<mir::Expr>;

}  // namespace lyra::lowering::hir_to_mir
