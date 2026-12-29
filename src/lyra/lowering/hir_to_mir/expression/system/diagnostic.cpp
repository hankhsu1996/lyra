#include "lyra/lowering/hir_to_mir/expression/system/diagnostic.hpp"

#include <cstddef>
#include <cstdint>
#include <expected>
#include <utility>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/control.hpp"
#include "lyra/lowering/hir_to_mir/print_items.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/system_subroutine.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// The report a severity task makes: its message formatted from the items at
// `items_offset` on, with decimal as the bare-argument radix (LRM 20.10,
// 21.2.1.4), handed to the diagnostic dispatcher at the severity `entries`
// names.
auto BuildReportCall(
    ProcessLowerer& process, const WalkFrame& frame, const hir::CallExpr& call,
    support::ReportEntries entries, std::size_t items_offset)
    -> diag::Result<mir::Expr> {
  auto items_or = BuildDisplayListPrintItems(
      process, frame, call, support::PrintRadix::kDecimal, items_offset);
  if (!items_or) return std::unexpected(std::move(items_or.error()));
  auto& unit = process.Owner().Unit();
  mir::Builder block = frame.Builder();
  const auto time_unit_power =
      static_cast<std::int64_t>(process.Resolution().unit_power);
  const mir::ExprId items_array =
      block.Add(BuildPrintItemsArray(unit, block, *items_or, time_unit_power));
  const mir::ExprId text_id = block.Add(
      BuildFormatCallExpr(unit, block, items_array, FormattedAs::kText));
  const mir::ExprId diagnostic_id =
      block.Add(BuildDiagnosticCallExpr(unit, block));
  return BuildReportCallExpr(unit, frame, entries, diagnostic_id, text_id);
}

}  // namespace

auto LowerDiagnosticSystemSubroutineCall(
    ProcessLowerer& process, WalkFrame frame, const hir::CallExpr& call,
    const support::DiagnosticSystemSubroutineInfo& info)
    -> diag::Result<mir::Expr> {
  return BuildReportCall(process, frame, call, info.report, 0);
}

auto LowerFatalSystemSubroutineCall(
    ProcessLowerer& process, WalkFrame frame, const hir::CallExpr& call)
    -> diag::Result<mir::Expr> {
  // $fatal takes its first argument as the finish number (LRM 20.10), held in
  // a local before the message's arguments are evaluated, and ends the run
  // with an implicit $finish after the report. The report is a statement of
  // its own, and the $finish is this lowering's expression, which departs from
  // the calling execution rather than returning.
  auto finish_number = BuildFinishNumber(process, frame, call);
  if (!finish_number) return std::unexpected(std::move(finish_number.error()));
  const mir::ExprId held = EvaluatedOnce(frame, *finish_number);
  auto reported = BuildReportCall(
      process, frame, call, support::kFatalReport,
      call.arguments.empty() ? 0 : 1);
  if (!reported) return std::unexpected(std::move(reported.error()));
  mir::Builder block = frame.Builder();
  block.AppendStmt(mir::ExprStmt{.expr = block.Add(*std::move(reported))});
  return BuildEndRunCall(process, block, support::BuiltinFn::kFinish, held);
}

}  // namespace lyra::lowering::hir_to_mir
