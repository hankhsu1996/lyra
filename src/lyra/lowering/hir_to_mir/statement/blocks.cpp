#include "lyra/lowering/hir_to_mir/statement/blocks.hpp"

#include <cstddef>
#include <cstdint>
#include <expected>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_var.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/covergroup_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/declared_scope.hpp"
#include "lyra/lowering/hir_to_mir/expression/assignment.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/statement/disable.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// The statements `statements` begin with that each only schedule an update.
// None in a constant function call, which schedules nothing (LRM 13.4.3).
auto LeadingUpdates(
    const ProcessLowerer& process, const WalkFrame& frame,
    std::span<const hir::StmtId> statements) -> std::vector<ScheduledUpdate> {
  std::vector<ScheduledUpdate> updates;
  if (frame.IsImmediateFunctionContext()) return updates;
  const hir::ProceduralBody& body = process.HirBody();
  for (const hir::StmtId id : statements) {
    const hir::Stmt& stmt = body.stmts.Get(id);
    const auto* evaluated = std::get_if<hir::ExprStmt>(&stmt.data);
    if (evaluated == nullptr) break;
    const auto* assign = std::get_if<hir::AssignExpr>(
        &body.code.exprs.Get(evaluated->expr).data);
    if (assign == nullptr || !OnlySchedulesAnUpdate(process, *assign)) break;
    updates.push_back(ScheduledUpdate{.assign = assign, .span = stmt.span});
  }
  return updates;
}

}  // namespace

auto VariablesDeclaredBy(
    const hir::ProceduralBody& body, std::span<const hir::StmtId> statements)
    -> std::vector<hir::ProceduralVarId> {
  std::vector<hir::ProceduralVarId> declared;
  for (const hir::StmtId statement : statements) {
    if (const auto* declaration =
            std::get_if<hir::VarDeclStmt>(&body.stmts.Get(statement).data)) {
      declared.push_back(declaration->var);
    }
  }
  return declared;
}

void OpenActivationScope(
    ExprLowerer& lowerer, const WalkFrame& frame,
    std::span<const hir::ProceduralVarId> declared) {
  const auto& vars = lowerer.HirCode().procedural_vars;
  std::vector<hir::ProceduralVarId> promoted;
  for (const hir::ProceduralVarId var : declared) {
    if (vars.Get(var).lifetime_extended) {
      promoted.push_back(var);
    }
  }
  if (promoted.empty()) {
    return;
  }

  UnitLowerer& unit_lowerer = lowerer.Owner();
  mir::CompilationUnit& unit = unit_lowerer.Unit();

  // Each handle is a synthesized carrier declared in this body, before the
  // locals they stand in for, and captured (by value, owning) by any branch
  // that borrows its local. Their origins come from the unit's
  // synthesized-site allocator, the one collision-free id space every
  // synthesized carrier shares. A cell is built empty, and the local's
  // declaration initializes it where it is reached.
  const std::uint32_t site = unit_lowerer.NextSynthesizedSite();
  mir::Builder block = frame.Builder();
  for (std::size_t i = 0; i < promoted.size(); ++i) {
    const mir::TypeId cell_type = mir::ObservableCellOf(
        unit.types, unit_lowerer.TranslateType(vars.Get(promoted[i]).type));
    const mir::TypeId handle_type = unit.types.Intern(
        mir::Type{mir::PointerType{
            .pointee = cell_type,
            .ownership = mir::PointerOwnership::kShared,
            .mutability = support::Mutability::kMutable}});
    const BindingOriginId handle_origin = SynthesizedOrigin{
        .owner_site = site, .ordinal = static_cast<std::uint32_t>(i)};
    const mir::LocalId handle =
        frame.bindings->Declare(handle_origin, handle_type);
    block.AppendStmt(
        mir::LocalDeclStmt{
            .target = handle,
            .init = block.Add(
                mir::MakeCallExpr(mir::Construct{}, {}, handle_type))});
    lowerer.RecordPendingActivation(
        promoted[i],
        PromotedVarBinding{
            .handle_origin = handle_origin, .cell_type = cell_type});
  }
}

auto LowerEmptyStmt() -> diag::Result<mir::Stmt> {
  return mir::Stmt{.data = mir::EmptyStmt{}};
}

auto LowerBlockStmt(
    ProcessLowerer& process, WalkFrame frame, const hir::BlockStmt& b)
    -> diag::Result<mir::Stmt> {
  return BuildScope(
      process, frame, b.scope,
      [&](const WalkFrame& scope_frame) -> diag::Result<void> {
        const DeclaredScope& scope = process.Scopes().Get(b.scope);
        // A block the source named is part of the name everything inside it
        // reports (LRM 21.2.1.5).
        const WalkFrame block_frame = scope_frame.WithScopeName(scope.name);
        const hir::ProceduralBody& hir_proc = process.HirBody();
        OpenActivationScope(
            process, block_frame, VariablesDeclaredBy(hir_proc, b.statements));
        // A covergroup sampled where the block begins or ends samples there
        // (LRM 19.3). Its end is owed on every normal way out -- falling off
        // the end, or a jump out of the block -- and on none a departure takes.
        const ScopeBlockEvents& events = scope.block_events;
        AppendBlockEventTriggers(process, block_frame, events.at_begin);
        const NormalCleanup end{
            .emit =
                [&](const WalkFrame& at) {
                  AppendBlockEventTriggers(process, at, events.at_end);
                },
            .outer = block_frame.normal_cleanups};
        const WalkFrame inside = events.at_end.empty()
                                     ? block_frame
                                     : block_frame.WithNormalCleanup(end);
        std::span<const hir::StmtId> rest = b.statements;
        while (!rest.empty()) {
          // One update alone has none to share with, so its statement is
          // lowered as it is anywhere else.
          const std::vector<ScheduledUpdate> updates =
              LeadingUpdates(process, inside, rest);
          if (updates.size() < 2) {
            auto lowered =
                process.LowerStmt(hir_proc.stmts.Get(rest.front()), inside);
            if (!lowered) return std::unexpected(std::move(lowered.error()));
            block_frame.Builder().AppendStmt(*std::move(lowered));
            rest = rest.subspan(1);
            continue;
          }
          auto lowered = LowerUpdates(process, inside, updates);
          if (!lowered) return std::unexpected(std::move(lowered.error()));
          for (mir::Stmt& stmt : *lowered) {
            block_frame.Builder().AppendStmt(std::move(stmt));
          }
          rest = rest.subspan(updates.size());
        }
        end.emit(block_frame);
        return {};
      });
}

auto LowerStmtIntoChildScope(
    ProcessLowerer& process, WalkFrame frame, hir::StmtId hir_stmt_id)
    -> diag::Result<mir::Block> {
  mir::Block child_block;
  mir::Builder child_block_builder(child_block, frame.span);
  const WalkFrame child_frame = frame.WithBlock(&child_block);
  const hir::Stmt& hir_stmt = process.HirBody().stmts.Get(hir_stmt_id);
  auto lowered = process.LowerStmt(hir_stmt, child_frame);
  if (!lowered) {
    return std::unexpected(std::move(lowered.error()));
  }
  child_block_builder.AppendStmt(*std::move(lowered));
  return child_block;
}

}  // namespace lyra::lowering::hir_to_mir
