#include "lyra/lowering/hir_to_mir/static_cell_bring_up.hpp"

#include <cstddef>
#include <cstdint>
#include <optional>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/overloaded.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/statement/disable.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/enclosing_hops.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/mutability.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// Calls `fn` on the library object lying at `object`, with `arguments`
// everything it takes but the running simulation.
void CallOn(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId object,
    support::BuiltinFn fn, std::vector<mir::ExprId> arguments) {
  block.AppendStmt(
      mir::ExprStmt{
          .expr = block.Add(
              mir::MakeRuntimeCall(
                  unit, block, mir::Direct{.target = fn, .receiver = object},
                  std::move(arguments), unit.builtins.void_type))});
}

// Calls `fn` on what the cell `binding` binds holds, where `frame` lowers.
void CallOnCell(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const StaticCellBinding& binding, support::BuiltinFn fn,
    std::vector<mir::ExprId> arguments) {
  mir::Builder block = frame.Builder();
  const mir::ExprId cell = block.Add(BuildStaticStorageAccess(
      unit, frame, binding.home, binding.cell_type, mir::EnclosingHops{}));
  CallOn(unit, block, cell, fn, std::move(arguments));
}

}  // namespace

void InstallEvaluationTable(
    const mir::CompilationUnit& unit, const WalkFrame& frame, mir::ExprId place,
    mir::TypeId table_type, const EvaluationTableCell& table) {
  mir::Builder block = frame.Builder();
  const mir::TypeId pointer = mir::BorrowedPointerTo(
      unit.types, table_type, support::Mutability::kMutable);
  CallOn(
      unit, block, place, support::BuiltinFn::kEvaluationTableInstall,
      {mir::BuildMachineWord(unit, block, table.words),
       mir::BuildMachineWord(unit, block, table.queues),
       mir::BuildMachineWord(unit, block, table.inner.size())});
  if (table.keeps_values) {
    CallOn(
        unit, block, place, support::BuiltinFn::kEvaluationTableKeepValues, {});
  }
  for (std::size_t at = 0; at < table.inner.size(); ++at) {
    const mir::ExprId inner = block.Add(
        mir::MakeCallExpr(
            mir::Direct{
                .target = support::BuiltinFn::kEvaluationTableInner,
                .receiver = place},
            {mir::BuildMachineWord(unit, block, at)}, pointer));
    const mir::LocalId held = DeclareLocal(frame, inner);
    InstallEvaluationTable(
        unit, frame,
        block.Add(
            mir::MakeDerefExpr(block.ReadLocal(held, pointer), table_type)),
        table_type, table.inner[at]);
  }
}

namespace {

// The address of the disable target of the block the label of `control`'s
// statement makes around it (LRM 9.3.5), null where it has no label. The
// statement stands directly in that block.
auto LabelTarget(
    ProcessLowerer& process, const hir::ControlledAssertionDecl& decl,
    const WalkFrame& frame, const AssertionControlCell& control)
    -> mir::ExprId {
  if (!decl.name.empty()) {
    if (const std::optional<StaticStorageHome>& target =
            process.Scopes().Get(control.within.back()).disable_target) {
      return CancellationTarget(process, frame, *target);
    }
  }
  return frame.Builder().Add(
      mir::Expr{
          .data = mir::NullLiteral{},
          .type = ActivationPositionType(process.Owner().Unit().types)});
}

// States what a statement's control is for -- the type and directive the
// assertion control tasks select it by (LRM 20.11), which also say what it
// keeps, the label a `disable` names the statement by (LRM 16.4.4), and where
// the statement is written (LRM 39.3.2) -- where its storage is constructed, so
// that it answers as what it is to whatever reaches it first, an initializer of
// another instance among them.
void DescribeAssertionControl(
    ProcessLowerer& process, const hir::ProceduralBody& body,
    const WalkFrame& construct_frame, const StaticCellBinding& binding,
    const AssertionControlCell& control) {
  const mir::CompilationUnit& unit = process.Owner().Unit();
  mir::Builder block = construct_frame.Builder();
  const hir::ControlledAssertionDecl& decl =
      body.controlled_assertions.Get(control.assertion);
  CallOnCell(
      unit, construct_frame, binding,
      support::BuiltinFn::kAssertionControlDescribe,
      {mir::BuildMachineWord(
           unit, block, static_cast<std::uint64_t>(decl.type)),
       mir::BuildMachineWord(
           unit, block,
           decl.directive.has_value()
               ? static_cast<std::uint64_t>(*decl.directive)
               : 0),
       LabelTarget(process, decl, construct_frame, control),
       BuildSourceLocationIn(unit, construct_frame, decl.span)});
}

// Makes a statement's control one the assertion control tasks select (LRM
// 20.11), before any initializer can run a task (LRM 10.5): held by the
// instance whose storage it is or, for a class's, a run-time class's or a
// package's, by none, and within each named scope it stands in, which owns a
// disable target that a task naming the scope reaches it through.
void RegisterAssertionControl(
    ProcessLowerer& process, const WalkFrame& resolve_frame,
    const StaticCellBinding& binding, const AssertionControlCell& control) {
  mir::CompilationUnit& unit = process.Owner().Unit();
  mir::Builder block = resolve_frame.Builder();
  std::visit(
      Overloaded{
          [&](const InstanceFieldHome&) {
            const mir::ExprId instance =
                block.Read(block.Add(MakeSelfRefExpr(resolve_frame)));
            CallOnCell(
                unit, resolve_frame, binding,
                support::BuiltinFn::kAssertionControlRegisterIn, {instance});
          },
          // One a class, a run-time class or the program holds stands on no
          // instance.
          [&](const ClassCellHome&) {
            CallOnCell(
                unit, resolve_frame, binding,
                support::BuiltinFn::kAssertionControlRegister, {});
          },
          [&](const UnitCellHome&) {
            CallOnCell(
                unit, resolve_frame, binding,
                support::BuiltinFn::kAssertionControlRegister, {});
          },
          [&](const RunTimeClassStaticsHome&) {
            CallOnCell(
                unit, resolve_frame, binding,
                support::BuiltinFn::kAssertionControlRegister, {});
          }},
      binding.home);
  for (const hir::ProceduralScopeId scope : control.within) {
    const std::optional<StaticStorageHome>& target =
        process.Scopes().Get(scope).disable_target;
    if (!target.has_value()) continue;
    CallOnCell(
        unit, resolve_frame, binding,
        support::BuiltinFn::kAssertionControlRegisterWithin,
        {CancellationTarget(process, resolve_frame, *target)});
  }
}

}  // namespace

void BringUpStaticCell(
    ProcessLowerer& process, const hir::ProceduralBody& body,
    const StorageBringUp& bring_up, const StaticCellBinding& binding) {
  const mir::CompilationUnit& unit = process.Owner().Unit();
  const WalkFrame& construct = bring_up.construct;
  const auto start_as = [&](mir::ExprId value) {
    mir::Builder block = construct.Builder();
    const mir::ExprId cell = block.Add(BuildStaticStorageAccess(
        unit, construct, binding.home, binding.cell_type,
        mir::EnclosingHops{}));
    block.AppendStmt(
        mir::ExprStmt{
            .expr =
                block.Add(mir::MakeAssignExpr(unit.builtins, cell, value))});
  };
  const auto start_at_zero = [&] {
    start_as(mir::BuildMachineWord(unit, construct.Builder(), 0));
  };
  std::visit(
      Overloaded{
          [&](const AssertionControlCell& control) {
            const diag::FailureContext at(
                body.controlled_assertions.Get(control.assertion).span);
            DescribeAssertionControl(
                process, body, bring_up.construct, binding, control);
            RegisterAssertionControl(
                process, bring_up.resolve, binding, control);
          },
          // No attempt is in flight before the first tick.
          [&](const AttemptsTableCell& cell) {
            std::visit(
                Overloaded{
                    [&](const AttemptsGenerationCell&) { start_at_zero(); },
                    [&](const AttemptsTickedCell&) { start_at_zero(); },
                    [&](const AttemptsStepDueCell&) { start_at_zero(); },
                    [&](const AttemptsSteppedAtCell&) { start_at_zero(); },
                    [&](const AttemptsInFlightCell&) {
                      start_as(construct.Builder().Add(
                          mir::MakeCallExpr(
                              mir::Direct{
                                  .target = support::BuiltinFn::kEventNew},
                              {}, unit.builtins.event)));
                    },
                    [](const KeptValueCell&) {},
                    [&](const EvaluationTableCell& table) {
                      mir::Builder block = construct.Builder();
                      InstallEvaluationTable(
                          unit, construct,
                          block.Add(BuildStaticStorageAccess(
                              unit, construct, binding.home, binding.cell_type,
                              mir::EnclosingHops{})),
                          binding.cell_type, table);
                    }},
                cell.of);
          },
          // A history is filled where the scope keeps its sampled value
          // functions' histories, once what they read is armed.
          [](const SampledHistoryCell&) {},
          [&](const CancellableBodyCell& cancellable) {
            PlaceCancellationTargets(process, construct, cancellable);
          },
          // The process stands inside no scope before it runs.
          [&](const ProcessPositionCell&) {
            start_as(construct.Builder().Add(
                mir::Expr{
                    .data = mir::NullLiteral{}, .type = binding.cell_type}));
          },
          [&](const ProcessActivationCell&) {
            EnrollProcessActivation(process, construct);
          }},
      binding.of);
}

}  // namespace lyra::lowering::hir_to_mir
