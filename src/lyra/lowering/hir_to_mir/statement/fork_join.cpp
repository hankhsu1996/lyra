#include "lyra/lowering/hir_to_mir/statement/fork_join.hpp"

#include <expected>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/lowering/hir_to_mir/closure_builder.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/statement/blocks.hpp"
#include "lyra/lowering/hir_to_mir/statement/disable.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/callable_bounds.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// What a join mode dispatches to (LRM 9.3.2, Table 9-1): the entry that spawns
// the branches under that mode's wait condition, and whether the process that
// ran the fork waits for the condition at all -- every branch for `join`, the
// first of them for `join_any`, nothing for `join_none`. Both follow from the
// mode alone.
struct JoinDispatch {
  support::BuiltinFn callee;
  bool parent_waits;
};

auto DispatchForJoinMode(hir::JoinMode mode) -> JoinDispatch {
  switch (mode) {
    case hir::JoinMode::kAll:
      return {.callee = support::BuiltinFn::kForkWaitAll, .parent_waits = true};
    case hir::JoinMode::kAny:
      return {
          .callee = support::BuiltinFn::kForkWaitFirst, .parent_waits = true};
    case hir::JoinMode::kNone:
      return {.callee = support::BuiltinFn::kSpawnAll, .parent_waits = false};
  }
  throw InternalError("DispatchForJoinMode: unknown hir::JoinMode");
}

// LRM 9.3.2: a fork is a block whose block_item_declarations are variables of
// the block, initialized at block entry -- in the parent, before any branch
// spawns -- and named by every branch as any variable of an enclosing scope is.
// The fork's block declares them, and its last statement is the mode's dispatch
// call. The branches cross as one machine array after the runtime handle, the
// way every sequence of same-typed operands crosses; each target reads that
// array in its own spelling -- a fixed-length value on one, a
// length-and-address pair on the other -- so neither spelling is stated here.
// Every mode's call yields nothing, so the modes differ only in whether the
// parent awaits it. In a body that runs as a function call, where only
// `join_none` can be written, the block first asks whether the thread calling
// it may schedule past the call's return (LRM 13.4.4).
auto LowerForkInto(
    ProcessLowerer& process, const WalkFrame& scope_frame,
    const hir::ForkStmt& f) -> diag::Result<void> {
  const hir::ProceduralBody& hir_proc = process.HirBody();
  // A fork the source named is part of the hierarchical name of everything
  // lexically inside it (LRM 23.9 lists a fork-join block among the constructs
  // that define a scope) -- the block items, which run in this execution
  // context, and every branch, which runs in its own.
  const WalkFrame fork_frame =
      scope_frame.WithScopeName(process.Scopes().Get(f.scope).name);
  mir::Builder fork_block_builder = fork_frame.Builder();
  AppendScheduleAfterReturnRequirement(process.Owner(), fork_frame);

  // A block item named by a branch that can run after the fork's block is
  // left -- a branch of a `join_any` or `join_none` fork, this one or one
  // nested in its branches -- is held in a cell that entering the fork makes,
  // as entering any block does (LRM 6.21).
  OpenActivationScope(
      process, fork_frame, VariablesDeclaredBy(hir_proc, f.declarations));

  for (const hir::StmtId declaration : f.declarations) {
    auto lowered =
        process.LowerStmt(hir_proc.stmts.Get(declaration), fork_frame);
    if (!lowered) {
      return std::unexpected(std::move(lowered.error()));
    }
    fork_block_builder.AppendStmt(*std::move(lowered));
  }

  const auto& builtins = process.Owner().Unit().builtins;
  std::vector<mir::ExprId> branches;
  branches.reserve(f.branches.size());
  for (const hir::StmtId branch_hir_id : f.branches) {
    const hir::Stmt& branch = hir_proc.stmts.Get(branch_hir_id);
    // LRM 9.3.2: a branch is a concurrent thread whose body may suspend on
    // timing controls / event waits, so it lowers as a coroutine closure --
    // returns inside it become `co_return`.
    ClosureBuilder closure(
        process.Owner().Unit(), fork_frame, support::ClosureKind::kFnOnce);
    auto lowered = process.LowerStmt(
        branch, BeginActivationOf(
                    process, closure.Frame().WithRunsAsFunctionCall(false),
                    branch_hir_id));
    if (!lowered) {
      return std::unexpected(std::move(lowered.error()));
    }
    closure.Body().AppendStmt(*std::move(lowered));
    branches.push_back(fork_block_builder.Add(closure.BuildCallOnce()));
  }

  const mir::TypeId branches_type = mir::MachineArrayOf(
      process.Owner().Unit().types, builtins.coroutine_void, branches.size());
  const mir::ExprId branches_id = fork_block_builder.Add(
      mir::Expr{
          .data = mir::CompositeExpr{.parts = std::move(branches)},
          .type = branches_type});

  const JoinDispatch dispatch = DispatchForJoinMode(f.mode);
  const mir::ExprId call_id = fork_block_builder.Add(
      mir::MakeRuntimeCall(
          process.Owner().Unit(), fork_block_builder,
          mir::Direct{.target = dispatch.callee}, {branches_id},
          dispatch.parent_waits
              ? mir::WaitBuiltBy(process.Owner().Unit().types, dispatch.callee)
              : builtins.void_type));

  if (dispatch.parent_waits) {
    fork_block_builder.AppendStmt(
        BuildStopStmt(process.Owner(), fork_frame, call_id));
  } else {
    fork_block_builder.AppendStmt(mir::ExprStmt{.expr = call_id});
  }
  return {};
}

}  // namespace

// A fork the source named is one a `disable` can name (LRM 9.6.2), and what
// that must reach is every process executing it: the thread that runs the block
// items and awaits the join, which goes on past the fork, and each branch,
// started while that thread stands inside the fork, which is ended.
auto LowerForkStmt(
    ProcessLowerer& process, WalkFrame frame, const hir::ForkStmt& f)
    -> diag::Result<mir::Stmt> {
  return BuildScope(process, frame, f.scope, [&](const WalkFrame& inside) {
    return LowerForkInto(process, inside, f);
  });
}

// LRM 9.6.1 `wait fork`: wait for the executing process's immediate children to
// terminate. The wait is built by a single runtime call taking only the runtime
// handle; the child set is resolved at runtime from the executing process, so
// MIR carries no operand. The same shape as `join`, and for the same reason.
auto LowerWaitForkStmt(ProcessLowerer& process, WalkFrame frame)
    -> diag::Result<mir::Stmt> {
  mir::Builder block = frame.Builder();
  const mir::CompilationUnit& unit = process.Owner().Unit();
  const mir::ExprId wait_id = block.Add(
      mir::MakeRuntimeCall(
          unit, block, mir::Direct{.target = support::BuiltinFn::kWaitFork}, {},
          mir::WaitBuiltBy(unit.types, support::BuiltinFn::kWaitFork)));
  return BuildStopStmt(process.Owner(), frame, wait_id);
}

// LRM 9.6.3 `disable fork` terminates every descendant of the executing
// process. It lowers to a single runtime call taking only the runtime handle;
// the descendant set is resolved at runtime, so MIR carries no operand. The
// caller does not block, so the call is not awaited -- the same shape as
// `join_none`.
auto LowerDisableForkStmt(ProcessLowerer& process, WalkFrame frame)
    -> diag::Result<mir::Stmt> {
  mir::Builder block = frame.Builder();
  const mir::CompilationUnit& unit = process.Owner().Unit();
  const mir::ExprId call_id = block.Add(
      mir::MakeRuntimeCall(
          unit, block, mir::Direct{.target = support::BuiltinFn::kDisableFork},
          {}, unit.builtins.void_type));
  return mir::Stmt{.data = mir::ExprStmt{.expr = call_id}};
}

}  // namespace lyra::lowering::hir_to_mir
