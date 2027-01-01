#include "lyra/mir_transform/reaction.hpp"

#include <algorithm>
#include <array>
#include <cstddef>
#include <cstdint>
#include <iterator>
#include <optional>
#include <span>
#include <unordered_map>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/abi/records.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/mir/block_id.hpp"
#include "lyra/mir/callable.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/callable_id.hpp"
#include "lyra/mir/class_id.hpp"
#include "lyra/mir/code_source.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/constant_id.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/library_record_builder.hpp"
#include "lyra/mir/linkage.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/visit.hpp"
#include "lyra/mir_transform/block_rebuild.hpp"
#include "lyra/mir_transform/node_ref.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"
#include "lyra/support/linkage.hpp"
#include "lyra/support/mutability.hpp"
#include "lyra/support/start_kind.hpp"

namespace lyra::mir_transform {

namespace {

// The order the loop of a process that stops only at its head does its two
// things in: running its statements and then stopping, or stopping and then
// running them.
enum class LoopOrder : std::uint8_t { kRunThenStop, kStopThenRun };

// How the run calls the parts a loop of `order` is split into.
auto FormOf(LoopOrder order) -> support::ReactionForm {
  switch (order) {
    case LoopOrder::kRunThenStop:
      return support::ReactionForm::kRunThenStop;
    case LoopOrder::kStopThenRun:
      return support::ReactionForm::kStopThenRun;
  }
  throw InternalError("mir_transform: a loop of no order");
}

// A wait that follows from what a body accesses: which wait, and the unit's
// record of the accesses.
struct WaitOnAccesses {
  support::RecordedWait wait;
  mir::ConstantId accesses;
};

// Where a body that fits the rule keeps what the split takes apart: the
// statements before its loop, less the one declaring a wait on what the body
// accesses, which `waits_on` states instead; the loop's block, and the path
// from it through blocks holding nothing but one block each to the block whose
// statements the loop runs; the order that block runs in and the statement
// stopping at its head; and the local holding the wait.
struct ReactionShape {
  std::vector<mir::StmtId> before_loop;
  std::optional<WaitOnAccesses> waits_on;
  mir::BlockId loop;
  std::vector<mir::BlockId> inner_blocks;
  mir::StmtId stop;
  LoopOrder order;
  mir::LocalId wait_local;
};

// The library entry `data` calls on no receiver, none where it calls none.
auto EntryCalled(const mir::ExprData& data)
    -> std::optional<support::RuntimeEntry> {
  const auto* call = std::get_if<mir::CallExpr>(&data);
  const auto* direct =
      call != nullptr ? std::get_if<mir::Direct>(&call->callee) : nullptr;
  const auto* entry = direct != nullptr && !direct->receiver.has_value()
                          ? std::get_if<support::BuiltinFn>(&direct->target)
                          : nullptr;
  return entry != nullptr ? std::optional{support::RuntimeEntryOf(*entry)}
                          : std::nullopt;
}

// The entry that makes a reaction wait as the wait `data` builds would, where
// `data` is a call of a library entry that has one.
auto ReactionWaitOf(const mir::ExprData& data)
    -> std::optional<support::BuiltinFn> {
  const std::optional<support::RuntimeEntry> entry = EntryCalled(data);
  return entry.has_value() ? entry->as_a_reaction : std::nullopt;
}

// Whether `operand` is the value of `local`, its type converted or not.
auto IsValueOf(const mir::Block& block, mir::ExprId operand, mir::LocalId local)
    -> bool {
  const mir::Expr* expr = &block.exprs.Get(operand);
  if (const auto* cast = std::get_if<mir::CastExpr>(&expr->data)) {
    expr = &block.exprs.Get(cast->operand);
  }
  const auto* copy = std::get_if<mir::CopyExpr>(&expr->data);
  return copy != nullptr &&
         mir::ReferencedLocal(block.exprs.Get(copy->place).data) == local;
}

// The wait `decl`, a statement of `block`, declares, where that is one on what
// a body accesses, run on the object `self` holds.
auto WaitOnAccessesOf(
    const mir::Block& block, const mir::LocalDeclStmt& decl, mir::LocalId self)
    -> std::optional<WaitOnAccesses> {
  if (!decl.init.has_value()) {
    return std::nullopt;
  }
  const mir::Expr& built = block.exprs.Get(*decl.init);
  const std::optional<support::RuntimeEntry> entry = EntryCalled(built.data);
  if (!entry.has_value() || !entry->recorded_wait.has_value()) {
    return std::nullopt;
  }
  const std::vector<mir::ExprId>& operands =
      std::get<mir::CallExpr>(built.data).arguments;
  const std::optional<mir::ConstantId> accesses =
      mir::ConstantAddressedBy(block, operands.at(0));
  if (!accesses.has_value() || !IsValueOf(block, operands.at(1), self)) {
    return std::nullopt;
  }
  return WaitOnAccesses{.wait = *entry->recorded_wait, .accesses = *accesses};
}

// Whether the wait `decl` declares, a statement of `block`, is built by an
// entry that makes a reaction wait the same way: its initializer is that call,
// or a block expression ending with it, whose steps make what it is handed.
auto BuiltForAReaction(const mir::Block& block, const mir::LocalDeclStmt& decl)
    -> bool {
  if (!decl.init.has_value()) {
    return false;
  }
  return ReactionWaitOf(ChainOf(NodeRef{.block = &block, .id = *decl.init})
                            .value.Get()
                            .data)
      .has_value();
}

// Whether anything in `block`, at any depth, stops the execution running it,
// other than `allowed`, one of `block`'s own expressions.
auto StopsWithin(const mir::Block& block, std::optional<mir::ExprId> allowed)
    -> bool {
  return mir::AnyExpr(
      block, [&](const mir::Block& in, mir::ExprId id, const mir::Expr& expr) {
        return mir::IsSuspension(expr.data) && (&in != &block || allowed != id);
      });
}

// Whether one of `stmts`, statements of `block`, leaves the stretch they make
// up other than by reaching its end: a return, a break naming a statement the
// stretch does not hold, or a continue meant for a loop the stretch is the body
// of rather than for one nested inside it. `held` are the labels of the
// statements around `block` that the stretch holds.
auto LeavesEarly(
    const mir::Block& block, std::span<const mir::StmtId> stmts,
    const std::vector<mir::LabelId>& held, bool in_inner_loop) -> bool {
  const auto child = [&](mir::BlockId id, bool inner,
                         std::optional<mir::LabelId> label) {
    std::vector<mir::LabelId> within = held;
    if (label.has_value()) {
      within.push_back(*label);
    }
    const mir::Block& scope = block.child_scopes.Get(id);
    return LeavesEarly(scope, scope.root_stmts, within, inner);
  };
  return std::ranges::any_of(stmts, [&](mir::StmtId id) {
    const mir::Stmt& stmt = block.stmts.Get(id);
    const diag::FailureContext at(stmt.span);
    return std::visit(
        Overloaded{
            [](const mir::EmptyStmt&) { return false; },
            [](const mir::LocalDeclStmt&) { return false; },
            [](const mir::ExprStmt&) { return false; },
            [](const mir::RaiseStmt&) { return false; },
            [&](const mir::BlockStmt& s) {
              return child(s.scope, in_inner_loop, s.break_label);
            },
            [&](const mir::TryStmt& s) {
              return child(s.body, in_inner_loop, std::nullopt) ||
                     child(s.handler, in_inner_loop, std::nullopt);
            },
            [&](const mir::FinallyStmt& s) {
              return child(s.body, in_inner_loop, std::nullopt) ||
                     child(s.cleanup, in_inner_loop, std::nullopt);
            },
            [&](const mir::IfStmt& s) {
              return child(s.then_scope, in_inner_loop, std::nullopt) ||
                     (s.else_scope.has_value() &&
                      child(*s.else_scope, in_inner_loop, std::nullopt));
            },
            [&](const mir::SwitchStmt& s) {
              return std::ranges::any_of(
                         s.cases,
                         [&](const mir::SwitchCase& selected) {
                           return child(
                               selected.body, in_inner_loop, std::nullopt);
                         }) ||
                     (s.default_body.has_value() &&
                      child(*s.default_body, in_inner_loop, std::nullopt));
            },
            [&](const mir::ForStmt& s) {
              return child(s.scope, true, s.break_label);
            },
            [&](const mir::WhileStmt& s) {
              return child(s.scope, true, s.break_label);
            },
            [&](const mir::DoWhileStmt& s) {
              return child(s.scope, true, s.break_label);
            },
            [&](const mir::BreakStmt& s) {
              return !std::ranges::contains(held, s.target);
            },
            [&](const mir::ContinueStmt&) { return !in_inner_loop; },
            [](const mir::ReturnStmt&) { return true; }},
        stmt.data);
  });
}

void CollectLocals(
    const mir::Block& block, std::vector<mir::LocalId>& named,
    std::vector<mir::LocalId>& declared) {
  mir::VisitExprs(block, [&](mir::ExprId, const mir::Expr& expr) {
    if (const std::optional<mir::LocalId> local =
            mir::ReferencedLocal(expr.data)) {
      named.push_back(*local);
    }
  });
  mir::VisitStmts(block, [&](mir::StmtId, const mir::Stmt& stmt) {
    if (const auto* decl = std::get_if<mir::LocalDeclStmt>(&stmt.data)) {
      declared.push_back(decl->target);
    } else if (const auto* attempt = std::get_if<mir::TryStmt>(&stmt.data)) {
      declared.push_back(attempt->caught);
    } else if (const auto* loop = std::get_if<mir::ForStmt>(&stmt.data)) {
      for (const mir::ForInit& init : loop->init) {
        if (const auto* induction = std::get_if<mir::ForInitDecl>(&init)) {
          declared.push_back(induction->induction_var);
        }
      }
    }
  });
  for (const mir::Block& child : block.child_scopes) {
    CollectLocals(child, named, declared);
  }
}

// Whether `block`, at any depth, names a local the body declared outside it
// other than those `allowed`. A local declared inside it begins again on each
// run of it, so only one from outside can carry a value from one run to the
// next.
auto NamesOutsideLocals(
    const mir::Block& block, std::span<const mir::LocalId> allowed) -> bool {
  std::vector<mir::LocalId> named;
  std::vector<mir::LocalId> declared;
  CollectLocals(block, named, declared);
  const auto among = [](std::span<const mir::LocalId> locals,
                        mir::LocalId local) {
    return std::ranges::find(locals, local) != locals.end();
  };
  return std::ranges::any_of(named, [&](mir::LocalId local) {
    return !among(declared, local) && !among(allowed, local);
  });
}

// The block the loop runs, `loop`, running its statements but `stop`, the one
// stopping at its head.
auto LoopBodyWithoutItsStop(
    const mir::CompilationUnit& unit, const mir::CallableCode& process,
    const mir::Block& loop, mir::StmtId stop) -> mir::Block {
  const RebuildRules rules;
  BlockRebuild rebuild(unit.types, loop, rules, process.span);
  std::vector<mir::StmtId> ran;
  ran.reserve(loop.root_stmts.size());
  for (const mir::StmtId id : loop.root_stmts) {
    if (id != stop) {
      ran.push_back(rebuild.Stmt(id));
    }
  }
  return std::move(rebuild).Finish(std::move(ran));
}

// The block `block` holds and nothing else, where that is all it holds: a
// scope that adds nothing to the one it opens.
auto SoleNestedBlock(const mir::Block& block) -> std::optional<mir::BlockId> {
  if (!block.exprs.empty() || block.root_stmts.size() != 1) {
    return std::nullopt;
  }
  const auto* only = std::get_if<mir::BlockStmt>(
      &block.stmts.Get(block.root_stmts.front()).data);
  return only != nullptr ? std::optional{only->scope} : std::nullopt;
}

// Whether `decl`, a callable of a class, is a body entered on its object alone
// and completing with nothing, as a process's is.
auto IsEnteredOnItsObjectAlone(
    const mir::CompilationUnit& unit, const mir::CallableDecl& decl) -> bool {
  const mir::CallableCode& code = decl.code;
  return !mir::VirtualDispatchOf(decl).has_value() && code.body.has_value() &&
         code.result_type == unit.builtins.coroutine_void &&
         code.params.size() == 1 && code.TakesReceiver();
}

// What a process body that stops only at the head of its loop is made of, where
// `code` is one: entered on its object alone and completing with nothing;
// statements that never stop, then a loop that runs until left, then at most a
// bare return; the loop's body stopping at its last statement, or at its first
// where the statements before the loop never return, and nowhere else, and
// never leaving the loop; that stop parked on a wait the statements before the
// loop declared, on what the body accesses and the last of them, or built by an
// entry that makes a reaction wait the same way; and nothing else they declared
// named in the loop, the wait named by the stop alone. `decl` is a body entered
// on its object alone.
auto MatchReaction(
    const mir::CompilationUnit& unit, const mir::CallableDecl& decl)
    -> std::optional<ReactionShape> {
  const mir::CallableCode& code = decl.code;
  const mir::Block& body = *code.body;

  std::span<const mir::StmtId> stmts = body.root_stmts;
  if (!stmts.empty()) {
    const auto* ret =
        std::get_if<mir::ReturnStmt>(&body.stmts.Get(stmts.back()).data);
    if (ret != nullptr && !ret->value.has_value()) {
      stmts = stmts.first(stmts.size() - 1);
    }
  }
  if (stmts.empty()) {
    return std::nullopt;
  }
  const auto* loop =
      std::get_if<mir::ForStmt>(&body.stmts.Get(stmts.back()).data);
  if (loop == nullptr || !loop->init.empty() || loop->condition.has_value() ||
      !loop->step.empty()) {
    return std::nullopt;
  }
  const std::span<const mir::StmtId> before_loop =
      stmts.first(stmts.size() - 1);

  std::vector<mir::BlockId> inner_blocks;
  const mir::Block* runs = &body.child_scopes.Get(loop->scope);
  while (const std::optional<mir::BlockId> inner = SoleNestedBlock(*runs)) {
    inner_blocks.push_back(*inner);
    runs = &runs->child_scopes.Get(*inner);
  }
  const mir::Block& pass = *runs;
  if (pass.root_stmts.empty()) {
    return std::nullopt;
  }
  // The wait `id` stops at, where it is a statement stopping and nothing else.
  const auto stopping = [&](mir::StmtId id) -> std::optional<mir::ExprId> {
    const mir::Stmt& stmt = pass.stmts.Get(id);
    const diag::FailureContext at(stmt.span);
    const auto* evaluates = std::get_if<mir::ExprStmt>(&stmt.data);
    if (evaluates == nullptr || !std::holds_alternative<mir::WaitExpr>(
                                    pass.exprs.Get(evaluates->expr).data)) {
      return std::nullopt;
    }
    return evaluates->expr;
  };
  LoopOrder order = LoopOrder::kRunThenStop;
  mir::StmtId stop = pass.root_stmts.back();
  std::optional<mir::ExprId> wait = stopping(stop);
  if (!wait.has_value()) {
    order = LoopOrder::kStopThenRun;
    stop = pass.root_stmts.front();
    wait = stopping(stop);
  }
  if (!wait.has_value() || StopsWithin(pass, wait) ||
      LeavesEarly(pass, pass.root_stmts, {}, false)) {
    return std::nullopt;
  }
  // A setup going on to the first stop answers whether to stop there, which
  // leaves it no answer for the process having ended, so the statements before
  // the loop must not return.
  switch (order) {
    case LoopOrder::kRunThenStop:
      break;
    case LoopOrder::kStopThenRun:
      if (LeavesEarly(body, before_loop, {}, false)) {
        return std::nullopt;
      }
      break;
  }

  // Every expression of the body's own block belongs to a statement before the
  // loop, which has none, or to the bare return.
  if (std::ranges::any_of(body.exprs, [](const mir::Expr& expr) {
        return mir::IsSuspension(expr.data);
      })) {
    return std::nullopt;
  }
  for (const mir::BlockId child : body.child_scopes.Ids()) {
    if (child != loop->scope &&
        StopsWithin(body.child_scopes.Get(child), std::nullopt)) {
      return std::nullopt;
    }
  }

  const auto is_a_wait = [&](mir::LocalId local) {
    return unit.types.Get(code.locals.Get(local).type).IsAWait();
  };
  std::optional<mir::LocalId> wait_local;
  std::optional<WaitOnAccesses> waits_on;
  for (const mir::StmtId id : before_loop) {
    const mir::Stmt& stmt = body.stmts.Get(id);
    const diag::FailureContext at(stmt.span);
    const auto* decl = std::get_if<mir::LocalDeclStmt>(&stmt.data);
    if (decl == nullptr || !is_a_wait(decl->target)) {
      continue;
    }
    if (wait_local.has_value()) {
      return std::nullopt;
    }
    // The run builds a wait on what the body accesses once the setup is over,
    // so nothing may stand between it and the loop.
    if (id == before_loop.back()) {
      waits_on = WaitOnAccessesOf(body, *decl, *code.receiver);
    }
    if (!waits_on.has_value() && !BuiltForAReaction(body, *decl)) {
      return std::nullopt;
    }
    wait_local = decl->target;
  }
  if (!wait_local.has_value()) {
    return std::nullopt;
  }
  // The reaction holds what the wait would and no wait is built, so nothing
  // but the stop may name it: not the statements before the loop, nor any
  // block beside the loop's.
  const auto names_the_wait = [&](const mir::Block& block) {
    std::vector<mir::LocalId> named;
    std::vector<mir::LocalId> declared;
    CollectLocals(block, named, declared);
    return std::ranges::contains(named, *wait_local);
  };
  if (std::ranges::any_of(
          body.exprs,
          [&](const mir::Expr& expr) {
            return mir::ReferencedLocal(expr.data) == wait_local;
          }) ||
      std::ranges::any_of(body.child_scopes.Ids(), [&](mir::BlockId child) {
        return child != loop->scope &&
               names_the_wait(body.child_scopes.Get(child));
      })) {
    return std::nullopt;
  }
  // The pass is handed the object alone, so the statements it runs name
  // nothing from outside them but the object; the stop it leaves out names the
  // wait and nothing else.
  if (NamesOutsideLocals(
          LoopBodyWithoutItsStop(unit, code, pass, stop),
          std::array{*code.receiver})) {
    return std::nullopt;
  }
  // The run stops the process at the wait its reaction holds, which the
  // statements before the loop named; a stop at a wait the loop builds afresh
  // is not that stop.
  std::vector<mir::LocalId> named;
  std::vector<mir::LocalId> declared;
  CollectLocals(pass, named, declared);
  if (std::ranges::any_of(declared, is_a_wait)) {
    return std::nullopt;
  }

  const std::span<const mir::StmtId> set_up =
      waits_on.has_value() ? before_loop.first(before_loop.size() - 1)
                           : before_loop;
  return ReactionShape{
      .before_loop = {set_up.begin(), set_up.end()},
      .waits_on = waits_on,
      .loop = loop->scope,
      .inner_blocks = std::move(inner_blocks),
      .stop = stop,
      .order = order,
      .wait_local = *wait_local};
}

// How a rewritten process was compiled: its setup and its pass, where it has
// each, how the run calls them, and what it waits for where no setup says.
struct ReactionParts {
  std::optional<mir::CallableId> setup;
  std::optional<mir::CallableId> pass;
  support::ReactionForm form;
  std::optional<WaitOnAccesses> waits_on;
};

// Each rewritten process, by its callable, and how it was compiled.
using RewrittenProcesses = std::unordered_map<mir::CallableId, ReactionParts>;

// A setup's signature and locals, without its body: the process's locals, the
// wait's among them though the setup names it nowhere, and the object and the
// reaction it is handed erased.
struct SetupCode {
  mir::CallableCode code;
  mir::LocalId object;
  mir::LocalId reaction;
};

auto SetupCodeOf(
    const mir::CompilationUnit& unit, const mir::CallableCode& process)
    -> SetupCode {
  mir::CallableCode code;
  for (const mir::LocalId id : process.locals.Ids()) {
    code.locals.Add(process.locals.Get(id));
  }
  const mir::TypeId erased =
      mir::ErasedPointer(unit.types, support::Mutability::kMutable);
  const mir::LocalId object = code.AddLocal(erased);
  const mir::LocalId reaction = code.AddLocal(erased);
  code.params = {object, reaction};
  code.result_type = unit.builtins.machine_bool;
  code.named_locals = process.named_locals;
  code.span = process.span;
  return SetupCode{
      .code = std::move(code), .object = object, .reaction = reaction};
}

// A pass's signature and locals, without its body: the process's locals, the
// wait's among them though the pass names it nowhere, and the object it is
// handed erased.
struct PassCode {
  mir::CallableCode code;
  mir::LocalId object;
};

auto PassCodeOf(
    const mir::CompilationUnit& unit, const mir::CallableCode& process)
    -> PassCode {
  mir::CallableCode code;
  for (const mir::LocalId id : process.locals.Ids()) {
    code.locals.Add(process.locals.Get(id));
  }
  const mir::LocalId object = code.AddLocal(
      mir::ErasedPointer(unit.types, support::Mutability::kMutable));
  code.params = {object};
  code.result_type = unit.builtins.void_type;
  code.named_locals = process.named_locals;
  code.span = process.span;
  code.is_idempotent = process.is_idempotent;
  return PassCode{.code = std::move(code), .object = object};
}

// `to = (T)from;`, a parameter handed erased restored to its type.
auto RestoreErased(
    const mir::CompilationUnit& unit, BlockRebuild& rebuild, mir::LocalId from,
    mir::LocalId to, mir::TypeId type) -> mir::StmtId {
  const mir::TypeId erased =
      mir::ErasedPointer(unit.types, support::Mutability::kMutable);
  const mir::ExprId read = rebuild.Add(
      mir::MakeCopyExpr(
          rebuild.Add(mir::MakeLocalRefExpr(from, erased)), erased));
  const mir::ExprId cast = rebuild.Add(
      mir::Expr{.data = mir::CastExpr{.operand = read}, .type = type});
  return rebuild.Add(mir::LocalDeclStmt{.target = to, .init = cast});
}

// `self = (Object*)object;`, the statement opening each part.
auto RestoreSelf(
    const mir::CompilationUnit& unit, const mir::CallableCode& process,
    mir::LocalId object, BlockRebuild& rebuild) -> mir::StmtId {
  const mir::LocalId self = *process.receiver;
  return RestoreErased(
      unit, rebuild, object, self, process.locals.Get(self).type);
}

auto MachineBool(const mir::CompilationUnit& unit, bool value) -> mir::Expr {
  return mir::Expr{
      .data = mir::MachineBoolLiteral{.value = value},
      .type = unit.builtins.machine_bool};
}

// A bare return in a setup, where the body returns before its loop, answers
// that no pass follows.
auto AnswerAtBareReturn(
    const mir::CompilationUnit& unit, BlockRebuild& rebuild,
    const mir::Stmt& stmt) -> std::optional<mir::StmtData> {
  const auto* ret = std::get_if<mir::ReturnStmt>(&stmt.data);
  if (ret == nullptr || ret->value.has_value()) {
    return std::nullopt;
  }
  return mir::ReturnStmt{.value = rebuild.Add(MachineBool(unit, false))};
}

// The block whose statements the loop of `body` runs.
auto LoopBody(const mir::Block& body, const ReactionShape& shape)
    -> const mir::Block& {
  const mir::Block* runs = &body.child_scopes.Get(shape.loop);
  for (const mir::BlockId inner : shape.inner_blocks) {
    runs = &runs->child_scopes.Get(inner);
  }
  return *runs;
}

// The statements before the loop: where one of them builds the wait, the setup
// makes the reaction it was handed wait the same way, holding what the wait
// would, so the reaction ends it with itself however the setup leaves. What the
// wait is built from is made as the body makes it, in the steps of any block
// expression the wait ends; only the last call, and so what each such block
// expression yields, changes. A return answers that the body never reaches its
// loop, and reaching the loop answers that it does.
auto SetupOf(
    const mir::CompilationUnit& unit, const mir::CallableCode& process,
    const ReactionShape& shape) -> mir::CallableCode {
  SetupCode part = SetupCodeOf(unit, process);
  const mir::Block& body = process.Body();
  const mir::TypeId erased =
      mir::ErasedPointer(unit.types, support::Mutability::kMutable);
  const RebuildRules rules{
      .expr = [&](BlockRebuild& rebuild,
                  mir::ExprId id) -> std::optional<mir::Expr> {
        const mir::Expr& expr = rebuild.From().exprs.Get(id);
        if (!unit.types.Get(expr.type).IsAWait()) {
          return std::nullopt;
        }
        if (std::holds_alternative<mir::BlockExpr>(expr.data)) {
          return mir::Expr{
              .data = rebuild.WithOperandsTaken(
                  expr.data,
                  [&](mir::ExprId operand) { return rebuild.Expr(operand); }),
              .type = unit.builtins.void_type};
        }
        const std::optional<support::BuiltinFn> as_a_reaction =
            ReactionWaitOf(expr.data);
        if (!as_a_reaction.has_value()) {
          throw InternalError(
              "mir_transform: a reaction's setup builds a wait no entry makes "
              "a reaction wait on -- please report this as a bug");
        }
        std::vector<mir::ExprId> operands{rebuild.Add(
            mir::MakeCopyExpr(
                rebuild.Add(mir::MakeLocalRefExpr(part.reaction, erased)),
                erased))};
        for (const mir::ExprId operand :
             std::get<mir::CallExpr>(expr.data).arguments) {
          operands.push_back(rebuild.Expr(operand));
        }
        return mir::MakeCallExpr(
            mir::Direct{.target = *as_a_reaction}, std::move(operands),
            unit.builtins.void_type);
      },
      .stmt = [&](BlockRebuild& rebuild,
                  const mir::Stmt& stmt) -> std::optional<mir::StmtData> {
        if (std::optional<mir::StmtData> answered =
                AnswerAtBareReturn(unit, rebuild, stmt)) {
          return answered;
        }
        const auto* decl = std::get_if<mir::LocalDeclStmt>(&stmt.data);
        if (decl == nullptr || decl->target != shape.wait_local) {
          return std::nullopt;
        }
        if (!decl->init.has_value()) {
          throw InternalError(
              "mir_transform: a reaction's wait is declared with nothing "
              "building it -- please report this as a bug");
        }
        return mir::ExprStmt{.expr = rebuild.Evaluation(*decl->init)};
      }};

  BlockRebuild rebuild(unit.types, body, rules, process.span);
  std::vector<mir::StmtId> stmts{
      RestoreSelf(unit, process, part.object, rebuild)};
  std::ranges::copy(
      rebuild.Stmts(shape.before_loop), std::back_inserter(stmts));
  stmts.push_back(rebuild.Add(
      mir::ReturnStmt{.value = rebuild.Add(MachineBool(unit, true))}));
  part.code.body = std::move(rebuild).Finish(std::move(stmts));
  return std::move(part.code);
}

// The loop's statements, run once. The stop the loop makes at its head is no
// statement of the pass: the run stops the process at its wait once the pass
// returns, as it does once a setup has answered.
auto PassOf(
    const mir::CompilationUnit& unit, const mir::CallableCode& process,
    const ReactionShape& shape) -> mir::CallableCode {
  PassCode part = PassCodeOf(unit, process);
  const mir::Block& loop = LoopBody(process.Body(), shape);

  const mir::Block empty;
  const RebuildRules rules;
  BlockRebuild rebuild(unit.types, empty, rules, process.span);
  std::vector<mir::StmtId> stmts{
      RestoreSelf(unit, process, part.object, rebuild),
      rebuild.Add(
          mir::BlockStmt{
              .scope = rebuild.Add(
                  LoopBodyWithoutItsStop(unit, process, loop, shape.stop))})};
  part.code.body = std::move(rebuild).Finish(std::move(stmts));
  return std::move(part.code);
}

// A body that never stops as its reaction's setup: handed its object and the
// reaction, which it never makes wait, both erased, it runs its statements
// once, and its answer is not read.
auto OnlySetupOf(
    const mir::CompilationUnit& unit, const mir::CallableCode& process)
    -> mir::CallableCode {
  SetupCode part = SetupCodeOf(unit, process);
  const mir::Block& body = process.Body();
  const RebuildRules rules{
      .stmt = [&](BlockRebuild& rebuild, const mir::Stmt& stmt) {
        return AnswerAtBareReturn(unit, rebuild, stmt);
      }};
  BlockRebuild rebuild(unit.types, body, rules, process.span);
  std::vector<mir::StmtId> stmts{
      RestoreSelf(unit, process, part.object, rebuild)};
  std::ranges::copy(rebuild.Stmts(body.root_stmts), std::back_inserter(stmts));
  stmts.push_back(rebuild.Add(
      mir::ReturnStmt{.value = rebuild.Add(MachineBool(unit, false))}));
  part.code.body = std::move(rebuild).Finish(std::move(stmts));
  return std::move(part.code);
}

// A registration of a process that was rewritten: the call, how its entry
// hands the run a body, and the process that body is.
struct RewrittenRegistration {
  const mir::CallExpr* registration;
  support::HandsTheRunABody hands;
  mir::CallableId process;
};

// The registration `data` is, where it registers a process that was rewritten.
auto RewrittenRegistrationOf(
    const mir::Block& block, const mir::ExprData& data,
    const RewrittenProcesses& rewritten)
    -> std::optional<RewrittenRegistration> {
  const auto* call = std::get_if<mir::CallExpr>(&data);
  const auto* direct =
      call != nullptr ? std::get_if<mir::Direct>(&call->callee) : nullptr;
  const auto* entry = direct != nullptr
                          ? std::get_if<support::BuiltinFn>(&direct->target)
                          : nullptr;
  const std::optional<support::HandsTheRunABody> hands =
      entry != nullptr ? support::RuntimeEntryOf(*entry).hands_the_run_a_body
                       : std::nullopt;
  if (!hands.has_value()) {
    return std::nullopt;
  }
  if (hands->body_at + 1 != call->arguments.size()) {
    throw InternalError(
        "mir_transform: a registration's body is not its last operand -- "
        "please report this as a bug");
  }
  const auto* started = std::get_if<mir::CallExpr>(
      &block.exprs.Get(call->arguments.at(hands->body_at)).data);
  const auto* started_direct =
      started != nullptr ? std::get_if<mir::Direct>(&started->callee) : nullptr;
  const auto* target =
      started_direct != nullptr
          ? std::get_if<mir::CallableTarget>(&started_direct->target)
          : nullptr;
  if (target == nullptr || !rewritten.contains(target->callable)) {
    return std::nullopt;
  }
  if (!started_direct->receiver.has_value() || !started->arguments.empty()) {
    throw InternalError(
        "mir_transform: a process body is started other than on its object "
        "alone -- please report this as a bug");
  }
  return RewrittenRegistration{
      .registration = call, .hands = *hands, .process = target->callable};
}

// Whether `block`, at any depth, registers a process that was rewritten.
auto RegistersRewrittenProcess(
    const mir::Block& block, const RewrittenProcesses& rewritten) -> bool {
  return mir::AnyExpr(
      block, [&](const mir::Block& in, mir::ExprId, const mir::Expr& expr) {
        return RewrittenRegistrationOf(in, expr.data, rewritten).has_value();
      });
}

// The constant `operand` is the address of, which an entry handing the run a
// static process is handed its definition as.
auto RegisteredDefinition(const mir::Block& block, mir::ExprId operand)
    -> mir::ConstantId {
  const std::optional<mir::ConstantId> constant =
      mir::ConstantAddressedBy(block, operand);
  if (!constant.has_value()) {
    throw InternalError(
        "mir_transform: a process is registered with a definition that is no "
        "constant of the unit -- please report this as a bug");
  }
  return *constant;
}

// The unit's record of how the process `process_definition` states was
// compiled as a reaction, as `parts` say.
auto InternReactionDefinition(
    const mir::CompilationUnit& unit, const ReactionParts& parts,
    mir::ConstantId process_definition) -> mir::ConstantId {
  using Record = abi::ReactionDefinition;
  mir::LibraryRecordBuilder<Record> record(unit);
  const auto part = [&](auto member, std::optional<mir::CallableId> callable) {
    record.Set(
        member, callable.has_value()
                    ? mir::AddressConstant(
                          mir::FunctionRef{.callable = *callable},
                          record.TypeOf(member))
                    : mir::NullConstant());
  };
  part(&Record::setup, parts.setup);
  part(&Record::pass, parts.pass);
  record.Set(
      &Record::form,
      mir::NumberConstant(static_cast<std::int64_t>(parts.form)));
  record.Set(
      &Record::wait, mir::NumberConstant(
                         parts.waits_on.has_value()
                             ? static_cast<std::int64_t>(parts.waits_on->wait)
                             : 0));
  record.Set(
      &Record::waits_on, parts.waits_on.has_value()
                             ? mir::AddressOf(unit, parts.waits_on->accesses)
                             : mir::NullConstant());
  record.Set(&Record::process, mir::AddressOf(unit, process_definition));
  record.Set(
      &Record::joined,
      mir::ViewOf(
          unit,
          mir::LibraryTypeOf(unit.types, support::LibraryDecl::kJoinedProcess),
          {}));
  return std::move(record).Intern();
}

// `register_coroutine(scope, instance, runs_as, &definition, written_at,
// body(*self))` becomes `register_reaction(scope, instance, runs_as,
// written_at, &reaction)`: the same process, handed to the run as the parts
// its body was split into, whose record names the definition.
auto RewriteRegistrations(
    const mir::CompilationUnit& unit, const mir::CallableCode& code,
    const RewrittenProcesses& rewritten) -> mir::CallableCode {
  const RebuildRules rules{
      .expr = [&](BlockRebuild& rebuild,
                  mir::ExprId id) -> std::optional<mir::Expr> {
        const mir::Block& from = rebuild.From();
        const mir::Expr& expr = from.exprs.Get(id);
        const std::optional<RewrittenRegistration> registration =
            RewrittenRegistrationOf(from, expr.data, rewritten);
        if (!registration.has_value()) {
          return std::nullopt;
        }
        const support::HandsTheRunABody& hands = registration->hands;
        const std::vector<mir::ExprId>& handed =
            registration->registration->arguments;
        std::vector<mir::ExprId> operands;
        for (std::size_t i = 0; i < hands.body_at; ++i) {
          if (i != hands.definition_at) {
            operands.push_back(rebuild.Expr(handed.at(i)));
          }
        }
        operands.push_back(
            mir::BuildConstantAddress(
                unit,
                InternReactionDefinition(
                    unit, rewritten.at(registration->process),
                    RegisteredDefinition(from, handed.at(hands.definition_at))),
                rebuild));
        return mir::MakeCallExpr(
            mir::Direct{.target = hands.as_a_reaction}, std::move(operands),
            expr.type);
      }};
  return RebuildCode(unit.types, code, rules);
}

using ReactionShapes = std::unordered_map<mir::CallableId, ReactionShape>;

}  // namespace

auto SplitReactions(mir::CompilationUnit unit) -> mir::CompilationUnit {
  ReactionShapes shapes;
  std::unordered_map<mir::CallableId, mir::CallableCode> setups;
  RewrittenProcesses rewritten;
  for (const mir::ClassId owner : unit.classes.Ids()) {
    // A body changes its signature here, which only every caller's unit can
    // keep up with, so a class another unit can name keeps its bodies as they
    // are, as LLVM rewrites only a function of local linkage.
    switch (mir::LinkageOf(unit, owner)) {
      case support::Linkage::kInternal:
        break;
      case support::Linkage::kExternal:
      case support::Linkage::kShared:
        continue;
    }
    for (const mir::CallableId callable : unit.CallablesOf(owner).callables) {
      const mir::CallableDecl& process = unit.callables.Get(callable);
      if (!IsEnteredOnItsObjectAlone(unit, process)) {
        continue;
      }
      const diag::FailureContext declared_at(process.code.span);
      if (std::optional<ReactionShape> shape = MatchReaction(unit, process)) {
        if (!shape->before_loop.empty()) {
          setups.emplace(callable, SetupOf(unit, process.code, *shape));
        }
        shapes.emplace(callable, *std::move(shape));
      } else if (!StopsWithin(*process.code.body, std::nullopt)) {
        rewritten.emplace(
            callable, ReactionParts{
                          .setup = callable,
                          .pass = std::nullopt,
                          .form = support::ReactionForm::kRunsOnce,
                          .waits_on = std::nullopt});
      }
    }
  }
  if (rewritten.empty() && shapes.empty()) {
    return unit;
  }

  // Each setup is added to its class before any code naming one is rebuilt,
  // so every code the rewrite below reads is defined.
  for (const mir::ClassId owner : unit.classes.Ids()) {
    const std::vector<mir::CallableId> declared =
        unit.CallablesOf(owner).callables;
    for (const mir::CallableId callable : declared) {
      if (const auto shape = shapes.find(callable); shape != shapes.end()) {
        std::optional<mir::CallableId> setup;
        if (const auto code = setups.find(callable); code != setups.end()) {
          setup = unit.AddClassCallable(
              owner, std::nullopt, std::move(code->second));
        }
        rewritten.emplace(
            callable, ReactionParts{
                          .setup = setup,
                          .pass = callable,
                          .form = FormOf(shape->second.order),
                          .waits_on = shape->second.waits_on});
      }
    }
  }

  // Each process split around its loop becomes its pass, and one that never
  // stops its own setup; every code registering one hands it to the run as a
  // reaction.
  return mir::RewriteEachCode(
      std::move(unit),
      [&](const mir::CompilationUnit& unit, const mir::CodeSource& at,
          const mir::CallableCode& code) -> std::optional<mir::CallableCode> {
        if (const auto* method = std::get_if<mir::CallableTarget>(&at)) {
          if (const auto shape = shapes.find(method->callable);
              shape != shapes.end()) {
            return PassOf(unit, code, shape->second);
          }
          if (rewritten.contains(method->callable)) {
            return OnlySetupOf(unit, code);
          }
        }
        if (!code.body.has_value() ||
            !RegistersRewrittenProcess(*code.body, rewritten)) {
          return std::nullopt;
        }
        return RewriteRegistrations(unit, code, rewritten);
      });
}

}  // namespace lyra::mir_transform
