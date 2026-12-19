#include "lyra/mir_transform/writes_before_a_stop.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <optional>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/mir/block_id.hpp"
#include "lyra/mir/callable_code.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir_transform/block_rebuild.hpp"
#include "lyra/mir_transform/node_ref.hpp"
#include "lyra/mir_transform/pass.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"

namespace lyra::mir_transform {

namespace {

// How the body goes on once a block's statements are done: at the statement
// after the one holding the block, at the block's own first statement where it
// is the body of a loop that runs until left, or by something that reads -- a
// loop's condition, a cleanup, a return to whoever called the body.
enum class BlockEnd : std::uint8_t { kResumesParent, kLoopsBack, kReads };

// A block the body is in, the statement of it the body is at, and how the
// body goes on once the block ends.
struct EnclosingBlock {
  const mir::Block* block;
  std::size_t at;
  BlockEnd end;
};

// Where the body is: each block it is in, the body's own first.
using Nesting = std::vector<EnclosingBlock>;

auto RunsUntilLeft(const mir::ForStmt& loop) -> bool {
  return loop.init.empty() && !loop.condition.has_value() && loop.step.empty();
}

// Whether the operand `id` of a wait's construction reads nothing: a constant
// of the unit, a literal, or the run it is built in.
auto ReadsNothing(const mir::Block& block, mir::ExprId id) -> bool {
  const mir::ExprData& data = block.exprs.Get(id).data;
  if (const auto* reference = std::get_if<mir::ReferenceExpr>(&data)) {
    return std::holds_alternative<mir::ConstantRef>(reference->target);
  }
  if (std::holds_alternative<mir::MachineIntLiteral>(data)) {
    return true;
  }
  const auto* call = std::get_if<mir::CallExpr>(&data);
  return call != nullptr && call->arguments.empty() &&
         mir::DirectBuiltinFn(*call) == support::BuiltinFn::kCurrentRuntime;
}

// Whether `decl` declares a wait an entry of the library builds out of
// operands reading nothing, as a delay by a constant is built.
auto DeclaresAWaitReadingNothing(
    const mir::CompilationUnit& unit, const mir::Block& block,
    const mir::LocalDeclStmt& decl) -> bool {
  if (!decl.init.has_value()) {
    return false;
  }
  const mir::Expr& init = block.exprs.Get(*decl.init);
  const auto* call = std::get_if<mir::CallExpr>(&init.data);
  if (call == nullptr || !unit.types.Get(init.type).IsAWait() ||
      !mir::DirectBuiltinFn(*call).has_value() ||
      std::get<mir::Direct>(call->callee).receiver.has_value()) {
    return false;
  }
  return std::ranges::all_of(call->arguments, [&](mir::ExprId operand) {
    return ReadsNothing(block, operand);
  });
}

// Whether the wait `stop` stops at takes a write made just before the stop as
// it would the same write made at the stop.
auto TakesAWriteBeforeItAsAtTheStop(
    const mir::CompilationUnit& unit, const mir::Block& block,
    const mir::WaitExpr& stop) -> bool {
  const std::optional<support::WriteBeforeTheStop> write =
      unit.types.Get(block.exprs.Get(stop.wait).type).WriteBeforeTheStop();
  if (!write.has_value()) {
    throw InternalError(
        "mir_transform: a body stops at what is no wait -- please report "
        "this as a bug");
  }
  switch (*write) {
    case support::WriteBeforeTheStop::kIndistinguishable:
      return true;
    case support::WriteBeforeTheStop::kDistinguishable:
      return false;
  }
  throw InternalError("mir_transform: a wait of no kind");
}

// Whether the body, going on from where `nesting` ends, reaches a stop at a
// wait taking a write made before it as made at the stop, reading and writing
// nothing on the way: it leaves blocks, enters them, goes round a loop that
// runs until left, and declares the wait from constants, and nothing else. A
// statement it comes to a second time is a loop with no such stop.
auto ReachesAStopFirst(const mir::CompilationUnit& unit, Nesting nesting)
    -> bool {
  std::vector<std::pair<const mir::Block*, std::size_t>> seen;
  while (true) {
    const mir::Block& block = *nesting.back().block;
    const std::size_t at = nesting.back().at;
    if (std::ranges::contains(seen, std::pair{&block, at})) {
      return false;
    }
    seen.emplace_back(&block, at);
    if (at == block.root_stmts.size()) {
      switch (nesting.back().end) {
        case BlockEnd::kResumesParent:
          nesting.pop_back();
          ++nesting.back().at;
          continue;
        case BlockEnd::kLoopsBack:
          nesting.back().at = 0;
          continue;
        case BlockEnd::kReads:
          return false;
      }
      throw InternalError("mir_transform: a block ending no way");
    }
    // Nothing for a statement the body goes on past, and otherwise whether
    // the statement is the stop sought.
    const auto enter = [&](mir::BlockId child, BlockEnd end) {
      nesting.push_back(
          EnclosingBlock{
              .block = &block.child_scopes.Get(child), .at = 0, .end = end});
      return std::optional<bool>{};
    };
    const auto past = [&] {
      ++nesting.back().at;
      return std::optional<bool>{};
    };
    const std::optional<bool> answer = std::visit(
        Overloaded{
            [&](const mir::EmptyStmt&) { return past(); },
            [&](const mir::LocalDeclStmt& decl) {
              return DeclaresAWaitReadingNothing(unit, block, decl)
                         ? past()
                         : std::optional{false};
            },
            [&](const mir::ExprStmt& stmt) -> std::optional<bool> {
              const auto* stop =
                  std::get_if<mir::WaitExpr>(&block.exprs.Get(stmt.expr).data);
              return stop != nullptr &&
                     TakesAWriteBeforeItAsAtTheStop(unit, block, *stop);
            },
            [&](const mir::BlockStmt& stmt) {
              return enter(stmt.scope, BlockEnd::kResumesParent);
            },
            [&](const mir::ForStmt& loop) {
              return RunsUntilLeft(loop)
                         ? enter(loop.scope, BlockEnd::kLoopsBack)
                         : std::optional{false};
            },
            [](const mir::TryStmt&) { return std::optional{false}; },
            [](const mir::RaiseStmt&) { return std::optional{false}; },
            [](const mir::FinallyStmt&) { return std::optional{false}; },
            [](const mir::IfStmt&) { return std::optional{false}; },
            [](const mir::SwitchStmt&) { return std::optional{false}; },
            [](const mir::WhileStmt&) { return std::optional{false}; },
            [](const mir::DoWhileStmt&) { return std::optional{false}; },
            [](const mir::BreakStmt&) { return std::optional{false}; },
            [](const mir::ContinueStmt&) { return std::optional{false}; },
            [](const mir::ReturnStmt&) { return std::optional{false}; }},
        block.stmts.Get(block.root_stmts.at(at)).data);
    if (answer.has_value()) {
      return *answer;
    }
  }
}

// The write of a whole value a statement's evaluation ends with, where it ends
// with one: the statement's expression, or the value a block expression it is
// ends with, which runs after its steps.
auto EndingWrite(const mir::Block& block, mir::ExprId id)
    -> std::optional<NodeRef> {
  const NodeRef value = ChainOf(NodeRef{.block = &block, .id = id}).value;
  if (mir::BuiltinCallOf(value.Get(), support::BuiltinFn::kSet) == nullptr) {
    return std::nullopt;
  }
  return value;
}

// Whether the storage `write` writes has a write made just before a stop of
// its own: a variable's, directly or through a reference, and never a net
// driver's.
auto HasABeforeStopForm(const mir::CompilationUnit& unit, NodeRef write)
    -> bool {
  const auto& call = std::get<mir::CallExpr>(write.Get().data);
  const std::optional<mir::ExprId> receiver =
      std::get<mir::Direct>(call.callee).receiver;
  return receiver.has_value() &&
         unit.types.Get(write.At(*receiver).Get().type)
             .Defines(support::BuiltinFn::kSetBeforeStop);
}

// Each block a statement holds and how the body goes on once it ends: past
// the statement where the block is one of its branches or what it runs once,
// back at its own start where it is the body of a loop that runs until left,
// and otherwise by what reads.
auto HeldBlocks(const mir::StmtData& data)
    -> std::vector<std::pair<mir::BlockId, BlockEnd>> {
  using Held = std::vector<std::pair<mir::BlockId, BlockEnd>>;
  return std::visit(
      Overloaded{
          [](const mir::EmptyStmt&) { return Held{}; },
          [](const mir::LocalDeclStmt&) { return Held{}; },
          [](const mir::ExprStmt&) { return Held{}; },
          [](const mir::RaiseStmt&) { return Held{}; },
          [](const mir::BreakStmt&) { return Held{}; },
          [](const mir::ContinueStmt&) { return Held{}; },
          [](const mir::ReturnStmt&) { return Held{}; },
          [](const mir::BlockStmt& s) {
            return Held{{s.scope, BlockEnd::kResumesParent}};
          },
          [](const mir::TryStmt& s) {
            return Held{
                {s.body, BlockEnd::kResumesParent},
                {s.handler, BlockEnd::kResumesParent}};
          },
          [](const mir::FinallyStmt& s) {
            return Held{
                {s.body, BlockEnd::kReads}, {s.cleanup, BlockEnd::kReads}};
          },
          [](const mir::IfStmt& s) {
            Held held{{s.then_scope, BlockEnd::kResumesParent}};
            if (s.else_scope.has_value()) {
              held.emplace_back(*s.else_scope, BlockEnd::kResumesParent);
            }
            return held;
          },
          [](const mir::SwitchStmt& s) {
            Held held;
            for (const mir::SwitchCase& selected : s.cases) {
              held.emplace_back(selected.body, BlockEnd::kResumesParent);
            }
            if (s.default_body.has_value()) {
              held.emplace_back(*s.default_body, BlockEnd::kResumesParent);
            }
            return held;
          },
          [](const mir::ForStmt& s) {
            return Held{
                {s.scope,
                 RunsUntilLeft(s) ? BlockEnd::kLoopsBack : BlockEnd::kReads}};
          },
          [](const mir::WhileStmt& s) {
            return Held{{s.scope, BlockEnd::kReads}};
          },
          [](const mir::DoWhileStmt& s) {
            return Held{{s.scope, BlockEnd::kReads}};
          }},
      data);
}

// Adds to `marked` each write of the block `nesting` ends in, at any depth,
// that the body follows with a stop taking it as made at the stop.
void CollectWritesBeforeAStop(
    const mir::CompilationUnit& unit, Nesting& nesting,
    std::vector<NodeRef>& marked) {
  const std::size_t depth = nesting.size() - 1;
  const mir::Block& block = *nesting[depth].block;
  for (std::size_t at = 0; at < block.root_stmts.size(); ++at) {
    nesting[depth].at = at;
    const mir::StmtData& data = block.stmts.Get(block.root_stmts[at]).data;
    if (const auto* stmt = std::get_if<mir::ExprStmt>(&data)) {
      const std::optional<NodeRef> write = EndingWrite(block, stmt->expr);
      if (write.has_value() && HasABeforeStopForm(unit, *write)) {
        Nesting after = nesting;
        after.back().at = at + 1;
        if (ReachesAStopFirst(unit, std::move(after))) {
          marked.push_back(*write);
        }
      }
    }
    for (const auto& [child, end] : HeldBlocks(data)) {
      nesting.push_back(
          EnclosingBlock{
              .block = &block.child_scopes.Get(child), .at = 0, .end = end});
      CollectWritesBeforeAStop(unit, nesting, marked);
      nesting.pop_back();
    }
  }
}

}  // namespace

auto WritesBeforeAStopOnBody(
    const PassContext& context, const mir::CallableCode& code)
    -> std::optional<mir::CallableCode> {
  if (!code.body.has_value()) {
    return std::nullopt;
  }
  const mir::CompilationUnit& unit = *context.unit;
  std::vector<NodeRef> marked;
  Nesting nesting{
      EnclosingBlock{.block = &*code.body, .at = 0, .end = BlockEnd::kReads}};
  CollectWritesBeforeAStop(unit, nesting, marked);
  if (marked.empty()) {
    return std::nullopt;
  }
  const RebuildRules rules{
      .expr = [&](BlockRebuild& rebuild,
                  mir::ExprId id) -> std::optional<mir::Expr> {
        if (!std::ranges::contains(
                marked, NodeRef{.block = &rebuild.From(), .id = id})) {
          return std::nullopt;
        }
        const mir::Expr& expr = rebuild.From().exprs.Get(id);
        mir::ExprData carried = rebuild.WithOperandsTaken(
            expr.data,
            [&](mir::ExprId operand) { return rebuild.Expr(operand); });
        std::get<mir::Direct>(std::get<mir::CallExpr>(carried).callee).target =
            support::BuiltinFn::kSetBeforeStop;
        return mir::Expr{.data = std::move(carried), .type = expr.type};
      }};
  return RebuildCode(code, rules);
}

}  // namespace lyra::mir_transform
