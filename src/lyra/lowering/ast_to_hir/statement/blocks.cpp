#include "lyra/lowering/ast_to_hir/statement/blocks.hpp"

#include <expected>
#include <optional>
#include <string>
#include <utility>
#include <vector>

#include <slang/ast/ASTVisitor.h>
#include <slang/ast/Statement.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/statements/LoopStatements.h>
#include <slang/ast/statements/MiscStatements.h>
#include <slang/ast/symbols/BlockSymbols.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/lowering/ast_to_hir/lifetime_extension.hpp"
#include "lyra/lowering/ast_to_hir/name_in_a_path.hpp"
#include "lyra/lowering/ast_to_hir/process_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// The identifier the source gave a `begin` / `fork`, absent when it gave none.
// A block slang recorded no symbol for and one whose symbol carries no name are
// the same case: LRM 9.3.5 makes the `block_identifier` what a name outside can
// reach, and neither has one. A statement label (LRM 9.3.5) arrives here too,
// since slang records it as the block symbol's name.
auto SourceBlockName(const slang::ast::StatementBlockSymbol* symbol)
    -> std::optional<std::string> {
  if (symbol == nullptr || symbol->name.empty()) {
    return std::nullopt;
  }
  return NameInAPath(*symbol);
}

// The one statement `block` holds where it is a named `begin` / `end`, which
// LRM 9.3.5 makes that statement written under the block's name as its label,
// and null for any other block.
auto LabelledStatementOf(const slang::ast::BlockStatement& block)
    -> const slang::ast::Statement* {
  switch (block.blockKind) {
    case slang::ast::StatementBlockKind::Sequential:
      break;
    case slang::ast::StatementBlockKind::JoinAll:
    case slang::ast::StatementBlockKind::JoinAny:
    case slang::ast::StatementBlockKind::JoinNone:
      return nullptr;
  }
  if (!SourceBlockName(block.blockSymbol).has_value()) return nullptr;
  const auto* list = block.body.as_if<slang::ast::StatementList>();
  if (list == nullptr) return &block.body;
  return list->list.size() == 1 ? list->list.front() : nullptr;
}

// The lexical declaration scope a `begin` / `fork` opens (LRM 9.3.4 / 9.3.2).
// Every one of them opens exactly one: of the construct's kind where the front
// end made the block a scope, which it does where the source named it or it
// directly declares an item (LRM 9.3.4, 37.12 detail 1), and one no name can
// reach where it made none.
//
// Its identity comes from the compilation unit's declaration pass where that
// pass minted one -- a block the source named, which a peer can name before
// this walk reaches it, and one a static variable is written in, which its
// scope declares as written there -- and is minted here otherwise, for a block
// nothing outside this body names.
class ProceduralScope {
 public:
  ProceduralScope(
      ProcessLowerer& proc, const WalkFrame& enclosing,
      const slang::ast::BlockStatement& block, hir::ProceduralScopeKind kind)
      : ProceduralScope(
            proc, enclosing, block.blockSymbol,
            block.blockSymbol == nullptr ? hir::ProceduralScopeKind::kImplicit
                                         : kind,
            SourceBlockName(block.blockSymbol), LabelledStatementOf(block)) {
  }

  ProceduralScope(const ProceduralScope&) = delete;
  auto operator=(const ProceduralScope&) -> ProceduralScope& = delete;
  ProceduralScope(ProceduralScope&&) = delete;
  auto operator=(ProceduralScope&&) -> ProceduralScope& = delete;
  ~ProceduralScope() = default;

  // The frame the construct's statements lower under.
  [[nodiscard]] auto Frame() const -> const WalkFrame& {
    return frame_;
  }

  // Fills the finished contents into the scope's identity and hangs it under
  // the enclosing one, yielding the scope the construct opened.
  auto Seal() -> hir::ProceduralScopeId {
    return enclosing_.SealScope(std::move(open_));
  }

 private:
  ProceduralScope(
      ProcessLowerer& proc, const WalkFrame& enclosing,
      const slang::ast::StatementBlockSymbol* symbol,
      hir::ProceduralScopeKind kind, std::optional<std::string> source_name,
      const slang::ast::Statement* labelled)
      : enclosing_(enclosing),
        open_(
            IdentityOf(proc, enclosing, symbol), kind, std::move(source_name),
            labelled),
        frame_(enclosing.WithOpenScope(&open_)) {
  }

  static auto IdentityOf(
      const ProcessLowerer& proc, const WalkFrame& enclosing,
      const slang::ast::StatementBlockSymbol* symbol)
      -> hir::ProceduralScopeId {
    if (symbol != nullptr) {
      if (const auto minted =
              proc.Owner().LookupMintedProceduralScope(*symbol)) {
        return minted->scope;
      }
      if (!symbol->name.empty()) {
        throw InternalError(
            "ProceduralScope: a block the source named was not minted by the "
            "declaration pass -- please report this as a bug");
      }
    }
    return enclosing.ProceduralScopes().Declare();
  }

  WalkFrame enclosing_;
  OpenProceduralScope open_;
  WalkFrame frame_;
};

// What opened a sequential block: a `for` loop declaring its own variables,
// whose block declares them; a `foreach` loop, which LRM 12.7.1 and 12.7.3
// make an implicit block around the loop; or a `begin ... end` the source wrote
// or a statement label opened (LRM 9.3.5), a label on a `for` declaring no
// variable among them.
auto SequentialKindOf(const slang::ast::BlockStatement& block)
    -> hir::ProceduralScopeKind {
  if (block.body.kind == slang::ast::StatementKind::ForeachLoop) {
    return hir::ProceduralScopeKind::kForeach;
  }
  const auto* list = block.body.as_if<slang::ast::StatementList>();
  if (list == nullptr) return hir::ProceduralScopeKind::kBegin;
  for (const slang::ast::Statement* statement : list->list) {
    const auto* loop = statement->as_if<slang::ast::ForLoopStatement>();
    if (loop != nullptr && !loop->loopVars.empty() &&
        loop->loopVars.front()->getParentScope() == block.blockSymbol) {
      return hir::ProceduralScopeKind::kFor;
    }
  }
  return hir::ProceduralScopeKind::kBegin;
}

// The join keyword a fork's block kind is (LRM 9.3.2 Table 9-1).
auto JoinModeOf(slang::ast::StatementBlockKind kind) -> hir::JoinMode {
  switch (kind) {
    case slang::ast::StatementBlockKind::JoinAll:
      return hir::JoinMode::kAll;
    case slang::ast::StatementBlockKind::JoinAny:
      return hir::JoinMode::kAny;
    case slang::ast::StatementBlockKind::JoinNone:
      return hir::JoinMode::kNone;
    case slang::ast::StatementBlockKind::Sequential:
      break;
  }
  throw InternalError("JoinModeOf: a sequential block is no fork");
}

// The kind of scope a fork joining as `mode` opens.
auto ForkScopeKind(hir::JoinMode mode) -> hir::ProceduralScopeKind {
  switch (mode) {
    case hir::JoinMode::kAll:
      return hir::ProceduralScopeKind::kForkJoin;
    case hir::JoinMode::kAny:
      return hir::ProceduralScopeKind::kForkJoinAny;
    case hir::JoinMode::kNone:
      return hir::ProceduralScopeKind::kForkJoinNone;
  }
  throw InternalError("ForkScopeKind: unknown join mode");
}

auto ScopeKindOf(const slang::ast::BlockStatement& block)
    -> hir::ProceduralScopeKind {
  if (block.blockKind == slang::ast::StatementBlockKind::Sequential) {
    return SequentialKindOf(block);
  }
  return ForkScopeKind(JoinModeOf(block.blockKind));
}

class ScopeDefiner : public slang::ast::ASTVisitor<
                         ScopeDefiner, slang::ast::VisitFlags::Statements> {
 public:
  ScopeDefiner(ProcessLowerer& proc, WalkFrame frame)
      : proc_(&proc), frame_(std::move(frame)) {
  }

  void handle(const slang::ast::BlockStatement& block) {
    ProceduralScope scope(*proc_, frame_, block, ScopeKindOf(block));
    ScopeDefiner inner(*proc_, scope.Frame());
    block.body.visit(inner);
    scope.Seal();
  }

 private:
  ProcessLowerer* proc_;
  WalkFrame frame_;
};

// LRM 9.3.2 parallel block. Each parallel statement becomes one branch. A
// function body cannot suspend, so the frontend rejects `join` / `join_any`
// there; `join_none` spawns without awaiting and needs no coroutine host.
auto LowerForkStmt(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::BlockStatement& block, source::Span span)
    -> diag::Result<hir::Stmt> {
  const hir::JoinMode mode = JoinModeOf(block.blockKind);

  // LRM 9.3.2: a fork's block_item_declarations are variables of the fork's
  // scope, initialized in the parent at block entry before any branch spawns.
  // They lower in the parent execution context but attach to the fork scope,
  // so only a branch is ever lowered as one its fork may not wait for.
  ProceduralScope scope(proc, frame, block, ScopeKindOf(block));
  const WalkFrame& fork_scope_frame = scope.Frame();

  const ForkBody body = SplitForkBody(block);
  std::vector<hir::StmtId> declarations;
  for (const slang::ast::Statement* declaration : body.declarations) {
    auto declaration_stmt = proc.LowerStmt(*declaration, fork_scope_frame);
    if (!declaration_stmt) {
      return std::unexpected(std::move(declaration_stmt.error()));
    }
    declarations.push_back(fork_scope_frame.current_procedural_body->stmts.Add(
        *std::move(declaration_stmt)));
  }

  std::vector<hir::StmtId> branches;
  branches.reserve(body.branches.size());
  const WalkFrame branch_frame = BranchesMayOutliveBlock(block.blockKind)
                                     ? fork_scope_frame.WithinDetachedBranch()
                                     : fork_scope_frame;
  for (const slang::ast::Statement* child : body.branches) {
    auto child_stmt = proc.LowerStmt(*child, branch_frame);
    if (!child_stmt) return std::unexpected(std::move(child_stmt.error()));
    branches.push_back(branch_frame.current_procedural_body->stmts.Add(
        *std::move(child_stmt)));
  }

  return hir::Stmt{
      .data =
          hir::ForkStmt{
              .mode = mode,
              .declarations = std::move(declarations),
              .branches = std::move(branches),
              .scope = scope.Seal()},
      .span = frame.InternSpan(span)};
}

}  // namespace

auto LowerStatementListStmt(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::StatementList& list, source::Span span)
    -> diag::Result<hir::Stmt> {
  // Statements the source wrote without a `begin ... end` around them, which
  // LRM 13.4 gives the same sequential meaning as a begin-end group. The
  // sequence is a statement and not a declaration scope: what a task or an
  // `initial` writes at its own level belongs to that construct, whose scope
  // the walk is already in, and LRM 6.21 makes which scope a declaration sits
  // in the difference between a name outside reaching it and not.
  const hir::ProceduralScopeId scope = frame.SealScope(
      OpenProceduralScope{
          frame.ProceduralScopes().Declare(),
          hir::ProceduralScopeKind::kImplicit, std::nullopt});

  std::vector<hir::StmtId> kids;
  kids.reserve(list.list.size());
  for (const auto* child : list.list) {
    auto child_stmt = proc.LowerStmt(*child, frame);
    if (!child_stmt) return std::unexpected(std::move(child_stmt.error()));
    kids.push_back(
        frame.current_procedural_body->stmts.Add(*std::move(child_stmt)));
  }

  return hir::Stmt{
      .data = hir::BlockStmt{.statements = std::move(kids), .scope = scope},
      .span = frame.InternSpan(span)};
}

auto LowerBlockStmt(
    ProcessLowerer& proc, WalkFrame frame,
    const slang::ast::BlockStatement& block, source::Span span)
    -> diag::Result<hir::Stmt> {
  if (block.blockKind != slang::ast::StatementBlockKind::Sequential) {
    return LowerForkStmt(proc, frame, block, span);
  }
  ProceduralScope scope(proc, frame, block, ScopeKindOf(block));
  const WalkFrame& body_frame = scope.Frame();

  std::vector<hir::StmtId> kids;
  if (block.body.kind == slang::ast::StatementKind::List) {
    const auto& list = block.body.as<slang::ast::StatementList>();
    kids.reserve(list.list.size());
    for (const auto* child : list.list) {
      auto child_stmt = proc.LowerStmt(*child, body_frame);
      if (!child_stmt) return std::unexpected(std::move(child_stmt.error()));
      kids.push_back(body_frame.current_procedural_body->stmts.Add(
          *std::move(child_stmt)));
    }
  } else {
    auto child_stmt = proc.LowerStmt(block.body, body_frame);
    if (!child_stmt) return std::unexpected(std::move(child_stmt.error()));
    kids.push_back(
        body_frame.current_procedural_body->stmts.Add(*std::move(child_stmt)));
  }

  return hir::Stmt{
      .data =
          hir::BlockStmt{.statements = std::move(kids), .scope = scope.Seal()},
      .span = frame.InternSpan(span)};
}

void DefineScopesOf(
    ProcessLowerer& proc, const WalkFrame& frame,
    const slang::ast::Statement& stmt) {
  ScopeDefiner definer(proc, frame);
  stmt.visit(definer);
}

}  // namespace lyra::lowering::ast_to_hir
