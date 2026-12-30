#include "lyra/lowering/ast_to_hir/variable_uses.hpp"

#include <cstddef>
#include <span>
#include <unordered_map>
#include <utility>
#include <variant>
#include <vector>

#include <slang/ast/ASTVisitor.h>
#include <slang/ast/SemanticFacts.h>
#include <slang/ast/Statement.h>
#include <slang/ast/TimingControl.h>
#include <slang/ast/expressions/AssignmentExpressions.h>
#include <slang/ast/expressions/CallExpression.h>
#include <slang/ast/expressions/MiscExpressions.h>
#include <slang/ast/statements/LoopStatements.h>
#include <slang/ast/statements/MiscStatements.h>
#include <slang/ast/symbols/SubroutineSymbols.h>
#include <slang/ast/symbols/VariableSymbols.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/lowering/ast_to_hir/sensitivity.hpp"
#include "lyra/lowering/ast_to_hir/unit_identity.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// Walks the body in source order. At each enclosing detached fork it records,
// once the fork's own declarations are visited, the count of automatics
// declared so far as a boundary; a reference inside a branch to an automatic
// whose declaration index is below that boundary -- one of the fork's own or
// one declared before the fork, so enclosing the branch -- is a borrow. A
// branch's own locals are declared after the boundary and so are excluded.
struct VariableUseCollector
    : slang::ast::ASTVisitor<
          VariableUseCollector, slang::ast::VisitFlags::AllGood> {
  std::unordered_map<const slang::ast::VariableSymbol*, std::size_t>
      declared_index;
  std::size_t declared_count = 0;
  std::vector<std::size_t> detached_boundaries;
  SensitivityAnalyzer* sensitivity;
  const slang::ast::Symbol* containing_symbol;
  // Whether what is being walked is something a process may wait on.
  bool waited_on = false;
  VariableUses uses;

  VariableUseCollector(
      SensitivityAnalyzer& analyzer, const slang::ast::Symbol& containing)
      : sensitivity(&analyzer), containing_symbol(&containing) {
  }

  void Observe(const slang::ast::ValueSymbol& symbol) {
    const auto* const var = symbol.as_if<slang::ast::VariableSymbol>();
    if (var != nullptr && !HasStaticStorage(*var)) {
      uses.observed.insert(var);
    }
  }

  void Declare(const slang::ast::VariableSymbol& var) {
    if (!HasStaticStorage(var)) {
      declared_index.emplace(&var, declared_count++);
    }
  }

  // Walks what `walk` walks as something a process may wait on.
  template <typename Walk>
  void WalkWaitedOn(Walk walk) {
    const bool outer = std::exchange(waited_on, true);
    walk();
    waited_on = outer;
  }

  void handle(const slang::ast::VariableDeclStatement& s) {
    Declare(s.symbol);
    // A declaration's initializer is one of the expressions the body evaluates,
    // and it hangs off the declared symbol rather than under the statement, so
    // the walk reaches it only by descending through the symbol. LRM 9.3.2
    // makes that the interesting position: a branch's own declaration is
    // initialized when the branch starts running, so an enclosing automatic it
    // names has to outlive the scope that declared it.
    s.symbol.visit(*this);
    visitDefault(s);
  }

  // LRM 12.7.3: a foreach declares its loop variables itself, automatic, with
  // no declaration statement, so the loop is where each one is declared.
  void handle(const slang::ast::ForeachLoopStatement& s) {
    for (const auto& dim : s.loopDims) {
      if (dim.loopVar != nullptr) {
        Declare(*dim.loopVar);
      }
    }
    visitDefault(s);
  }

  // A fork's block items initialize in the forking process before any branch
  // is spawned (LRM 9.3.2), so a name in one is no borrow. They are variables
  // of the fork's scope, which every branch is inside, so a branch naming one
  // borrows it as it borrows any automatic declared before the fork.
  void handle(const slang::ast::BlockStatement& b) {
    if (!BranchesMayOutliveBlock(b.blockKind)) {
      visitDefault(b);
      return;
    }
    const ForkBody body = SplitForkBody(b);
    for (const slang::ast::Statement* declaration : body.declarations) {
      declaration->visit(*this);
    }
    detached_boundaries.push_back(declared_count);
    for (const slang::ast::Statement* branch : body.branches) {
      branch->visit(*this);
    }
    detached_boundaries.pop_back();
  }

  // Every event control names what it waits for here (LRM 9.4.2), whether a
  // statement stands under it or it stands inside an assignment, a trigger, a
  // repetition or a list.
  void handle(const slang::ast::SignalEventControl& c) {
    WalkWaitedOn([&] { visitDefault(c); });
  }

  // LRM 9.4.2.2: an implicit list is what the statement under it reads.
  void handle(const slang::ast::TimedStatement& s) {
    if (s.timing.kind == slang::ast::TimingControlKind::ImplicitEvent) {
      for (const AccessedPart& listed : sensitivity->AnalyzeImplicitEventList(
               s.stmt, *containing_symbol)) {
        Observe(*listed.symbol);
      }
    }
    visitDefault(s);
  }

  void handle(const slang::ast::WaitStatement& s) {
    WalkWaitedOn([&] { s.cond.visit(*this); });
    s.stmt.visit(*this);
  }

  void handle(const slang::ast::WaitOrderStatement& s) {
    WalkWaitedOn([&] { s.visitExprs(*this); });
    s.visitStmts(*this);
  }

  // What a property reads between two of its ticks, as a disable condition
  // does, is waited on (LRM 16.12).
  void handle(const slang::ast::ConcurrentAssertionStatement& s) {
    WalkWaitedOn([&] { s.visitExprs(*this); });
    s.visitStmts(*this);
  }

  void handle(const slang::ast::CallExpression& e) {
    e.visitExprsNoArgs(*this);
    const auto* const callee =
        std::get_if<const slang::ast::SubroutineSymbol*>(&e.subroutine);
    for (std::size_t i = 0; i < e.arguments().size(); ++i) {
      const slang::ast::Expression& actual = *e.arguments()[i];
      const bool lent_to_a_task =
          callee != nullptr &&
          (*callee)->subroutineKind == slang::ast::SubroutineKind::Task &&
          (*callee)->getArguments()[i]->direction ==
              slang::ast::ArgumentDirection::Ref;
      if (lent_to_a_task) {
        WalkWaitedOn([&] { actual.visit(*this); });
      } else {
        actual.visit(*this);
      }
    }
  }

  // A covergroup samples at a clocking event that may name its formals (LRM
  // 19.3), which one passed by reference is another name of the actual.
  void handle(const slang::ast::NewCovergroupExpression& e) {
    WalkWaitedOn([&] { visitDefault(e); });
  }

  void handle(const slang::ast::NamedValueExpression& e) {
    if (waited_on) Observe(e.symbol);
    if (const auto* var = e.symbol.as_if<slang::ast::VariableSymbol>()) {
      const auto it = declared_index.find(var);
      if (it != declared_index.end() && !detached_boundaries.empty() &&
          it->second < detached_boundaries.back()) {
        uses.lifetime_extended.insert(var);
      }
    }
    visitDefault(e);
  }
};

}  // namespace

auto SplitForkBody(const slang::ast::BlockStatement& block) -> ForkBody {
  ForkBody body;
  const auto place = [&](const slang::ast::Statement& child) {
    if (child.kind == slang::ast::StatementKind::VariableDeclaration) {
      body.declarations.push_back(&child);
    } else {
      body.branches.push_back(&child);
    }
  };
  if (block.body.kind == slang::ast::StatementKind::List) {
    for (const slang::ast::Statement* child :
         block.body.as<slang::ast::StatementList>().list) {
      place(*child);
    }
  } else {
    place(block.body);
  }
  return body;
}

auto BranchesMayOutliveBlock(slang::ast::StatementBlockKind kind) -> bool {
  switch (kind) {
    case slang::ast::StatementBlockKind::Sequential:
    case slang::ast::StatementBlockKind::JoinAll:
      return false;
    case slang::ast::StatementBlockKind::JoinAny:
    case slang::ast::StatementBlockKind::JoinNone:
      return true;
  }
  throw InternalError("BranchesMayOutliveBlock: unknown StatementBlockKind");
}

auto CollectVariableUses(
    SensitivityAnalyzer& sensitivity,
    const slang::ast::Symbol& containing_symbol,
    std::span<const slang::ast::VariableSymbol* const> declared_ahead,
    const slang::ast::Statement& body) -> VariableUses {
  VariableUseCollector collector(sensitivity, containing_symbol);
  for (const slang::ast::VariableSymbol* var : declared_ahead) {
    collector.Declare(*var);
  }
  body.visit(collector);
  return std::move(collector.uses);
}

}  // namespace lyra::lowering::ast_to_hir
