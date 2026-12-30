#pragma once

#include <span>
#include <unordered_set>
#include <vector>

#include <slang/ast/SemanticFacts.h>

namespace slang::ast {
class BlockStatement;
class Statement;
class Symbol;
class VariableSymbol;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

class SensitivityAnalyzer;

// A fork-join block's body: its block_item_declarations, which the grammar
// places first and which run in the forking process, then each statement it
// spawns as a process of its own (LRM 9.3.2).
struct ForkBody {
  std::vector<const slang::ast::Statement*> declarations;
  std::vector<const slang::ast::Statement*> branches;
};
[[nodiscard]] auto SplitForkBody(const slang::ast::BlockStatement& block)
    -> ForkBody;

// Whether a block of `kind` can be left while branches it started still run,
// and so outlive the scope around it: a fork that does not wait for every
// branch (LRM 9.3.2 Table 9-1).
[[nodiscard]] auto BranchesMayOutliveBlock(slang::ast::StatementBlockKind kind)
    -> bool;

// What a body does with the automatic variables it declares that decides how
// each is stored, read off the whole body before any of it is lowered.
struct VariableUses {
  // LRM 6.21: those a detached (join_none / join_any) fork branch borrows and
  // can outlive. A borrow is a reference inside such a branch to an automatic
  // of a scope enclosing the branch -- one of the fork's own block items, or
  // one declared before the fork; a branch's own locals are excluded.
  std::unordered_set<const slang::ast::VariableSymbol*> lifetime_extended;
  // Those a process may wait on: one a wait of the body names, its branches'
  // included (LRM 9.4.2, 9.4.3), and one the body lends to a task, which may
  // wait on its `ref` formal (LRM 13.5.2). Nothing else reaches a variable a
  // body declares, so no wait names any other. A name that only stands beside
  // what is waited on, as the index of an element does, is counted too.
  std::unordered_set<const slang::ast::VariableSymbol*> observed;
};

// `containing_symbol` is the process or the subroutine `body` is of, and
// `declared_ahead` are the variables the body's scope declares before any
// statement of it -- a subroutine's formal arguments and its result -- which
// every fork in the body therefore encloses.
[[nodiscard]] auto CollectVariableUses(
    SensitivityAnalyzer& sensitivity,
    const slang::ast::Symbol& containing_symbol,
    std::span<const slang::ast::VariableSymbol* const> declared_ahead,
    const slang::ast::Statement& body) -> VariableUses;

}  // namespace lyra::lowering::ast_to_hir
