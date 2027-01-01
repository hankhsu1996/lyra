#include "lyra/lowering/ast_to_hir/takeover_targets.hpp"

#include <slang/ast/ASTVisitor.h>
#include <slang/ast/Expression.h>
#include <slang/ast/expressions/AssignmentExpressions.h>
#include <slang/ast/expressions/MiscExpressions.h>
#include <slang/ast/statements/MiscStatements.h>
#include <slang/ast/symbols/MemberSymbols.h>
#include <slang/ast/symbols/ValueSymbol.h>

namespace lyra::lowering::ast_to_hir {

void TakeoverTargets::AddTargetsOf(
    const slang::ast::ProceduralAssignStatement& takeover) {
  AddNamedIn(takeover.assignment.as<slang::ast::AssignmentExpression>().left());
}

// A name inside a select's index is taken in as well. It is a constant there
// (LRM 10.6.2), so it is no variable or net.
void TakeoverTargets::AddNamedIn(const slang::ast::Expression& target) {
  auto names = slang::ast::makeVisitor(
      [&](auto&, const slang::ast::ValueExpressionBase& name) {
        const slang::ast::ValueSymbol* named = &name.symbol;
        while (const auto* port =
                   named->as_if<slang::ast::ModportPortSymbol>()) {
          if (port->explicitConnection != nullptr) {
            AddNamedIn(*port->explicitConnection);
            return;
          }
          if (port->internalSymbol == nullptr) return;
          named = &port->internalSymbol->as<slang::ast::ValueSymbol>();
        }
        declared_at_.insert(named->location);
      });
  target.visit(names);
}

auto TakeoverTargets::Contains(const slang::ast::ValueSymbol& declared) const
    -> bool {
  return declared_at_.contains(declared.location);
}

}  // namespace lyra::lowering::ast_to_hir
