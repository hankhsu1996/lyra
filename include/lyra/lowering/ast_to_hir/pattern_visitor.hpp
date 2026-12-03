#pragma once

// A walk over the text a design element's body writes -- the pattern every
// instance of it is made from -- rather than over the instantiation the front
// end elaborated, which keeps some of that text where the elaboration used it
// instead of where the source wrote it. A unit is compiled once for many
// instances, so each expression belongs to the body that wrote it:
//
// - What an instantiation writes for an instance -- its connections and the
//   values it assigns the instance's parameters (LRM 23.3.2, 23.10.2) -- is
//   the holding body's, though the front end keeps the values under the
//   instance's own parameters. The instance's body is a pattern of its own and
//   is not entered.
// - A parameter's own text is the default its declaration writes, whatever an
//   instantiation assigned it, since every object left to the default
//   evaluates it in the declaring scope (LRM 6.20.1, 23.10).
// - A generate construct's scheme, and a conditional one's condition and case
//   items, are run by the construction as written (LRM 27.4, 27.5), whichever
//   alternative they selected here; each is visited once, though every block
//   of the construct states it.
// - A name a view defines with an expression of its own (LRM 25.5.4), and the
//   target of a disable (LRM 9.6.2), are visited, though the front end's own
//   walk passes both by.
//
// A walk deriving from this one decides what it does at each expression it
// reaches, and may change which blocks of a construct it enters by handling
// the block itself, still visiting what selects the block through this walk.

#include <unordered_set>

#include <slang/ast/ASTVisitor.h>
#include <slang/ast/Expression.h>
#include <slang/ast/statements/MiscStatements.h>
#include <slang/ast/symbols/BlockSymbols.h>
#include <slang/ast/symbols/InstanceSymbols.h>
#include <slang/ast/symbols/MemberSymbols.h>
#include <slang/ast/symbols/ParameterSymbols.h>

#include "lyra/lowering/ast_to_hir/hierarchy_override.hpp"

namespace lyra::lowering::ast_to_hir {

template <typename Derived>
class PatternVisitor
    : public slang::ast::ASTVisitor<Derived, slang::ast::VisitFlags::AllGood> {
 public:
  void handle(const slang::ast::InstanceSymbol& inst) {
    inst.visitExprs(Self());
    for (const slang::ast::ParameterSymbolBase* base :
         inst.body.getParameters()) {
      const auto* param = base->symbol.as_if<slang::ast::ParameterSymbol>();
      if (param == nullptr) continue;
      if (const slang::ast::Expression* written =
              ValueWrittenAtInstantiation(inst, *param)) {
        written->visit(Self());
      }
    }
  }

  void handle(const slang::ast::ParameterSymbol& param) {
    if (const slang::ast::Expression* declared =
            ValueWrittenAtDeclaration(param)) {
      declared->visit(Self());
    }
  }

  void handle(const slang::ast::GenerateBlockSymbol& block) {
    VisitSelection(block);
    this->visitDefault(block);
  }

  void handle(const slang::ast::GenerateBlockArraySymbol& loop) {
    for (const slang::ast::Expression* scheme :
         {loop.initialExpression, loop.stopExpression, loop.iterExpression}) {
      if (scheme != nullptr) scheme->visit(Self());
    }
    this->visitDefault(loop);
  }

  void handle(const slang::ast::ModportPortSymbol& port) {
    if (port.explicitConnection != nullptr) {
      port.explicitConnection->visit(Self());
    }
    this->visitDefault(port);
  }

  void handle(const slang::ast::DisableStatement& disable) {
    disable.target.visit(Self());
  }

 protected:
  // The front end states the conditions a block stands under on the block,
  // sharing one expression among every block of a construct and one span of
  // labels among every block under a case item.
  void VisitSelection(const slang::ast::GenerateBlockSymbol& block) {
    for (const slang::ast::GenerateSelection& selection : block.selectionPath) {
      if (selection.condition != nullptr) VisitOnce(*selection.condition);
      for (const slang::ast::Expression* item : selection.caseItems) {
        VisitOnce(*item);
      }
    }
  }

 private:
  PatternVisitor() = default;
  friend Derived;

  auto Self() -> Derived& {
    return *static_cast<Derived*>(this);
  }

  void VisitOnce(const slang::ast::Expression& selecting) {
    if (selections_visited_.insert(&selecting).second) {
      selecting.visit(Self());
    }
  }

  std::unordered_set<const slang::ast::Expression*> selections_visited_;
};

}  // namespace lyra::lowering::ast_to_hir
