#pragma once

#include <unordered_set>

#include <slang/ast/Expression.h>
#include <slang/ast/statements/MiscStatements.h>
#include <slang/ast/symbols/ValueSymbol.h>
#include <slang/text/SourceLocation.h>

namespace lyra::lowering::ast_to_hir {

// The declarations of every variable and net some statement of the design may
// take over, by a `force` or a procedural `assign` (LRM 10.6). The statement
// may stand in any unit, and may name one object of many, so what is kept is
// where the declaration is written: every object built from it is described
// alike, and a unit compiled once for all of them states one answer.
class TakeoverTargets {
 public:
  void AddTargetsOf(const slang::ast::ProceduralAssignStatement& takeover);

  [[nodiscard]] auto Contains(const slang::ast::ValueSymbol& declared) const
      -> bool;

 private:
  // Takes in each variable or net `target` names, and what stands behind a name
  // a modport defines (LRM 25.5.4).
  void AddNamedIn(const slang::ast::Expression& target);

  std::unordered_set<slang::SourceLocation> declared_at_;
};

}  // namespace lyra::lowering::ast_to_hir
