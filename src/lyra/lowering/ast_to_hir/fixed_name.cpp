#include "lyra/lowering/ast_to_hir/fixed_name.hpp"

#include <string>

#include <slang/ast/Scope.h>
#include <slang/ast/Symbol.h>
#include <slang/ast/symbols/ClassSymbols.h>

#include "lyra/hir/class_declaration.hpp"
#include "lyra/hir/fixed_name.hpp"
#include "lyra/lowering/ast_to_hir/unit_identity.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// The innermost scope of the design hierarchy `scope` is or lies in, where
// one is: the one whose instance's name a run puts in front of everything
// declared inside it.
auto InnermostInstanceScope(const slang::ast::Scope& scope)
    -> const slang::ast::Scope* {
  for (const slang::ast::Scope* level = &scope; level != nullptr;
       level = level->asSymbol().getParentScope()) {
    if (IsInstanceScope(*level)) return level;
  }
  return nullptr;
}

}  // namespace

auto FixedNameOf(const slang::ast::Scope& scope) -> hir::FixedName {
  const slang::ast::Scope* instance = InnermostInstanceScope(scope);
  if (instance == &scope) return hir::NameBelowInstance{};
  const slang::ast::Symbol& symbol = scope.asSymbol();
  if (symbol.kind == slang::ast::SymbolKind::CompilationUnit) {
    return hir::WholeName{};
  }
  if (const auto* cls = symbol.as_if<slang::ast::ClassType>();
      cls != nullptr &&
      RunTimeClassMakerOf(*cls) == hir::RunTimeClassMaker::kProgram) {
    return hir::NameBelowSpecialization{};
  }
  // The front end writes the instance's name, then `.`, then what the
  // instance declares, so what follows that is the scope's name below it.
  const std::string name = symbol.getHierarchicalPath();
  if (instance == nullptr) return hir::WholeName{.text = name};
  const std::string instance_name = instance->asSymbol().getHierarchicalPath();
  return hir::NameBelowInstance{.text = name.substr(instance_name.size() + 1)};
}

}  // namespace lyra::lowering::ast_to_hir
