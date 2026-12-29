#include "lyra/lowering/ast_to_hir/hierarchy_override.hpp"

#include <slang/ast/Expression.h>
#include <slang/ast/symbols/ParameterSymbols.h>
#include <slang/ast/symbols/ValueSymbol.h>
#include <slang/ast/types/Type.h>

namespace lyra::lowering::ast_to_hir {

auto ValueSetElsewhere(const slang::ast::ParameterSymbol& param) -> bool {
  return param.isFromConfig() || param.isFromHierarchyOverride();
}

auto GivenAValue(const slang::ast::ParameterSymbol& param) -> bool {
  return param.isOverridden() || ValueSetElsewhere(param);
}

auto ValueWrittenAtInstantiation(const slang::ast::ParameterSymbol& param)
    -> const slang::ast::Expression* {
  if (!param.isOverridden() || ValueSetElsewhere(param)) {
    return nullptr;
  }
  return param.getInitializer();
}

auto ValueWrittenAtDeclaration(const slang::ast::ValueSymbol& param)
    -> const slang::ast::Expression* {
  const auto* parameter = param.as_if<slang::ast::ParameterSymbol>();
  const slang::ast::Expression* declared = parameter != nullptr
                                               ? parameter->getDefaultValue()
                                               : param.getInitializer();
  if (declared == nullptr || declared->bad() ||
      !declared->type->isMatching(param.getType())) {
    return nullptr;
  }
  return declared;
}

}  // namespace lyra::lowering::ast_to_hir
