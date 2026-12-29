#include "lyra/lowering/ast_to_hir/constraint_block.hpp"

#include <string_view>

#include <slang/ast/Symbol.h>
#include <slang/ast/symbols/ClassSymbols.h>
#include <slang/ast/types/Type.h>

namespace lyra::lowering::ast_to_hir {

auto OverriddenConstraintBlock(
    const slang::ast::ClassType& cls, std::string_view name)
    -> const slang::ast::ConstraintBlockSymbol* {
  const slang::ast::Type* base = cls.getBaseClass();
  while (base != nullptr) {
    const auto& base_class =
        base->getCanonicalType().as<slang::ast::ClassType>();
    // A class's own members share one name space (LRM 8.3), so the member of
    // the name is the constraint or nothing of that kind is.
    if (const slang::ast::Symbol* member = base_class.find(name)) {
      if (const auto* block =
              member->as_if<slang::ast::ConstraintBlockSymbol>();
          block != nullptr && block->getParentScope() == &base_class) {
        return block;
      }
    }
    base = base_class.getBaseClass();
  }
  return nullptr;
}

auto IntroducingConstraintBlock(const slang::ast::ConstraintBlockSymbol& block)
    -> const slang::ast::ConstraintBlockSymbol& {
  const slang::ast::ConstraintBlockSymbol* introducing = &block;
  while (const slang::ast::ConstraintBlockSymbol* overridden =
             OverriddenConstraintBlock(
                 introducing->getParentScope()
                     ->asSymbol()
                     .as<slang::ast::ClassType>(),
                 introducing->name)) {
    introducing = overridden;
  }
  return *introducing;
}

}  // namespace lyra::lowering::ast_to_hir
