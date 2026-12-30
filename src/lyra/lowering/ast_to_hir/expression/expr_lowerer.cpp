#include "lyra/lowering/ast_to_hir/expression/expr_lowerer.hpp"

#include <optional>
#include <string>

#include <slang/ast/symbols/ValueSymbol.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/hir/expression_arenas.hpp"
#include "lyra/hir/procedural_var.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/type_id.hpp"

namespace lyra::lowering::ast_to_hir {

auto ExprLowerer::LookupProceduralVar(const slang::ast::ValueSymbol& var) const
    -> std::optional<hir::ProceduralVarId> {
  const auto it = procedural_var_bindings_.find(&var);
  if (it == procedural_var_bindings_.end()) return std::nullopt;
  return it->second;
}

auto ExprLowerer::DeclareVar(
    hir::ExpressionArenas& code, const slang::ast::ValueSymbol& var)
    -> hir::ProceduralVarId {
  const hir::ProceduralVarId id = code.procedural_vars.Declare();
  const auto [_, inserted] = procedural_var_bindings_.emplace(&var, id);
  if (!inserted) {
    throw InternalError(
        "ExprLowerer::DeclareVar: the code already declares this variable");
  }
  return id;
}

auto ExprLowerer::EnsureConstructVar(
    hir::ExpressionArenas& code, const slang::ast::ValueSymbol& var,
    hir::TypeId type) -> hir::ProceduralVarId {
  if (const auto declared = LookupProceduralVar(var)) return *declared;
  const hir::ProceduralVarId id = DeclareVar(code, var);
  code.procedural_vars.Define(
      id, hir::ProceduralVarDecl{
              .name = std::string{var.name},
              .type = type,
              .lifetime_extended = false,
              .observed = false,
              .init = std::nullopt});
  return id;
}

}  // namespace lyra::lowering::ast_to_hir
