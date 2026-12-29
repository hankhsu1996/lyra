#pragma once

#include "lyra/hir/param_direction.hpp"

namespace slang::ast {
class ValueSymbol;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

// A parameter of a function evaluating an expression: `variable`, which the
// expression names, stands in the function for what the call hands it, taken as
// `direction` says.
struct EvaluatorParameter {
  const slang::ast::ValueSymbol* variable = nullptr;
  hir::ParamDirection direction = hir::ParamDirection::kConstRef;
};

}  // namespace lyra::lowering::ast_to_hir
