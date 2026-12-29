#include "lyra/lowering/ast_to_hir/port_direction.hpp"

#include <slang/ast/SemanticFacts.h>
#include <slang/ast/symbols/PortSymbols.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/support/port_direction.hpp"

namespace lyra::lowering::ast_to_hir {

auto PortDirectionOf(const slang::ast::PortSymbol& port)
    -> support::PortDirection {
  switch (port.direction) {
    case slang::ast::ArgumentDirection::In:
      return support::PortDirection::kInput;
    case slang::ast::ArgumentDirection::Out:
      return support::PortDirection::kOutput;
    case slang::ast::ArgumentDirection::InOut:
      return support::PortDirection::kInOut;
    case slang::ast::ArgumentDirection::Ref:
      return support::PortDirection::kRef;
  }
  throw InternalError(
      "PortDirectionOf: a direction the language does not define");
}

}  // namespace lyra::lowering::ast_to_hir
