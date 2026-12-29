#pragma once

#include <slang/ast/symbols/PortSymbols.h>

#include "lyra/support/port_direction.hpp"

namespace lyra::lowering::ast_to_hir {

// The direction `port` is declared with (LRM 23.2.2.3).
auto PortDirectionOf(const slang::ast::PortSymbol& port)
    -> support::PortDirection;

}  // namespace lyra::lowering::ast_to_hir
