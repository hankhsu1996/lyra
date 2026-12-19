#include "lyra/lowering/ast_to_hir/elaborated_instances.hpp"

#include <vector>

#include <slang/ast/symbols/InstanceSymbols.h>

#include "lyra/lowering/ast_to_hir/climb.hpp"
#include "lyra/lowering/ast_to_hir/outside_reach.hpp"

namespace lyra::lowering::ast_to_hir {

auto ElaboratedInstances::LandingsOf(const slang::ast::InstanceSymbol& inst)
    const -> const std::vector<ClimbAnchor>& {
  return ast_to_hir::LandingsOf(inst, landings_);
}

}  // namespace lyra::lowering::ast_to_hir
