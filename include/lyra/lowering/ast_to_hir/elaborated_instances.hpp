#pragma once

#include <vector>

#include "lyra/lowering/ast_to_hir/climb.hpp"
#include "lyra/lowering/ast_to_hir/outside_reach.hpp"

namespace slang::ast {
class InstanceSymbol;
}  // namespace slang::ast

namespace lyra::lowering::ast_to_hir {

// What follows of each elaborated instance from where it stands and is read by
// every lowering above it: where each name leaving it lands.
//
// It is worked out from the source once and kept, which is why the lookup is
// const and the table is not; it is one answer for every instance read through
// one body, so it is kept under the instance the body was elaborated for. The
// rest of what an instance reaches, and what that comes to for it, is read only
// by its own lowering, which works it out when it starts and holds it until it
// ends.
class ElaboratedInstances {
 public:
  ElaboratedInstances() = default;
  ElaboratedInstances(const ElaboratedInstances&) = delete;
  auto operator=(const ElaboratedInstances&) -> ElaboratedInstances& = delete;
  ElaboratedInstances(ElaboratedInstances&&) = delete;
  auto operator=(ElaboratedInstances&&) -> ElaboratedInstances& = delete;
  ~ElaboratedInstances() = default;

  // Where each name leaving `inst` lands.
  [[nodiscard]] auto LandingsOf(const slang::ast::InstanceSymbol& inst) const
      -> const std::vector<ClimbAnchor>&;

 private:
  mutable LandingsByInstance landings_;
};

}  // namespace lyra::lowering::ast_to_hir
