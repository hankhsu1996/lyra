#include "lyra/lowering/hir_to_mir/property_recursion.hpp"

#include <algorithm>
#include <set>
#include <vector>

#include "lyra/hir/assertion.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/procedural_body.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// Adds to `found` the instantiations the text of `id` has instances of.
void FindInstantiated(
    const hir::ProceduralBody& body, hir::PropertyExprId id,
    std::set<hir::PropertyInstantiationId>& found) {
  hir::ForEachPartOf(
      body.property_exprs.Get(id), [](hir::ExprId) {},
      [](hir::SequenceExprId) {},
      [&](hir::PropertyExprId part) { FindInstantiated(body, part, found); },
      [&](hir::PropertyInstantiationId entered) { found.insert(entered); });
}

// The instantiations entered inside `instantiation`, however deep.
auto EnteredInside(
    const hir::ProceduralBody& body, hir::PropertyInstantiationId instantiation)
    -> std::set<hir::PropertyInstantiationId> {
  std::set<hir::PropertyInstantiationId> entered;
  std::vector<hir::PropertyInstantiationId> left{instantiation};
  while (!left.empty()) {
    const hir::PropertyInstantiationId from = left.back();
    left.pop_back();
    std::set<hir::PropertyInstantiationId> found;
    FindInstantiated(body, body.property_instantiations.Get(from).body, found);
    for (const hir::PropertyInstantiationId one : found) {
      if (entered.insert(one).second) left.push_back(one);
    }
  }
  return entered;
}

}  // namespace

auto EnteredAgainWith(
    const hir::ProceduralBody& body, hir::PropertyInstantiationId instantiation)
    -> std::set<hir::PropertyInstantiationId> {
  std::set<hir::PropertyInstantiationId> entered =
      EnteredInside(body, instantiation);
  std::erase_if(entered, [&](hir::PropertyInstantiationId one) {
    return !EnteredInside(body, one).contains(instantiation);
  });
  return entered;
}

auto Instantiates(
    const hir::ProceduralBody& body, hir::PropertyExprId id,
    const std::set<hir::PropertyInstantiationId>& instantiations) -> bool {
  std::set<hir::PropertyInstantiationId> found;
  FindInstantiated(body, id, found);
  return std::ranges::any_of(found, [&](hir::PropertyInstantiationId one) {
    return instantiations.contains(one);
  });
}

}  // namespace lyra::lowering::hir_to_mir
