#include "lyra/hir/construction_table.hpp"

#include <cstdint>
#include <variant>
#include <vector>

#include "lyra/base/overloaded.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/lowering_ref.hpp"
#include "lyra/hir/owned_child_step.hpp"
#include "lyra/hir/scope_construction.hpp"
#include "lyra/hir/structural_scope.hpp"

namespace lyra::hir {

auto InstantiationIndexOf(const StructuralScope& scope, InstanceMemberId member)
    -> InstantiationIndex {
  std::uint32_t before = 0;
  for (std::uint32_t m = 0; m < member.value; ++m) {
    before += static_cast<std::uint32_t>(
        scope.instance_members.Get(InstanceMemberId{m}).taken.size());
  }
  return InstantiationIndex{before};
}

ConstructionTable::ConstructionTable(
    const CompilationUnit& unit, const StructuralScope& scope,
    const ScopeConstruction& construction)
    : elaboration_constants_(construction.elaboration_constants) {
  for (const std::vector<LoweringRef>& member : construction.instances) {
    instantiated_.insert(instantiated_.end(), member.begin(), member.end());
  }
  generates_.reserve(construction.generates.size());
  for (const GenerateId g : scope.generates.Ids()) {
    const Generate& generate = scope.generates.Get(g);
    GeneratePlaces& placed = generates_.emplace_back();
    placed.handed_an_index = std::visit(
        Overloaded{
            [](const SingleBlock&) { return false; },
            [](const BlocksRepeat&) { return true; },
            [](const BlocksChoose&) { return false; }},
        generate.counting);
    placed.places.reserve(construction.generates[g.value].size());
    for (const BlockConstruction& block : construction.generates[g.value]) {
      placed.places.push_back(
          PlacedBlock{
              .body = block.body,
              .made = block.body.has_value()
                          ? ConstructionTable(
                                unit, unit.block_bodies.Get(*block.body).scope,
                                block.built)
                          : ConstructionTable()});
    }
  }
}

}  // namespace lyra::hir
