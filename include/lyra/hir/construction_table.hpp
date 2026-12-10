#pragma once

#include <compare>
#include <cstdint>
#include <optional>
#include <span>
#include <vector>

#include "lyra/base/pool_id.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/lowering_ref.hpp"
#include "lyra/hir/owned_child_step.hpp"
#include "lyra/hir/scope_construction.hpp"
#include "lyra/hir/structural_scope.hpp"

namespace lyra::hir {

// Which entry of a scope's construction table an instantiation the scope
// declares is.
struct InstantiationIndex {
  std::uint32_t value = base::kUnassignedId;

  auto operator<=>(const InstantiationIndex&) const
      -> std::strong_ordering = default;
};

// Where the first object of the instance member `member` stands among the
// instantiations `scope` declares: every object of every member, the members
// in the order the scope declares them and each member's objects in row-major
// order (LRM 23.3.2). It is a fact of the scope alone, so the code of the
// scope names it wherever the scope stands, and counts out the member's other
// objects from there.
[[nodiscard]] auto InstantiationIndexOf(
    const StructuralScope& scope, InstanceMemberId member)
    -> InstantiationIndex;

struct PlacedBlock;

// The places of one generate, in the order its table lists them, each with
// the block an object builds there, and whether each block is handed the index
// its loop stood at (LRM 27.4), the one argument a block is ever handed, since
// a block has no parameter ports (Syntax 27-1).
struct GeneratePlaces {
  bool handed_an_index = false;
  std::vector<PlacedBlock> places;

  auto operator==(const GeneratePlaces&) const -> bool = default;
};

// The construction table one object of a scope is built with: at each
// instantiation the scope declares (LRM 23.3.2), which lowering of which unit
// is made, at each place of each of its generates, which block body is built
// and the table of that block in turn, and the value of each elaboration
// constant its code reads. Which body is made where, and those values, are the
// object's, stated where the program is assembled; the scope's code names an
// instantiation by where the scope declares it, a block by its generate and its
// place, and a constant by its position, so that code is the same wherever the
// scope stands. It is read off the lowering while its body is still held, which
// is why it carries the one fact of the body the assembly needs: whether each
// generate hands its blocks an index.
class ConstructionTable {
 public:
  // What a place no block stands at makes: nothing.
  ConstructionTable() = default;
  ConstructionTable(
      const CompilationUnit& unit, const StructuralScope& scope,
      const ScopeConstruction& construction);

  // What is made at each of this scope's instantiations, in index order.
  [[nodiscard]] auto Instantiated() const -> std::span<const LoweringRef> {
    return instantiated_;
  }
  // The places of each generate, in the order the scope declares them.
  [[nodiscard]] auto Generates() const -> std::span<const GeneratePlaces> {
    return generates_;
  }
  // The value of each elaboration constant, by its position.
  [[nodiscard]] auto ElaborationConstants() const
      -> std::span<const std::int32_t> {
    return elaboration_constants_;
  }

  auto operator==(const ConstructionTable&) const -> bool = default;

 private:
  std::vector<LoweringRef> instantiated_;
  std::vector<GeneratePlaces> generates_;
  std::vector<std::int32_t> elaboration_constants_;
};

// The block one place builds: its body among the unit's, absent where the
// object builds none there -- an alternative it did not select -- and what
// that block makes in turn, nothing where there is none.
struct PlacedBlock {
  std::optional<BlockBodyId> body;
  ConstructionTable made;

  auto operator==(const PlacedBlock&) const -> bool = default;
};

}  // namespace lyra::hir
