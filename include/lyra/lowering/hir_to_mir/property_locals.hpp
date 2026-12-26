#pragma once

#include <map>
#include <set>
#include <span>

#include "lyra/hir/assertion.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/lowering/hir_to_mir/property_condition.hpp"
#include "lyra/lowering/hir_to_mir/saved_operands.hpp"

namespace lyra::lowering::hir_to_mir {

using PropertyLocals = std::set<hir::ProceduralVarId>;

// What a part of an assertion reads that one attempt alone holds: local
// variables of its property, and values it saved (LRM 16.14.6.1).
struct AttemptReads {
  PropertyLocals locals;
  std::set<SavedOperandId> saved;
};

// What setting formals or running match items does with the local variables of
// a property (LRM 16.10).
struct LocalUse {
  AttemptReads reads;
  // Those given a value that owes nothing to the one before.
  PropertyLocals sets;
  // Those given one made of the one before, which are among `reads` too.
  PropertyLocals changes;
  // Those of `changes` it writes only a part of, which one with no value yet
  // can be (LRM 16.10).
  PropertyLocals writes_part;
};

// Finds what the parts of an assertion do with the local variables of its
// property, those `locals` holds as a part is asked about, and with the values
// `saved` lists.
class PropertyLocalUses {
 public:
  PropertyLocalUses(
      const hir::ProceduralBody& body, const PropertyLocals& locals,
      std::span<const SavedOperand> saved);

  [[nodiscard]] auto Of(const PropertyCondition& condition) const
      -> AttemptReads;
  [[nodiscard]] auto Of(hir::StmtId action) const -> AttemptReads;
  // Every actual is read before any formal is set (LRM 16.10).
  [[nodiscard]] auto Of(std::span<const hir::LocalArgument> arguments) const
      -> LocalUse;
  [[nodiscard]] auto Of(std::span<const hir::MatchItem> items) const
      -> LocalUse;

 private:
  void Read(hir::ExprId expr, AttemptReads& reads) const;
  // Adds what `walk` comes to, handed the walk to go through it by.
  template <typename Walks>
  void ReadBy(const Walks& walk, AttemptReads& reads) const;

  const hir::ProceduralBody* body_;
  const PropertyLocals* locals_;
  std::map<hir::ExprId, SavedOperandId> saved_;
};

}  // namespace lyra::lowering::hir_to_mir
