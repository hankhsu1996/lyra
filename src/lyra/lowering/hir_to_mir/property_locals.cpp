#include "lyra/lowering/hir_to_mir/property_locals.hpp"

#include <cstdint>
#include <functional>
#include <optional>
#include <span>
#include <variant>

#include "lyra/base/id_range.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/hir/assertion.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/place.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/lowering/hir_to_mir/kept_piece.hpp"
#include "lyra/lowering/hir_to_mir/operand_walk.hpp"
#include "lyra/lowering/hir_to_mir/property_condition.hpp"
#include "lyra/lowering/hir_to_mir/saved_operands.hpp"

namespace lyra::lowering::hir_to_mir {

PropertyLocalUses::PropertyLocalUses(
    const hir::ProceduralBody& body, const PropertyLocals& locals,
    std::span<const SavedOperand> saved)
    : body_(&body), locals_(&locals) {
  const auto count = static_cast<std::uint32_t>(saved.size());
  for (const SavedOperandId id : base::IdRange<SavedOperandId>{count}) {
    for (const hir::ExprId read : saved[id.value].reads) {
      saved_.emplace(read, id);
    }
  }
}

auto PropertyLocalUses::Of(const PropertyCondition& condition) const
    -> AttemptReads {
  AttemptReads reads;
  std::visit(
      Overloaded{
          [&](const BooleanCondition& boolean) { Read(boolean.expr, reads); },
          [&](const CaseItemCondition& item) {
            Read(item.subject, reads);
            for (const hir::ExprId label : item.labels) Read(label, reads);
          }},
      condition);
  return reads;
}

auto PropertyLocalUses::Of(std::span<const hir::LocalArgument> arguments) const
    -> LocalUse {
  LocalUse use;
  for (const hir::LocalArgument& argument : arguments) {
    Read(argument.actual, use.reads);
    use.sets.insert(argument.formal);
  }
  return use;
}

auto PropertyLocalUses::Of(hir::StmtId action) const -> AttemptReads {
  AttemptReads reads;
  ReadBy([&](const OperandWalk& walk) { WalkStmt(walk, action); }, reads);
  return reads;
}

auto PropertyLocalUses::Of(std::span<const hir::MatchItem> items) const
    -> LocalUse {
  LocalUse use;
  // What an item reads once one before it has set it is not the value the
  // items begin with.
  const auto read = [&](hir::ExprId expr) {
    AttemptReads reads;
    Read(expr, reads);
    for (const hir::ProceduralVarId local : reads.locals) {
      if (!use.sets.contains(local)) use.reads.locals.insert(local);
    }
    use.reads.saved.merge(reads.saved);
  };
  for (const hir::MatchItem& item : items) {
    const hir::Expr& expr = body_->code.exprs.Get(item.expr);
    const auto* assign = std::get_if<hir::AssignExpr>(&expr.data);
    const auto* step = std::get_if<hir::IncDecExpr>(&expr.data);
    std::optional<hir::ProceduralVarId> var;
    bool whole = false;
    if (assign != nullptr || step != nullptr) {
      const hir::Place place = hir::PlaceOf(
          body_->code.exprs, assign != nullptr ? assign->lhs : step->target);
      var = ProceduralVarRead(body_->code.exprs.Get(place.base));
      if (var.has_value() && !locals_->contains(*var)) var.reset();
      whole = place.projections.empty();
    }
    if (var.has_value() && whole && assign != nullptr &&
        !assign->compound.has_value()) {
      read(assign->rhs);
      use.sets.insert(*var);
      continue;
    }
    read(item.expr);
    if (!var.has_value() || use.sets.contains(*var)) continue;
    use.changes.insert(*var);
    if (!whole) use.writes_part.insert(*var);
  }
  return use;
}

void PropertyLocalUses::Read(hir::ExprId expr, AttemptReads& reads) const {
  ReadBy([&](const OperandWalk& walk) { walk(expr); }, reads);
}

template <typename Walks>
void PropertyLocalUses::ReadBy(const Walks& walk, AttemptReads& reads) const {
  const std::function<bool(hir::ExprId)> visit = [&](hir::ExprId id) {
    if (const auto saved = saved_.find(id); saved != saved_.end()) {
      reads.saved.insert(saved->second);
      return false;
    }
    const std::optional<hir::ProceduralVarId> var =
        ProceduralVarRead(body_->code.exprs.Get(id));
    if (var.has_value() && locals_->contains(*var)) reads.locals.insert(*var);
    return true;
  };
  walk(OperandWalk{.body = body_, .visit = &visit});
}

}  // namespace lyra::lowering::hir_to_mir
