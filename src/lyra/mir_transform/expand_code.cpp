#include "lyra/mir_transform/expand_code.hpp"

#include <optional>
#include <utility>
#include <variant>

#include "lyra/mir/closure.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/operand_use.hpp"
#include "lyra/mir_transform/node_ref.hpp"

namespace lyra::mir_transform {

auto InitReadBy(NodeRef node, const LocalInits& inits)
    -> std::optional<NodeRef> {
  const auto* read = std::get_if<mir::CopyExpr>(&node.Get().data);
  if (read == nullptr) {
    return std::nullopt;
  }
  const std::optional<mir::LocalId> local =
      mir::ReferencedLocal(node.block->exprs.Get(read->place).data);
  const auto found = local.has_value() ? inits.find(*local) : inits.end();
  if (found == inits.end()) {
    return std::nullopt;
  }
  return found->second;
}

auto IsSafeToExpand(NodeRef node, const LocalInits& inits) -> bool {
  if (const std::optional<NodeRef> init = InitReadBy(node, inits)) {
    return IsSafeToExpand(*init, inits);
  }
  const mir::ExprData& data = node.Get().data;
  if (std::holds_alternative<mir::BlockExpr>(data) ||
      std::holds_alternative<mir::ConditionalExpr>(data) ||
      std::holds_alternative<mir::ClosureExpr>(data)) {
    return false;
  }
  if (const std::optional<mir::LocalId> local = mir::ReferencedLocal(data);
      local.has_value() && inits.contains(*local)) {
    return false;
  }
  bool safe = true;
  mir::ForEachOperand(data, [&](mir::ExprId operand, mir::OperandUse) {
    safe = safe && IsSafeToExpand(node.At(operand), inits);
  });
  return safe;
}

auto ExpandCode(NodeRef node, const Into& into, const LocalInits& inits)
    -> mir::ExprId {
  if (const std::optional<NodeRef> init = InitReadBy(node, inits)) {
    return ExpandCode(*init, into, inits);
  }
  const mir::Expr& expr = node.Get();
  mir::ExprData data = expr.data;
  mir::ForEachOperand(data, [&](mir::ExprId& operand, mir::OperandUse) {
    operand = ExpandCode(node.At(operand), into, inits);
  });
  return into(
      mir::Expr{.data = std::move(data), .type = expr.type, .span = expr.span});
}

}  // namespace lyra::mir_transform
