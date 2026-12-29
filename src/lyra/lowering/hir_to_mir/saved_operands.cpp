#include "lyra/lowering/hir_to_mir/saved_operands.hpp"

#include <cstdint>
#include <functional>
#include <map>
#include <optional>
#include <set>
#include <span>
#include <variant>
#include <vector>

#include "lyra/base/overloaded.hpp"
#include "lyra/base/registry.hpp"
#include "lyra/hir/assertion.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/hir_to_mir/kept_piece.hpp"
#include "lyra/lowering/hir_to_mir/operand_walk.hpp"

namespace lyra::lowering::hir_to_mir {

auto TypeOfSaved(const hir::ProceduralBody& body, const SavedOperand& operand)
    -> hir::TypeId {
  return body.code.exprs.Get(operand.reads.front()).type;
}

auto SavedOperandsOf(
    const hir::ProceduralBody& body,
    const base::Registry<hir::ProceduralScopeDecl, hir::ProceduralScopeId>&
        scopes,
    std::span<const hir::ProceduralScopeId> within,
    const hir::ConcurrentAssertion& assertion) -> std::vector<SavedOperand> {
  std::set<hir::ProceduralVarId> around;
  for (const hir::ProceduralScopeId id : within) {
    const std::vector<hir::ProceduralVarId>& declared =
        scopes.Get(id).declarations;
    around.insert(declared.begin(), declared.end());
  }

  std::vector<SavedOperand> saved;
  std::map<hir::ProceduralVarId, SavedOperandId> of_variable;
  std::set<hir::ExprId> seen;
  const std::function<bool(hir::ExprId)> visit = [&](hir::ExprId id) {
    const hir::Expr& expr = body.code.exprs.Get(id);
    const auto* conversion = std::get_if<hir::ConversionExpr>(&expr.data);
    const std::optional<hir::ProceduralVarId> var = ProceduralVarRead(expr);
    const bool is_variable = var.has_value() && around.contains(*var);
    if (!is_variable &&
        (conversion == nullptr || !IsConstCast(conversion->kind))) {
      return true;
    }
    if (!seen.insert(id).second) return false;
    const SavedOperandId next{static_cast<std::uint32_t>(saved.size())};
    const SavedOperandId at =
        is_variable ? of_variable.try_emplace(*var, next).first->second : next;
    if (at == next) saved.emplace_back();
    saved[at.value].reads.push_back(id);
    return false;
  };
  const OperandWalk walk{.body = &body, .visit = &visit};

  const hir::PropertySpec& spec = hir::PropertyOf(assertion);
  walk.Evaluated().ThroughProperty(spec.body);
  if (spec.disable.has_value()) walk(spec.disable->condition);
  const auto walk_arm = [&](const std::optional<hir::ActionStatement>& arm) {
    if (arm.has_value()) WalkStmt(walk, arm->stmt);
  };
  std::visit(
      Overloaded{
          [&](const hir::ConcurrentAssertStmt& check) {
            walk_arm(check.pass_stmt);
            walk_arm(check.fail_stmt);
          },
          [&](const hir::ConcurrentCoverStmt& cover) {
            walk_arm(cover.pass_stmt);
          }},
      assertion);
  return saved;
}

}  // namespace lyra::lowering::hir_to_mir
