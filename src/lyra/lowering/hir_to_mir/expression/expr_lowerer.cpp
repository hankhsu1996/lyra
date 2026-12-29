#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"

#include <format>
#include <optional>
#include <string>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/time.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/expression/evaluation_domain.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type.hpp"

namespace lyra::lowering::hir_to_mir {

auto PromotedVarPlace(
    const mir::TypePool& types, const WalkFrame& frame,
    const PromotedVarBinding& binding) -> mir::Expr {
  mir::Builder block = frame.Builder();
  const mir::ExprId handle = block.Add(frame.bindings->MakeBindingPlace(
      frame.bindings->EnsureCarrier(binding.handle_origin), block));
  return mir::MakeDerefExpr(
      block.DerefOperand(types, handle), binding.cell_type);
}

auto ExprLowerer::DomainAt(const WalkFrame& frame) const -> ConcreteDomain {
  return {owner_->Unit(), frame};
}

auto ExprLowerer::EnclosingScopeLowerer() const
    -> const StructuralScopeLowerer& {
  if (enclosing_scope_lowerer_ == nullptr) {
    throw InternalError(
        "ExprLowerer::EnclosingScopeLowerer: this code counts its hops from "
        "no structural scope; a namespace unit replicates nothing, so a "
        "callable of one reaches its declarations through the namespace");
  }
  return *enclosing_scope_lowerer_;
}

auto ExprLowerer::Resolution() const -> TimeResolution {
  return TimeScopeOf(*owner_, enclosing_scope_lowerer_);
}

auto ExprLowerer::TakePendingActivation(hir::ProceduralVarId hir_id)
    -> PromotedVarBinding {
  const auto it = pending_activation_.find(hir_id);
  if (it == pending_activation_.end()) {
    throw InternalError(
        "ExprLowerer::TakePendingActivation: var was not opened into an "
        "activation scope");
  }
  const PromotedVarBinding binding = it->second;
  pending_activation_.erase(it);
  return binding;
}

auto ExprLowerer::LookupProceduralVar(hir::ProceduralVarId hir_id) const
    -> const ProceduralVarBinding& {
  const ProceduralVarBinding* binding = bindings_.Find(hir_id);
  if (binding == nullptr) {
    const std::optional<std::string>& name =
        hir_code_->procedural_vars.Get(hir_id).name;
    throw InternalError(
        std::format(
            "a reference to {} reaches it before its declaration has been "
            "passed",
            name.has_value() ? std::format("variable `{}`", *name)
                             : std::string{"a variable the lowering made"}));
  }
  return *binding;
}

}  // namespace lyra::lowering::hir_to_mir
