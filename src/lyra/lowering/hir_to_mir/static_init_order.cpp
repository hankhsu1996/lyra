#include "lyra/lowering/hir_to_mir/static_init_order.hpp"

#include <optional>
#include <set>
#include <string>
#include <variant>

#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/mir/block_id.hpp"
#include "lyra/mir/bring_up_entry.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/static_data_id.hpp"
#include "lyra/mir/static_data_key.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/visit.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// Held in order, because what is done with each is emitting a call and a
// design compiles to the same program each time.
struct Used {
  std::set<std::string> namespaces;
  std::set<mir::StaticDataId> run_time_classes;
};

// A body is a tree of blocks -- a predicate that declares identifiers (LRM
// 12.6.3) puts the arms it guards in one of its own -- so what the body uses
// is the union over the whole tree, gathered here as the walk descends.
void Gather(
    const mir::CompilationUnit& unit, const mir::Block& body, Used& used) {
  mir::VisitExprs(body, [&](mir::ExprId, const mir::Expr& expr) {
    const auto* reference = std::get_if<mir::ReferenceExpr>(&expr.data);
    if (reference == nullptr) {
      return;
    }
    if (const auto* ref =
            std::get_if<mir::StaticVariableRef>(&reference->target)) {
      if (const std::optional<std::string>& defining =
              unit.static_variables.Get(ref->variable).defining_unit) {
        used.namespaces.emplace(*defining);
      }
    }
    if (const auto* ref =
            std::get_if<mir::StaticPropertyRef>(&reference->target)) {
      if (const std::optional<std::string>& defining =
              unit.GetClass(ref->owner).defining_unit) {
        used.namespaces.emplace(*defining);
      }
    }
    if (const auto* ref = std::get_if<mir::StaticDataRef>(&reference->target);
        ref != nullptr && std::holds_alternative<mir::ProgramRunTimeClass>(
                              unit.static_data.Get(ref->data))) {
      used.run_time_classes.emplace(ref->data);
    }
  });
  for (const mir::BlockId id : body.child_scopes.Ids()) {
    Gather(unit, body.child_scopes.Get(id), used);
  }
}

}  // namespace

void AppendInitializationOfWhatIsUsed(
    const UnitLowerer& unit_lowerer, mir::Builder block,
    const mir::Block& initializers) {
  const mir::CompilationUnit& unit = unit_lowerer.Unit();
  Used used;
  Gather(unit, initializers, used);
  for (const std::string& read : used.namespaces) {
    block.AppendStmt(
        mir::ExprStmt{
            .expr = block.Add(
                mir::MakeCallExpr(
                    mir::Direct{
                        .target =
                            mir::ExternalBringUpTarget{
                                .unit_name = read,
                                .entry =
                                    mir::BringUpEntry::kInitializeStorage}},
                    {}, unit.builtins.void_type))});
  }
  for (const mir::StaticDataId named : used.run_time_classes) {
    const mir::ExprId cls = mir::BuildDataAddress(
        unit, mir::StaticDataAddress(unit, unit.static_data.Get(named)), block);
    AppendRuntimeEffectStmt(
        unit_lowerer, block, support::BuiltinFn::kInitializeRunTimeClass,
        {cls});
  }
}

}  // namespace lyra::lowering::hir_to_mir
