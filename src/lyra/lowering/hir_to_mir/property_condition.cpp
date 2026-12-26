#include "lyra/lowering/hir_to_mir/property_condition.hpp"

#include <expected>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/case_keyword.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/procedural_body.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/condition.hpp"
#include "lyra/lowering/hir_to_mir/predicate.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/value_operations.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

auto DeclareWhetherHolds(
    ProcessLowerer& action, const WalkFrame& frame,
    const PropertyCondition& condition) -> diag::Result<mir::LocalId> {
  mir::CompilationUnit& unit = action.Owner().Unit();
  mir::Builder block = frame.Builder();
  const auto lowered = [&action](
                           const WalkFrame& at,
                           hir::ExprId expr) -> diag::Result<mir::ExprId> {
    auto value = action.LowerExpr(action.HirBody().exprs.Get(expr), at);
    if (!value) return std::unexpected(std::move(value.error()));
    return at.Builder().Add(*std::move(value));
  };
  return std::visit(
      Overloaded{
          [&](const BooleanCondition& boolean) -> diag::Result<mir::LocalId> {
            auto value = lowered(frame, boolean.expr);
            if (!value) return std::unexpected(std::move(value.error()));
            return DeclareLocal(frame, ReduceToCondition(unit, block, *value));
          },
          [&](const CaseItemCondition& item) -> diag::Result<mir::LocalId> {
            auto subject = lowered(frame, item.subject);
            if (!subject) return std::unexpected(std::move(subject.error()));
            const mir::TypeId subject_type = block.Get(*subject).type;
            const mir::LocalId subject_local = DeclareLocal(frame, *subject);
            std::vector<Evaluation> labels;
            labels.reserve(item.labels.size());
            for (const hir::ExprId label : item.labels) {
              labels.emplace_back(
                  [&,
                   label](const WalkFrame& tried) -> diag::Result<mir::ExprId> {
                    auto written = lowered(tried, label);
                    if (!written) return written;
                    mir::Builder at = tried.Builder();
                    const mir::ExprId held_subject =
                        at.LocalPlace(subject_local, subject_type);
                    const mir::ExprId label_value =
                        OperandAtHandleType(unit, at, *written, subject_type);
                    return BuildCaseComparison(
                        unit, at, hir::CaseKeyword::kCase, held_subject,
                        label_value);
                  });
            }
            const mir::LocalId held =
                DeclareLocal(frame, BuildMachineBool(unit, block, false));
            auto assigned = AssignAnyHoldsInOrder(unit, frame, held, labels);
            if (!assigned) return std::unexpected(std::move(assigned.error()));
            return held;
          }},
      condition);
}

}  // namespace lyra::lowering::hir_to_mir
