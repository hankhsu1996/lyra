#include "lyra/lowering/hir_to_mir/expression/inside.hpp"

#include <expected>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/lowering/hir_to_mir/constraint/constraint_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/inside_predicate.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/type_id.hpp"

namespace lyra::lowering::hir_to_mir {

template <ValueLowerer Lowerer>
auto LowerHirInsideExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::InsideExpr& in,
    mir::TypeId result_type) -> diag::Result<ValueOf<Lowerer>> {
  using Operand = OperandOf<Lowerer>;
  if (in.items.empty()) {
    throw InternalError(
        "LowerHirInsideExpr: hir::InsideExpr has empty item list");
  }

  // The left operand is one operand of the operator, compared with every
  // member of the set (LRM 11.4.13), so it is evaluated once and each
  // comparison reads that. Evaluating it and comparing are the steps of one
  // block expression, so it is evaluated where the operator is written.
  return lowerer.DomainAt(frame).Block(
      [&](const WalkFrame& steps) -> diag::Result<Operand> {
        const auto domain = lowerer.DomainAt(steps);
        auto lhs = LowerAndAddOperand(lowerer, steps, in.lhs);
        if (!lhs) return std::unexpected(std::move(lhs.error()));
        const Operand left = domain.Held(*lhs);

        std::vector<Operand> tests;
        tests.reserve(in.items.size());
        for (const hir::ExprId item : in.items) {
          auto test = SetMemberTest(lowerer, steps, left, item, result_type);
          if (!test) return std::unexpected(std::move(test.error()));
          tests.push_back(*test);
        }
        return domain.AnyOf(tests, result_type);
      });
}

template auto LowerHirInsideExpr(
    ProcessLowerer&, WalkFrame, const hir::InsideExpr&, mir::TypeId)
    -> diag::Result<mir::Expr>;
template auto LowerHirInsideExpr(
    const StructuralScopeLowerer&, WalkFrame, const hir::InsideExpr&,
    mir::TypeId) -> diag::Result<mir::Expr>;
template auto LowerHirInsideExpr(
    const ConstraintLowerer&, WalkFrame, const hir::InsideExpr&, mir::TypeId)
    -> diag::Result<SymbolicValue>;

}  // namespace lyra::lowering::hir_to_mir
