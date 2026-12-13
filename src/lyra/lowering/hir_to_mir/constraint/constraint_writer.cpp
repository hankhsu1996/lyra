#include "lyra/lowering/hir_to_mir/constraint/constraint_writer.hpp"

#include <cstdint>
#include <expected>
#include <functional>
#include <optional>
#include <utility>

#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

auto HirExpr(const ConstraintWriter& w, hir::ExprId id) -> const hir::Expr& {
  return w.Lowerer().HirExprs().Get(id);
}

auto MirTypeOf(const ConstraintWriter& w, hir::ExprId id) -> mir::TypeId {
  return w.Lowerer().Owner().TranslateType(HirExpr(w, id).type);
}

auto IsIntegralType(const ConstraintWriter& w, mir::TypeId type) -> bool {
  return w.Unit().types.Get(type).IsIntegral();
}
auto IsIntegral(const ConstraintWriter& w, hir::ExprId id) -> bool {
  return IsIntegralType(w, MirTypeOf(w, id));
}

auto WidthOfType(const ConstraintWriter& w, mir::TypeId type) -> std::int64_t {
  return static_cast<std::int64_t>(
      w.Unit().types.Get(type).Integral().bit_width);
}
auto WidthOf(const ConstraintWriter& w, hir::ExprId id) -> std::int64_t {
  return WidthOfType(w, MirTypeOf(w, id));
}

auto IsSignedType(const ConstraintWriter& w, mir::TypeId type) -> bool {
  return w.Unit().types.Get(type).Integral().signedness ==
         mir::Signedness::kSigned;
}
auto IsSigned(const ConstraintWriter& w, hir::ExprId id) -> bool {
  return IsSignedType(w, MirTypeOf(w, id));
}

auto StatesNothing() -> PartStatement {
  return [](const ConstraintWriter&) { return diag::Result<void>{}; };
}

auto Assigning(mir::LocalId result, const PartForm& form) -> PartStatement {
  return [result, &form](const ConstraintWriter& at) -> diag::Result<void> {
    auto term = form(at);
    if (!term) return std::unexpected(std::move(term.error()));
    at.AssignTerm(result, *term);
    return {};
  };
}

auto WhereHolds(
    const ConstraintWriter& w, mir::ExprId condition, const PartStatement& then,
    const PartStatement& otherwise) -> diag::Result<void> {
  mir::Block holds;
  if (auto r = then(w.At(w.Frame().WithBlock(&holds))); !r) {
    return r;
  }
  mir::Block fails;
  if (auto r = otherwise(w.At(w.Frame().WithBlock(&fails))); !r) {
    return r;
  }
  mir::Builder block = w.Block();
  block.AppendStmt(
      mir::IfStmt{
          .condition = condition,
          .then_scope = block.AddScope(std::move(holds)),
          .else_scope = block.AddScope(std::move(fails))});
  return {};
}

auto AssigningError(mir::LocalId result) -> ErrorStatement {
  return
      [result](
          const ConstraintWriter& at, mir::ExprId error) -> diag::Result<void> {
        at.AssignTerm(result, error);
        return {};
      };
}

auto StatesNoError() -> ErrorStatement {
  return [](const ConstraintWriter&, mir::ExprId) -> diag::Result<void> {
    return {};
  };
}

auto Guarded(
    const ConstraintWriter& w, std::optional<mir::LocalId> guard,
    mir::ExprId condition) -> mir::ExprId {
  if (!guard.has_value()) {
    return condition;
  }
  return w.Term(
      support::BuiltinFn::kConstraintLogicalOr,
      {w.Term(support::BuiltinFn::kConstraintLogicalNot, {w.ReadTerm(*guard)}),
       condition});
}

auto Failing(std::optional<mir::LocalId> guard) -> ErrorStatement {
  return [guard](
             const ConstraintWriter& at,
             mir::ExprId error) -> diag::Result<void> {
    at.Effect(
        support::BuiltinFn::kConstraintRequire, {Guarded(at, guard, error)});
    return {};
  };
}

auto TermStated(
    const ConstraintWriter& w,
    const std::function<diag::Result<void>(mir::LocalId)>& stating)
    -> diag::Result<mir::ExprId> {
  const mir::LocalId result =
      w.Bind(w.Unit().builtins.machine_int64, w.Machine(0));
  if (auto r = stating(result); !r) {
    return std::unexpected(std::move(r.error()));
  }
  return w.ReadTerm(result);
}

auto Evaluated(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<mir::ExprId> {
  auto value = w.Lowerer().LowerExpr(HirExpr(w, id), w.Frame());
  if (!value) return std::unexpected(std::move(value.error()));
  return w.Block().Add(*std::move(value));
}

}  // namespace lyra::lowering::hir_to_mir
