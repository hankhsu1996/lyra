#include "lyra/lowering/hir_to_mir/expression/enum_method.hpp"

#include <cstdint>
#include <expected>
#include <optional>
#include <utility>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/enum_method.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/lowering/hir_to_mir/call_operands.hpp"
#include "lyra/lowering/hir_to_mir/constraint/constraint_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/evaluation_domain.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/enum_table.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// A question put to an enumeration's member list about a value.
auto AskMembers(
    const mir::CompilationUnit& unit, mir::Builder block,
    support::BuiltinFn question, mir::TypeId enumeration, mir::ExprId value,
    mir::TypeId answer_type) -> mir::Expr {
  return mir::MakeCallExpr(
      mir::Direct{
          .target = question,
          .receiver = mir::BuildEnumMemberTable(unit, block, enumeration)},
      {value}, answer_type);
}

// The member list an enumeration declares.
auto MembersOf(const mir::CompilationUnit& unit, mir::TypeId enumeration)
    -> const std::vector<mir::EnumMember>& {
  const auto& members =
      unit.types.Get(enumeration).Get<mir::EnumType>().members;
  if (members.empty()) {
    throw InternalError(
        "an enumeration reached lowering with no members -- please report this "
        "as a bug");
  }
  return members;
}

// The operand bearing the enumeration the called method belongs to: for an
// instance call it is the value the method is applied to, for a type-static one
// a bearer the source names the enumeration through.
auto BearerOf(const hir::CallExpr& c) -> hir::ExprId {
  if (c.arguments.empty() || !c.arguments.front().has_value()) {
    throw InternalError(
        "an enumerated type method reached lowering without the argument "
        "bearing its enumeration -- please report this as a bug");
  }
  return *c.arguments.front();
}

// LRM 6.19.5.3 `next` and 6.19.5.4 `prev`: the value, and how many members to
// step, which the source may omit and which then moves by one.
template <ValueLowerer Lowerer>
auto LowerStepCall(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& c,
    StepDirection step, mir::TypeId enumeration)
    -> diag::Result<ValueOf<Lowerer>> {
  using Operand = OperandOf<Lowerer>;
  auto value = LowerAndAddOperand(lowerer, frame, BearerOf(c));
  if (!value) return std::unexpected(std::move(value.error()));
  const auto domain = lowerer.DomainAt(frame);
  const std::optional<hir::ExprId> written = OptionalOperand(c, 1);
  auto count = written.has_value()
                   ? LowerAndAddOperand(lowerer, frame, *written)
                   : diag::Result<Operand>{domain.Integer(1)};
  if (!count) return std::unexpected(std::move(count.error()));
  return domain.SteppedMember(step, *value, *count, enumeration);
}

}  // namespace

auto BuildEnumNameCallExpr(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId value,
    mir::TypeId enumeration) -> mir::Expr {
  return AskMembers(
      unit, block, support::BuiltinFn::kEnumerationName, enumeration, value,
      unit.builtins.string);
}

auto BuildEnumMembershipCallExpr(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId value,
    mir::TypeId enumeration) -> mir::Expr {
  return AskMembers(
      unit, block, support::BuiltinFn::kEnumerationHas, enumeration, value,
      unit.builtins.machine_int64);
}

template <ValueLowerer Lowerer>
auto LowerEnumMethod(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& c,
    hir::EnumMethodRef ref, mir::TypeId result_type)
    -> diag::Result<ValueOf<Lowerer>> {
  const hir::ExprId bearer = BearerOf(c);
  const mir::TypeId enumeration =
      lowerer.Owner().TranslateType(lowerer.HirExprs().Get(bearer).type);
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  const auto domain = lowerer.DomainAt(frame);
  switch (ref.method) {
    case hir::EnumMethod::kNum:
      return domain.Get(domain.Integer(
          static_cast<std::int64_t>(MembersOf(unit, enumeration).size())));
    case hir::EnumMethod::kFirst:
      return domain.Constant(
          MembersOf(unit, enumeration).front().value, result_type);
    case hir::EnumMethod::kLast:
      return domain.Constant(
          MembersOf(unit, enumeration).back().value, result_type);
    case hir::EnumMethod::kName: {
      auto value = LowerAndAddOperand(lowerer, frame, bearer);
      if (!value) return std::unexpected(std::move(value.error()));
      return domain.MemberName(*value, enumeration);
    }
    case hir::EnumMethod::kNext:
      return LowerStepCall(
          lowerer, frame, c, StepDirection::kNext, enumeration);
    case hir::EnumMethod::kPrev:
      return LowerStepCall(
          lowerer, frame, c, StepDirection::kPrev, enumeration);
  }
  throw InternalError("LowerEnumMethod: unknown enumerated type method");
}

template auto LowerEnumMethod(
    ProcessLowerer&, WalkFrame, const hir::CallExpr&, hir::EnumMethodRef,
    mir::TypeId) -> diag::Result<mir::Expr>;
template auto LowerEnumMethod(
    const StructuralScopeLowerer&, WalkFrame, const hir::CallExpr&,
    hir::EnumMethodRef, mir::TypeId) -> diag::Result<mir::Expr>;
template auto LowerEnumMethod(
    const ConstraintLowerer&, WalkFrame, const hir::CallExpr&,
    hir::EnumMethodRef, mir::TypeId) -> diag::Result<SymbolicValue>;

}  // namespace lyra::lowering::hir_to_mir
