#include "lyra/mir/condition.hpp"

#include <optional>
#include <ranges>
#include <span>
#include <vector>

#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/unary_op.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::mir {

auto BuildMachineBool(const CompilationUnit& unit, Builder block, bool value)
    -> ExprId {
  return block.Add(
      Expr{
          .data = MachineBoolLiteral{.value = value},
          .type = unit.builtins.machine_bool});
}

auto ReduceToCondition(const CompilationUnit& unit, Builder block, ExprId cond)
    -> ExprId {
  cond = block.AsValue(unit.types, cond);
  if (block.Get(cond).type == unit.builtins.machine_bool) {
    return cond;
  }
  if (block.Get(cond).type == unit.builtins.string) {
    // As an integral value a string is its characters, none of which is "\0"
    // (LRM 6.16), so it is zero exactly where it has none.
    cond = block.Add(MakeBuiltinCall(
        unit, block.Body(), support::BuiltinFn::kLen, cond, {},
        unit.builtins.int_type));
  }
  return block.Add(
      Expr{
          .data = CastExpr{.operand = cond},
          .type = unit.builtins.machine_bool});
}

auto BuildConditionNot(
    const CompilationUnit& unit, Builder block, ExprId condition) -> ExprId {
  return block.Add(MakeUnary(
      unit, block.Body(), UnaryOp::kLogicalNot, condition,
      unit.builtins.machine_bool));
}

auto BuildIsNull(const CompilationUnit& unit, Builder block, ExprId address)
    -> ExprId {
  return block.Add(
      Expr{
          .data =
              BinaryExpr{
                  .op = BinaryOp::kEquality,
                  .lhs = address,
                  .rhs = block.Add(
                      Expr{
                          .data = NullLiteral{},
                          .type = block.Get(address).type})},
          .type = unit.builtins.machine_bool});
}

auto ConditionAsBit(const CompilationUnit& unit, Builder block, ExprId value)
    -> ExprId {
  const ExprId condition = ReduceToCondition(unit, block, value);
  return block.Add(MakeBuiltinCall(
      unit, block.Body(), support::BuiltinFn::kFromBool, std::nullopt,
      {condition}, unit.builtins.bit1));
}

auto BuildSelectionChain(
    Builder block, std::span<const SelectedValue> arms, ExprId otherwise,
    TypeId type) -> ExprId {
  ExprId rest = otherwise;
  for (const SelectedValue& arm : arms | std::views::reverse) {
    rest = block.Add(
        Expr{
            .data =
                ConditionalExpr{
                    .condition = arm.selected,
                    .then_value = arm.value,
                    .else_value = rest},
            .type = type});
  }
  return rest;
}

namespace {

// The search through `conditions` that stops at the first one equal to
// `settles`, answering `settles` there and the last condition's own answer
// when none did. Each condition selects between the answer it settles and the
// search through the ones after it, so no condition is negated to be asked:
//
//   any:  c0 ? true : c1 ? true : ... : last
//   all:  c0 ? (c1 ? ... last ... : false) : false
auto Search(
    const CompilationUnit& unit, Builder block,
    std::span<const ExprId> conditions, bool settles) -> ExprId {
  if (conditions.empty()) {
    return BuildMachineBool(unit, block, !settles);
  }
  std::vector<ExprId> held;
  held.reserve(conditions.size());
  for (const ExprId condition : conditions) {
    held.push_back(ReduceToCondition(unit, block, condition));
  }
  ExprId rest = held.back();
  for (const ExprId holds :
       std::span(held).first(held.size() - 1) | std::views::reverse) {
    const ExprId settled = BuildMachineBool(unit, block, settles);
    rest = block.Add(
        Expr{
            .data =
                ConditionalExpr{
                    .condition = holds,
                    .then_value = settles ? settled : rest,
                    .else_value = settles ? rest : settled},
            .type = unit.builtins.machine_bool});
  }
  return rest;
}

}  // namespace

auto AllHold(
    const CompilationUnit& unit, Builder block,
    std::span<const ExprId> conditions) -> ExprId {
  return Search(unit, block, conditions, false);
}

auto AnyHolds(
    const CompilationUnit& unit, Builder block,
    std::span<const ExprId> conditions) -> ExprId {
  return Search(unit, block, conditions, true);
}

}  // namespace lyra::mir
