#include "lyra/mir/same_expression.hpp"

#include <algorithm>
#include <variant>
#include <vector>

#include "lyra/base/overloaded.hpp"
#include "lyra/mir/closure.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/operand_use.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::mir {

namespace {

// Whether both call one operation of the library's. What a body the program
// compiles does is for whoever reads that body to say.
auto CallOneLibraryOperation(const Callee& a, const Callee& b) -> bool {
  const auto* one = std::get_if<Direct>(&a);
  const auto* other = std::get_if<Direct>(&b);
  if (one == nullptr || other == nullptr) return false;
  const auto& [target, receiver, part, type_arguments] = *one;
  const auto* entry = std::get_if<support::BuiltinFn>(&target);
  const auto* other_entry = std::get_if<support::BuiltinFn>(&other->target);
  return entry != nullptr && other_entry != nullptr && *entry == *other_entry &&
         receiver.has_value() == other->receiver.has_value() &&
         part == other->part && type_arguments == other->type_arguments;
}

// Whether `a` and `b` are one operation, the operands of each set aside. A node
// stating more than its operands is taken apart by all it states, so one that
// comes to state more does not compile until this says what it means.
auto AreOneOperation(const ExprData& a, const ExprData& b) -> bool {
  if (a.index() != b.index()) return false;
  return std::visit(
      Overloaded{
          [&](const MachineBoolLiteral& e) {
            return e.value == std::get<MachineBoolLiteral>(b).value;
          },
          [&](const MachineIntLiteral& e) {
            return e.value == std::get<MachineIntLiteral>(b).value;
          },
          [&](const ReferenceExpr& e) {
            return e.target == std::get<ReferenceExpr>(b).target;
          },
          [&](const UnaryExpr& e) {
            const auto& [op, operand] = e;
            return op == std::get<UnaryExpr>(b).op;
          },
          [&](const BinaryExpr& e) {
            const auto& [op, lhs, rhs] = e;
            return op == std::get<BinaryExpr>(b).op;
          },
          [&](const CallExpr& e) {
            return CallOneLibraryOperation(
                e.callee, std::get<CallExpr>(b).callee);
          },
          [&](const FieldAccessExpr& e) {
            const auto& [receiver, field] = e;
            return field == std::get<FieldAccessExpr>(b).field;
          },
          [&](const SliceExpr& e) {
            const auto& [receiver, start, required_tag] = e;
            return required_tag == std::get<SliceExpr>(b).required_tag;
          },
          // Each is its operands and its type.
          [](const NullLiteral&) { return true; },
          [](const CastExpr&) { return true; },
          [](const ConditionalExpr&) { return true; },
          [](const DerefExpr&) { return true; },
          [](const AddressOfExpr&) { return true; },
          [](const BorrowExpr&) { return true; },
          [](const CopyExpr&) { return true; },
          [](const DiscriminantExpr&) { return true; },
          [](const IndexExpr&) { return true; },
          [](const CompositeExpr&) { return true; },
          // Two texts or two floating values are left to be kept twice, and
          // each of the rest makes something, changes something, or holds steps
          // of its own.
          [](const StringLiteral&) { return false; },
          [](const FloatingLiteral&) { return false; },
          [](const TaggedUnionExpr&) { return false; },
          [](const BlockExpr&) { return false; },
          [](const AssignExpr&) { return false; },
          [](const NewExpr&) { return false; },
          [](const MoveExpr&) { return false; },
          [](const ClosureExpr&) { return false; },
          [](const AwaitExpr&) { return false; },
          [](const WaitExpr&) { return false; }},
      a);
}

auto OperandsOf(const Expr& expr) -> std::vector<ExprId> {
  std::vector<ExprId> operands;
  ForEachOperand(expr.data, [&](ExprId operand, OperandUse) {
    operands.push_back(operand);
  });
  return operands;
}

}  // namespace

auto IsSameExpression(const Block& block, ExprId a, ExprId b) -> bool {
  if (a == b) return true;
  const Expr& one = block.exprs.Get(a);
  const Expr& other = block.exprs.Get(b);
  if (one.type != other.type || !AreOneOperation(one.data, other.data)) {
    return false;
  }
  return std::ranges::equal(
      OperandsOf(one), OperandsOf(other), [&](ExprId left, ExprId right) {
        return IsSameExpression(block, left, right);
      });
}

}  // namespace lyra::mir
