#include "lyra/mir_transform/loop_analysis.hpp"

#include <optional>
#include <utility>
#include <variant>

#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/operand_use.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/visit.hpp"
#include "lyra/mir_transform/alias_analysis.hpp"
#include "lyra/mir_transform/expand_code.hpp"
#include "lyra/mir_transform/node_ref.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::mir_transform {

namespace {

// Whether converting from `from` to `to` keeps every value `from` holds: the
// same width read the same way, or a wider one that extends it as its own
// signedness says to.
auto KeepsEveryValue(const mir::IntegralType& from, const mir::IntegralType& to)
    -> bool {
  if (to.bit_width == from.bit_width) {
    return to.signedness == from.signedness;
  }
  return to.bit_width > from.bit_width &&
         (to.signedness == mir::Signedness::kSigned ||
          from.signedness == mir::Signedness::kUnsigned);
}

}  // namespace

auto InductionVariableReadBy(const mir::CompilationUnit& unit, NodeRef node)
    -> std::optional<UnderlyingObject> {
  const auto* read = std::get_if<mir::CopyExpr>(&node.Get().data);
  if (read == nullptr) {
    return std::nullopt;
  }
  const NodeRef place = node.At(read->place);
  if (const auto* deref = std::get_if<mir::DerefExpr>(&place.Get().data);
      deref != nullptr && mir::BuiltinCallOf(
                              place.block->exprs.Get(deref->pointer),
                              support::BuiltinFn::kGet) != nullptr) {
    return std::nullopt;
  }
  return UnderlyingObjectOf(unit, place);
}

LoopEvolution::LoopEvolution(
    const mir::CompilationUnit& unit, std::optional<mir::LocalId> receiver,
    const LocalInits& inits, UnderlyingObject induction)
    : unit_(&unit),
      receiver_(receiver),
      inits_(&inits),
      induction_(std::move(induction)) {
}

auto LoopEvolution::ReadsInductionVariable(NodeRef node) const -> bool {
  return InductionVariableReadBy(*unit_, node) == induction_;
}

auto LoopEvolution::ReadsBesideInductionVariable(NodeRef place) const -> bool {
  const std::optional<UnderlyingObject> object =
      UnderlyingObjectOf(*unit_, place);
  return object.has_value() && !MayAlias(*object, induction_, receiver_);
}

auto LoopEvolution::IsLoopInvariant(NodeRef node) const -> bool {
  if (ReadsInductionVariable(node)) {
    return false;
  }
  if (const std::optional<NodeRef> init = InitReadBy(node, *inits_)) {
    return IsLoopInvariant(*init);
  }
  const mir::Expr& expr = node.Get();
  if (const auto* read = std::get_if<mir::CopyExpr>(&expr.data);
      read != nullptr && !ReadsBesideInductionVariable(node.At(read->place))) {
    return false;
  }
  if (const auto* block = std::get_if<mir::BlockExpr>(&expr.data)) {
    return IsInvariantIn(node.block->child_scopes.Get(block->scope));
  }
  bool invariant = true;
  mir::ForEachOperand(expr.data, [&](mir::ExprId operand, mir::OperandUse) {
    invariant = invariant && IsLoopInvariant(node.At(operand));
  });
  return invariant;
}

auto LoopEvolution::IsInvariantIn(const mir::Block& block) const -> bool {
  return !mir::AnyExpr(
      block, [&](const mir::Block& in, mir::ExprId id, const mir::Expr&) {
        return !IsLoopInvariant(NodeRef{.block = &in, .id = id});
      });
}

auto LoopEvolution::AddRecurrenceOf(NodeRef node) const
    -> std::optional<AddRecurrence> {
  if (ReadsInductionVariable(node)) {
    return AddRecurrence{};
  }
  if (const std::optional<NodeRef> init = InitReadBy(node, *inits_)) {
    return AddRecurrenceOf(*init);
  }
  const mir::Expr& expr = node.Get();
  const mir::Type& type = unit_->types.Get(expr.type);
  if (!type.IsIntegral()) {
    return std::nullopt;
  }
  const bool at_position = mir::IsPositionType(unit_->types, expr.type);
  if (const auto* binary = std::get_if<mir::BinaryExpr>(&expr.data)) {
    if (binary->op != mir::BinaryOp::kAdd &&
        binary->op != mir::BinaryOp::kSub) {
      return std::nullopt;
    }
    const NodeRef lhs = node.At(binary->lhs);
    const NodeRef rhs = node.At(binary->rhs);
    const bool lhs_moves = !IsLoopInvariant(lhs);
    if (lhs_moves == !IsLoopInvariant(rhs) ||
        (binary->op == mir::BinaryOp::kSub && !lhs_moves)) {
      return std::nullopt;
    }
    const NodeRef moving = lhs_moves ? lhs : rhs;
    std::optional<AddRecurrence> recurrence = AddRecurrenceOf(moving);
    if (!recurrence.has_value()) {
      return std::nullopt;
    }
    // A sum taken where it may wrap is checked as the position it becomes, so
    // no position is summed after it.
    if (at_position) {
      return recurrence->wraps_at.has_value() ? std::nullopt : recurrence;
    }
    if (moving.Get().type != expr.type) {
      return std::nullopt;
    }
    return AddRecurrence{.wraps_at = type.Integral()};
  }
  const mir::CallExpr* convert =
      mir::BuiltinCallOf(expr, support::BuiltinFn::kToPosition);
  if (convert == nullptr) {
    convert = mir::BuiltinCallOf(expr, support::BuiltinFn::kIntegralConvert);
  }
  if (convert == nullptr || convert->arguments.size() != 1) {
    return std::nullopt;
  }
  const NodeRef from = node.At(convert->arguments.front());
  const mir::Type& from_type = unit_->types.Get(from.Get().type);
  if (!from_type.IsIntegral() ||
      !KeepsEveryValue(from_type.Integral(), type.Integral())) {
    return std::nullopt;
  }
  return AddRecurrenceOf(from);
}

}  // namespace lyra::mir_transform
