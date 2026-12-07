#include "lyra/lowering/hir_to_mir/expression/operators.hpp"

#include <array>
#include <expected>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/source_span.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/conversion.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/unary_op.hpp"
#include "lyra/lowering/hir_to_mir/bitstream.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/condition.hpp"
#include "lyra/lowering/hir_to_mir/predicate.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/value_operations.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/unary_op.hpp"
#include "lyra/mir/value_parts.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/value_operation.hpp"

namespace lyra::lowering::hir_to_mir {

auto LowerBinaryOp(hir::BinaryOp op) -> mir::BinaryOp {
  switch (op) {
    case hir::BinaryOp::kAdd:
      return mir::BinaryOp::kAdd;
    case hir::BinaryOp::kSub:
      return mir::BinaryOp::kSub;
    case hir::BinaryOp::kMul:
      return mir::BinaryOp::kMul;
    case hir::BinaryOp::kDiv:
      return mir::BinaryOp::kDiv;
    case hir::BinaryOp::kMod:
      return mir::BinaryOp::kMod;
    case hir::BinaryOp::kBitwiseAnd:
      return mir::BinaryOp::kBitwiseAnd;
    case hir::BinaryOp::kBitwiseOr:
      return mir::BinaryOp::kBitwiseOr;
    case hir::BinaryOp::kBitwiseXor:
      return mir::BinaryOp::kBitwiseXor;
    case hir::BinaryOp::kEquality:
      return mir::BinaryOp::kEquality;
    case hir::BinaryOp::kInequality:
      return mir::BinaryOp::kInequality;
    case hir::BinaryOp::kGreaterEqual:
      return mir::BinaryOp::kGreaterEqual;
    case hir::BinaryOp::kGreaterThan:
      return mir::BinaryOp::kGreaterThan;
    case hir::BinaryOp::kLessEqual:
      return mir::BinaryOp::kLessEqual;
    case hir::BinaryOp::kLessThan:
      return mir::BinaryOp::kLessThan;
    case hir::BinaryOp::kLogicalAnd:
    case hir::BinaryOp::kLogicalOr:
    case hir::BinaryOp::kLogicalImplication:
    case hir::BinaryOp::kLogicalEquivalence:
    case hir::BinaryOp::kLogicalShiftLeft:
    case hir::BinaryOp::kArithmeticShiftLeft:
    case hir::BinaryOp::kLogicalShiftRight:
    case hir::BinaryOp::kArithmeticShiftRight:
    case hir::BinaryOp::kPower:
    case hir::BinaryOp::kBitwiseXnor:
    case hir::BinaryOp::kCaseEquality:
    case hir::BinaryOp::kCaseInequality:
    case hir::BinaryOp::kWildcardEquality:
    case hir::BinaryOp::kWildcardInequality:
      break;
  }
  throw InternalError(
      "LowerBinaryOp: the operator is not one a target applies to two values "
      "and is settled before a binary node is built");
}

namespace {

template <ExprLowerer Lowerer>
auto LowerAndAddOperand(
    Lowerer& lowerer, const WalkFrame& frame, hir::ExprId id)
    -> diag::Result<mir::ExprId> {
  auto lowered = lowerer.LowerExpr(lowerer.HirExprs().Get(id), frame);
  if (!lowered) return std::unexpected(std::move(lowered.error()));
  return frame.Builder().Add(*std::move(lowered));
}

// The same operand named rather than read -- a place where it names storage --
// for an operation that settles how it takes the operand once it knows which
// operation it is.
template <ExprLowerer Lowerer>
auto LowerAndAddNamed(Lowerer& lowerer, const WalkFrame& frame, hir::ExprId id)
    -> diag::Result<mir::ExprId> {
  auto lowered = lowerer.LowerAsPlace(lowerer.HirExprs().Get(id), frame);
  if (!lowered) return std::unexpected(std::move(lowered.error()));
  return frame.Builder().Add(*std::move(lowered));
}

// An operand as a logical operator takes it: its truth, 1, 0 or x (LRM
// 11.4.7), read as clang's Sema reads a scalar as a boolean
// (`CK_IntegralToBoolean`), so the operator reads one bit whatever the
// operand's type and width.
auto BuildLogicalOperand(
    const mir::CompilationUnit& unit, mir::Builder block, mir::ExprId operand)
    -> mir::ExprId {
  return BuildTruth(unit, block, operand);
}

// `tests` folded by a logical operator that evaluates both of its operands,
// answering with the operator's identity where there is nothing to fold.
auto BuildLogicalFold(
    const mir::CompilationUnit& unit, mir::Builder block, mir::BinaryOp op,
    bool identity, mir::TypeId type, std::span<const mir::ExprId> tests)
    -> mir::ExprId {
  if (tests.empty()) {
    return ConvertToType(
        unit, block, mir::BuildBit1Literal(unit, block, identity), type);
  }
  mir::ExprId folded = tests.front();
  for (const mir::ExprId test : tests.subspan(1)) {
    folded =
        block.Add(mir::MakeBinary(unit, block.Body(), op, folded, test, type));
  }
  return folded;
}

// The MIR a source-level unary operator names. The operand arrives as an
// expression rather than an id because an operator that names nothing answers
// with it, and interning it first would leave a node nothing reaches.
auto BuildMirUnaryExpr(
    const mir::CompilationUnit& unit, mir::Builder block, hir::UnaryOp op,
    mir::Expr operand, mir::TypeId result_type) -> mir::Expr {
  const auto apply = [&](mir::UnaryOp value_op) {
    return mir::MakeUnary(
        unit, block.Body(), value_op, block.Add(std::move(operand)),
        result_type);
  };
  // LRM 11.4.9: a reduction is an operation over the operand's bits, which a
  // library performs and no target spells as an operator on a value.
  const auto reduce = [&](support::BuiltinFn entry) {
    return mir::MakeBuiltinCall(
        unit, block.Body(), entry, block.Add(std::move(operand)), {},
        result_type);
  };
  switch (op) {
    // Unary plus leaves its operand's value unchanged (LRM 11.4.3), so the
    // expression it names is the operand itself.
    case hir::UnaryOp::kPlus:
      return operand;
    case hir::UnaryOp::kMinus:
      return apply(mir::UnaryOp::kMinus);
    case hir::UnaryOp::kBitwiseNot:
      return apply(mir::UnaryOp::kBitwiseNot);
    // LRM 11.4.7 negates the operand's truth, and a real (LRM 11.3.1) or a
    // handle (LRM 6.14, 8.4) has one as well as an integral value does.
    case hir::UnaryOp::kLogicalNot:
      return mir::MakeUnary(
          unit, block.Body(), mir::UnaryOp::kLogicalNot,
          BuildLogicalOperand(unit, block, block.Add(std::move(operand))),
          result_type);
    case hir::UnaryOp::kReductionAnd:
      return reduce(support::BuiltinFn::kReductionAnd);
    case hir::UnaryOp::kReductionOr:
      return reduce(support::BuiltinFn::kReductionOr);
    case hir::UnaryOp::kReductionXor:
      return reduce(support::BuiltinFn::kReductionXor);
    case hir::UnaryOp::kReductionNand:
      return reduce(support::BuiltinFn::kReductionNand);
    case hir::UnaryOp::kReductionNor:
      return reduce(support::BuiltinFn::kReductionNor);
    case hir::UnaryOp::kReductionXnor:
      return reduce(support::BuiltinFn::kReductionXnor);
  }
  throw InternalError("BuildMirUnaryExpr: unknown HIR UnaryOp");
}

}  // namespace

auto BuildMirLogicalAnd(
    const mir::CompilationUnit& unit, mir::Builder block, mir::TypeId type,
    std::span<const mir::ExprId> tests) -> mir::ExprId {
  return BuildLogicalFold(
      unit, block, mir::BinaryOp::kLogicalAnd, true, type, tests);
}

auto BuildMirLogicalOr(
    const mir::CompilationUnit& unit, mir::Builder block, mir::TypeId type,
    std::span<const mir::ExprId> tests) -> mir::ExprId {
  return BuildLogicalFold(
      unit, block, mir::BinaryOp::kLogicalOr, false, type, tests);
}

auto AccumulateMirBinary(
    const mir::CompilationUnit& unit, mir::Builder block, mir::BinaryOp op,
    mir::ExprId identity, mir::LocalId held, mir::TypeId type,
    std::span<const mir::ExprId> terms) -> mir::ExprId {
  block.AppendStmt(mir::LocalDeclStmt{.target = held, .init = identity});
  for (const mir::ExprId term : terms) {
    AssignLocal(
        unit, block, held,
        block.Add(
            mir::MakeBinary(
                unit, block.Body(), op, block.ReadLocal(held, type), term,
                type)));
  }
  return block.ReadLocal(held, type);
}

auto AccumulateMirLogicalAnd(
    const mir::CompilationUnit& unit, mir::Builder block, mir::LocalId held,
    mir::TypeId type, std::span<const mir::ExprId> tests) -> mir::ExprId {
  return AccumulateMirBinary(
      unit, block, mir::BinaryOp::kLogicalAnd,
      ConvertToType(
          unit, block, mir::BuildBit1Literal(unit, block, true), type),
      held, type, tests);
}

auto AccumulateMirLogicalOr(
    const mir::CompilationUnit& unit, mir::Builder block, mir::LocalId held,
    mir::TypeId type, std::span<const mir::ExprId> tests) -> mir::ExprId {
  return AccumulateMirBinary(
      unit, block, mir::BinaryOp::kLogicalOr,
      ConvertToType(
          unit, block, mir::BuildBit1Literal(unit, block, false), type),
      held, type, tests);
}

auto BuildMirBinaryExpr(
    const mir::CompilationUnit& unit, mir::Builder block, hir::BinaryOp op,
    mir::ExprId lhs_named, mir::ExprId rhs_named, mir::TypeId result_type)
    -> mir::Expr {
  const mir::TypeId lhs_type = block.Get(lhs_named).type;
  const mir::TypeId rhs_type = block.Get(rhs_named).type;
  // An equality takes its operands as named, since a type with operations of
  // its own compares them where they lie; every other operator takes their
  // values.
  const auto lhs_value = [&] { return block.AsValue(unit.types, lhs_named); };
  const auto rhs_value = [&] { return block.AsValue(unit.types, rhs_named); };

  const auto at_result_type = [&](mir::ExprId answer) {
    return block.Get(ConvertToType(unit, block, answer, result_type));
  };
  const auto apply = [&](mir::BinaryOp value_op) {
    const mir::ExprId lhs = lhs_value();
    const mir::ExprId rhs = rhs_value();
    return mir::MakeBinary(unit, block.Body(), value_op, lhs, rhs, result_type);
  };
  // The entry that performs an operator a target cannot apply to two values of
  // one type. Three reasons put one here: its operands are not two values of
  // one type (a shift's amount is sized on its own, LRM 11.4.10); it reads a
  // value's representation rather than its value (a wildcard equality compares
  // x and z as themselves, LRM 11.4.6); or it composes several operations into
  // one (power, xnor).
  const auto library = [&](support::BuiltinFn entry) {
    const mir::ExprId lhs = lhs_value();
    const mir::ExprId rhs = rhs_value();
    return mir::MakeBuiltinCall(
        unit, block.Body(), entry, lhs, {rhs}, result_type);
  };
  // LRM 11.4.6 `==?`: the answer can be unknown exactly where an operand can,
  // so it is stated at the one-bit type of the operands' own state domain, and
  // a context wanting another representation takes the conversion.
  const auto wildcard_equality = [&] {
    const mir::ExprId lhs = lhs_value();
    const mir::ExprId rhs = rhs_value();
    return block.Add(
        mir::MakeBuiltinCall(
            unit, block.Body(), support::BuiltinFn::kWildcardEquals, lhs, {rhs},
            mir::OneBitAnswerType(unit, std::array{lhs_type, rhs_type})));
  };

  // A handle is compared with one of a class it extends or implements, the
  // same object whichever class it is seen as (LRM 8.15, 8.26.5), so both
  // operands of an equality are brought to one handle's type where one of them
  // is a handle. Operands of any other kind are left as they are.
  struct Comparands {
    mir::ExprId lhs;
    mir::ExprId rhs;
  };
  const auto comparands = [&] {
    const mir::TypeId compared_at =
        unit.types.Get(lhs_type).Is<mir::ManagedRefType>() ? lhs_type
                                                           : rhs_type;
    return Comparands{
        .lhs = OperandAtHandleType(unit, block, lhs_named, compared_at),
        .rhs = OperandAtHandleType(unit, block, rhs_named, compared_at)};
  };
  // LRM 11.4.5 `==` and `!=`.
  const auto logical_equality = [&](support::EqualityItem item) {
    const Comparands compared = comparands();
    return block.Get(BuildEquality(
        unit, block, item, compared.lhs, compared.rhs, result_type));
  };
  // LRM 11.4.5 `===` over any data type, an aggregate included. The clause
  // makes the result always a known 1'b0 or 1'b1, so the question answers with
  // a two-state bit whatever its operands carry, and a context wanting another
  // representation takes the conversion.
  const auto case_equality = [&] {
    const Comparands compared = comparands();
    return BuildCaseEquality(unit, block, compared.lhs, compared.rhs);
  };

  switch (op) {
    case hir::BinaryOp::kAdd:
    case hir::BinaryOp::kSub:
    case hir::BinaryOp::kMul:
    case hir::BinaryOp::kDiv:
    case hir::BinaryOp::kMod:
    case hir::BinaryOp::kBitwiseAnd:
    case hir::BinaryOp::kBitwiseOr:
    case hir::BinaryOp::kBitwiseXor:
    case hir::BinaryOp::kGreaterEqual:
    case hir::BinaryOp::kGreaterThan:
    case hir::BinaryOp::kLessEqual:
    case hir::BinaryOp::kLessThan:
      return apply(LowerBinaryOp(op));
    case hir::BinaryOp::kEquality:
      return logical_equality(support::EqualityItem::kEqual);
    case hir::BinaryOp::kInequality:
      return logical_equality(support::EqualityItem::kNotEqual);
    case hir::BinaryOp::kCaseEquality:
      return at_result_type(case_equality());
    case hir::BinaryOp::kCaseInequality:
      return at_result_type(BuildLogicalNot(unit, block, case_equality()));
    case hir::BinaryOp::kWildcardEquality:
      return at_result_type(wildcard_equality());
    // SV spells `!=?` as an operator of its own, answering with the negation of
    // the comparison beside it (LRM 11.4.6).
    case hir::BinaryOp::kWildcardInequality:
      return at_result_type(BuildLogicalNot(unit, block, wildcard_equality()));
    case hir::BinaryOp::kPower:
      return library(support::BuiltinFn::kPow);
    case hir::BinaryOp::kLogicalShiftLeft:
    case hir::BinaryOp::kArithmeticShiftLeft:
      return library(support::BuiltinFn::kShiftLeft);
    case hir::BinaryOp::kLogicalShiftRight:
      return library(support::BuiltinFn::kLogicalShiftRight);
    case hir::BinaryOp::kArithmeticShiftRight:
      return library(support::BuiltinFn::kArithmeticShiftRight);
    case hir::BinaryOp::kBitwiseXnor:
      return library(support::BuiltinFn::kBitwiseXnor);
    // LRM 11.4.7 evaluates both operands of `<->` exactly once and compares
    // their truths, and the answer can be unknown exactly where an operand can.
    case hir::BinaryOp::kLogicalEquivalence: {
      const mir::ExprId lhs = BuildLogicalOperand(unit, block, lhs_value());
      const mir::ExprId rhs = BuildLogicalOperand(unit, block, rhs_value());
      return at_result_type(block.Add(
          mir::MakeBuiltinCall(
              unit, block.Body(), support::BuiltinFn::kLogicalEquivalence, lhs,
              {rhs},
              mir::OneBitAnswerType(unit, std::array{lhs_type, rhs_type}))));
    }
    case hir::BinaryOp::kLogicalAnd:
    case hir::BinaryOp::kLogicalOr:
    case hir::BinaryOp::kLogicalImplication:
      throw InternalError(
          "BuildMirBinaryExpr: the operator may leave its second operand "
          "unevaluated, so it is built before both are lowered");
  }
  throw InternalError("BuildMirBinaryExpr: unknown HIR BinaryOp");
}

template <ExprLowerer Lowerer>
auto LowerHirUnaryExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::UnaryExpr& u,
    mir::TypeId result_type) -> diag::Result<mir::Expr> {
  auto operand_or = lowerer.LowerExpr(lowerer.HirExprs().Get(u.operand), frame);
  if (!operand_or) {
    return std::unexpected(std::move(operand_or.error()));
  }
  return BuildMirUnaryExpr(
      lowerer.Owner().Unit(), frame.Builder(), u.op, *std::move(operand_or),
      result_type);
}

// The operands of the run `root` heads, in the order the source wrote them: an
// operand that is the same operator stands for its own operands, unless
// `frame` binds it to a value it was evaluated to. Sound for an operator whose
// answer and whose evaluated operands are the same however a run of it is
// grouped, which `&&`, `||` and `<->` are (LRM 11.4.7) and `->` is not.
template <ExprLowerer Lowerer>
auto RunOperands(
    Lowerer& lowerer, const WalkFrame& frame, const hir::BinaryExpr& root)
    -> std::vector<hir::ExprId> {
  std::vector<hir::ExprId> operands;
  std::vector<hir::ExprId> unvisited{root.rhs, root.lhs};
  while (!unvisited.empty()) {
    const hir::ExprId next = unvisited.back();
    unvisited.pop_back();
    const auto* same =
        std::get_if<hir::BinaryExpr>(&lowerer.HirExprs().Get(next).data);
    if (same == nullptr || same->op != root.op || frame.Binds(next)) {
      operands.push_back(next);
      continue;
    }
    unvisited.push_back(same->rhs);
    unvisited.push_back(same->lhs);
  }
  return operands;
}

// `&&` and `||` evaluate an operand only where the ones before it leave the
// answer open, and an unknown operand leaves it open (LRM 11.4.7, 11.3.5), so
// each is a search through its operands, and `->` is the search `||` makes.
// Every other operator evaluates both operands.
template <ExprLowerer Lowerer>
auto LowerHirBinaryExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::BinaryExpr& b,
    mir::TypeId result_type) -> diag::Result<mir::Expr> {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  const auto search =
      [&](SettledBy rule,
          std::span<const Predicate> terms) -> diag::Result<mir::Expr> {
    auto answer_or = BuildSearch(unit, frame, rule, terms, result_type);
    if (!answer_or) return std::unexpected(std::move(answer_or.error()));
    return block.Get(*answer_or);
  };
  const auto terms_of = [&](std::span<const hir::ExprId> operands) {
    std::vector<Predicate> terms;
    terms.reserve(operands.size());
    for (const hir::ExprId operand : operands) {
      terms.push_back(ExpressionPredicate(lowerer, operand));
    }
    return terms;
  };
  switch (b.op) {
    case hir::BinaryOp::kLogicalAnd:
      return search(
          SettledBy::kFalseTerm, terms_of(RunOperands(lowerer, frame, b)));
    case hir::BinaryOp::kLogicalOr:
      return search(
          SettledBy::kTrueTerm, terms_of(RunOperands(lowerer, frame, b)));
    // `a -> b` is `!a || b` (LRM 11.4.7), and a second operand that is itself
    // an implication, and not bound to a value, goes on with the same search,
    // as the third operand of a conditional goes on with its selection.
    case hir::BinaryOp::kLogicalImplication: {
      std::vector<Predicate> terms;
      const hir::BinaryExpr* implication = &b;
      for (;;) {
        terms.push_back(
            Negated(unit, ExpressionPredicate(lowerer, implication->lhs)));
        const auto* consequent = std::get_if<hir::BinaryExpr>(
            &lowerer.HirExprs().Get(implication->rhs).data);
        if (consequent == nullptr || consequent->op != b.op ||
            frame.Binds(implication->rhs)) {
          break;
        }
        implication = consequent;
      }
      terms.push_back(ExpressionPredicate(lowerer, implication->rhs));
      return search(SettledBy::kTrueTerm, terms);
    }
    // A run is asked first operand to last, each answer the first operand of
    // the next question.
    case hir::BinaryOp::kLogicalEquivalence: {
      const std::vector<hir::ExprId> operands = RunOperands(lowerer, frame, b);
      auto answer_or = LowerAndAddOperand(lowerer, frame, operands.front());
      if (!answer_or) return std::unexpected(std::move(answer_or.error()));
      mir::ExprId answer = *answer_or;
      for (const hir::ExprId next : std::span(operands).subspan(1)) {
        auto next_or = LowerAndAddOperand(lowerer, frame, next);
        if (!next_or) return std::unexpected(std::move(next_or.error()));
        answer = block.Add(BuildMirBinaryExpr(
            unit, block, b.op, answer, *next_or, result_type));
      }
      return block.Get(answer);
    }
    case hir::BinaryOp::kAdd:
    case hir::BinaryOp::kSub:
    case hir::BinaryOp::kMul:
    case hir::BinaryOp::kDiv:
    case hir::BinaryOp::kMod:
    case hir::BinaryOp::kBitwiseAnd:
    case hir::BinaryOp::kBitwiseOr:
    case hir::BinaryOp::kBitwiseXor:
    case hir::BinaryOp::kBitwiseXnor:
    case hir::BinaryOp::kEquality:
    case hir::BinaryOp::kInequality:
    case hir::BinaryOp::kCaseEquality:
    case hir::BinaryOp::kCaseInequality:
    case hir::BinaryOp::kWildcardEquality:
    case hir::BinaryOp::kWildcardInequality:
    case hir::BinaryOp::kGreaterEqual:
    case hir::BinaryOp::kGreaterThan:
    case hir::BinaryOp::kLessEqual:
    case hir::BinaryOp::kLessThan:
    case hir::BinaryOp::kLogicalShiftLeft:
    case hir::BinaryOp::kArithmeticShiftLeft:
    case hir::BinaryOp::kLogicalShiftRight:
    case hir::BinaryOp::kArithmeticShiftRight:
    case hir::BinaryOp::kPower:
      break;
  }
  auto lhs_or = LowerAndAddNamed(lowerer, frame, b.lhs);
  if (!lhs_or) return std::unexpected(std::move(lhs_or.error()));
  auto rhs_or = LowerAndAddNamed(lowerer, frame, b.rhs);
  if (!rhs_or) return std::unexpected(std::move(rhs_or.error()));
  return BuildMirBinaryExpr(unit, block, b.op, *lhs_or, *rhs_or, result_type);
}

// Whether `expr` is of `null`'s type, which a value of it has only until a
// conversion says which type it is a value of.
template <ExprLowerer Lowerer>
auto IsOfNullType(const Lowerer& lowerer, const hir::Expr& expr) -> bool {
  return lowerer.Owner()
      .Hir()
      .types.Get(expr.type)
      .template Is<hir::NullType>();
}

template <ExprLowerer Lowerer>
auto LowerNullAt(
    Lowerer& lowerer, WalkFrame frame, const hir::Expr& source,
    mir::TypeId type) -> diag::Result<mir::Expr> {
  if (const auto* chosen = std::get_if<hir::ConditionalExpr>(&source.data)) {
    return LowerHirConditionalExpr(lowerer, frame, *chosen, type);
  }
  const auto* primary = std::get_if<hir::PrimaryExpr>(&source.data);
  if (primary == nullptr ||
      !std::holds_alternative<hir::NullLiteral>(primary->data)) {
    throw InternalError(
        "hir_to_mir: an expression of null's type is neither `null` nor a "
        "conditional choosing among them -- please report this as a bug");
  }
  return mir::Expr{.data = mir::NullLiteral{}, .type = type};
}

// The conditional operator: a selection by its predicate, a series of clauses,
// between its two expressions (LRM 11.4.11, 12.6.3). A third operand that is
// itself a conditional of the same type, and not bound to a value, goes on
// with the selection, so `p ? a : q ? b : c` is one selection of two arms.
// Every value carries the type the conditional yields whatever its own
// expression produced, because what reads a conditional reads the type off the
// node. The identifiers a clause's pattern introduces are declared in the block
// the whole selection stands in, which encloses the clauses after it and its
// arm's expression, the two things that may read them.
template <ExprLowerer Lowerer>
auto LowerHirConditionalExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::ConditionalExpr& c,
    mir::TypeId result_type) -> diag::Result<mir::Expr> {
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  const auto value_of = [&lowerer, &unit,
                         result_type](hir::ExprId value) -> Evaluation {
    return [&lowerer, &unit, value,
            result_type](const WalkFrame& at) -> diag::Result<mir::ExprId> {
      const hir::Expr& arm = lowerer.HirExprs().Get(value);
      if (IsOfNullType(lowerer, arm)) {
        auto null_or = LowerNullAt(lowerer, at, arm, result_type);
        if (!null_or) return std::unexpected(std::move(null_or.error()));
        return at.current_block->exprs.Add(*std::move(null_or));
      }
      auto value_or = LowerAndAddOperand(lowerer, at, value);
      if (!value_or) return value_or;
      return ConvertToType(unit, at.Builder(), *value_or, result_type);
    };
  };
  std::vector<SelectionArm> arms;
  const hir::ConditionalExpr* conditional = &c;
  for (;;) {
    arms.push_back(
        {.predicate =
             ClauseSeriesPredicate(lowerer, frame, conditional->conditions),
         .value = value_of(conditional->then_value)});
    const hir::Expr& otherwise =
        lowerer.HirExprs().Get(conditional->else_value);
    const auto* nested = std::get_if<hir::ConditionalExpr>(&otherwise.data);
    if (nested == nullptr || frame.Binds(conditional->else_value) ||
        (!IsOfNullType(lowerer, otherwise) &&
         lowerer.Owner().TranslateType(otherwise.type) != result_type)) {
      break;
    }
    conditional = nested;
  }
  return BuildSelection(
      unit, frame, arms, value_of(conditional->else_value), result_type);
}

namespace {

// Where a conversion's operand is read. The sampled value of a constant cast
// is its argument's current value, past ones included (LRM 16.5.1), so an
// assertion reading as of the Preponed region or of an earlier tick reads
// under one as it is now; every other conversion reads its operand where the
// conversion is read.
auto OperandFrameOf(hir::ConversionKind kind, const WalkFrame& frame)
    -> WalkFrame {
  switch (kind) {
    case hir::ConversionKind::kConstCast:
      return frame.WithReadsAsOf(ReadsAsOf::kNow).WithPriorTicks({});
    case hir::ConversionKind::kImplicit:
    case hir::ConversionKind::kPropagated:
    case hir::ConversionKind::kStreamingConcat:
    case hir::ConversionKind::kExplicit:
    case hir::ConversionKind::kBitstreamCast:
    case hir::ConversionKind::kCondition:
      return frame;
  }
  throw InternalError("OperandFrameOf: unknown hir::ConversionKind");
}

}  // namespace

template <ExprLowerer Lowerer>
auto LowerHirConversionExpr(
    Lowerer& lowerer, WalkFrame frame, const hir::ConversionExpr& cv,
    mir::TypeId result_type) -> diag::Result<mir::Expr> {
  const hir::Expr& source = lowerer.HirExprs().Get(cv.operand);
  const diag::SourceSpan span = source.span;
  if (IsOfNullType(lowerer, source)) {
    return LowerNullAt(lowerer, frame, source, result_type);
  }
  // A stream is asked of a value where it lies, which a struct's own method
  // borrows there; every other conversion takes the operand's value.
  auto operand_or =
      LowerAndAddNamed(lowerer, OperandFrameOf(cv.kind, frame), cv.operand);
  if (!operand_or) return std::unexpected(std::move(operand_or.error()));
  const mir::ExprId named = *operand_or;
  const auto& unit = lowerer.Owner().Unit();
  mir::Builder block = frame.Builder();
  const auto value = [&] { return block.AsValue(unit.types, named); };
  switch (cv.kind) {
    case hir::ConversionKind::kPropagated:
      return BuildPropagatedConversion(unit, block, value(), result_type);
    // An assignment extends its right-hand side by that side's own signedness
    // (LRM 11.8.3), and a cast converts the operand to the casting type without
    // restating its signedness first (LRM 6.24.1), so both take the widening
    // every non-propagated context takes.
    // A const cast converts its operand to its own type (LRM 6.24.1).
    case hir::ConversionKind::kImplicit:
    case hir::ConversionKind::kExplicit:
    case hir::ConversionKind::kConstCast:
      return BuildValueConversion(unit, block, value(), result_type);
    // LRM 6.24.3 reinterprets the operand as a bit stream and repacks it into
    // the casting type, which is a different operation from reshaping one
    // value's representation into another's -- the operand and the result need
    // not even be the same kind of value. The clause states it in two steps and
    // this is those two steps.
    case hir::ConversionKind::kBitstreamCast: {
      auto packed_or = BuildToBitstream(unit, block, named, span);
      if (!packed_or) return std::unexpected(std::move(packed_or.error()));
      return block.Get(
          BuildFromBitstreamCast(unit, frame, *packed_or, result_type));
    }
    // LRM 11.4.14 streaming operators, which slang marks as a conversion when
    // one feeds an assignment. The operand is already the stream the operator
    // built, so what is left is the target's own half of the clause: widen to
    // what it takes, then read the bits back as a value of it.
    case hir::ConversionKind::kStreamingConcat:
      return block.Get(
          BuildFromStreamAssigned(unit, frame, value(), result_type));
    case hir::ConversionKind::kCondition:
      return block.Get(ConditionAsBit(unit, block, value()));
  }
  throw InternalError("LowerHirConversionExpr: unknown hir::ConversionKind");
}

// One instantiation per pass class. The templates are defined in this file
// rather than the header so the file-local helpers stay private.
template auto LowerHirUnaryExpr(
    ProcessLowerer&, WalkFrame, const hir::UnaryExpr&, mir::TypeId)
    -> diag::Result<mir::Expr>;
template auto LowerHirUnaryExpr(
    const StructuralScopeLowerer&, WalkFrame, const hir::UnaryExpr&,
    mir::TypeId) -> diag::Result<mir::Expr>;
template auto LowerHirBinaryExpr(
    ProcessLowerer&, WalkFrame, const hir::BinaryExpr&, mir::TypeId)
    -> diag::Result<mir::Expr>;
template auto LowerHirBinaryExpr(
    const StructuralScopeLowerer&, WalkFrame, const hir::BinaryExpr&,
    mir::TypeId) -> diag::Result<mir::Expr>;
template auto LowerHirConditionalExpr(
    ProcessLowerer&, WalkFrame, const hir::ConditionalExpr&, mir::TypeId)
    -> diag::Result<mir::Expr>;
template auto LowerHirConditionalExpr(
    const StructuralScopeLowerer&, WalkFrame, const hir::ConditionalExpr&,
    mir::TypeId) -> diag::Result<mir::Expr>;
template auto LowerNullAt(
    ProcessLowerer&, WalkFrame, const hir::Expr&, mir::TypeId)
    -> diag::Result<mir::Expr>;
template auto LowerNullAt(
    const StructuralScopeLowerer&, WalkFrame, const hir::Expr&, mir::TypeId)
    -> diag::Result<mir::Expr>;
template auto LowerHirConversionExpr(
    ProcessLowerer&, WalkFrame, const hir::ConversionExpr&, mir::TypeId)
    -> diag::Result<mir::Expr>;
template auto LowerHirConversionExpr(
    const StructuralScopeLowerer&, WalkFrame, const hir::ConversionExpr&,
    mir::TypeId) -> diag::Result<mir::Expr>;

}  // namespace lyra::lowering::hir_to_mir
