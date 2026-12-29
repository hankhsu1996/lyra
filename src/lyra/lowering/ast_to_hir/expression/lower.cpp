#include <cstdint>
#include <expected>
#include <optional>
#include <string>
#include <utility>
#include <vector>

#include <slang/ast/Compilation.h>
#include <slang/ast/Expression.h>
#include <slang/ast/Scope.h>
#include <slang/ast/SemanticFacts.h>
#include <slang/ast/expressions/AssignmentExpressions.h>
#include <slang/ast/expressions/CallExpression.h>
#include <slang/ast/expressions/ConversionExpression.h>
#include <slang/ast/expressions/LiteralExpressions.h>
#include <slang/ast/expressions/MiscExpressions.h>
#include <slang/ast/expressions/Operator.h>
#include <slang/ast/expressions/OperatorExpressions.h>
#include <slang/ast/expressions/SelectExpressions.h>
#include <slang/ast/symbols/VariableSymbols.h>
#include <slang/ast/types/AllTypes.h>

#include "lyra/base/component_index.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/frontend/slang_source_span.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/real_bits.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/ast_to_hir/covergroup_access.hpp"
#include "lyra/lowering/ast_to_hir/expression/aggregates.hpp"
#include "lyra/lowering/ast_to_hir/expression/assignment.hpp"
#include "lyra/lowering/ast_to_hir/expression/calls.hpp"
#include "lyra/lowering/ast_to_hir/expression/expr_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/expression/inside.hpp"
#include "lyra/lowering/ast_to_hir/expression/operators.hpp"
#include "lyra/lowering/ast_to_hir/expression/references.hpp"
#include "lyra/lowering/ast_to_hir/expression/selects.hpp"
#include "lyra/lowering/ast_to_hir/expression/slang_atoms.hpp"
#include "lyra/lowering/ast_to_hir/integral_constant.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/source/span.hpp"
#include "lyra/source/span_id.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

auto MakeIntegerLiteralExpr(
    const slang::ast::IntegerLiteral& lit, hir::TypeId type,
    source::SpanId span) -> hir::Expr {
  return hir::Expr{
      .type = type,
      .data =
          hir::PrimaryExpr{
              .data =
                  hir::IntegerLiteral{
                      .value = LowerSVIntToIntegralConstant(lit.getValue()),
                  }},
      .span = span,
  };
}

auto MakeUnbasedUnsizedLiteralExpr(
    const slang::ast::UnbasedUnsizedIntegerLiteral& lit, hir::TypeId type,
    source::SpanId span) -> hir::Expr {
  return hir::Expr{
      .type = type,
      .data =
          hir::PrimaryExpr{
              .data =
                  hir::IntegerLiteral{
                      .value = LowerSVIntToIntegralConstant(lit.getValue()),
                  }},
      .span = span,
  };
}

auto MakeStringLiteralExpr(
    std::string text, hir::TypeId type, source::SpanId span) -> hir::Expr {
  return hir::Expr{
      .type = type,
      .data =
          hir::PrimaryExpr{
              .data = hir::StringLiteral{.value = std::move(text)}},
      .span = span,
  };
}

auto MakeRealLiteralExpr(double value, hir::TypeId type, source::SpanId span)
    -> hir::Expr {
  return hir::Expr{
      .type = type,
      .data =
          hir::PrimaryExpr{
              .data = hir::RealLiteral{.value = hir::RealBits::Of(value)}},
      .span = span,
  };
}

auto MakeNullLiteralExpr(hir::TypeId type, source::SpanId span) -> hir::Expr {
  return hir::Expr{
      .type = type,
      .data = hir::PrimaryExpr{.data = hir::NullLiteral{}},
      .span = span,
  };
}

// The form of a value range of `kind` over the operands `left` and `right` (LRM
// 11.4.13), each lowered. A `$` the range is written with is the lowest or
// highest value of the type, never the last index of a queue a select around
// the range names, so the operands are lowered outside such a select, and a
// bound written `$` is stated as absent. A tolerance range's center stands at
// the type the range is made at, and the tolerance at its own; a relative
// tolerance multiplies the two at the type the front end fixes for a binary
// operator over them, which is how it reads the range itself.
auto LowerValueRangeForm(
    ExprLowerer& lowerer, WalkFrame frame, slang::ast::ValueRangeKind kind,
    const slang::ast::Expression& left, const slang::ast::Expression& right,
    source::Span span) -> diag::Result<hir::ValueRangeForm> {
  const WalkFrame operand_frame = frame.OutsideQueueSelect();
  const auto operand =
      [&](const slang::ast::Expression& written) -> diag::Result<hir::ExprId> {
    auto lowered = lowerer.LowerExpr(written, operand_frame);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    return frame.Exprs().Add(*std::move(lowered));
  };
  const auto bound = [&](const slang::ast::Expression& written)
      -> diag::Result<std::optional<hir::ExprId>> {
    if (IsUnbounded(written)) return std::nullopt;
    return operand(written);
  };
  switch (kind) {
    case slang::ast::ValueRangeKind::Simple: {
      auto lo = bound(left);
      if (!lo) return std::unexpected(std::move(lo.error()));
      auto hi = bound(right);
      if (!hi) return std::unexpected(std::move(hi.error()));
      return hir::SimpleValueRange{.lo = *lo, .hi = *hi};
    }
    case slang::ast::ValueRangeKind::AbsoluteTolerance: {
      auto center = operand(left);
      if (!center) return std::unexpected(std::move(center.error()));
      auto tolerance = operand(right);
      if (!tolerance) return std::unexpected(std::move(tolerance.error()));
      return hir::AbsoluteToleranceRange{
          .center = *center, .tolerance = *tolerance};
    }
    case slang::ast::ValueRangeKind::RelativeTolerance: {
      auto center = operand(left);
      if (!center) return std::unexpected(std::move(center.error()));
      auto tolerance = operand(right);
      if (!tolerance) return std::unexpected(std::move(tolerance.error()));
      if (frame.reader_scope == nullptr) {
        throw InternalError(
            "LowerValueRangeForm: a value range is lowered outside every "
            "scope");
      }
      const slang::ast::Type* product = slang::ast::OpInfo::binaryType(
          frame.reader_scope->getCompilation(), left.type, right.type, false);
      auto product_type = lowerer.Owner().InternResultType(*product, span);
      if (!product_type) {
        return std::unexpected(std::move(product_type.error()));
      }
      return hir::RelativeToleranceRange{
          .center = *center,
          .tolerance = *tolerance,
          .product_type = *product_type};
    }
  }
  throw InternalError("LowerValueRangeForm: unknown kind of value range");
}

}  // namespace

auto ExprLowerer::LowerExpr(const slang::ast::Expression& expr, WalkFrame frame)
    -> diag::Result<hir::Expr> {
  if (frame.driven_clockvar != nullptr &&
      &expr == frame.driven_clockvar->operand) {
    return frame.driven_clockvar->written;
  }
  auto& unit_lowerer = Owner();
  const auto span = frontend::SpanOf(expr.sourceRange);
  const diag::FailureContext at(frame.InternSpan(span));

  switch (expr.kind) {
    case slang::ast::ExpressionKind::IntegerLiteral: {
      auto type_id = unit_lowerer.InternExpressionType(expr, span);
      if (!type_id) return std::unexpected(std::move(type_id.error()));
      return MakeIntegerLiteralExpr(
          expr.as<slang::ast::IntegerLiteral>(), *type_id,
          frame.InternSpan(span));
    }

    case slang::ast::ExpressionKind::UnbasedUnsizedIntegerLiteral: {
      auto type_id = unit_lowerer.InternExpressionType(expr, span);
      if (!type_id) return std::unexpected(std::move(type_id.error()));
      return MakeUnbasedUnsizedLiteralExpr(
          expr.as<slang::ast::UnbasedUnsizedIntegerLiteral>(), *type_id,
          frame.InternSpan(span));
    }

    case slang::ast::ExpressionKind::StringLiteral: {
      const auto& sl = expr.as<slang::ast::StringLiteral>();
      auto type_id = unit_lowerer.InternExpressionType(expr, span);
      if (!type_id) return std::unexpected(std::move(type_id.error()));
      return MakeStringLiteralExpr(
          std::string{sl.getValue()}, *type_id, frame.InternSpan(span));
    }

    // LRM 5.8: a time literal is a `realtime` value scaled to the time unit of
    // the scope it sits in, so `5us`, `5000ns` and `5` all name the number 5
    // where that unit is 1us. The front end has already applied that scaling,
    // and the unit the literal was written with is spent in producing the
    // number -- what reaches HIR is a real, and its type says which real.
    case slang::ast::ExpressionKind::TimeLiteral: {
      const auto& tl = expr.as<slang::ast::TimeLiteral>();
      auto type_id = unit_lowerer.InternExpressionType(expr, span);
      if (!type_id) return std::unexpected(std::move(type_id.error()));
      return MakeRealLiteralExpr(
          tl.getValue(), *type_id, frame.InternSpan(span));
    }

    case slang::ast::ExpressionKind::RealLiteral: {
      const auto& rl = expr.as<slang::ast::RealLiteral>();
      auto type_id = unit_lowerer.InternExpressionType(expr, span);
      if (!type_id) return std::unexpected(std::move(type_id.error()));
      return MakeRealLiteralExpr(
          rl.getValue(), *type_id, frame.InternSpan(span));
    }

    case slang::ast::ExpressionKind::NullLiteral: {
      auto type_id = unit_lowerer.InternExpressionType(expr, span);
      if (!type_id) return std::unexpected(std::move(type_id.error()));
      return MakeNullLiteralExpr(*type_id, frame.InternSpan(span));
    }

    case slang::ast::ExpressionKind::NamedValue:
      // A covergroup's options named alone (LRM 19.7, 19.10).
      if (NamesCoverageOptions(expr)) {
        return LowerCoverageOptions(*this, frame, expr, span);
      }
      return LowerNamedValue(
          *this, frame, expr.as<slang::ast::NamedValueExpression>());

    case slang::ast::ExpressionKind::HierarchicalValue:
      return LowerHierarchicalValue(
          unit_lowerer, frame,
          expr.as<slang::ast::HierarchicalValueExpression>());

    case slang::ast::ExpressionKind::LValueReference:
      throw InternalError(
          "LowerExpr: slang LValueReference must not reach HIR; compound "
          "assignment is lowered as a single AssignExpr naming its operator, "
          "and the LValueReference-bearing BinaryOp tree slang constructed is "
          "discarded at AST -> HIR");

    case slang::ast::ExpressionKind::Conversion:
      return LowerConversionExpr(
          *this, frame, expr.as<slang::ast::ConversionExpression>(), span);

    case slang::ast::ExpressionKind::UnaryOp: {
      const auto& un = expr.as<slang::ast::UnaryExpression>();
      if (slang::ast::OpInfo::isLValue(un.op)) {
        return LowerIncDecExpr(*this, frame, un, span);
      }
      return LowerUnaryExpr(*this, frame, un, span);
    }

    case slang::ast::ExpressionKind::BinaryOp:
      return LowerBinaryExpr(
          *this, frame, expr.as<slang::ast::BinaryExpression>(), span);

    case slang::ast::ExpressionKind::ConditionalOp:
      return LowerConditionalExpr(
          *this, frame, expr.as<slang::ast::ConditionalExpression>(), span);

    case slang::ast::ExpressionKind::Call:
      return LowerCallExpr(
          *this, frame, expr.as<slang::ast::CallExpression>(), span);

    case slang::ast::ExpressionKind::Assignment:
      return LowerAssignmentExpr(
          *this, frame, expr.as<slang::ast::AssignmentExpression>(), span);

    case slang::ast::ExpressionKind::ValueRange: {
      const auto& range = expr.as<slang::ast::ValueRangeExpression>();
      return LowerValueRange(range, range.left(), range.right(), frame);
    }

    case slang::ast::ExpressionKind::Inside:
      return LowerInsideExpr(
          *this, frame, expr.as<slang::ast::InsideExpression>(), span);

    case slang::ast::ExpressionKind::ElementSelect:
      return LowerElementSelectExpr(
          *this, frame, expr.as<slang::ast::ElementSelectExpression>(), span);

    case slang::ast::ExpressionKind::RangeSelect:
      return LowerRangeSelectExpr(
          *this, frame, expr.as<slang::ast::RangeSelectExpression>(), span);

    case slang::ast::ExpressionKind::MemberAccess:
      return LowerMemberAccessExpr(
          *this, frame, expr.as<slang::ast::MemberAccessExpression>(), span);

    case slang::ast::ExpressionKind::UnboundedLiteral:
      return LowerUnboundedLiteral(*this, frame, span);

    case slang::ast::ExpressionKind::Concatenation:
      return LowerConcatExpr(
          *this, frame, expr.as<slang::ast::ConcatenationExpression>(), span);

    case slang::ast::ExpressionKind::Replication:
      return LowerReplicationExpr(
          *this, frame, expr.as<slang::ast::ReplicationExpression>(), span);

    case slang::ast::ExpressionKind::SimpleAssignmentPattern:
      return LowerSimpleAssignmentPattern(
          *this, frame,
          expr.as<slang::ast::SimpleAssignmentPatternExpression>(), span);

    case slang::ast::ExpressionKind::StructuredAssignmentPattern:
      return LowerStructuredAssignmentPattern(
          *this, frame,
          expr.as<slang::ast::StructuredAssignmentPatternExpression>(), span);

    case slang::ast::ExpressionKind::ReplicatedAssignmentPattern:
      return LowerReplicatedAssignmentPatternExpr(
          *this, frame,
          expr.as<slang::ast::ReplicatedAssignmentPatternExpression>(), span);

    case slang::ast::ExpressionKind::NewArray:
      return LowerNewArrayExpr(
          *this, frame, expr.as<slang::ast::NewArrayExpression>(), span);

    case slang::ast::ExpressionKind::NewClass:
      return LowerNewClassExpr(
          *this, frame, expr.as<slang::ast::NewClassExpression>(), span);

    case slang::ast::ExpressionKind::TaggedUnion: {
      const auto& tu = expr.as<slang::ast::TaggedUnionExpression>();
      auto type_id = unit_lowerer.InternExpressionType(tu, span);
      if (!type_id) return std::unexpected(std::move(type_id.error()));
      std::optional<hir::ExprId> payload_id;
      if (tu.valueExpr != nullptr) {
        auto payload_or = LowerExpr(*tu.valueExpr, frame);
        if (!payload_or) {
          return std::unexpected(std::move(payload_or.error()));
        }
        payload_id = frame.Exprs().Add(*std::move(payload_or));
      }
      // LRM 11.9: `tagged Member primary` names the member by declaration-
      // order position within the union. slang resolves the identifier to a
      // FieldSymbol whose `fieldIndex` gives that position -- HIR carries the
      // position, dropping the name.
      const auto& field = tu.member.as<slang::ast::FieldSymbol>();
      return hir::Expr{
          .type = *type_id,
          .data =
              hir::TaggedUnionExpr{
                  .member_index =
                      base::ComponentIndex{
                          static_cast<std::uint32_t>(field.fieldIndex)},
                  .payload = payload_id},
          .span = frame.InternSpan(span)};
    }

    case slang::ast::ExpressionKind::Streaming:
      return LowerStreamingConcatExpr(
          *this, frame, expr.as<slang::ast::StreamingConcatenationExpression>(),
          span);

    case slang::ast::ExpressionKind::TypeReference:
    case slang::ast::ExpressionKind::DataType:
      throw InternalError(
          "LowerExpr: a type stands in a comparison of types or as an argument "
          "of a query (LRM 6.23, 20.6), which the front end answers -- please "
          "report this as a bug");

    case slang::ast::ExpressionKind::ArbitrarySymbol:
      return LowerArbitrarySymbol(
          unit_lowerer, frame, expr.as<slang::ast::ArbitrarySymbolExpression>(),
          span);

    case slang::ast::ExpressionKind::EmptyArgument:
      throw InternalError(
          "LowerExpr: an omitted argument has no value, and the call omitting "
          "it says what stands for it -- please report this as a bug");

    // LRM 11.11: a min:typ:max expression is the one of its three the tool was
    // told to use, and the front end has already chosen it.
    case slang::ast::ExpressionKind::MinTypMax:
      return LowerExpr(
          expr.as<slang::ast::MinTypMaxExpression>().selected(), frame);

    case slang::ast::ExpressionKind::CopyClass: {
      const auto& copy = expr.as<slang::ast::CopyClassExpression>();
      auto type_id = unit_lowerer.InternExpressionType(copy, span);
      if (!type_id) return std::unexpected(std::move(type_id.error()));
      auto source = LowerExpr(copy.sourceExpr(), frame);
      if (!source) return std::unexpected(std::move(source.error()));
      return hir::Expr{
          .type = *type_id,
          .data =
              hir::CopyClassExpr{
                  .source = frame.Exprs().Add(*std::move(source))},
          .span = frame.InternSpan(span),
      };
    }

    case slang::ast::ExpressionKind::Dist:
      // A constraint's own is lowered with the constraint (LRM 18.5.3), so the
      // one an assertion's expression writes arrives here (LRM 16.14.2).
      return diag::Fail(
          frame.InternSpan(span), diag::DiagCode::kUnsupportedExpressionForm,
          "'dist' in an assertion is not yet supported");

    case slang::ast::ExpressionKind::NewCovergroup: {
      const auto& created = expr.as<slang::ast::NewCovergroupExpression>();
      std::vector<hir::ExprId> arguments;
      for (const slang::ast::Expression* argument : created.arguments) {
        auto lowered = LowerExpr(*argument, frame);
        if (!lowered) return std::unexpected(std::move(lowered.error()));
        arguments.push_back(frame.Exprs().Add(*std::move(lowered)));
      }
      return LowerNewCovergroup(
          *this, frame, created, std::move(arguments), span);
    }

    // One a property or a sequence is made of is lowered with it, so what
    // arrives here asks where one ends (LRM 9.4.2.4, 16.13.5).
    case slang::ast::ExpressionKind::AssertionInstance:
      return diag::Fail(
          frame.InternSpan(span), diag::DiagCode::kUnsupportedExpressionForm,
          "a sequence used as an event, or its 'triggered' or 'matched' "
          "method, is not yet supported");

    case slang::ast::ExpressionKind::ClockingEvent:
      throw InternalError(
          "LowerExpr: a clocking event is an argument of a sampled value "
          "function alone (LRM 16.9.3), which reads it itself -- please report "
          "this as a bug");

    // Where the front end built no expression to carry out it leaves this in
    // its place -- past a diagnostic it was asked to relax, and in places it
    // reports nothing at all, such as a branch it judges never to run. The
    // placeholder covers no text, so the refusal names no span; the statement
    // holding it does.
    case slang::ast::ExpressionKind::Invalid:
      return diag::Fail(
          diag::DiagCode::kErrorInvalidFrontendSemantics,
          "this expression has no behaviour to simulate");
  }
  throw InternalError("LowerExpr: unknown slang ExpressionKind");
}

auto ExprLowerer::LowerValueRange(
    const slang::ast::ValueRangeExpression& range,
    const slang::ast::Expression& left, const slang::ast::Expression& right,
    WalkFrame frame) -> diag::Result<hir::Expr> {
  const source::Span span = frontend::SpanOf(range.sourceRange);
  const source::SpanId at = frame.InternSpan(span);
  auto form =
      LowerValueRangeForm(*this, frame, range.rangeKind, left, right, span);
  if (!form) return std::unexpected(std::move(form.error()));
  auto type_id = Owner().InternExpressionType(range, span);
  if (!type_id) return std::unexpected(std::move(type_id.error()));
  return hir::Expr{
      .type = *type_id,
      .data = hir::ValueRangeExpr{.form = *std::move(form)},
      .span = at};
}

}  // namespace lyra::lowering::ast_to_hir
