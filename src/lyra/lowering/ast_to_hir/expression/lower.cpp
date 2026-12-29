#include <concepts>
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
#include "lyra/lowering/ast_to_hir/process_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/structural_scope_lowerer.hpp"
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

// The form of the value range `range` (LRM 11.4.13), its operands lowered. A
// `$` the range is written with is the lowest or highest value of the type,
// never the last index of a queue a select around the range names, so the
// operands are lowered outside such a select, and a bound written `$` is
// stated as absent. The front end has already brought a tolerance range's
// center to the type the range is compared at, and the tolerance stands at its
// own; a relative tolerance multiplies the two at the type the front end fixes
// for a binary operator over them, which is how it reads the range itself.
template <ExprLowerer Lowerer>
auto LowerValueRangeForm(
    Lowerer& lowerer, WalkFrame frame,
    const slang::ast::ValueRangeExpression& range, source::Span span)
    -> diag::Result<hir::ValueRangeForm> {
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
  switch (range.rangeKind) {
    case slang::ast::ValueRangeKind::Simple: {
      auto lo = bound(range.left());
      if (!lo) return std::unexpected(std::move(lo.error()));
      auto hi = bound(range.right());
      if (!hi) return std::unexpected(std::move(hi.error()));
      return hir::SimpleValueRange{.lo = *lo, .hi = *hi};
    }
    case slang::ast::ValueRangeKind::AbsoluteTolerance: {
      auto center = operand(range.left());
      if (!center) return std::unexpected(std::move(center.error()));
      auto tolerance = operand(range.right());
      if (!tolerance) return std::unexpected(std::move(tolerance.error()));
      return hir::AbsoluteToleranceRange{
          .center = *center, .tolerance = *tolerance};
    }
    case slang::ast::ValueRangeKind::RelativeTolerance: {
      auto center = operand(range.left());
      if (!center) return std::unexpected(std::move(center.error()));
      auto tolerance = operand(range.right());
      if (!tolerance) return std::unexpected(std::move(tolerance.error()));
      if (frame.reader_scope == nullptr) {
        throw InternalError(
            "LowerValueRangeForm: a value range is lowered outside every "
            "scope");
      }
      const slang::ast::Type* product = slang::ast::OpInfo::binaryType(
          frame.reader_scope->getCompilation(), range.left().type,
          range.right().type, false);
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

// The one expression dispatcher, shared by both pass classes. An expression's
// meaning does not depend on whether a process body or a structural scope
// encloses it, so every context-free kind routes to one template handler listed
// exactly once -- a kind cannot be wired in one context and forgotten in the
// other. The only two real differences are parameterized inline: name
// resolution (a bare name maps to different storage per scope) and the queue
// `$` (LRM 7.10), which only a procedural walk carries. Constructor-time
// constness is enforced upstream by slang, so a structural expression never
// carries a simulation-time call / `$isunknown` even though this dispatcher
// would lower one.
template <ExprLowerer Lowerer>
auto LowerExprImpl(
    Lowerer& lowerer, WalkFrame frame, const slang::ast::Expression& expr)
    -> diag::Result<hir::Expr> {
  auto& unit_lowerer = lowerer.Owner();
  const auto span = frontend::SpanOf(expr.sourceRange);
  const diag::FailureContext at(frame.InternSpan(span));
  constexpr bool kProcedural = std::same_as<Lowerer, ProcessLowerer>;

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
        return LowerCoverageOptions(lowerer, frame, expr, span);
      }
      if constexpr (kProcedural) {
        return LowerNamedValueProc(
            lowerer, frame, expr.as<slang::ast::NamedValueExpression>());
      } else {
        return LowerNamedValueStructural(
            unit_lowerer, frame, expr.as<slang::ast::NamedValueExpression>());
      }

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
          lowerer, frame, expr.as<slang::ast::ConversionExpression>(), span);

    case slang::ast::ExpressionKind::UnaryOp: {
      const auto& un = expr.as<slang::ast::UnaryExpression>();
      if (slang::ast::OpInfo::isLValue(un.op)) {
        return LowerIncDecExpr(lowerer, frame, un, span);
      }
      return LowerUnaryExpr(lowerer, frame, un, span);
    }

    case slang::ast::ExpressionKind::BinaryOp:
      return LowerBinaryExpr(
          lowerer, frame, expr.as<slang::ast::BinaryExpression>(), span);

    case slang::ast::ExpressionKind::ConditionalOp:
      return LowerConditionalExpr(
          lowerer, frame, expr.as<slang::ast::ConditionalExpression>(), span);

    case slang::ast::ExpressionKind::Call:
      return LowerCallExpr(
          lowerer, frame, expr.as<slang::ast::CallExpression>(), span);

    case slang::ast::ExpressionKind::Assignment:
      return LowerAssignmentExpr(
          lowerer, frame, expr.as<slang::ast::AssignmentExpression>(), span);

    case slang::ast::ExpressionKind::ValueRange: {
      auto form = LowerValueRangeForm(
          lowerer, frame, expr.as<slang::ast::ValueRangeExpression>(), span);
      if (!form) return std::unexpected(std::move(form.error()));
      auto type_id = unit_lowerer.InternExpressionType(expr, span);
      if (!type_id) return std::unexpected(std::move(type_id.error()));
      return hir::Expr{
          .type = *type_id,
          .data = hir::ValueRangeExpr{.form = *std::move(form)},
          .span = frame.InternSpan(span)};
    }

    case slang::ast::ExpressionKind::Inside:
      return LowerInsideExpr(
          lowerer, frame, expr.as<slang::ast::InsideExpression>(), span);

    case slang::ast::ExpressionKind::ElementSelect:
      return LowerElementSelectExpr(
          lowerer, frame, expr.as<slang::ast::ElementSelectExpression>(), span);

    case slang::ast::ExpressionKind::RangeSelect:
      return LowerRangeSelectExpr(
          lowerer, frame, expr.as<slang::ast::RangeSelectExpression>(), span);

    case slang::ast::ExpressionKind::MemberAccess:
      return LowerMemberAccessExpr(
          lowerer, frame, expr.as<slang::ast::MemberAccessExpression>(), span);

    case slang::ast::ExpressionKind::UnboundedLiteral:
      if constexpr (kProcedural) {
        return LowerUnboundedLiteralProc(lowerer, frame, span);
      } else {
        // LRM 7.10 makes `$` the last index of a queue and says nothing about
        // where it may be written, and the front end admits it here, so what
        // is missing is this walk's reach rather than the source's right to
        // write it.
        return diag::Fail(
            frame.InternSpan(span),
            diag::DiagCode::kUnsupportedStructuralExpressionForm,
            "a queue index of '$' is not yet supported outside procedural "
            "code");
      }

    case slang::ast::ExpressionKind::Concatenation:
      return LowerConcatExpr(
          lowerer, frame, expr.as<slang::ast::ConcatenationExpression>(), span);

    case slang::ast::ExpressionKind::Replication:
      return LowerReplicationExpr(
          lowerer, frame, expr.as<slang::ast::ReplicationExpression>(), span);

    case slang::ast::ExpressionKind::SimpleAssignmentPattern:
      return LowerSimpleAssignmentPattern(
          lowerer, frame,
          expr.as<slang::ast::SimpleAssignmentPatternExpression>(), span);

    case slang::ast::ExpressionKind::StructuredAssignmentPattern:
      return LowerStructuredAssignmentPattern(
          lowerer, frame,
          expr.as<slang::ast::StructuredAssignmentPatternExpression>(), span);

    case slang::ast::ExpressionKind::ReplicatedAssignmentPattern:
      return LowerReplicatedAssignmentPatternExpr(
          lowerer, frame,
          expr.as<slang::ast::ReplicatedAssignmentPatternExpression>(), span);

    case slang::ast::ExpressionKind::NewArray:
      return LowerNewArrayExpr(
          lowerer, frame, expr.as<slang::ast::NewArrayExpression>(), span);

    case slang::ast::ExpressionKind::NewClass:
      return LowerNewClassExpr(
          lowerer, frame, expr.as<slang::ast::NewClassExpression>(), span);

    case slang::ast::ExpressionKind::TaggedUnion: {
      const auto& tu = expr.as<slang::ast::TaggedUnionExpression>();
      auto type_id = lowerer.Owner().InternExpressionType(tu, span);
      if (!type_id) return std::unexpected(std::move(type_id.error()));
      std::optional<hir::ExprId> payload_id;
      if (tu.valueExpr != nullptr) {
        auto payload_or = lowerer.LowerExpr(*tu.valueExpr, frame);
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
          lowerer, frame,
          expr.as<slang::ast::StreamingConcatenationExpression>(), span);

    case slang::ast::ExpressionKind::TypeReference:
      // LRM 6.23.
      return diag::Fail(
          frame.InternSpan(span), diag::DiagCode::kUnsupportedExpressionForm,
          "the 'type' operator is not yet supported");

    case slang::ast::ExpressionKind::DataType:
      return diag::Fail(
          frame.InternSpan(span), diag::DiagCode::kUnsupportedExpressionForm,
          "a data type in an expression position is not yet supported");

    case slang::ast::ExpressionKind::ArbitrarySymbol:
      return LowerArbitrarySymbol(
          lowerer.Owner(), frame,
          expr.as<slang::ast::ArbitrarySymbolExpression>(), span);

    case slang::ast::ExpressionKind::EmptyArgument:
      return diag::Fail(
          frame.InternSpan(span), diag::DiagCode::kUnsupportedExpressionForm,
          "an omitted subroutine argument is not yet supported");

    // LRM 11.11: a min:typ:max expression is the one of its three the tool was
    // told to use, and the front end has already chosen it.
    case slang::ast::ExpressionKind::MinTypMax:
      return LowerExprImpl(
          lowerer, frame,
          expr.as<slang::ast::MinTypMaxExpression>().selected());

    case slang::ast::ExpressionKind::CopyClass: {
      const auto& copy = expr.as<slang::ast::CopyClassExpression>();
      auto type_id = lowerer.Owner().InternExpressionType(copy, span);
      if (!type_id) return std::unexpected(std::move(type_id.error()));
      auto source = LowerExprImpl(lowerer, frame, copy.sourceExpr());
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
      // LRM 18.5.3.
      return diag::Fail(
          frame.InternSpan(span), diag::DiagCode::kUnsupportedExpressionForm,
          "a distribution constraint is not yet supported");

    case slang::ast::ExpressionKind::NewCovergroup: {
      const auto& created = expr.as<slang::ast::NewCovergroupExpression>();
      std::vector<hir::ExprId> arguments;
      for (const slang::ast::Expression* argument : created.arguments) {
        auto lowered = LowerExprImpl(lowerer, frame, *argument);
        if (!lowered) return std::unexpected(std::move(lowered.error()));
        arguments.push_back(frame.Exprs().Add(*std::move(lowered)));
      }
      return LowerNewCovergroup(
          lowerer, frame, created, std::move(arguments), span);
    }

    case slang::ast::ExpressionKind::AssertionInstance:
      return diag::Fail(
          frame.InternSpan(span), diag::DiagCode::kUnsupportedExpressionForm,
          "a sequence or property instance is not yet supported here");

    case slang::ast::ExpressionKind::ClockingEvent:
      return diag::Fail(
          frame.InternSpan(span), diag::DiagCode::kUnsupportedExpressionForm,
          "a clocking event in an expression is not yet supported");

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

}  // namespace

// Class method wrappers. Both pass-class entries delegate to the one
// dispatcher template above; this keeps per-kind handlers free from
// class-method declaration growth and forces the two instantiations here.

auto ProcessLowerer::LowerExpr(
    const slang::ast::Expression& expr, WalkFrame frame)
    -> diag::Result<hir::Expr> {
  return LowerExprImpl(*this, frame, expr);
}

auto StructuralScopeLowerer::LowerExpr(
    const slang::ast::Expression& expr, WalkFrame frame)
    -> diag::Result<hir::Expr> {
  return LowerExprImpl(*this, frame, expr);
}

}  // namespace lyra::lowering::ast_to_hir
