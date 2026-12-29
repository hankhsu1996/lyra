#include "lyra/lowering/ast_to_hir/expression/slang_atoms.hpp"

#include <cstddef>
#include <optional>
#include <string_view>

#include <slang/ast/expressions/AssignmentExpressions.h>
#include <slang/ast/expressions/CallExpression.h>
#include <slang/ast/expressions/ConversionExpression.h>
#include <slang/ast/expressions/LiteralExpressions.h>
#include <slang/ast/expressions/MiscExpressions.h>
#include <slang/ast/expressions/OperatorExpressions.h>
#include <slang/ast/expressions/SelectExpressions.h>
#include <slang/ast/symbols/ParameterSymbols.h>
#include <slang/ast/types/AllTypes.h>
#include <slang/ast/types/Type.h>

#include "lyra/base/internal_error.hpp"
#include "lyra/hir/array_iterator_method.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/conversion.hpp"
#include "lyra/hir/enum_method.hpp"
#include "lyra/hir/inc_dec_op.hpp"
#include "lyra/hir/procedural_scope.hpp"
#include "lyra/hir/randomization_hook.hpp"
#include "lyra/hir/subroutine_kind.hpp"
#include "lyra/hir/unary_op.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/system_subroutine.hpp"

namespace lyra::lowering::ast_to_hir {

auto LowerConversionKind(const slang::ast::ConversionExpression& conversion)
    -> hir::ConversionKind {
  // The front end states a const cast (LRM 6.24.1) as an explicit conversion
  // it marks; HIR names it as a kind of its own.
  if (conversion.isConstCast) return hir::ConversionKind::kConstCast;
  switch (conversion.conversionKind) {
    case slang::ast::ConversionKind::Implicit:
      return hir::ConversionKind::kImplicit;
    case slang::ast::ConversionKind::Propagated:
      return hir::ConversionKind::kPropagated;
    case slang::ast::ConversionKind::StreamingConcat:
      return hir::ConversionKind::kStreamingConcat;
    case slang::ast::ConversionKind::Explicit:
      return hir::ConversionKind::kExplicit;
    case slang::ast::ConversionKind::BitstreamCast:
      return hir::ConversionKind::kBitstreamCast;
  }
  throw InternalError("LowerConversionKind: unknown slang ConversionKind");
}

auto LowerBinaryOp(slang::ast::BinaryOperator op) -> hir::BinaryOp {
  switch (op) {
    case slang::ast::BinaryOperator::Add:
      return hir::BinaryOp::kAdd;
    case slang::ast::BinaryOperator::Subtract:
      return hir::BinaryOp::kSub;
    case slang::ast::BinaryOperator::Multiply:
      return hir::BinaryOp::kMul;
    case slang::ast::BinaryOperator::Divide:
      return hir::BinaryOp::kDiv;
    case slang::ast::BinaryOperator::Mod:
      return hir::BinaryOp::kMod;
    case slang::ast::BinaryOperator::Power:
      return hir::BinaryOp::kPower;
    case slang::ast::BinaryOperator::BinaryAnd:
      return hir::BinaryOp::kBitwiseAnd;
    case slang::ast::BinaryOperator::BinaryOr:
      return hir::BinaryOp::kBitwiseOr;
    case slang::ast::BinaryOperator::BinaryXor:
      return hir::BinaryOp::kBitwiseXor;
    case slang::ast::BinaryOperator::BinaryXnor:
      return hir::BinaryOp::kBitwiseXnor;
    case slang::ast::BinaryOperator::Equality:
      return hir::BinaryOp::kEquality;
    case slang::ast::BinaryOperator::Inequality:
      return hir::BinaryOp::kInequality;
    case slang::ast::BinaryOperator::CaseEquality:
      return hir::BinaryOp::kCaseEquality;
    case slang::ast::BinaryOperator::CaseInequality:
      return hir::BinaryOp::kCaseInequality;
    case slang::ast::BinaryOperator::WildcardEquality:
      return hir::BinaryOp::kWildcardEquality;
    case slang::ast::BinaryOperator::WildcardInequality:
      return hir::BinaryOp::kWildcardInequality;
    case slang::ast::BinaryOperator::GreaterThanEqual:
      return hir::BinaryOp::kGreaterEqual;
    case slang::ast::BinaryOperator::GreaterThan:
      return hir::BinaryOp::kGreaterThan;
    case slang::ast::BinaryOperator::LessThanEqual:
      return hir::BinaryOp::kLessEqual;
    case slang::ast::BinaryOperator::LessThan:
      return hir::BinaryOp::kLessThan;
    case slang::ast::BinaryOperator::LogicalAnd:
      return hir::BinaryOp::kLogicalAnd;
    case slang::ast::BinaryOperator::LogicalOr:
      return hir::BinaryOp::kLogicalOr;
    case slang::ast::BinaryOperator::LogicalImplication:
      return hir::BinaryOp::kLogicalImplication;
    case slang::ast::BinaryOperator::LogicalEquivalence:
      return hir::BinaryOp::kLogicalEquivalence;
    case slang::ast::BinaryOperator::LogicalShiftLeft:
      return hir::BinaryOp::kLogicalShiftLeft;
    case slang::ast::BinaryOperator::LogicalShiftRight:
      return hir::BinaryOp::kLogicalShiftRight;
    case slang::ast::BinaryOperator::ArithmeticShiftLeft:
      return hir::BinaryOp::kArithmeticShiftLeft;
    case slang::ast::BinaryOperator::ArithmeticShiftRight:
      return hir::BinaryOp::kArithmeticShiftRight;
  }
  throw InternalError("LowerBinaryOp: unknown slang BinaryOperator");
}

auto LowerUnaryOp(slang::ast::UnaryOperator op) -> hir::UnaryOp {
  switch (op) {
    case slang::ast::UnaryOperator::Plus:
      return hir::UnaryOp::kPlus;
    case slang::ast::UnaryOperator::Minus:
      return hir::UnaryOp::kMinus;
    case slang::ast::UnaryOperator::BitwiseNot:
      return hir::UnaryOp::kBitwiseNot;
    case slang::ast::UnaryOperator::LogicalNot:
      return hir::UnaryOp::kLogicalNot;
    case slang::ast::UnaryOperator::BitwiseAnd:
      return hir::UnaryOp::kReductionAnd;
    case slang::ast::UnaryOperator::BitwiseOr:
      return hir::UnaryOp::kReductionOr;
    case slang::ast::UnaryOperator::BitwiseXor:
      return hir::UnaryOp::kReductionXor;
    case slang::ast::UnaryOperator::BitwiseNand:
      return hir::UnaryOp::kReductionNand;
    case slang::ast::UnaryOperator::BitwiseNor:
      return hir::UnaryOp::kReductionNor;
    case slang::ast::UnaryOperator::BitwiseXnor:
      return hir::UnaryOp::kReductionXnor;
    case slang::ast::UnaryOperator::Preincrement:
    case slang::ast::UnaryOperator::Predecrement:
    case slang::ast::UnaryOperator::Postincrement:
    case slang::ast::UnaryOperator::Postdecrement:
      throw InternalError(
          "LowerUnaryOp: increment / decrement is handled via "
          "LowerSlangIncDecOp into hir::IncDecExpr, not hir::UnaryExpr");
  }
  throw InternalError("LowerUnaryOp: unknown slang UnaryOperator");
}

auto LowerSlangIncDecOp(slang::ast::UnaryOperator op) -> hir::IncDecOp {
  switch (op) {
    case slang::ast::UnaryOperator::Preincrement:
      return hir::IncDecOp::kPreInc;
    case slang::ast::UnaryOperator::Postincrement:
      return hir::IncDecOp::kPostInc;
    case slang::ast::UnaryOperator::Predecrement:
      return hir::IncDecOp::kPreDec;
    case slang::ast::UnaryOperator::Postdecrement:
      return hir::IncDecOp::kPostDec;
    default:
      throw InternalError(
          "LowerSlangIncDecOp: not an increment / decrement operator");
  }
}

auto FromSlangSubroutineKind(slang::ast::SubroutineKind k)
    -> support::SystemSubroutineKind {
  switch (k) {
    case slang::ast::SubroutineKind::Function:
      return support::SystemSubroutineKind::kFunction;
    case slang::ast::SubroutineKind::Task:
      return support::SystemSubroutineKind::kTask;
  }
  throw InternalError("FromSlangSubroutineKind: unknown SubroutineKind");
}

auto ToHirSubroutineKind(slang::ast::SubroutineKind k) -> hir::SubroutineKind {
  switch (k) {
    case slang::ast::SubroutineKind::Function:
      return hir::SubroutineKind::kFunction;
    case slang::ast::SubroutineKind::Task:
      return hir::SubroutineKind::kTask;
  }
  throw InternalError("ToHirSubroutineKind: unknown SubroutineKind");
}

auto ToHirProceduralScopeKind(slang::ast::SubroutineKind k)
    -> hir::ProceduralScopeKind {
  switch (k) {
    case slang::ast::SubroutineKind::Function:
      return hir::ProceduralScopeKind::kFunction;
    case slang::ast::SubroutineKind::Task:
      return hir::ProceduralScopeKind::kTask;
  }
  throw InternalError("ToHirProceduralScopeKind: unknown SubroutineKind");
}

auto LowerEnumMethodName(std::string_view name)
    -> std::optional<hir::EnumMethod> {
  if (name == "first") return hir::EnumMethod::kFirst;
  if (name == "last") return hir::EnumMethod::kLast;
  if (name == "num") return hir::EnumMethod::kNum;
  if (name == "next") return hir::EnumMethod::kNext;
  if (name == "prev") return hir::EnumMethod::kPrev;
  if (name == "name") return hir::EnumMethod::kName;
  return std::nullopt;
}

auto LowerRandomizationHookName(std::string_view name)
    -> std::optional<hir::RandomizationHook> {
  if (name == "pre_randomize") return hir::RandomizationHook::kPreRandomize;
  if (name == "post_randomize") return hir::RandomizationHook::kPostRandomize;
  return std::nullopt;
}

auto LowerStringMethodName(std::string_view name)
    -> std::optional<support::BuiltinFn> {
  if (name == "len") return support::BuiltinFn::kLen;
  if (name == "getc") return support::BuiltinFn::kGetc;
  if (name == "putc") return support::BuiltinFn::kPutc;
  if (name == "toupper") return support::BuiltinFn::kToupper;
  if (name == "tolower") return support::BuiltinFn::kTolower;
  if (name == "compare") return support::BuiltinFn::kCompare;
  if (name == "icompare") return support::BuiltinFn::kIcompare;
  if (name == "substr") return support::BuiltinFn::kSubstr;
  if (name == "atoi") return support::BuiltinFn::kAtoi;
  if (name == "atohex") return support::BuiltinFn::kAtohex;
  if (name == "atooct") return support::BuiltinFn::kAtooct;
  if (name == "atobin") return support::BuiltinFn::kAtobin;
  if (name == "atoreal") return support::BuiltinFn::kAtoreal;
  if (name == "itoa") return support::BuiltinFn::kItoa;
  if (name == "hextoa") return support::BuiltinFn::kHextoa;
  if (name == "octtoa") return support::BuiltinFn::kOcttoa;
  if (name == "bintoa") return support::BuiltinFn::kBintoa;
  if (name == "realtoa") return support::BuiltinFn::kRealtoa;
  return std::nullopt;
}

auto LowerProcessMethodName(std::string_view name)
    -> std::optional<support::BuiltinFn> {
  if (name == "self") return support::BuiltinFn::kProcessSelf;
  if (name == "status") return support::BuiltinFn::kProcessStatus;
  if (name == "kill") return support::BuiltinFn::kProcessKill;
  if (name == "await") return support::BuiltinFn::kProcessAwait;
  if (name == "suspend") return support::BuiltinFn::kProcessSuspend;
  if (name == "resume") return support::BuiltinFn::kProcessResume;
  return std::nullopt;
}

auto LowerArrayMethodName(std::string_view name)
    -> std::optional<support::BuiltinFn> {
  if (name == "size") return support::BuiltinFn::kSize;
  if (name == "delete") return support::BuiltinFn::kDelete;
  if (name == "reverse") return support::BuiltinFn::kReverse;
  if (name == "shuffle") return support::BuiltinFn::kShuffle;
  return std::nullopt;
}

auto LowerArrayIteratorMethodName(std::string_view name)
    -> std::optional<hir::ArrayIteratorMethod> {
  using hir::ArrayIteratorMethod;
  if (name == "sort") return ArrayIteratorMethod::kSort;
  if (name == "rsort") return ArrayIteratorMethod::kRsort;
  if (name == "sum") return ArrayIteratorMethod::kSum;
  if (name == "product") return ArrayIteratorMethod::kProduct;
  if (name == "and") return ArrayIteratorMethod::kAnd;
  if (name == "or") return ArrayIteratorMethod::kOr;
  if (name == "xor") return ArrayIteratorMethod::kXor;
  if (name == "find") return ArrayIteratorMethod::kFind;
  if (name == "find_index") return ArrayIteratorMethod::kFindIndex;
  if (name == "find_first") return ArrayIteratorMethod::kFindFirst;
  if (name == "find_first_index") return ArrayIteratorMethod::kFindFirstIndex;
  if (name == "find_last") return ArrayIteratorMethod::kFindLast;
  if (name == "find_last_index") return ArrayIteratorMethod::kFindLastIndex;
  if (name == "min") return ArrayIteratorMethod::kMin;
  if (name == "max") return ArrayIteratorMethod::kMax;
  if (name == "unique") return ArrayIteratorMethod::kUnique;
  if (name == "unique_index") return ArrayIteratorMethod::kUniqueIndex;
  if (name == "map") return ArrayIteratorMethod::kMap;
  return std::nullopt;
}

// LRM 7.9.3 / 7.10.2.3: an index names the one entry that goes; with none, the
// whole container empties. Both families that admit the two forms read the
// spelling the same way, and each removes the entry its own kind of index
// names.
auto DeleteForm(std::size_t argument_count, support::BuiltinFn at_an_index)
    -> support::BuiltinFn {
  return argument_count == 0 ? support::BuiltinFn::kDelete : at_an_index;
}

auto LowerQueueMethodName(std::string_view name, std::size_t argument_count)
    -> std::optional<support::BuiltinFn> {
  if (name == "size") return support::BuiltinFn::kSize;
  if (name == "insert") return support::BuiltinFn::kInsert;
  if (name == "delete") {
    return DeleteForm(argument_count, support::BuiltinFn::kDeleteIndex);
  }
  if (name == "pop_front") return support::BuiltinFn::kPopFront;
  if (name == "pop_back") return support::BuiltinFn::kPopBack;
  if (name == "push_front") return support::BuiltinFn::kPushFront;
  if (name == "push_back") return support::BuiltinFn::kPushBack;
  return std::nullopt;
}

auto LowerAssociativeMethodName(
    std::string_view name, std::size_t argument_count)
    -> std::optional<support::BuiltinFn> {
  // LRM 7.9 `num` is an alias of LRM 7.4.3 `size`; both flatten onto kSize.
  if (name == "num" || name == "size") return support::BuiltinFn::kSize;
  if (name == "exists") return support::BuiltinFn::kExists;
  if (name == "delete") {
    return DeleteForm(argument_count, support::BuiltinFn::kAssocDeleteIndex);
  }
  if (name == "first") return support::BuiltinFn::kAssocFirst;
  if (name == "last") return support::BuiltinFn::kAssocLast;
  if (name == "next") return support::BuiltinFn::kAssocNext;
  if (name == "prev") return support::BuiltinFn::kAssocPrev;
  return std::nullopt;
}

auto LowerRealMathName(slang::parsing::KnownSystemName name)
    -> std::optional<support::BuiltinFn> {
  using slang::parsing::KnownSystemName;
  switch (name) {
    case KnownSystemName::Ln:
      return support::BuiltinFn::kLn;
    case KnownSystemName::Log10:
      return support::BuiltinFn::kLog10;
    case KnownSystemName::Exp:
      return support::BuiltinFn::kExp;
    case KnownSystemName::Sqrt:
      return support::BuiltinFn::kSqrt;
    case KnownSystemName::Floor:
      return support::BuiltinFn::kFloor;
    case KnownSystemName::Ceil:
      return support::BuiltinFn::kCeil;
    case KnownSystemName::Sin:
      return support::BuiltinFn::kSin;
    case KnownSystemName::Cos:
      return support::BuiltinFn::kCos;
    case KnownSystemName::Tan:
      return support::BuiltinFn::kTan;
    case KnownSystemName::Asin:
      return support::BuiltinFn::kAsin;
    case KnownSystemName::Acos:
      return support::BuiltinFn::kAcos;
    case KnownSystemName::Atan:
      return support::BuiltinFn::kAtan;
    case KnownSystemName::Sinh:
      return support::BuiltinFn::kSinh;
    case KnownSystemName::Cosh:
      return support::BuiltinFn::kCosh;
    case KnownSystemName::Tanh:
      return support::BuiltinFn::kTanh;
    case KnownSystemName::Asinh:
      return support::BuiltinFn::kAsinh;
    case KnownSystemName::Acosh:
      return support::BuiltinFn::kAcosh;
    case KnownSystemName::Atanh:
      return support::BuiltinFn::kAtanh;
    // The two-argument rows. `Pow` is the operation LRM 11.4.3 `**` already
    // asks for on real operands, so both spellings reach one entry.
    case KnownSystemName::Pow:
      return support::BuiltinFn::kPow;
    case KnownSystemName::Atan2:
      return support::BuiltinFn::kAtan2;
    case KnownSystemName::Hypot:
      return support::BuiltinFn::kHypot;
    default:
      return std::nullopt;
  }
}

auto LowerRealConversionName(slang::parsing::KnownSystemName name)
    -> std::optional<support::BuiltinFn> {
  using slang::parsing::KnownSystemName;
  switch (name) {
    case KnownSystemName::Rtoi:
      return support::BuiltinFn::kTruncate;
    // Both precisions read out the pattern the same way and differ only in how
    // wide the result they land in is, which the call's own type carries.
    case KnownSystemName::RealToBits:
    case KnownSystemName::ShortrealToBits:
      return support::BuiltinFn::kToBits;
    case KnownSystemName::BitsToReal:
    case KnownSystemName::BitsToShortreal:
      return support::BuiltinFn::kFromBits;
    default:
      return std::nullopt;
  }
}

auto TypeFillingArg(const slang::ast::Expression& expr)
    -> const slang::ast::Type* {
  if (expr.kind != slang::ast::ExpressionKind::Assignment) return nullptr;
  const slang::ast::Expression* filler =
      &expr.as<slang::ast::AssignmentExpression>().right();
  while (filler->kind == slang::ast::ExpressionKind::Conversion) {
    filler = &filler->as<slang::ast::ConversionExpression>().operand();
  }
  return filler->kind == slang::ast::ExpressionKind::EmptyArgument
             ? &*filler->type
             : nullptr;
}

auto ArgLValue(const slang::ast::Expression& expr)
    -> const slang::ast::Expression* {
  return TypeFillingArg(expr) != nullptr
             ? &expr.as<slang::ast::AssignmentExpression>().left()
             : nullptr;
}

auto HoldsOpenArray(const slang::ast::Type& type) -> bool {
  const slang::ast::Type* layer = &type.getCanonicalType();
  while (const auto* fixed =
             layer->as_if<slang::ast::FixedSizeUnpackedArrayType>()) {
    layer = &fixed->elementType.getCanonicalType();
  }
  return layer->kind == slang::ast::SymbolKind::DPIOpenArrayType;
}

auto ActualAsWritten(const slang::ast::Expression& expr)
    -> const slang::ast::Expression& {
  const slang::ast::Expression* place = ArgLValue(expr);
  if (place != nullptr) return *place;
  const slang::ast::Expression* actual = &expr;
  while (actual->kind == slang::ast::ExpressionKind::Conversion &&
         HoldsOpenArray(*actual->type)) {
    actual = &actual->as<slang::ast::ConversionExpression>().operand();
  }
  return *actual;
}

auto CompoundExpansionOf(const slang::ast::Expression& slang_expanded_rhs)
    -> CompoundExpansion {
  // Slang's `convertAssignment` adds at most one outer Conversion when the
  // BinaryOp result type differs from the lhs type; it never nests, so a
  // single conditional peel is exact (not defensive). An extra Conversion
  // here would mean slang changed its emission invariant.
  const auto& binop_layer =
      slang_expanded_rhs.kind == slang::ast::ExpressionKind::Conversion
          ? slang_expanded_rhs.as<slang::ast::ConversionExpression>().operand()
          : slang_expanded_rhs;
  if (binop_layer.kind != slang::ast::ExpressionKind::BinaryOp) {
    throw InternalError(
        "CompoundExpansionOf: expected BinaryOp under slang's compound "
        "expansion; slang's invariant (zero or one Conversion above a "
        "BinaryOp via convertAssignment) has changed");
  }
  const auto& bin = binop_layer.as<slang::ast::BinaryExpression>();

  // `BinaryExpression::fromComponents` adds at most one promotion Conversion
  // per operand, so one conditional peel finds the synthetic LValueReference.
  // `a op= e` is `a = a op e`, so the target is the left operand. The right
  // one is taken as it stands, promotion included: that is the operand at the
  // type the operator is applied at.
  const auto names_the_target = [](const slang::ast::Expression& e) {
    const slang::ast::Expression& bare =
        e.kind == slang::ast::ExpressionKind::Conversion
            ? e.as<slang::ast::ConversionExpression>().operand()
            : e;
    return bare.kind == slang::ast::ExpressionKind::LValueReference;
  };
  if (!names_the_target(bin.left()) || names_the_target(bin.right())) {
    throw InternalError(
        "CompoundExpansionOf: expected the LValueReference as the left "
        "operand, and only there, in slang's compound expansion");
  }
  return CompoundExpansion{.applied_at = bin.type, .operand = &bin.right()};
}

namespace {

// Whether `expr` yields a value with no range of its own, one no declaration
// numbers: what LRM 11.4 calls an operator, a conversion the context makes
// (LRM 6.24, 11.6) and a `const` cast (LRM 6.24.1), which keeps its operand's
// type, an assignment used as an expression, a part-select, a concatenation, a
// replication, a stream, a set membership test, a value range, a min:typ:max
// choice, what a system subroutine returns, and an unbased unsized literal,
// whose every bit is the one it spells at whatever width its context gives it
// (LRM 5.7.1). Any other cast is to the type it names, or to a width or a
// signedness alone, numbered from zero (LRM 6.24.1).
auto HasNoRangeOfItsOwn(const slang::ast::Expression& expr) -> bool {
  switch (expr.kind) {
    case slang::ast::ExpressionKind::Conversion: {
      const auto& conversion = expr.as<slang::ast::ConversionExpression>();
      return conversion.isImplicit() || conversion.isConstCast;
    }
    case slang::ast::ExpressionKind::UnaryOp:
    case slang::ast::ExpressionKind::BinaryOp:
    case slang::ast::ExpressionKind::ConditionalOp:
    case slang::ast::ExpressionKind::Assignment:
    case slang::ast::ExpressionKind::RangeSelect:
    case slang::ast::ExpressionKind::Concatenation:
    case slang::ast::ExpressionKind::Replication:
    case slang::ast::ExpressionKind::Streaming:
    case slang::ast::ExpressionKind::Inside:
    case slang::ast::ExpressionKind::ValueRange:
    case slang::ast::ExpressionKind::MinTypMax:
    case slang::ast::ExpressionKind::UnbasedUnsizedIntegerLiteral:
      return true;
    case slang::ast::ExpressionKind::Call:
      return expr.as<slang::ast::CallExpression>().isSystemCall();
    case slang::ast::ExpressionKind::Invalid:
    case slang::ast::ExpressionKind::IntegerLiteral:
    case slang::ast::ExpressionKind::RealLiteral:
    case slang::ast::ExpressionKind::TimeLiteral:
    case slang::ast::ExpressionKind::NullLiteral:
    case slang::ast::ExpressionKind::UnboundedLiteral:
    case slang::ast::ExpressionKind::StringLiteral:
    case slang::ast::ExpressionKind::NamedValue:
    case slang::ast::ExpressionKind::HierarchicalValue:
    case slang::ast::ExpressionKind::ElementSelect:
    case slang::ast::ExpressionKind::MemberAccess:
    case slang::ast::ExpressionKind::DataType:
    case slang::ast::ExpressionKind::TypeReference:
    case slang::ast::ExpressionKind::ArbitrarySymbol:
    case slang::ast::ExpressionKind::LValueReference:
    case slang::ast::ExpressionKind::SimpleAssignmentPattern:
    case slang::ast::ExpressionKind::StructuredAssignmentPattern:
    case slang::ast::ExpressionKind::ReplicatedAssignmentPattern:
    case slang::ast::ExpressionKind::EmptyArgument:
    case slang::ast::ExpressionKind::Dist:
    case slang::ast::ExpressionKind::NewArray:
    case slang::ast::ExpressionKind::NewClass:
    case slang::ast::ExpressionKind::NewCovergroup:
    case slang::ast::ExpressionKind::CopyClass:
    case slang::ast::ExpressionKind::ClockingEvent:
    case slang::ast::ExpressionKind::AssertionInstance:
    case slang::ast::ExpressionKind::TaggedUnion:
      return false;
  }
  throw InternalError("HasNoRangeOfItsOwn: unknown slang ExpressionKind");
}

}  // namespace

auto IsUnbounded(const slang::ast::Expression& expr) -> bool {
  const slang::ast::Expression& written = expr.unwrapImplicitConversions();
  if (written.type->isUnbounded()) return true;
  const auto* access = written.as_if<slang::ast::MemberAccessExpression>();
  if (access == nullptr) return false;
  const auto* parameter = access->member.as_if<slang::ast::ParameterSymbol>();
  return parameter != nullptr && parameter->getValue().isUnbounded();
}

auto IsFixedRangeArray(const slang::ast::Type& type) -> bool {
  const slang::ast::SymbolKind kind = type.getCanonicalType().kind;
  return kind == slang::ast::SymbolKind::PackedArrayType ||
         kind == slang::ast::SymbolKind::FixedSizeUnpackedArrayType;
}

auto IsNumberedFromZero(const slang::ast::Expression& expr) -> bool {
  return HasNoRangeOfItsOwn(expr) && IsFixedRangeArray(*expr.type);
}

}  // namespace lyra::lowering::ast_to_hir
