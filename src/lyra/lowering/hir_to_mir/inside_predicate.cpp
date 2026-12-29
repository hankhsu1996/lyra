#include "lyra/lowering/hir_to_mir/inside_predicate.hpp"

#include <array>
#include <expected>
#include <initializer_list>
#include <optional>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/constraint/constraint_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/entry_walk.hpp"
#include "lyra/lowering/hir_to_mir/expression/evaluation_domain.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/operators.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/value_range.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_builders.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/value_parts.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/library_decl.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// Whether `left` matches the single value `value`, both evaluated where
// `domain` stands (LRM 11.4.13): by wildcard equality where the comparison is
// of integral values, so an x or z bit of `value` is a do-not-care and one of
// `left` is not, and by equality where it is not. The front end brings the
// left operand and every member that is no array to the type the comparison is
// made at; an element of an array is reached only as it is evaluated, so it is
// brought there here.
template <typename Domain>
auto MatchesSingleValue(
    const mir::CompilationUnit& unit, const Domain& domain,
    typename Domain::Operand left, typename Domain::Operand value)
    -> diag::Result<typename Domain::Operand> {
  const mir::TypeId compared_at = domain.TypeOf(left);
  const mir::Type& type = unit.types.Get(compared_at);
  const bool integral = type.IsIntegral();
  if (integral || type.Is<mir::RealType>() ||
      type.IsDeclaredBy(support::LibraryDecl::kString)) {
    auto converted = domain.AtType(value, compared_at);
    if (!converted) return std::unexpected(std::move(converted.error()));
    value = *converted;
  }
  auto matched = domain.Binary(
      integral ? hir::BinaryOp::kWildcardEquality : hir::BinaryOp::kEquality,
      left, value,
      mir::OneBitAnswerType(
          unit, std::array{compared_at, domain.TypeOf(value)}));
  if (!matched) return std::unexpected(std::move(matched.error()));
  return domain.Add(*std::move(matched));
}

// Whether `left` matches any single value `value` holds, both already in the
// frame's block, `value` being of the static type `value_type`. An unpacked
// array holds the single values its elements hold (LRM 11.4.13), so the answer
// over them is the OR of this same question asked of each element in turn: one
// bit, unknown where no element matched and some comparison was unknown, and 0
// for an array holding nothing.
auto BuildMatchAnywhereIn(
    UnitLowerer& unit_lowerer, const WalkFrame& frame, mir::ExprId left,
    mir::ExprId value, hir::TypeId value_type) -> diag::Result<mir::ExprId> {
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();
  const mir::TypeId held = block.Get(value).type;
  if (!unit.types.Get(held).ContainerElementType().has_value()) {
    return MatchesSingleValue(unit, ConcreteDomain(unit, frame), left, value);
  }

  const mir::TypeId left_type = block.Get(left).type;
  const mir::LocalId compared = DeclareLocal(frame, left);
  const WalkedArray array = WalkedArrayOf(
      unit_lowerer.Unit(), frame, value,
      DeclaredRangeOf(unit_lowerer, value_type));
  const std::optional<hir::TypeId> element_type =
      unit_lowerer.Hir().types.Get(value_type).ContainerElementType();
  if (!element_type.has_value()) {
    throw InternalError(
        "BuildMatchAnywhereIn: an array's static type holds no element type");
  }
  const mir::TypeId bit =
      mir::PackedVectorOf(unit.types, 1, mir::IntegralStateKind::kFourState);
  BlockBuilder steps(frame);
  mir::Builder body = steps.Body();
  const mir::LocalId any = DeclareLocal(
      steps.Frame(),
      ConvertToType(unit, body, mir::BuildBit1Literal(unit, body, false), bit));
  auto walked = BuildEntryLoopStmt(
      unit_lowerer.Unit(), steps.Frame(), array, std::nullopt,
      [&](const WalkFrame& at,
          const VisitedEntry& entry) -> diag::Result<void> {
        mir::Builder b = at.Builder();
        auto matched = BuildMatchAnywhereIn(
            unit_lowerer, at, b.ReadLocal(compared, left_type), entry.element,
            *element_type);
        if (!matched) return std::unexpected(std::move(matched.error()));
        const mir::ExprId lhs = b.ReadLocal(any, bit);
        const mir::ExprId rhs = ConvertToType(unit, b, *matched, bit);
        AssignLocal(
            unit, b, any,
            b.Add(BuildMirBinaryExpr(
                unit, b, hir::BinaryOp::kBitwiseOr, lhs, rhs, bit)));
        return {};
      });
  if (!walked) return std::unexpected(std::move(walked.error()));
  body.AppendStmt(*std::move(walked));
  return block.Add(steps.Build(body.ReadLocal(any, bit)));
}

// A body a program runs evaluates a range's bounds as values, and reaches an
// array's elements one by one as it runs.
template <ExprLowerer Lowerer>
auto ValueRangeBoundsOf(Lowerer& lowerer, WalkFrame frame, hir::ExprId range)
    -> diag::Result<ValueRangeBounds<mir::ExprId>> {
  return ValueRangeBoundsOf(
      lowerer, std::move(frame),
      std::get<hir::ValueRangeExpr>(lowerer.HirExprs().Get(range).data));
}

template <ExprLowerer Lowerer>
auto AnyElementMatches(
    Lowerer& lowerer, WalkFrame frame, mir::ExprId left, hir::ExprId array)
    -> diag::Result<mir::ExprId> {
  auto value = LowerAndAddOperand(lowerer, frame, array);
  if (!value) return std::unexpected(std::move(value.error()));
  return BuildMatchAnywhereIn(
      lowerer.Owner(), frame, left, *value, lowerer.HirExprs().Get(array).type);
}

}  // namespace

template <ValueLowerer Lowerer>
auto SetMemberTest(
    Lowerer& lowerer, WalkFrame frame, OperandOf<Lowerer> left,
    hir::ExprId member, mir::TypeId result_type)
    -> diag::Result<OperandOf<Lowerer>> {
  using Operand = OperandOf<Lowerer>;
  const auto domain = lowerer.DomainAt(frame);
  const mir::CompilationUnit& unit = lowerer.Owner().Unit();
  const hir::Expr& written = lowerer.HirExprs().Get(member);

  if (!std::holds_alternative<hir::ValueRangeExpr>(written.data)) {
    auto matched = [&]() -> diag::Result<Operand> {
      if (lowerer.Owner()
              .Hir()
              .types.Get(written.type)
              .ContainerElementType()
              .has_value()) {
        return AnyElementMatches(lowerer, frame, left, member);
      }
      auto value = LowerAndAddOperand(lowerer, frame, member);
      if (!value) return std::unexpected(std::move(value.error()));
      return MatchesSingleValue(unit, domain, left, *value);
    }();
    if (!matched) return std::unexpected(std::move(matched.error()));
    return domain.AtType(*matched, result_type);
  }

  // A range holds what lies between its bounds, each included, and a side
  // without one excludes nothing (LRM 11.4.13).
  auto bounds = ValueRangeBoundsOf(lowerer, frame, member);
  if (!bounds) return std::unexpected(std::move(bounds.error()));
  std::vector<mir::TypeId> compared{domain.TypeOf(left)};
  for (const std::optional<Operand>& limit : {bounds->lo, bounds->hi}) {
    if (limit.has_value()) compared.push_back(domain.TypeOf(*limit));
  }
  const mir::TypeId type = mir::OneBitAnswerType(unit, compared);
  std::vector<Operand> tests;
  for (const auto& [relation, limit] :
       {std::pair{hir::BinaryOp::kGreaterEqual, bounds->lo},
        std::pair{hir::BinaryOp::kLessEqual, bounds->hi}}) {
    if (!limit.has_value()) continue;
    auto test = domain.Binary(relation, left, *limit, type);
    if (!test) return std::unexpected(std::move(test.error()));
    tests.push_back(domain.Add(*std::move(test)));
  }
  return domain.AtType(domain.AllOf(tests, type), result_type);
}

template auto SetMemberTest(
    ProcessLowerer&, WalkFrame, mir::ExprId, hir::ExprId, mir::TypeId)
    -> diag::Result<mir::ExprId>;
template auto SetMemberTest(
    const StructuralScopeLowerer&, WalkFrame, mir::ExprId, hir::ExprId,
    mir::TypeId) -> diag::Result<mir::ExprId>;
template auto SetMemberTest(
    const ConstraintLowerer&, WalkFrame, SymbolicValue, hir::ExprId,
    mir::TypeId) -> diag::Result<SymbolicValue>;

}  // namespace lyra::lowering::hir_to_mir
