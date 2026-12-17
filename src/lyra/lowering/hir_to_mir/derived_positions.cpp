#include "lyra/lowering/hir_to_mir/derived_positions.hpp"

#include <array>
#include <cstdint>
#include <map>
#include <optional>
#include <utility>
#include <variant>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/base/translation.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/derived_part.hpp"
#include "lyra/hir/derived_position_id.hpp"
#include "lyra/hir/part_numbering.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/condition.hpp"
#include "lyra/lowering/hir_to_mir/select_position.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/value_operations.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/value_operation.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// A part's numbers as a constructor computes them. A number that differs
// between the objects is a signed 128-bit machine integer, which holds every
// sum, difference and product of the numbering exactly: an index is taken only
// where it fits an `int64_t`, and the most a select multiplies one by is the
// width of an element, which the standard lets a tool bound (LRM 6.9.1) and
// the front end bounds below 2^24 bits, so no number of a numbering of a few
// selects comes near 2^127. Beside it is whether an index naming a part leads
// to it, a machine boolean, none where every object's does.
class ConstructionArithmetic {
 public:
  struct PerObjectNumber {
    mir::ExprId value;
    std::optional<mir::ExprId> known;

    auto operator==(const PerObjectNumber&) const -> bool = default;
  };
  using Number = std::variant<std::optional<std::int64_t>, PerObjectNumber>;
  using Truth = std::variant<bool, mir::ExprId>;

  // An arithmetic over the indices an object reads, each lowered once in
  // `indices`.
  ConstructionArithmetic(
      const mir::CompilationUnit& unit, const WalkFrame& frame,
      const base::Translation<hir::PerObjectIndexId, mir::ExprId>& indices)
      : unit_(&unit),
        frame_(&frame),
        int128_(unit.types.Intern(
            mir::Type{mir::MachineIntType{
                .width = mir::MachineIntWidth::k128,
                .signedness = mir::Signedness::kSigned}})),
        indices_(indices.size()) {
    for (const mir::ExprId lowered : indices) {
      indices_.Append(IndexNumberOf(lowered));
    }
  }

  [[nodiscard]] static auto Constant(std::int64_t value) -> Number {
    return std::optional<std::int64_t>{value};
  }
  [[nodiscard]] auto IndexOf(const hir::SelectIndex& index) const -> Number {
    return std::visit(
        Overloaded{
            [](const std::optional<std::int64_t>& fixed) -> Number {
              return fixed;
            },
            [&](const hir::PerObjectIndexId& id) -> Number {
              return indices_.Get(id);
            }},
        index);
  }
  [[nodiscard]] auto Subtract(const Number& lhs, const Number& rhs) const
      -> Number {
    return BinaryOp(hir::PositionBinaryOp::kSubtract, lhs, rhs);
  }
  [[nodiscard]] auto Multiply(const Number& lhs, const Number& rhs) const
      -> Number {
    return BinaryOp(hir::PositionBinaryOp::kMultiply, lhs, rhs);
  }
  [[nodiscard]] auto Add(const Number& lhs, const Number& rhs) const -> Number {
    return BinaryOp(hir::PositionBinaryOp::kAdd, lhs, rhs);
  }
  [[nodiscard]] auto Less(const Number& lhs, const Number& rhs) const -> Truth {
    return Comparison(hir::PositionPredicate::kLess, lhs, rhs);
  }
  [[nodiscard]] auto AtLeast(const Number& lhs, const Number& rhs) const
      -> Truth {
    return Comparison(hir::PositionPredicate::kAtLeast, lhs, rhs);
  }
  [[nodiscard]] auto Equal(const Number& lhs, const Number& rhs) const
      -> Truth {
    return Comparison(hir::PositionPredicate::kEqual, lhs, rhs);
  }
  [[nodiscard]] static auto IsKnown(const Number& number) -> Truth {
    if (const std::optional<bool> folded = hir::FoldIsKnown(number)) {
      return *folded;
    }
    const std::optional<mir::ExprId>& known =
        std::get<PerObjectNumber>(number).known;
    if (known.has_value()) {
      return *known;
    }
    return true;
  }
  [[nodiscard]] auto And(const Truth& lhs, const Truth& rhs) const -> Truth {
    if (const std::optional<Truth> folded = hir::FoldAnd(lhs, rhs)) {
      return *folded;
    }
    return BuildAnd(std::get<mir::ExprId>(lhs), std::get<mir::ExprId>(rhs));
  }
  [[nodiscard]] auto Select(
      const Truth& holds, const Number& then_value,
      const Number& else_value) const -> Number {
    if (const std::optional<Number> folded =
            hir::FoldSelect(holds, then_value, else_value)) {
      return *folded;
    }
    const mir::ExprId condition = std::get<mir::ExprId>(holds);
    const PerObjectNumber then_number = AsPerObject(then_value);
    const PerObjectNumber else_number = AsPerObject(else_value);
    std::optional<mir::ExprId> known;
    if (then_number.known.has_value() || else_number.known.has_value()) {
      known = BuildSelect(
          condition, KnownOf(then_number), KnownOf(else_number),
          unit_->builtins.machine_bool);
    }
    return PerObjectNumber{
        .value = BuildSelect(
            condition, then_number.value, else_number.value, int128_),
        .known = known};
  }

  // `number` as the `int64_t` a field holds. A number the numbering keeps is
  // one an index naming a part leads to, which lies within what the part's
  // value holds.
  [[nodiscard]] auto AsInt64(const Number& number) const -> mir::ExprId {
    mir::Builder block = frame_->Builder();
    return std::visit(
        Overloaded{
            [&](const std::optional<std::int64_t>& fixed) -> mir::ExprId {
              if (!fixed.has_value()) {
                throw InternalError(
                    "ConstructionArithmetic::AsInt64: a part's number is kept "
                    "only where an index naming a part leads to it -- please "
                    "report this as a bug");
              }
              return mir::BuildMachineIntLiteral(*unit_, block, *fixed);
            },
            [&](const PerObjectNumber& per_object) -> mir::ExprId {
              return block.Add(
                  mir::Expr{
                      .data = mir::CastExpr{.operand = per_object.value},
                      .type = unit_->builtins.machine_int64});
            }},
        number);
  }

 private:
  // The index an object reads, its value `lowered`: a value of a type no bit
  // of which is x or z and that an `int64_t` holds is that number; any other
  // names a part only where it has no such bit and an `int64_t` holds it (LRM
  // 7.4.5, 11.5.1).
  [[nodiscard]] auto IndexNumberOf(mir::ExprId lowered) const
      -> PerObjectNumber {
    mir::Builder block = frame_->Builder();
    const mir::Type& type = unit_->types.Get(block.Get(lowered).type);
    if (type.IsIntegral()) {
      const mir::IntegralType& integral = type.Integral();
      const std::uint64_t fits =
          integral.signedness == mir::Signedness::kSigned ? 64 : 63;
      if (!mir::IsFourState(integral.state_kind) &&
          integral.bit_width <= fits) {
        return PerObjectNumber{
            .value = EvaluatedOnce(
                *frame_, ToInt128(BuildToInt64Call(*unit_, block, lowered))),
            .known = std::nullopt};
      }
    }
    const mir::ExprId position =
        EvaluatedOnce(*frame_, BuildOrdinalPosition(*unit_, block, lowered));
    return PerObjectNumber{
        .value = EvaluatedOnce(
            *frame_, ToInt128(BuildToInt64Call(*unit_, block, position))),
        .known = EvaluatedOnce(
            *frame_, BuildConditionNot(
                         *unit_, block,
                         BuildValueOperation(
                             *unit_, block, support::UnknownItem::kHasUnknown,
                             position, {}, unit_->builtins.machine_bool)))};
  }

  [[nodiscard]] auto BinaryOp(
      hir::PositionBinaryOp op, const Number& lhs, const Number& rhs) const
      -> Number {
    if (const std::optional<Number> folded = hir::FoldBinaryOp(op, lhs, rhs)) {
      return *folded;
    }
    const PerObjectNumber lhs_number = AsPerObject(lhs);
    const PerObjectNumber rhs_number = AsPerObject(rhs);
    const mir::BinaryOp binary = [&] {
      switch (op) {
        case hir::PositionBinaryOp::kSubtract:
          return mir::BinaryOp::kSub;
        case hir::PositionBinaryOp::kMultiply:
          return mir::BinaryOp::kMul;
        case hir::PositionBinaryOp::kAdd:
          return mir::BinaryOp::kAdd;
      }
      std::unreachable();
    }();
    mir::Builder block = frame_->Builder();
    return PerObjectNumber{
        .value = EvaluatedOnce(
            *frame_, block.Add(
                         mir::MakeBinary(
                             *unit_, block.Body(), binary, lhs_number.value,
                             rhs_number.value, int128_))),
        .known = BothKnown(lhs_number.known, rhs_number.known)};
  }

  [[nodiscard]] auto Comparison(
      hir::PositionPredicate op, const Number& lhs, const Number& rhs) const
      -> Truth {
    if (const std::optional<bool> folded = hir::FoldComparison(op, lhs, rhs)) {
      return *folded;
    }
    const PerObjectNumber lhs_number = AsPerObject(lhs);
    const PerObjectNumber rhs_number = AsPerObject(rhs);
    const mir::BinaryOp binary = [&] {
      switch (op) {
        case hir::PositionPredicate::kLess:
          return mir::BinaryOp::kLessThan;
        case hir::PositionPredicate::kAtLeast:
          return mir::BinaryOp::kGreaterEqual;
        case hir::PositionPredicate::kEqual:
          return mir::BinaryOp::kEquality;
      }
      std::unreachable();
    }();
    mir::Builder block = frame_->Builder();
    const mir::ExprId compared = EvaluatedOnce(
        *frame_, block.Add(
                     mir::MakeBinary(
                         *unit_, block.Body(), binary, lhs_number.value,
                         rhs_number.value, unit_->builtins.machine_bool)));
    const std::optional<mir::ExprId> known =
        BothKnown(lhs_number.known, rhs_number.known);
    return known.has_value() ? BuildAnd(*known, compared) : compared;
  }

  // `number` as a number that differs between the objects: one naming no part
  // is one no index naming a part leads to.
  [[nodiscard]] auto AsPerObject(const Number& number) const
      -> PerObjectNumber {
    return std::visit(
        Overloaded{
            [&](const std::optional<std::int64_t>& fixed) -> PerObjectNumber {
              mir::Builder block = frame_->Builder();
              if (!fixed.has_value()) {
                return PerObjectNumber{
                    .value = Int128Literal(0),
                    .known = BuildMachineBool(*unit_, block, false)};
              }
              return PerObjectNumber{
                  .value = Int128Literal(*fixed), .known = std::nullopt};
            },
            [](const PerObjectNumber& per_object) { return per_object; }},
        number);
  }

  [[nodiscard]] auto KnownOf(const PerObjectNumber& number) const
      -> mir::ExprId {
    return number.known.has_value()
               ? *number.known
               : BuildMachineBool(*unit_, frame_->Builder(), true);
  }

  [[nodiscard]] auto BothKnown(
      const std::optional<mir::ExprId>& lhs,
      const std::optional<mir::ExprId>& rhs) const
      -> std::optional<mir::ExprId> {
    if (!lhs.has_value()) return rhs;
    if (!rhs.has_value() || *lhs == *rhs) return lhs;
    return BuildAnd(*lhs, *rhs);
  }

  [[nodiscard]] auto BuildAnd(mir::ExprId lhs, mir::ExprId rhs) const
      -> mir::ExprId {
    const std::array conditions{lhs, rhs};
    return EvaluatedOnce(
        *frame_, AllHold(*unit_, frame_->Builder(), conditions));
  }

  [[nodiscard]] auto BuildSelect(
      mir::ExprId condition, mir::ExprId then_value, mir::ExprId else_value,
      mir::TypeId type) const -> mir::ExprId {
    return EvaluatedOnce(
        *frame_, frame_->Builder().Add(
                     mir::Expr{
                         .data =
                             mir::ConditionalExpr{
                                 .condition = condition,
                                 .then_value = then_value,
                                 .else_value = else_value},
                         .type = type}));
  }

  [[nodiscard]] auto Int128Literal(std::int64_t value) const -> mir::ExprId {
    return frame_->Builder().Add(
        mir::Expr{
            .data = mir::MachineIntLiteral{.value = value}, .type = int128_});
  }

  [[nodiscard]] auto ToInt128(mir::ExprId number) const -> mir::ExprId {
    return frame_->Builder().Add(
        mir::Expr{.data = mir::CastExpr{.operand = number}, .type = int128_});
  }

  const mir::CompilationUnit* unit_;
  const WalkFrame* frame_;
  mir::TypeId int128_;
  base::Translation<hir::PerObjectIndexId, PerObjectNumber> indices_;
};

using Number = ConstructionArithmetic::Number;

}  // namespace

auto BuildDerivedPositions(
    const mir::CompilationUnit& unit, const WalkFrame& frame,
    const hir::CompilationUnit& hir_unit, const hir::StructuralScope& scope,
    const base::Translation<hir::PerObjectIndexId, mir::ExprId>& indices)
    -> base::Translation<hir::DerivedPositionId, mir::ExprId> {
  const ConstructionArithmetic arithmetic(unit, frame, indices);
  std::map<hir::DerivedPartId, hir::ComputedPartPositions<Number>> computed;
  const auto positions_of =
      [&](hir::DerivedPartId id) -> const hir::ComputedPartPositions<Number>& {
    auto at = computed.find(id);
    if (at == computed.end()) {
      const hir::DerivedPart& part = scope.derived_parts.Get(id);
      at = computed
               .emplace(
                   id, hir::ComputePartPositions(
                           hir_unit, arithmetic, part.root, part.selects))
               .first;
    }
    return at->second;
  };
  base::Translation<hir::DerivedPositionId, mir::ExprId> held(
      scope.derived_positions.size());
  for (const hir::DerivedPositionId id : scope.derived_positions.Ids()) {
    const hir::DerivedPosition& position = scope.derived_positions.Get(id);
    const hir::ComputedPartPositions<Number>& positions =
        positions_of(position.part);
    const Number number = std::visit(
        Overloaded{
            [&](const hir::StepNumber& step) {
              return positions.steps.at(step.step);
            },
            [&](const hir::FirstNumber&) { return positions.first; },
            [&](const hir::CountNumber&) { return positions.count; },
            [&](const hir::EdgeCountNumber&) {
              return hir::EdgeCountOf(arithmetic, positions);
            }},
        position.number);
    held.Append(arithmetic.AsInt64(number));
  }
  return held;
}

}  // namespace lyra::lowering::hir_to_mir
