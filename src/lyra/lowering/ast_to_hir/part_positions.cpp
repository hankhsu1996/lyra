#include "lyra/lowering/ast_to_hir/part_positions.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <functional>
#include <limits>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include <slang/ast/EvalContext.h>
#include <slang/ast/Expression.h>
#include <slang/ast/Scope.h>
#include <slang/ast/expressions/MiscExpressions.h>
#include <slang/ast/expressions/SelectExpressions.h>
#include <slang/ast/types/Type.h>
#include <slang/numeric/ConstantValue.h>

#include "lyra/base/arena.hpp"
#include "lyra/base/component_index.hpp"
#include "lyra/base/hash.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/conversion.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_builders.hpp"
#include "lyra/hir/integral_constant.hpp"
#include "lyra/hir/packed_layout.hpp"
#include "lyra/hir/pattern.hpp"
#include "lyra/hir/position_map.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/published_target.hpp"
#include "lyra/hir/range_bounds.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/ast_to_hir/expression/slang_atoms.hpp"
#include "lyra/lowering/ast_to_hir/structural_scope_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/event_edge.hpp"
#include "lyra/support/part_step.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// How wide a number of a part each object derives is computed: twice a
// position's, so that no difference, product or sum the numbering takes of an
// index of 64 bits, an origin, a step and a shift leaves it, and every
// position it names is the one the arithmetic of integers names.
constexpr std::uint32_t kDerivedWidth = 128;

// A number of a part the objects built from one text each compute as they are
// constructed: an expression of the scope, signed and of four states, x where
// an index it is read from has an unknown bit or lies past what 64 bits hold.
struct PerObject {
  hir::ExprId expr;

  auto operator==(const PerObject&) const -> bool = default;
};

// A number a select names a part by: one every object of the text names
// alike, none where an index it is read from has an unknown bit or it lies
// past what 64 bits hold (LRM 11.5.1); or one each object computes.
using Number = std::variant<std::optional<std::int64_t>, PerObject>;

// Whether something holds of a part, the same for every object or a `bit`
// each object computes: 1 where it holds, 0 where it does not or a number it
// is asked of is x.
struct PerObjectTruth {
  hir::ExprId expr;

  auto operator==(const PerObjectTruth&) const -> bool = default;
};

using Truth = std::variant<bool, PerObjectTruth>;

auto Known(std::int64_t value) -> Number {
  return std::optional<std::int64_t>{value};
}

// The arithmetic a part's numbers are computed in where the code naming it is
// lowered: on the numbers themselves where every object names them alike,
// and otherwise into expressions of the scope the code belongs to, which each
// object evaluates as it is constructed. Equal expressions are built once.
class PositionArithmetic {
 public:
  // The arithmetic of code no constructed scope holds, whose numbers are
  // those of the one elaboration it is lowered for.
  explicit PositionArithmetic(const hir::CompilationUnit& unit)
      : unit_(&unit),
        wide_(SignedType(unit, kDerivedWidth, unit.builtins.scalar_logic)),
        position_(SignedType(unit, 64, unit.builtins.scalar_bit)) {
  }

  // The arithmetic of code the scope `holder` builds holds.
  PositionArithmetic(
      const hir::CompilationUnit& unit, const ScopeUnderConstruction& holder)
      : unit_(&unit),
        holder_(holder),
        wide_(SignedType(unit, kDerivedWidth, unit.builtins.scalar_logic)),
        position_(SignedType(unit, 64, unit.builtins.scalar_bit)) {
  }

  // Whether a number may differ between the objects built from the code.
  [[nodiscard]] auto DerivesPerObject() const -> bool {
    return holder_.has_value();
  }

  [[nodiscard]] static auto Constant(std::int64_t value) -> Number {
    return Known(value);
  }

  // A difference, product or sum where one side leaves the other as it is --
  // an unknown one included -- is that other side, and builds nothing.
  [[nodiscard]] auto Subtract(const Number& lhs, const Number& rhs) const
      -> Number {
    if (rhs == Known(0)) return lhs;
    return Arithmetic(
        lhs, rhs, hir::BinaryOp::kSub,
        [](std::int64_t a, std::int64_t b, std::int64_t* out) {
          return __builtin_sub_overflow(a, b, out);
        });
  }

  [[nodiscard]] auto Multiply(const Number& lhs, const Number& rhs) const
      -> Number {
    if (lhs == Known(1)) return rhs;
    if (rhs == Known(1)) return lhs;
    return Arithmetic(
        lhs, rhs, hir::BinaryOp::kMul,
        [](std::int64_t a, std::int64_t b, std::int64_t* out) {
          return __builtin_mul_overflow(a, b, out);
        });
  }

  [[nodiscard]] auto Add(const Number& lhs, const Number& rhs) const -> Number {
    if (lhs == Known(0)) return rhs;
    if (rhs == Known(0)) return lhs;
    return Arithmetic(
        lhs, rhs, hir::BinaryOp::kAdd,
        [](std::int64_t a, std::int64_t b, std::int64_t* out) {
          return __builtin_add_overflow(a, b, out);
        });
  }

  // The greater or the lesser of two numbers each known: where either is
  // unknown the comparison does not hold and the answer means nothing, so a
  // caller asks whether both are known before it takes one.
  [[nodiscard]] auto Max(const Number& lhs, const Number& rhs) const -> Number {
    return Select(AtLeast(lhs, rhs), lhs, rhs);
  }

  [[nodiscard]] auto Min(const Number& lhs, const Number& rhs) const -> Number {
    return Select(Less(lhs, rhs), lhs, rhs);
  }

  [[nodiscard]] auto Less(const Number& lhs, const Number& rhs) const -> Truth {
    return Comparison(lhs, rhs, hir::BinaryOp::kLessThan, std::less<>{});
  }

  [[nodiscard]] auto AtLeast(const Number& lhs, const Number& rhs) const
      -> Truth {
    return Comparison(
        lhs, rhs, hir::BinaryOp::kGreaterEqual, std::greater_equal<>{});
  }

  [[nodiscard]] auto Equal(const Number& lhs, const Number& rhs) const
      -> Truth {
    return Comparison(lhs, rhs, hir::BinaryOp::kEquality, std::equal_to<>{});
  }

  // Whether `number` is one at all: an equality is unknown exactly where an
  // operand is (LRM 11.4.5).
  [[nodiscard]] auto IsKnown(const Number& number) const -> Truth {
    return Equal(number, number);
  }

  [[nodiscard]] auto And(const Truth& lhs, const Truth& rhs) const -> Truth {
    const auto* lhs_fixed = std::get_if<bool>(&lhs);
    const auto* rhs_fixed = std::get_if<bool>(&rhs);
    if (lhs_fixed != nullptr) return *lhs_fixed ? rhs : Truth{false};
    if (rhs_fixed != nullptr) return *rhs_fixed ? lhs : Truth{false};
    if (lhs == rhs) return lhs;
    return PerObjectTruth{Binary(
        hir::BinaryOp::kBitwiseAnd, std::get<PerObjectTruth>(lhs).expr,
        std::get<PerObjectTruth>(rhs).expr, Unit().builtins.scalar_bit)};
  }

  // `then_value` where `holds`, and `else_value` otherwise.
  [[nodiscard]] auto Select(
      const Truth& holds, const Number& then_value,
      const Number& else_value) const -> Number {
    if (const auto* fixed = std::get_if<bool>(&holds)) {
      return *fixed ? then_value : else_value;
    }
    if (then_value == else_value) return then_value;
    const hir::ExprId condition = std::get<PerObjectTruth>(holds).expr;
    const hir::ExprId then_expr = AsExpr(then_value);
    const hir::ExprId else_expr = AsExpr(else_value);
    std::size_t seed = 3;
    base::HashCombine(seed, condition.value);
    base::HashCombine(seed, then_expr.value);
    base::HashCombine(seed, else_expr.value);
    return PerObject{Intern(
        hir::Expr{
            .type = wide_,
            .data =
                hir::ConditionalExpr{
                    .conditions = {hir::ConditionClause{
                        .expr = condition, .pattern = std::nullopt}},
                    .then_value = then_expr,
                    .else_value = else_expr},
            .span = source::SpanId{}},
        seed)};
  }

  // The index each object reads where `frame` stands, its selector
  // `selector`.
  [[nodiscard]] auto IndexRead(
      const slang::ast::Expression& selector, const WalkFrame& frame) const
      -> diag::Result<Number> {
    DerivedNumbers& derived = holder_->lowerer->Derived();
    for (const DerivedNumbers::IndexRead& read : derived.indices) {
      if (read.selector->isEquivalentTo(selector)) {
        return PerObject{read.index};
      }
    }
    // The selector is lowered where the scope keeps its expressions, as the
    // code reading it would read it.
    WalkFrame in_scope = frame;
    in_scope.current_exprs = &holder_->scope->exprs;
    auto lowered = holder_->lowerer->LowerExpr(selector, in_scope);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    const hir::ExprId read = holder_->scope->exprs.Add(*std::move(lowered));
    const hir::ExprId index = HeldIndex(
        read, selector.type->getBitWidth(), selector.type->isSigned());
    derived.indices.push_back(
        DerivedNumbers::IndexRead{.selector = &selector, .index = index});
    return PerObject{index};
  }

  // `number` as a part's positions hold it: itself, or the position the scope
  // derives for it.
  [[nodiscard]] auto Settled(const Number& number) const
      -> hir::SettledPosition {
    return std::visit(
        Overloaded{
            [](const std::optional<std::int64_t>& known)
                -> hir::SettledPosition {
              if (!known.has_value()) {
                throw InternalError(
                    "PositionArithmetic::Settled: a part's number is taken "
                    "only where the part is named, and names a position "
                    "there -- please report this as a bug");
              }
              return *known;
            },
            [&](const PerObject& per_object) -> hir::SettledPosition {
              const hir::ExprId position =
                  Conversion(per_object.expr, position_);
              DerivedNumbers& derived = holder_->lowerer->Derived();
              if (const auto it = derived.derived.find(position);
                  it != derived.derived.end()) {
                return it->second;
              }
              const hir::DerivedPositionId id =
                  holder_->scope->derived_positions.Add(position);
              derived.derived.emplace(position, id);
              return id;
            }},
        number);
  }

 private:
  // A signed vector of `width` elements of the scalar type `element`, `logic`
  // or `bit`.
  static auto SignedType(
      const hir::CompilationUnit& unit, std::uint32_t width,
      hir::TypeId element) -> hir::TypeId {
    return unit.types.Intern(
        hir::Type{hir::PackedArrayType{
            .dim =
                hir::PackedRange{
                    .left = static_cast<std::int64_t>(width) - 1, .right = 0},
            .element_type = element,
            .signedness = hir::Signedness::kSigned}});
  }

  [[nodiscard]] auto Unit() const -> const hir::CompilationUnit& {
    return *unit_;
  }

  template <typename Fold>
  [[nodiscard]] auto Arithmetic(
      const Number& lhs, const Number& rhs, hir::BinaryOp op,
      const Fold& fold) const -> Number {
    const auto* lhs_known = std::get_if<std::optional<std::int64_t>>(&lhs);
    const auto* rhs_known = std::get_if<std::optional<std::int64_t>>(&rhs);
    if ((lhs_known != nullptr && !lhs_known->has_value()) ||
        (rhs_known != nullptr && !rhs_known->has_value())) {
      return std::optional<std::int64_t>{};
    }
    if (lhs_known != nullptr && rhs_known != nullptr) {
      std::int64_t out = 0;
      if (fold(**lhs_known, **rhs_known, &out)) {
        return std::optional<std::int64_t>{};
      }
      return Known(out);
    }
    return PerObject{Binary(op, AsExpr(lhs), AsExpr(rhs), wide_)};
  }

  template <typename Fold>
  [[nodiscard]] auto Comparison(
      const Number& lhs, const Number& rhs, hir::BinaryOp op,
      const Fold& fold) const -> Truth {
    const auto* lhs_known = std::get_if<std::optional<std::int64_t>>(&lhs);
    const auto* rhs_known = std::get_if<std::optional<std::int64_t>>(&rhs);
    if ((lhs_known != nullptr && !lhs_known->has_value()) ||
        (rhs_known != nullptr && !rhs_known->has_value())) {
      return false;
    }
    if (lhs_known != nullptr && rhs_known != nullptr) {
      return static_cast<bool>(fold(**lhs_known, **rhs_known));
    }
    return PerObjectTruth{Condition(
        Binary(op, AsExpr(lhs), AsExpr(rhs), Unit().builtins.scalar_logic))};
  }

  // `number` as an expression of the scope.
  [[nodiscard]] auto AsExpr(const Number& number) const -> hir::ExprId {
    return std::visit(
        Overloaded{
            [&](const std::optional<std::int64_t>& known) {
              return known.has_value() ? Literal(*known, wide_, kDerivedWidth)
                                       : Unknown(wide_, kDerivedWidth);
            },
            [](const PerObject& per_object) { return per_object.expr; }},
        number);
  }

  // The index `read` reads, of `width` bits, held as a number: x where it lies
  // past what 64 bits hold, as a select there names no part.
  [[nodiscard]] auto HeldIndex(
      hir::ExprId read, std::uint32_t width, bool is_signed) const
      -> hir::ExprId {
    const std::uint32_t held_width = std::max(kDerivedWidth, width + 1);
    const hir::TypeId held =
        SignedType(Unit(), held_width, Unit().builtins.scalar_logic);
    hir::ExprId value = Conversion(read, held);
    if (width > (is_signed ? 64U : 63U)) {
      const hir::ExprId in_range = Binary(
          hir::BinaryOp::kBitwiseAnd,
          Condition(Binary(
              hir::BinaryOp::kGreaterEqual, value,
              Literal(
                  std::numeric_limits<std::int64_t>::min(), held, held_width),
              Unit().builtins.scalar_logic)),
          Condition(Binary(
              hir::BinaryOp::kLessEqual, value,
              Literal(
                  std::numeric_limits<std::int64_t>::max(), held, held_width),
              Unit().builtins.scalar_logic)),
          Unit().builtins.scalar_bit);
      std::size_t seed = 3;
      base::HashCombine(seed, in_range.value);
      base::HashCombine(seed, value.value);
      value = Intern(
          hir::Expr{
              .type = held,
              .data =
                  hir::ConditionalExpr{
                      .conditions = {hir::ConditionClause{
                          .expr = in_range, .pattern = std::nullopt}},
                      .then_value = value,
                      .else_value = Unknown(held, held_width)},
              .span = source::SpanId{}},
          seed);
    }
    return Conversion(value, wide_);
  }

  [[nodiscard]] auto Binary(
      hir::BinaryOp op, hir::ExprId lhs, hir::ExprId rhs,
      hir::TypeId type) const -> hir::ExprId {
    std::size_t seed = 1;
    base::HashCombine(seed, static_cast<std::size_t>(op));
    base::HashCombine(seed, lhs.value);
    base::HashCombine(seed, rhs.value);
    base::HashCombine(seed, type.value);
    return Intern(
        hir::Expr{
            .type = type,
            .data = hir::BinaryExpr{.op = op, .lhs = lhs, .rhs = rhs},
            .span = source::SpanId{}},
        seed);
  }

  // `operand` read as a condition: a `bit`.
  [[nodiscard]] auto Condition(hir::ExprId operand) const -> hir::ExprId {
    std::size_t seed = 2;
    base::HashCombine(seed, operand.value);
    return Intern(
        hir::Expr{
            .type = Unit().builtins.scalar_bit,
            .data =
                hir::ConversionExpr{
                    .kind = hir::ConversionKind::kCondition,
                    .operand = operand},
            .span = source::SpanId{}},
        seed);
  }

  [[nodiscard]] auto Conversion(hir::ExprId operand, hir::TypeId type) const
      -> hir::ExprId {
    if (holder_->scope->exprs.Get(operand).type == type) return operand;
    std::size_t seed = 4;
    base::HashCombine(seed, operand.value);
    base::HashCombine(seed, type.value);
    return Intern(
        hir::MakeImplicitConversionExpr(operand, type, source::SpanId{}), seed);
  }

  // `value` as a literal of `type`, `width` bits wide.
  [[nodiscard]] auto Literal(
      std::int64_t value, hir::TypeId type, std::uint32_t width) const
      -> hir::ExprId {
    const std::uint64_t extension = value < 0 ? ~std::uint64_t{0} : 0;
    std::vector<std::uint64_t> words(WordsOf(width), extension);
    words.front() = static_cast<std::uint64_t>(value);
    return LiteralOf(std::move(words), false, type, width);
  }

  // A value of `type`, `width` bits wide, whose every bit is x.
  [[nodiscard]] auto Unknown(hir::TypeId type, std::uint32_t width) const
      -> hir::ExprId {
    return LiteralOf(
        std::vector<std::uint64_t>(WordsOf(width), ~std::uint64_t{0}), true,
        type, width);
  }

  static auto WordsOf(std::uint32_t width) -> std::size_t {
    return (static_cast<std::size_t>(width) + 63) / 64;
  }

  [[nodiscard]] auto LiteralOf(
      std::vector<std::uint64_t> words, bool unknown, hir::TypeId type,
      std::uint32_t width) const -> hir::ExprId {
    const std::uint32_t top_bits = width % 64;
    if (top_bits != 0) {
      words.back() &= (std::uint64_t{1} << top_bits) - 1;
    }
    std::vector<std::uint64_t> states =
        unknown ? words : std::vector<std::uint64_t>(words.size(), 0);
    std::size_t seed = 5;
    base::HashCombine(seed, type.value);
    base::HashCombine(seed, static_cast<std::size_t>(unknown));
    for (const std::uint64_t word : words) base::HashCombine(seed, word);
    return Intern(
        hir::Expr{
            .type = type,
            .data =
                hir::PrimaryExpr{
                    .data =
                        hir::IntegerLiteral{
                            .value =
                                hir::IntegralConstant{
                                    .value_words = std::move(words),
                                    .state_words = std::move(states),
                                    .width = width,
                                    .signedness = hir::Signedness::kSigned,
                                    .state_kind =
                                        hir::IntegralStateKind::kFourState}}},
            .span = source::SpanId{}},
        seed);
  }

  // `expr` in the scope's expressions, the one already there where it is.
  [[nodiscard]] auto Intern(hir::Expr expr, std::size_t seed) const
      -> hir::ExprId {
    if (!holder_.has_value()) {
      throw InternalError(
          "PositionArithmetic: a number differs between objects only where "
          "they are built from a scope -- please report this as a bug");
    }
    DerivedNumbers& derived = holder_->lowerer->Derived();
    auto& exprs = holder_->scope->exprs;
    const auto [begin, end] = derived.built.equal_range(seed);
    for (auto it = begin; it != end; ++it) {
      if (exprs.Get(it->second) == expr) return it->second;
    }
    const hir::ExprId id = exprs.Add(std::move(expr));
    derived.built.emplace(seed, id);
    return id;
  }

  const hir::CompilationUnit* unit_;
  std::optional<ScopeUnderConstruction> holder_;
  hir::TypeId wide_;
  hir::TypeId position_;
};

// The steps a select takes, as a wait's path into storage names them: first
// those to the storage the part's value is laid out in, then those within that
// value (LRM 7.2, 7.3, 7.4, 6.16). Each select's number is its position in
// the numbering of the value it selects from, a member's its index.
struct ToElement {
  Number position;
};
struct ToAssocElement {};
struct ToComponent {
  base::ComponentIndex index;
};
struct ToTaggedMember {
  base::ComponentIndex index;
};
struct ToUnionMember {};
struct ToCharacter {
  Number position;
};
struct ToBits {
  Number start;
};
struct ToWindow {
  Number start;
};
struct ToQueueWindow {};

struct SelectStep {
  std::variant<
      ToElement, ToAssocElement, ToComponent, ToTaggedMember, ToUnionMember,
      ToCharacter, ToBits, ToWindow, ToQueueWindow>
      to;
  hir::TypeId part_type;
};

// Whether `step` reaches storage of its own, as an element of an array, an
// entry of an associative array, a member of an unpacked structure and a
// member of a tagged union do; what lies within a value does not.
auto ReachesStorage(const SelectStep& step) -> bool {
  return std::visit(
      Overloaded{
          [](const ToElement&) { return true; },
          [](const ToAssocElement&) { return true; },
          [](const ToComponent&) { return true; },
          [](const ToTaggedMember&) { return true; },
          [](const ToUnionMember&) { return false; },
          [](const ToCharacter&) { return false; },
          [](const ToBits&) { return false; },
          [](const ToWindow&) { return false; },
          [](const ToQueueWindow&) { return false; }},
      step.to);
}

// Whether a step's number, an index or a bound, can differ between the
// objects one text builds: it reads something other than a literal or a value
// the unit fixes.
auto SameForEveryObject(
    const base::Arena<hir::Expr, hir::ExprId>& exprs, hir::ExprId id) -> bool {
  const hir::Expr& expr = exprs.Get(id);
  if (const auto* primary = std::get_if<hir::PrimaryExpr>(&expr.data)) {
    return std::holds_alternative<hir::IntegerLiteral>(primary->data);
  }
  if (std::holds_alternative<hir::ConstantExpr>(expr.data)) {
    return true;
  }
  if (const auto* conversion = std::get_if<hir::ConversionExpr>(&expr.data)) {
    return SameForEveryObject(exprs, conversion->operand);
  }
  if (const auto* unary = std::get_if<hir::UnaryExpr>(&expr.data)) {
    return SameForEveryObject(exprs, unary->operand);
  }
  if (const auto* binary = std::get_if<hir::BinaryExpr>(&expr.data)) {
    return SameForEveryObject(exprs, binary->lhs) &&
           SameForEveryObject(exprs, binary->rhs);
  }
  return false;
}

// One select of a static prefix, as written and as lowered.
struct WrittenSelect {
  const slang::ast::Expression* written;
  hir::ExprId lowered;
};

// What a lowered select selects from; none where it is no select.
auto SelectedBaseOf(const hir::Expr& expr) -> std::optional<hir::ExprId> {
  if (const auto* element = std::get_if<hir::ElementSelectExpr>(&expr.data)) {
    return element->base_value;
  }
  if (const auto* range = std::get_if<hir::RangeSelectExpr>(&expr.data)) {
    return range->base_value;
  }
  if (const auto* member = std::get_if<hir::MemberAccessExpr>(&expr.data)) {
    return member->base_value;
  }
  return std::nullopt;
}

// What a written select selects from.
auto WrittenBaseOf(const slang::ast::Expression& select)
    -> const slang::ast::Expression& {
  if (const auto* element =
          select.as_if<slang::ast::ElementSelectExpression>()) {
    return element->value();
  }
  if (const auto* range = select.as_if<slang::ast::RangeSelectExpression>()) {
    return range->value();
  }
  if (const auto* member = select.as_if<slang::ast::MemberAccessExpression>()) {
    return member->value();
  }
  throw InternalError(
      "WrittenBaseOf: a static prefix is lowered select for select, and this "
      "lowered select stands for no written one -- please report this as a "
      "bug");
}

// The selects of the static prefix written as `written` and lowered as
// `lowered`, from the name outward, and the name they select from as lowered.
struct SelectChain {
  hir::ExprId name;
  std::vector<WrittenSelect> selects;
};

auto ChainOf(
    const base::Arena<hir::Expr, hir::ExprId>& exprs,
    const slang::ast::Expression& written, hir::ExprId lowered) -> SelectChain {
  std::vector<WrittenSelect> selects;
  const slang::ast::Expression* at = &written;
  hir::ExprId id = lowered;
  while (const std::optional<hir::ExprId> base =
             SelectedBaseOf(exprs.Get(id))) {
    selects.push_back(WrittenSelect{.written = at, .lowered = id});
    at = &WrittenBaseOf(*at);
    id = *base;
  }
  std::ranges::reverse(selects);
  return SelectChain{.name = id, .selects = std::move(selects)};
}

// The step selecting the element `index` of a value of type `receiver` takes,
// reaching a part of type `part_type`.
auto ElementStepAt(
    const hir::CompilationUnit& unit, const PositionArithmetic& arithmetic,
    hir::TypeId receiver, hir::TypeId part_type, const Number& index)
    -> SelectStep {
  const hir::Type& type = unit.types.Get(receiver);
  if (type.Is<hir::AssociativeArrayType>()) {
    return SelectStep{.to = ToAssocElement{}, .part_type = part_type};
  }
  if (type.Is<hir::StringType>()) {
    return SelectStep{
        .to = ToCharacter{.position = index}, .part_type = part_type};
  }
  const Number position = hir::PositionOfIndex(
      hir::PositionMapOf(unit, receiver), index, 0, arithmetic);
  if (type.IsIntegral()) {
    return SelectStep{.to = ToBits{.start = position}, .part_type = part_type};
  }
  return SelectStep{
      .to = ToElement{.position = position}, .part_type = part_type};
}

// The step a slice of type `part_type` takes, starting at `index` of what
// `map` numbers, moved by `shift`.
auto SliceStepAt(
    const hir::CompilationUnit& unit, const PositionArithmetic& arithmetic,
    hir::TypeId part_type, const hir::PositionMap& map, std::int64_t shift,
    const Number& index) -> SelectStep {
  const Number position = hir::PositionOfIndex(map, index, shift, arithmetic);
  if (unit.types.Get(part_type).IsIntegral()) {
    return SelectStep{.to = ToBits{.start = position}, .part_type = part_type};
  }
  return SelectStep{.to = ToWindow{.start = position}, .part_type = part_type};
}

// The step selecting the member `index` of a value of type `receiver` takes.
auto MemberStepAt(
    const hir::CompilationUnit& unit, hir::TypeId receiver,
    hir::TypeId part_type, base::ComponentIndex index) -> SelectStep {
  const hir::Type& type = unit.types.Get(receiver);
  if (type.Is<hir::UnpackedStructType>()) {
    return SelectStep{
        .to = ToComponent{.index = index}, .part_type = part_type};
  }
  if (const auto* overlay = type.As<hir::UnpackedUnionType>()) {
    if (unit.DefinitionOf(*overlay).tagged) {
      return SelectStep{
          .to = ToTaggedMember{.index = index}, .part_type = part_type};
    }
    return SelectStep{.to = ToUnionMember{}, .part_type = part_type};
  }
  // A member of a packed aggregate is the bits of its vector it occupies
  // (LRM 7.2.1, 7.3.1).
  const hir::PackedLayout layout = hir::PackedLayoutOf(unit, type);
  if (index.value >= layout.members.size()) {
    throw InternalError(
        "MemberStepAt: a member select names a member its aggregate declares "
        "-- please report this as a bug");
  }
  return SelectStep{
      .to =
          ToBits{
              .start = Known(
                  static_cast<std::int64_t>(
                      layout.members[index.value].bit_offset))},
      .part_type = part_type};
}

// The step `selector`, a published descent into a member's value, takes from a
// value of type `receiver`; its index is a constant the publishing scope fixed.
auto PublishedStepOf(
    const hir::CompilationUnit& unit, const PositionArithmetic& arithmetic,
    const hir::PublishedSelector& selector, hir::TypeId receiver)
    -> SelectStep {
  return std::visit(
      Overloaded{
          [&](const hir::PublishedElementSelector& element) {
            return ElementStepAt(
                unit, arithmetic, receiver, element.projected_type,
                Known(element.index));
          },
          [&](const hir::PublishedSliceSelector& slice) {
            const hir::PositionMap map = hir::PositionMapOf(unit, receiver);
            const auto start = hir::SliceStartOf(
                slice.range, map,
                hir::SliceCountOf(unit, slice.projected_type));
            return SliceStepAt(
                unit, arithmetic, slice.projected_type, map, start.shift,
                Known(start.index));
          }},
      selector);
}

// Reads the selects of one static prefix where the code naming it is lowered,
// and turns each into the step it takes.
class SelectReader {
 public:
  SelectReader(
      const hir::CompilationUnit& unit, const WalkFrame& frame,
      const PositionArithmetic& arithmetic)
      : unit_(&unit),
        frame_(&frame),
        arithmetic_(&arithmetic),
        eval_(ReaderOf(frame)) {
  }

  // The step `select` takes from a value of type `receiver`.
  auto StepOf(const WrittenSelect& select, hir::TypeId receiver)
      -> diag::Result<SelectStep> {
    const hir::Expr& expr = frame_->Exprs().Get(select.lowered);
    if (const auto* element = std::get_if<hir::ElementSelectExpr>(&expr.data)) {
      const auto& written =
          select.written->as<slang::ast::ElementSelectExpression>();
      auto index = IndexOf(written.value(), written.selector(), element->index);
      if (!index) return std::unexpected(std::move(index.error()));
      return ElementStepAt(*unit_, *arithmetic_, receiver, expr.type, *index);
    }
    if (const auto* range = std::get_if<hir::RangeSelectExpr>(&expr.data)) {
      const auto& written =
          select.written->as<slang::ast::RangeSelectExpression>();
      if (unit_->types.Get(receiver).Is<hir::QueueType>()) {
        return SelectStep{.to = ToQueueWindow{}, .part_type = expr.type};
      }
      const hir::PositionMap map = hir::PositionMapOf(*unit_, receiver);
      const hir::SliceStart start = hir::SliceStartOf(
          range->bounds, map, hir::SliceCountOf(*unit_, expr.type));
      auto index = IndexOf(
          written.value(), BoundWritten(range->bounds, start.index, written),
          start.index);
      if (!index) return std::unexpected(std::move(index.error()));
      return SliceStepAt(
          *unit_, *arithmetic_, expr.type, map, start.shift, *index);
    }
    if (const auto* member = std::get_if<hir::MemberAccessExpr>(&expr.data)) {
      return MemberStepAt(*unit_, receiver, expr.type, member->field_index);
    }
    throw InternalError(
        "SelectReader::StepOf: a static prefix's select is an element, a "
        "range or a member select -- please report this as a bug");
  }

 private:
  static auto ReaderOf(const WalkFrame& frame) -> const slang::ast::Symbol& {
    if (frame.reader_scope == nullptr) {
      throw InternalError(
          "SelectReader: a static prefix is settled where the code naming it "
          "is lowered, and this frame names no scope -- please report this "
          "as a bug");
    }
    return frame.reader_scope->asSymbol();
  }

  // The index `selector` names an element of `base` by, in the numbering HIR
  // gives `base`, as `lowered` reads it: the one this elaboration gives where
  // every object of the code reads the same, and otherwise the one each
  // object reads. The one base of a static prefix HIR numbers from zero is a
  // part-select an instance array is connected to, which the source can never
  // select from: each instance's part of it is a select the front end builds,
  // its index a literal (LRM 23.3.3.5), so this elaboration's lowest is the
  // one to count from.
  auto IndexOf(
      const slang::ast::Expression& base,
      const slang::ast::Expression& selector, hir::ExprId lowered)
      -> diag::Result<Number> {
    Number index = std::optional<std::int64_t>{};
    if (!arithmetic_->DerivesPerObject() ||
        SameForEveryObject(frame_->Exprs(), lowered)) {
      const slang::ConstantValue value = selector.eval(eval_);
      if (value.isInteger() && !value.integer().hasUnknown()) {
        index = value.integer().as<std::int64_t>();
      }
    } else {
      auto read = arithmetic_->IndexRead(selector, *frame_);
      if (!read) return std::unexpected(std::move(read.error()));
      index = *std::move(read);
    }
    if (!IsNumberedFromZero(base)) {
      return index;
    }
    return arithmetic_->Subtract(
        index, Known(base.type->getFixedRange().lower()));
  }

  // The bound of `written` that `bounds` names its lowest position by.
  static auto BoundWritten(
      const hir::RangeBounds& bounds, hir::ExprId index,
      const slang::ast::RangeSelectExpression& written)
      -> const slang::ast::Expression& {
    const bool names_right = std::visit(
        Overloaded{
            [&](const hir::RangeConstantBounds& constant) {
              return index == constant.right_bound;
            },
            [](const hir::RangeIndexedUpBounds&) { return false; },
            [](const hir::RangeIndexedDownBounds&) { return false; }},
        bounds);
    return names_right ? written.right() : written.left();
  }

  const hir::CompilationUnit* unit_;
  const WalkFrame* frame_;
  const PositionArithmetic* arithmetic_;
  slang::ast::EvalContext eval_;
};

// A run of positions, and the position the select's own first lies at, inside
// the run or below it, which is where the part's least significant bit lies.
struct KeptRun {
  Number first;
  Number count;
  Number lowest;
};

// What is left of a run starting at `first` once narrowed to the positions
// from `low` up to `high`, none where `names_a_part` fails.
auto RunKept(
    const PositionArithmetic& arithmetic, const Number& first,
    const Number& low, const Number& high, const Truth& names_a_part)
    -> KeptRun {
  const Truth kept = arithmetic.And(names_a_part, arithmetic.Less(low, high));
  return KeptRun{
      .first = arithmetic.Select(kept, low, Known(0)),
      .count =
          arithmetic.Select(kept, arithmetic.Subtract(high, low), Known(0)),
      .lowest = first};
}

// The part `steps`, taken from a value of type `root`, names, each number
// before it is settled, and the position its least significant bit lies at.
struct PartNumbers {
  std::vector<Number> steps;
  Number first;
  Number count;
  Number lowest;
  bool inexact = false;
  bool change_told = false;
};

// Whether each of `steps`, taken from a value of type `root`, selects a part
// that type states, so a write along them is told as the part it reaches: an
// element or a window of a fixed-size array, a member of a structure, bits of
// a packed value.
auto PartsStatedAlong(
    const hir::CompilationUnit& unit, hir::TypeId root,
    std::span<const SelectStep> steps) -> bool {
  hir::TypeId within = root;
  for (const SelectStep& step : steps) {
    const bool fixed_array =
        unit.types.Get(within).Is<hir::UnpackedArrayType>();
    const bool stated = std::visit(
        Overloaded{
            [&](const ToElement&) { return fixed_array; },
            [&](const ToWindow&) { return fixed_array; },
            [](const ToComponent&) { return true; },
            [](const ToBits&) { return true; },
            [](const ToCharacter&) { return false; },
            [](const ToUnionMember&) { return false; },
            [](const ToTaggedMember&) { return false; },
            [](const ToAssocElement&) { return false; },
            [](const ToQueueWindow&) { return false; }},
        step.to);
    if (!stated) {
      return false;
    }
    within = step.part_type;
  }
  return true;
}

auto PartNumbersAlong(
    const hir::CompilationUnit& unit, const PositionArithmetic& arithmetic,
    hir::TypeId root, std::span<const SelectStep> steps) -> PartNumbers {
  PartNumbers named{
      .steps = {},
      .first = Known(0),
      .count = Known(0),
      .lowest = Known(0),
      .inexact = false,
      .change_told = false};
  hir::TypeId within = root;
  Truth reaches = true;
  // The part's run, none where it is the whole of what the steps reach.
  std::optional<KeptRun> run;
  const auto finish = [&](bool inexact) {
    const Number reached =
        run.has_value() ? run->count : Known(support::kWholePartCount);
    named.count = arithmetic.Select(reaches, reached, Known(0));
    named.first = run.has_value() ? run->first : Known(0);
    named.lowest = run.has_value() ? run->lowest : Known(0);
    named.inexact = inexact;
    named.change_told = !inexact && PartsStatedAlong(unit, root, steps);
    return named;
  };
  // Each step by its number where a wait's path names it, and whether it
  // names a part at all; one no such path names leaves the part the larger
  // one the steps before it reach.
  const auto take = [&](const SelectStep& step) {
    struct Numbered {
      support::PartStep kind;
      Number number;
      Truth names_a_part;
    };
    const auto from_the_first = [&](const Number& position) {
      return arithmetic.AtLeast(position, Known(0));
    };
    const std::optional<Numbered> numbered = std::visit(
        Overloaded{
            [&](const ToElement& element) -> std::optional<Numbered> {
              Truth inside = from_the_first(element.position);
              if (const auto* fixed =
                      unit.types.Get(within).As<hir::UnpackedArrayType>()) {
                inside = arithmetic.And(
                    inside,
                    arithmetic.Less(
                        element.position, Known(
                                              static_cast<std::int64_t>(
                                                  fixed->dim.ElementCount()))));
              }
              return Numbered{
                  .kind = support::PartStep::kElement,
                  .number = element.position,
                  .names_a_part = inside};
            },
            // A character is named as `getc` names one, by an `int` (LRM
            // 6.16.3).
            [&](const ToCharacter& character) -> std::optional<Numbered> {
              return Numbered{
                  .kind = support::PartStep::kCharacter,
                  .number = character.position,
                  .names_a_part = arithmetic.And(
                      from_the_first(character.position),
                      arithmetic.AtLeast(
                          Known(std::numeric_limits<std::int32_t>::max()),
                          character.position))};
            },
            [](const ToComponent& component) -> std::optional<Numbered> {
              return Numbered{
                  .kind = support::PartStep::kComponent,
                  .number = Known(component.index.value),
                  .names_a_part = true};
            },
            [](const ToTaggedMember& member) -> std::optional<Numbered> {
              return Numbered{
                  .kind = support::PartStep::kTaggedMember,
                  .number = Known(member.index.value),
                  .names_a_part = true};
            },
            [](const ToAssocElement&) -> std::optional<Numbered> {
              return Numbered{
                  .kind = support::PartStep::kAssocElement,
                  .number = Known(0),
                  .names_a_part = true};
            },
            [](const ToUnionMember&) -> std::optional<Numbered> {
              return std::nullopt;
            },
            [](const ToBits&) -> std::optional<Numbered> {
              return std::nullopt;
            },
            [](const ToWindow&) -> std::optional<Numbered> {
              return std::nullopt;
            },
            [](const ToQueueWindow&) -> std::optional<Numbered> {
              return std::nullopt;
            }},
        step.to);
    if (!numbered.has_value() ||
        !support::FollowingOf(numbered->kind).watched) {
      return false;
    }
    // A step naming no part has no number worth holding.
    named.steps.push_back(
        arithmetic.Select(numbered->names_a_part, numbered->number, Known(0)));
    reaches = arithmetic.And(reaches, numbered->names_a_part);
    within = step.part_type;
    return true;
  };

  std::size_t at = 0;
  for (; at < steps.size() && ReachesStorage(steps[at]); ++at) {
    if (!take(steps[at])) {
      return finish(true);
    }
  }
  std::span<const SelectStep> inside = steps.subspan(at);
  // A character lies within the string's value, and a wait's path still names
  // it by its number.
  if (!inside.empty() &&
      std::holds_alternative<ToCharacter>(inside.front().to)) {
    if (!take(inside.front())) {
      return finish(true);
    }
    inside = inside.subspan(1);
  }
  if (inside.empty()) {
    return finish(false);
  }
  // A window ending the path is those elements of the array the steps reach
  // that lie within it (LRM 7.4.5, 11.5.1). An array whose size the program
  // changes may hold an element past where it now ends by the time a write
  // reaches it, so only a fixed-size one is cut short, and another only to
  // the positions a number holds.
  if (const auto* window = std::get_if<ToWindow>(&inside.front().to);
      window != nullptr && inside.size() == 1) {
    const Number& first = window->start;
    const Number end = arithmetic.Add(
        first, Known(
                   static_cast<std::int64_t>(
                       hir::SliceCountOf(unit, inside.front().part_type))));
    const auto* fixed = unit.types.Get(within).As<hir::UnpackedArrayType>();
    run = RunKept(
        arithmetic, first, arithmetic.Max(first, Known(0)),
        arithmetic.Min(
            end, Known(
                     fixed != nullptr
                         ? static_cast<std::int64_t>(fixed->dim.ElementCount())
                         : std::numeric_limits<std::int64_t>::max())),
        arithmetic.IsKnown(first));
    return finish(false);
  }
  // What is left names bits of the packed value reached, each step from the
  // start of the one before it, kept to the bits every step's value holds;
  // anything else goes on in a way no path follows.
  if (!std::ranges::all_of(inside, [](const SelectStep& step) {
        return std::holds_alternative<ToBits>(step.to);
      })) {
    return finish(true);
  }
  const auto width_of = [&](hir::TypeId type) {
    return Known(
        static_cast<std::int64_t>(hir::BitWidthOf(unit, unit.types.Get(type))));
  };
  Number first = Known(0);
  Number low = Known(0);
  Number high = width_of(within);
  Truth known = true;
  for (const SelectStep& step : inside) {
    const Number& start = std::get<ToBits>(step.to).start;
    known = arithmetic.And(known, arithmetic.IsKnown(start));
    first = arithmetic.Add(first, start);
    low = arithmetic.Max(low, first);
    high =
        arithmetic.Min(high, arithmetic.Add(first, width_of(step.part_type)));
  }
  run = RunKept(arithmetic, first, low, high, known);
  return finish(false);
}

// The positions `numbers` name, each settled by `arithmetic`, for a reader
// told of `watched_for` of the part. An edge is of the part's least
// significant bit (LRM 9.4.2), which a select reaching below what it selects
// within leaves where no write moves it (LRM 11.5.1), so a wait on one is told
// of no write there.
auto SettledPart(
    const PartNumbers& numbers, const PositionArithmetic& arithmetic,
    support::EventEdge watched_for) -> hir::PartPositions {
  std::vector<hir::SettledPosition> steps;
  steps.reserve(numbers.steps.size());
  for (const Number& step : numbers.steps) {
    steps.push_back(arithmetic.Settled(step));
  }
  const Number count =
      support::IsAnEdge(watched_for)
          ? arithmetic.Select(
                arithmetic.Equal(numbers.lowest, numbers.first), numbers.count,
                Known(0))
          : numbers.count;
  return hir::PartPositions{
      .steps = std::move(steps),
      .first = arithmetic.Settled(numbers.first),
      .count = arithmetic.Settled(count),
      .inexact = numbers.inexact,
      .change_told = numbers.change_told};
}

// The arithmetic the code `frame` lowers computes its parts' numbers in: that
// of the scope it belongs to where it is a constructed scope's, whose objects
// may each name their own, and otherwise that of the one elaboration it is
// lowered for.
auto ArithmeticFor(const UnitLowerer& lowerer, const WalkFrame& frame)
    -> PositionArithmetic {
  if (frame.elaboration_constants == nullptr) {
    return PositionArithmetic(lowerer.Unit());
  }
  return {lowerer.Unit(), lowerer.RouteHolderOf(frame)};
}

}  // namespace

auto PartPositionsOf(
    UnitLowerer& lowerer, const WalkFrame& frame,
    const slang::ast::Expression& written, hir::ExprId lowered,
    bool bound_by_a_call, support::EventEdge watched_for)
    -> diag::Result<hir::PartPositions> {
  const hir::CompilationUnit& unit = lowerer.Unit();
  const PositionArithmetic arithmetic = ArithmeticFor(lowerer, frame);
  const SelectChain chain = ChainOf(frame.Exprs(), written, lowered);
  SelectReader reader(unit, frame, arithmetic);
  const hir::TypeId root = frame.Exprs().Get(chain.name).type;
  std::vector<SelectStep> steps;
  steps.reserve(chain.selects.size());
  hir::TypeId receiver = root;
  for (const WrittenSelect& select : chain.selects) {
    auto step = reader.StepOf(select, receiver);
    if (!step) return std::unexpected(std::move(step.error()));
    steps.push_back(*std::move(step));
    receiver = steps.back().part_type;
  }
  PartNumbers numbers = PartNumbersAlong(unit, arithmetic, root, steps);
  numbers.change_told = numbers.change_told && !bound_by_a_call;
  return SettledPart(numbers, arithmetic, watched_for);
}

auto PublishedPathPositionsOf(
    const hir::CompilationUnit& unit, hir::TypeId root,
    std::span<const hir::PublishedSelector> path) -> hir::PartPositions {
  // Every index of a published path is a constant of the publishing scope, the
  // same for every object it builds.
  const PositionArithmetic arithmetic(unit);
  std::vector<SelectStep> steps;
  hir::TypeId receiver = root;
  for (const hir::PublishedSelector& selector : path) {
    steps.push_back(PublishedStepOf(unit, arithmetic, selector, receiver));
    receiver = steps.back().part_type;
  }
  return SettledPart(
      PartNumbersAlong(unit, arithmetic, root, steps), arithmetic,
      support::EventEdge::kAnyChange);
}

auto ViewPlacePositionsOf(
    UnitLowerer& lowerer, const WalkFrame& frame,
    const hir::ScopeClassSignature& scope, const hir::ViewDefinedPlace& meaning,
    std::uint32_t place, const slang::ast::Expression& written,
    hir::ExprId lowered, support::EventEdge watched_for)
    -> diag::Result<hir::PartPositions> {
  const hir::CompilationUnit& unit = lowerer.Unit();
  const PositionArithmetic arithmetic = ArithmeticFor(lowerer, frame);
  const SelectChain chain = ChainOf(frame.Exprs(), written, lowered);
  SelectReader reader(unit, frame, arithmetic);
  const hir::MemberProjection& projection = meaning.parts.at(place);
  const hir::TypeId root = scope.members.Get(projection.member).type;
  std::vector<SelectStep> steps;
  hir::TypeId receiver = root;
  for (const hir::PublishedSelector& selector : projection.path) {
    steps.push_back(PublishedStepOf(unit, arithmetic, selector, receiver));
    receiver = steps.back().part_type;
  }
  if (scope.IsOnePlace(meaning)) {
    for (const WrittenSelect& select : chain.selects) {
      auto step = reader.StepOf(select, receiver);
      if (!step) return std::unexpected(std::move(step.error()));
      steps.push_back(*std::move(step));
      receiver = steps.back().part_type;
    }
    return SettledPart(
        PartNumbersAlong(unit, arithmetic, root, steps), arithmetic,
        watched_for);
  }
  // A select of a joined name names bits of the join, which run across its
  // places least significant last (LRM 11.4.12); each place takes those of
  // them below its own top.
  if (chain.selects.size() > 1) {
    return diag::Fail(
        frame.Exprs().Get(lowered).span,
        diag::DiagCode::kUnsupportedExpressionForm,
        "waiting on a select of a select of a name a modport joins is not yet "
        "supported");
  }
  if (!chain.selects.empty()) {
    auto joined = reader.StepOf(
        chain.selects.front(), frame.Exprs().Get(chain.name).type);
    if (!joined) return std::unexpected(std::move(joined.error()));
    const auto* bits = std::get_if<ToBits>(&joined->to);
    if (bits == nullptr) {
      throw InternalError(
          "ViewPlacePositionsOf: a joined name is a packed value, so a select "
          "of it names bits -- please report this as a bug");
    }
    std::int64_t below = 0;
    for (const hir::MemberProjection& part :
         std::span(meaning.parts).subspan(place + 1)) {
      below += static_cast<std::int64_t>(hir::BitWidthOf(
          unit, unit.types.Get(
                    part.TypeWithin(scope.members.Get(part.member).type))));
    }
    steps.push_back(
        SelectStep{
            .to =
                ToBits{.start = arithmetic.Subtract(bits->start, Known(below))},
            .part_type = joined->part_type});
  }
  return SettledPart(
      PartNumbersAlong(unit, arithmetic, root, steps), arithmetic, watched_for);
}

}  // namespace lyra::lowering::ast_to_hir
