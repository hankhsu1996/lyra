#include "lyra/lowering/ast_to_hir/part_positions.hpp"

#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <expected>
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
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/compilation_unit.hpp"
#include "lyra/hir/derived_part.hpp"
#include "lyra/hir/derived_position_id.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/packed_layout.hpp"
#include "lyra/hir/part_numbering.hpp"
#include "lyra/hir/position_map.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/published_modport.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/published_target.hpp"
#include "lyra/hir/range_bounds.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/timing.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/lowering/ast_to_hir/expression/slang_atoms.hpp"
#include "lyra/lowering/ast_to_hir/structural_scope_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/unit_lowerer.hpp"
#include "lyra/lowering/ast_to_hir/walk_frame.hpp"
#include "lyra/support/event_edge.hpp"

namespace lyra::lowering::ast_to_hir {

namespace {

// That a number or a condition differs between the objects one text builds;
// computing it is the constructor's.
struct DiffersPerObject {
  auto operator==(const DiffersPerObject&) const -> bool = default;
};

// A part's numbers as elaboration computes them: each one every object names
// alike, and of the rest only that they differ.
class ElaborationArithmetic {
 public:
  using Number = std::variant<std::optional<std::int64_t>, DiffersPerObject>;
  using Truth = std::variant<bool, DiffersPerObject>;

  [[nodiscard]] static auto Constant(std::int64_t value) -> Number {
    return std::optional<std::int64_t>{value};
  }
  [[nodiscard]] static auto IndexOf(const hir::SelectIndex& index) -> Number {
    if (const auto* fixed = std::get_if<std::optional<std::int64_t>>(&index)) {
      return *fixed;
    }
    return DiffersPerObject{};
  }
  [[nodiscard]] static auto Subtract(const Number& lhs, const Number& rhs)
      -> Number {
    return BinaryOp(hir::PositionBinaryOp::kSubtract, lhs, rhs);
  }
  [[nodiscard]] static auto Multiply(const Number& lhs, const Number& rhs)
      -> Number {
    return BinaryOp(hir::PositionBinaryOp::kMultiply, lhs, rhs);
  }
  [[nodiscard]] static auto Add(const Number& lhs, const Number& rhs)
      -> Number {
    return BinaryOp(hir::PositionBinaryOp::kAdd, lhs, rhs);
  }
  [[nodiscard]] static auto Less(const Number& lhs, const Number& rhs)
      -> Truth {
    return Comparison(hir::PositionPredicate::kLess, lhs, rhs);
  }
  [[nodiscard]] static auto AtLeast(const Number& lhs, const Number& rhs)
      -> Truth {
    return Comparison(hir::PositionPredicate::kAtLeast, lhs, rhs);
  }
  [[nodiscard]] static auto Equal(const Number& lhs, const Number& rhs)
      -> Truth {
    return Comparison(hir::PositionPredicate::kEqual, lhs, rhs);
  }
  // An index an object reads may hold an unknown bit in one object and not in
  // another.
  [[nodiscard]] static auto IsKnown(const Number& number) -> Truth {
    return FoldedOrDiffers<Truth>(hir::FoldIsKnown(number));
  }
  [[nodiscard]] static auto And(const Truth& lhs, const Truth& rhs) -> Truth {
    return FoldedOrDiffers<Truth>(hir::FoldAnd(lhs, rhs));
  }
  [[nodiscard]] static auto Select(
      const Truth& holds, const Number& then_value, const Number& else_value)
      -> Number {
    return FoldedOrDiffers<Number>(
        hir::FoldSelect(holds, then_value, else_value));
  }

 private:
  [[nodiscard]] static auto BinaryOp(
      hir::PositionBinaryOp op, const Number& lhs, const Number& rhs)
      -> Number {
    return FoldedOrDiffers<Number>(hir::FoldBinaryOp(op, lhs, rhs));
  }
  [[nodiscard]] static auto Comparison(
      hir::PositionPredicate op, const Number& lhs, const Number& rhs)
      -> Truth {
    return FoldedOrDiffers<Truth>(hir::FoldComparison(op, lhs, rhs));
  }
  // What `folded` is, and where no object's value settles it, a value that
  // differs between them.
  template <typename Result, typename Folded>
  [[nodiscard]] static auto FoldedOrDiffers(const std::optional<Folded>& folded)
      -> Result {
    if (folded.has_value()) {
      return Result{*folded};
    }
    return DiffersPerObject{};
  }
};

using Number = ElaborationArithmetic::Number;

// The scope the code naming a part belongs to, where it is a constructed
// scope's whose objects may each read their own indices; and what it derives
// of the parts that code names.
class DerivingScope {
 public:
  explicit DerivingScope(std::optional<ScopeUnderConstruction> holder)
      : holder_(holder) {
  }

  [[nodiscard]] auto DerivesPerObject() const -> bool {
    return holder_.has_value();
  }

  // The index each object reads by `selector` where `frame` stands, as yet
  // unassigned: it takes its place in the scope's list only once the part's
  // indices are listed, and a part no number of which differs is never stored.
  [[nodiscard]] auto PerObjectIndexOf(
      const slang::ast::Expression& selector, const WalkFrame& frame)
      -> hir::PerObjectIndexId {
    unlisted_.push_back(UnlistedIndex{.selector = &selector, .frame = &frame});
    return hir::PerObjectIndexId{};
  }

  // Gives each index `selects` read, in the order they were read, its place
  // among the indices the scope lists, listing it where no index the front end
  // holds equivalent is listed, lowered into the scope's own expressions as
  // the code reading it does. Called only for a part some number of which
  // differs between the objects, so an index no such number reads is never
  // listed, and no object reads it as it is built.
  auto ListIndicesOf(std::span<hir::PartSelect> selects) -> diag::Result<void> {
    std::size_t next = 0;
    for (hir::PartSelect& select : selects) {
      hir::SelectIndex* index = IndexOfSelect(select);
      auto* read = index != nullptr ? std::get_if<hir::PerObjectIndexId>(index)
                                    : nullptr;
      if (read == nullptr) continue;
      auto listed = ListedIndexOf(unlisted_.at(next++));
      if (!listed) return std::unexpected(std::move(listed.error()));
      *read = *listed;
    }
    return {};
  }

  // The number `which` of the part `selects` name from a value of type
  // `root`, as a part's positions hold it: the number itself where every
  // object names it alike, and otherwise the position the scope derives for
  // it.
  [[nodiscard]] auto Settled(
      const Number& number, hir::TypeId root,
      std::span<const hir::PartSelect> selects, hir::PartNumber which) const
      -> hir::SettledPosition {
    if (const auto* fixed = std::get_if<std::optional<std::int64_t>>(&number)) {
      if (!fixed->has_value()) {
        throw InternalError(
            "DerivingScope::Settled: a part's number is taken only where the "
            "part is named, and names a position there -- please report this "
            "as a bug");
      }
      return **fixed;
    }
    DerivedNumbers& derived = Holder().lowerer->Derived();
    hir::DerivedPart part{
        .root = root, .selects = {selects.begin(), selects.end()}};
    auto [part_at, part_added] =
        derived.parts.try_emplace(part, hir::DerivedPartId{});
    if (part_added) {
      part_at->second = Holder().scope->derived_parts.Add(std::move(part));
    }
    const hir::DerivedPosition position{
        .part = part_at->second, .number = which};
    auto [position_at, position_added] =
        derived.positions.try_emplace(position, hir::DerivedPositionId{});
    if (position_added) {
      position_at->second = Holder().scope->derived_positions.Add(position);
    }
    return position_at->second;
  }

 private:
  struct UnlistedIndex {
    const slang::ast::Expression* selector;
    const WalkFrame* frame;
  };

  [[nodiscard]] auto ListedIndexOf(const UnlistedIndex& read) const
      -> diag::Result<hir::PerObjectIndexId> {
    DerivedNumbers& derived = Holder().lowerer->Derived();
    for (const DerivedNumbers::IndexRead& listed : derived.indices) {
      if (listed.selector->isEquivalentTo(*read.selector)) {
        return listed.index;
      }
    }
    WalkFrame in_scope = *read.frame;
    in_scope.current_code = &Holder().scope->code;
    auto lowered = Holder().lowerer->LowerExpr(*read.selector, in_scope);
    if (!lowered) return std::unexpected(std::move(lowered.error()));
    const hir::PerObjectIndexId index = Holder().scope->per_object_indices.Add(
        in_scope.Exprs().Add(*std::move(lowered)));
    derived.indices.push_back(
        DerivedNumbers::IndexRead{.selector = read.selector, .index = index});
    return index;
  }

  static auto IndexOfSelect(hir::PartSelect& select) -> hir::SelectIndex* {
    return std::visit(
        Overloaded{
            [](hir::ElementPartSelect& element) -> hir::SelectIndex* {
              return &element.index;
            },
            [](hir::RangePartSelect& range) -> hir::SelectIndex* {
              return &range.index;
            },
            [](hir::JoinedPartSelect& joined) -> hir::SelectIndex* {
              return &joined.index;
            },
            [](hir::MemberPartSelect&) -> hir::SelectIndex* { return nullptr; },
            [](hir::UnnumberedPartSelect&) -> hir::SelectIndex* {
              return nullptr;
            }},
        select.select);
  }

  // A number differs between objects only where it is read from one, which
  // only a constructed scope's code does.
  [[nodiscard]] auto Holder() const -> const ScopeUnderConstruction& {
    if (!holder_.has_value()) {
      throw InternalError(
          "DerivingScope: a number differs between objects only where they "
          "are built from a scope -- please report this as a bug");
    }
    return *holder_;
  }

  std::optional<ScopeUnderConstruction> holder_;
  std::vector<UnlistedIndex> unlisted_;
};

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

// The select that `selector`, a published descent into a member's value, makes.
// Any index it holds is a constant the publishing scope fixed.
auto PublishedSelectOf(
    const hir::CompilationUnit& unit, const hir::PublishedSelector& selector,
    hir::TypeId receiver) -> hir::PartSelect {
  return std::visit(
      Overloaded{
          [&](const hir::PublishedElementSelector& element) {
            return hir::PartSelect{
                .select =
                    hir::ElementPartSelect{
                        .index = std::optional<std::int64_t>{element.index}},
                .part_type = element.projected_type};
          },
          [&](const hir::PublishedSliceSelector& slice) {
            const hir::PositionMap map = hir::PositionMapOf(unit, receiver);
            const auto start = hir::SliceStartOf(
                slice.range, map,
                hir::SliceCountOf(unit, slice.projected_type));
            return hir::PartSelect{
                .select =
                    hir::RangePartSelect{
                        .index = std::optional<std::int64_t>{start.index},
                        .shift = start.shift},
                .part_type = slice.projected_type};
          },
          [&](const hir::PublishedFieldSelector& field) {
            return hir::PartSelect{
                .select = hir::MemberPartSelect{.index = field.index},
                .part_type = field.projected_type};
          }},
      selector);
}

// Reads the selects of one static prefix where the code naming it is lowered,
// each with the index it reads.
class SelectReader {
 public:
  SelectReader(
      const hir::CompilationUnit& unit, const WalkFrame& frame,
      DerivingScope& deriving)
      : unit_(&unit),
        frame_(&frame),
        deriving_(&deriving),
        eval_(ReaderOf(frame), slang::ast::EvalFlags::SpecparamsAllowed) {
  }

  // The select `select` makes of a value of type `receiver`; one whose part no
  // number names reads nothing of its key or its bounds.
  auto SelectOf(const WrittenSelect& select, hir::TypeId receiver)
      -> hir::PartSelect {
    const hir::Expr& expr = frame_->Exprs().Get(select.lowered);
    if (const auto* member = std::get_if<hir::MemberAccessExpr>(&expr.data)) {
      return hir::PartSelect{
          .select = hir::MemberPartSelect{.index = member->field_index},
          .part_type = expr.type};
    }
    const bool element =
        std::holds_alternative<hir::ElementSelectExpr>(expr.data);
    const hir::Type& type = unit_->types.Get(receiver);
    if (type.Is<hir::AssociativeArrayType>() ||
        (!element && type.Is<hir::QueueType>())) {
      return hir::PartSelect{
          .select = hir::UnnumberedPartSelect{}, .part_type = expr.type};
    }
    hir::SliceStart<hir::SelectIndex> start = StartOf(select, receiver);
    if (element) {
      return hir::PartSelect{
          .select = hir::ElementPartSelect{.index = std::move(start.index)},
          .part_type = expr.type};
    }
    return hir::PartSelect{
        .select =
            hir::RangePartSelect{
                .index = std::move(start.index), .shift = start.shift},
        .part_type = expr.type};
  }

  // Where the element or range select `select` of a value of type `receiver`
  // starts: the index naming its lowest position, and how many positions on
  // from where the value's numbering puts that index.
  auto StartOf(const WrittenSelect& select, hir::TypeId receiver)
      -> hir::SliceStart<hir::SelectIndex> {
    const hir::Expr& expr = frame_->Exprs().Get(select.lowered);
    if (const auto* element = std::get_if<hir::ElementSelectExpr>(&expr.data)) {
      const auto& written =
          select.written->as<slang::ast::ElementSelectExpression>();
      return hir::SliceStart<hir::SelectIndex>{
          .index = IndexOf(written.value(), written.selector(), element->index),
          .shift = 0};
    }
    if (const auto* range = std::get_if<hir::RangeSelectExpr>(&expr.data)) {
      const auto& written =
          select.written->as<slang::ast::RangeSelectExpression>();
      const hir::SliceStart start = hir::SliceStartOf(
          range->bounds, hir::PositionMapOf(*unit_, receiver),
          hir::SliceCountOf(*unit_, expr.type));
      return hir::SliceStart<hir::SelectIndex>{
          .index = IndexOf(
              written.value(),
              BoundWritten(range->bounds, start.index, written), start.index),
          .shift = start.shift};
    }
    throw InternalError(
        "SelectReader::StartOf: a static prefix's select is an element, a "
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
  // its index a literal (LRM 23.3.3.5), so every object reads it alike and
  // this elaboration's lowest is the one to count from.
  auto IndexOf(
      const slang::ast::Expression& base,
      const slang::ast::Expression& selector, hir::ExprId lowered)
      -> hir::SelectIndex {
    if (deriving_->DerivesPerObject() &&
        !SameForEveryObject(frame_->Exprs(), lowered)) {
      return deriving_->PerObjectIndexOf(selector, *frame_);
    }
    const slang::ConstantValue value = selector.eval(eval_);
    if (!value.isInteger() || value.integer().hasUnknown()) {
      return std::optional<std::int64_t>{};
    }
    const std::optional<std::int64_t> index =
        value.integer().as<std::int64_t>();
    if (!index.has_value() || !IsNumberedFromZero(base)) {
      return index;
    }
    std::int64_t from_zero = 0;
    if (__builtin_sub_overflow(
            *index,
            static_cast<std::int64_t>(base.type->getFixedRange().lower()),
            &from_zero)) {
      return std::optional<std::int64_t>{};
    }
    return std::optional<std::int64_t>{from_zero};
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
  DerivingScope* deriving_;
  slang::ast::EvalContext eval_;
};

// The numbers of the part `selects`, taken from a value of type `root`, names,
// for a reader told of `watched_for` of the part: of a reader told of an edge,
// the count of the bits that edge can be on.
struct PartNumbers {
  hir::ComputedPartPositions<Number> positions;
  Number count;
  hir::PartNumber count_kind;
};

auto NumbersOf(
    const hir::CompilationUnit& unit, hir::TypeId root,
    std::span<const hir::PartSelect> selects, support::EventEdge watched_for)
    -> PartNumbers {
  const ElaborationArithmetic arithmetic;
  hir::ComputedPartPositions<Number> positions =
      hir::ComputePartPositions(unit, arithmetic, root, selects);
  if (support::IsAnEdge(watched_for)) {
    Number count = hir::EdgeCountOf(arithmetic, positions);
    return PartNumbers{
        .positions = std::move(positions),
        .count = std::move(count),
        .count_kind = hir::EdgeCountNumber{}};
  }
  Number count = positions.count;
  return PartNumbers{
      .positions = std::move(positions),
      .count = std::move(count),
      .count_kind = hir::CountNumber{}};
}

auto SomeNumberDiffers(const PartNumbers& numbers) -> bool {
  const auto differs = [](const Number& number) {
    return std::holds_alternative<DiffersPerObject>(number);
  };
  return std::ranges::any_of(numbers.positions.steps, differs) ||
         differs(numbers.positions.first) || differs(numbers.count);
}

// The positions `numbers` hold of the part `selects`, taken from a value of
// type `root`, names, each settled by `deriving`.
auto SettledPartPositions(
    const DerivingScope& deriving, hir::TypeId root,
    std::span<const hir::PartSelect> selects, const PartNumbers& numbers,
    bool bound_by_a_call) -> hir::PartPositions {
  const auto settled = [&](const Number& number, hir::PartNumber which) {
    return deriving.Settled(number, root, selects, which);
  };
  std::vector<hir::SettledPosition> steps;
  steps.reserve(numbers.positions.steps.size());
  for (std::uint32_t i = 0; i < numbers.positions.steps.size(); ++i) {
    steps.push_back(
        settled(numbers.positions.steps[i], hir::StepNumber{.step = i}));
  }
  return hir::PartPositions{
      .steps = std::move(steps),
      .first = settled(numbers.positions.first, hir::FirstNumber{}),
      .count = settled(numbers.count, numbers.count_kind),
      .inexact = numbers.positions.inexact,
      .change_told = numbers.positions.change_told && !bound_by_a_call};
}

// The positions the part `selects`, taken from a value of type `root`, names,
// where the code reading it is lowered: where a number of the part differs
// between the objects, the scope `deriving` lists the indices its selects read
// and derives the number from them.
auto ReadPartPositions(
    const hir::CompilationUnit& unit, DerivingScope& deriving, hir::TypeId root,
    std::vector<hir::PartSelect> selects, bool bound_by_a_call,
    support::EventEdge watched_for) -> diag::Result<hir::PartPositions> {
  const PartNumbers numbers = NumbersOf(unit, root, selects, watched_for);
  if (SomeNumberDiffers(numbers)) {
    auto listed = deriving.ListIndicesOf(selects);
    if (!listed) return std::unexpected(std::move(listed.error()));
  }
  return SettledPartPositions(
      deriving, root, selects, numbers, bound_by_a_call);
}

// The scope the code `frame` lowers derives its parts' numbers in, where it is
// a constructed scope's, whose objects may each name their own; none where it
// is lowered for one elaboration.
auto DerivingScopeOf(const UnitLowerer& lowerer, const WalkFrame& frame)
    -> DerivingScope {
  if (frame.elaboration_constants == nullptr) {
    return DerivingScope(std::nullopt);
  }
  return DerivingScope(lowerer.RouteHolderOf(frame));
}

}  // namespace

auto PartPositionsOf(
    UnitLowerer& lowerer, const WalkFrame& frame,
    const slang::ast::Expression& written, hir::ExprId lowered,
    bool bound_by_a_call, support::EventEdge watched_for)
    -> diag::Result<hir::PartPositions> {
  const hir::CompilationUnit& unit = lowerer.Unit();
  DerivingScope deriving = DerivingScopeOf(lowerer, frame);
  const SelectChain chain = ChainOf(frame.Exprs(), written, lowered);
  SelectReader reader(unit, frame, deriving);
  const hir::TypeId root = frame.Exprs().Get(chain.name).type;
  std::vector<hir::PartSelect> selects;
  selects.reserve(chain.selects.size());
  hir::TypeId receiver = root;
  for (const WrittenSelect& select : chain.selects) {
    selects.push_back(reader.SelectOf(select, receiver));
    receiver = selects.back().part_type;
  }
  return ReadPartPositions(
      unit, deriving, root, std::move(selects), bound_by_a_call, watched_for);
}

auto PublishedPathPositionsOf(
    const hir::CompilationUnit& unit, hir::TypeId root,
    std::span<const hir::PublishedSelector> path) -> hir::PartPositions {
  // Every index of a published path is a constant of the publishing scope, the
  // same for every object it builds.
  std::vector<hir::PartSelect> selects;
  hir::TypeId receiver = root;
  for (const hir::PublishedSelector& selector : path) {
    selects.push_back(PublishedSelectOf(unit, selector, receiver));
    receiver = selects.back().part_type;
  }
  DerivingScope for_one_elaboration(std::nullopt);
  return SettledPartPositions(
      for_one_elaboration, root, selects,
      NumbersOf(unit, root, selects, support::EventEdge::kAnyChange), false);
}

auto ViewPlacePositionsOf(
    UnitLowerer& lowerer, const WalkFrame& frame,
    const hir::ScopeClassSignature& scope, const hir::ViewDefinedPlace& meaning,
    std::uint32_t place, const slang::ast::Expression& written,
    hir::ExprId lowered, support::EventEdge watched_for)
    -> diag::Result<hir::PartPositions> {
  const hir::CompilationUnit& unit = lowerer.Unit();
  DerivingScope deriving = DerivingScopeOf(lowerer, frame);
  const SelectChain chain = ChainOf(frame.Exprs(), written, lowered);
  SelectReader reader(unit, frame, deriving);
  const hir::MemberProjection& projection = meaning.parts.at(place);
  const hir::TypeId root = scope.members.Get(projection.member).type;
  std::vector<hir::PartSelect> selects;
  hir::TypeId receiver = root;
  for (const hir::PublishedSelector& selector : projection.path) {
    selects.push_back(PublishedSelectOf(unit, selector, receiver));
    receiver = selects.back().part_type;
  }
  if (scope.IsOnePlace(meaning)) {
    for (const WrittenSelect& select : chain.selects) {
      selects.push_back(reader.SelectOf(select, receiver));
      receiver = selects.back().part_type;
    }
  } else if (chain.selects.size() > 1) {
    // A concatenation is one packed vector (LRM 11.4.12), so what a select of
    // it names is a bit or a range, and neither is selected from again.
    throw InternalError(
        "ViewPlacePositionsOf: a select of a select of the bits a modport "
        "joins -- please report this as a bug");
  } else if (!chain.selects.empty()) {
    const WrittenSelect& written_select = chain.selects.front();
    const hir::TypeId join_type = frame.Exprs().Get(chain.name).type;
    hir::SliceStart<hir::SelectIndex> start =
        reader.StartOf(written_select, join_type);
    std::int64_t bits_below = 0;
    for (const hir::MemberProjection& place_below :
         std::span(meaning.parts).subspan(place + 1)) {
      bits_below += static_cast<std::int64_t>(hir::BitWidthOf(
          unit, unit.types.Get(place_below.TypeWithin(
                    scope.members.Get(place_below.member).type))));
    }
    selects.push_back(
        hir::PartSelect{
            .select =
                hir::JoinedPartSelect{
                    .index = std::move(start.index),
                    .shift = start.shift,
                    .join_type = join_type,
                    .bits_below = bits_below},
            .part_type = frame.Exprs().Get(written_select.lowered).type});
  }
  return ReadPartPositions(
      unit, deriving, root, std::move(selects), false, watched_for);
}

}  // namespace lyra::lowering::ast_to_hir
