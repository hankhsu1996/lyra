#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <format>
#include <functional>
#include <optional>
#include <span>
#include <string_view>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/arena.hpp"
#include "lyra/base/component_index.hpp"
#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/array_iterator_method.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/interface_member_access.hpp"
#include "lyra/hir/operands.hpp"
#include "lyra/hir/packed_layout.hpp"
#include "lyra/hir/pattern.hpp"
#include "lyra/hir/place.hpp"
#include "lyra/hir/position_map.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/with_clause_depth.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/constraint/constraint_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/constraint/constraint_writer.hpp"
#include "lyra/lowering/hir_to_mir/constraint/randomization.hpp"
#include "lyra/lowering/hir_to_mir/expression/aggregates.hpp"
#include "lyra/lowering/hir_to_mir/expression/calls.hpp"
#include "lyra/lowering/hir_to_mir/expression/enum_method.hpp"
#include "lyra/lowering/hir_to_mir/expression/inside.hpp"
#include "lyra/lowering/hir_to_mir/expression/operators.hpp"
#include "lyra/lowering/hir_to_mir/expression/system/bit_vector.hpp"
#include "lyra/lowering/hir_to_mir/predicate.hpp"
#include "lyra/lowering/hir_to_mir/select_position.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/value_range.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/integral_constant.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/value_operations.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/system_subroutine.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

using support::BuiltinFn;

auto ReductionTerm(
    const ConstraintWriter& w, hir::ExprId id, const Reduction& reduction)
    -> diag::Result<mir::ExprId>;

// The value the storage a named variable names holds now, and, where it is an
// array whose size the program chooses, how many elements it holds now (LRM
// 7.5.2, 7.10.2.1), as a machine count.
auto ValueNow(const ConstraintWriter& w, const NamedReference& named)
    -> mir::ExprId {
  return w.Block().Read(named.Storage(w.Unit(), w.Block()));
}
auto SizeNow(const ConstraintWriter& w, const NamedReference& named)
    -> mir::ExprId {
  mir::Builder block = w.Block();
  return BuildToInt64Call(
      w.Unit(), block,
      block.Add(BuildBuiltinMethodCall(
          w.Unit(), block, BuiltinFn::kSize, named.Storage(w.Unit(), block), {},
          w.Unit().builtins.int_type)));
}

// How many bits the value `id` gives has, which must be integral for the solver
// to hold it.
auto IntegralWidthOf(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<std::int64_t> {
  if (!IsIntegral(w, id)) {
    return Unsupported(
        HirExpr(w, id).span,
        "a value that is not integral in a constraint is not yet supported");
  }
  return WidthOf(w, id);
}

// The term of the value `id` gives, which no variable stands in, evaluated
// where `w` is.
auto ValueTerm(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<mir::ExprId> {
  if (auto width = IntegralWidthOf(w, id); !width) {
    return std::unexpected(std::move(width.error()));
  }
  auto value = Evaluated(w, id);
  if (!value) return std::unexpected(std::move(value.error()));
  return w.Term(BuiltinFn::kConstraintConstant, {*value});
}

// The term of the truth of the value `id` gives, which no variable stands in,
// evaluated where `w` is: of a value of any type, as a condition reads it (LRM
// 12.4), a handle being true where it names an object.
auto TruthTerm(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<mir::ExprId> {
  auto value = Evaluated(w, id);
  if (!value) return std::unexpected(std::move(value.error()));
  return w.Term(
      BuiltinFn::kConstraintConstant,
      {BuildTruth(w.Unit(), w.Block(), *value)});
}

// A value the constraint reads that no variable stands in, evaluated where
// the constraint is.
auto ConstantTerm(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<mir::ExprId> {
  return EvaluatedTerm(
      w, id, [&](const ConstraintWriter& at) { return ValueTerm(at, id); });
}

// The term of a value read as a position: the value at 64 bits, signed, so the
// arithmetic of a select on it cannot wrap.
auto AsPosition(const ConstraintWriter& w, SymbolicValue value) -> mir::ExprId {
  return w.Term(
      BuiltinFn::kConstraintResize,
      {value.term, w.Machine(64), w.Bool(IsSignedType(w, value.type))});
}

// The term of the expression `id` read as a position.
auto PositionTerm(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<mir::ExprId> {
  auto term = TermOf(w, id);
  if (!term) return term;
  return AsPosition(w, SymbolicValue{.term = *term, .type = MirTypeOf(w, id)});
}

// The term of the variable of the problem `id` names, reached where the
// constraint is stated.
auto VariableTerm(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<mir::ExprId> {
  if (!IsIntegral(w, id)) {
    return Unsupported(
        HirExpr(w, id).span,
        "a variable that is not integral in a constraint is not yet "
        "supported");
  }
  return ReachedTerm(
      w, id, WidthOf(w, id),
      [&](const ConstraintWriter& at) -> diag::Result<mir::ExprId> {
        auto place = VariablePlaceOf(at, id);
        if (!place) return std::unexpected(std::move(place.error()));
        return PlaceTerm(at, *place);
      });
}

// The term `form` makes of the part the name `name` reaches through `element`,
// selected from `array`, whose index a variable of the problem decides,
// `width` bits wide. Where the call chooses some bit of the index, the part is
// whichever one the answer's index reaches (LRM 18.4): the term at each
// position the selected value holds, `form` written with the index standing
// for that position, chosen by the index's term, and at a position the value
// does not hold, the term `form` makes of what a read there gives (LRM 7.4.5,
// 7.8.6, 7.9.11). A member reached through a null handle there, or of a tagged
// union whose tag names another, holds zero, where the standard leaves the
// result of such an access to the tool (LRM 8.4, 11.9), and a position past
// the element that cannot be evaluated there is the error it meets (LRM
// 18.5.12). Where the call chooses none of the index's bits, the index holds
// one value, and the term is the one at that position; and where the index is
// not known, what stands for the part until it is (LRM 18.5.11).
auto ChoiceTerm(
    const ConstraintWriter& w, hir::ExprId name,
    const PositionedElement& element, const Place& array, std::int64_t width,
    const PartForm& form) -> diag::Result<mir::ExprId> {
  // The term of the part, written where the frame binds the element's index to
  // a position, or the element to what a read past the array gives.
  const PartForm reached =
      [&](const ConstraintWriter& at) -> diag::Result<mir::ExprId> {
    if (!ReachingEvaluates(at, name)) {
      return form(at);
    }
    return TermStated(at, [&](mir::LocalId result) {
      return WhereNamed(
          at, name, width, Assigning(result, form),
          [&](const ConstraintWriter& in, mir::ExprId) -> diag::Result<void> {
            in.AssignTerm(result, NumberTermOfWidth(in, 0, width));
            return {};
          },
          AssigningTerm(result));
    });
  };
  auto index_term = IndexTerm(w, element, array);
  if (!index_term) return std::unexpected(std::move(index_term.error()));
  // Where the call may choose the array's size, a position is the element
  // there where the answer's size holds it, and what a read past the array
  // gives where it does not (LRM 7.4.5); past what the array holds now, it is
  // a value nothing constrains where the size passes that, until the array is
  // grown.
  const VariablePlace* sized =
      SizeChosenIn(w, array, HirExpr(w, element.from).type);
  return TermStated(w, [&](mir::LocalId result) {
    return ByIndexChoice(
        w, element.index.expr, *index_term, width,
        [&](const ConstraintWriter& at) -> diag::Result<void> {
          auto past_end = WithBound(
              at, element.select, AbsentElement(at, element, array), reached);
          if (!past_end) return std::unexpected(std::move(past_end.error()));
          const mir::LocalId absent = at.Bind(*past_end);
          const mir::LocalId so_far = at.Bind(
              sized == nullptr ? at.ReadTerm(absent)
                               : PastStorageRead(at, *sized, absent));
          auto each = AtEachPosition(
              at, element, array,
              [&](const ConstraintWriter& in) -> diag::Result<void> {
                auto arm = reached(in);
                if (!arm) return std::unexpected(std::move(arm.error()));
                if (sized != nullptr) {
                  auto count = BoundPosition(in, element);
                  if (!count) return std::unexpected(std::move(count.error()));
                  arm = in.Term(
                      BuiltinFn::kConstraintSelect,
                      {HoldsTerm(in, *sized, *count), *arm,
                       in.ReadTerm(absent)});
                }
                auto position = TermOf(in, element.index.expr);
                if (!position) {
                  return std::unexpected(std::move(position.error()));
                }
                const mir::ExprId taken = in.Term(
                    BuiltinFn::kConstraintEqual,
                    {in.ReadTerm(*index_term), *position});
                in.AssignTerm(
                    so_far, in.Term(
                                BuiltinFn::kConstraintSelect,
                                {taken, *arm, in.ReadTerm(so_far)}));
                return {};
              });
          if (!each) return each;
          at.AssignTerm(result, at.ReadTerm(so_far));
          return {};
        },
        [&](const ConstraintWriter& at,
            mir::ExprId position) -> diag::Result<void> {
          auto term = TermAtHeldPosition(at, element, array, position, form);
          if (!term) return std::unexpected(std::move(term.error()));
          at.AssignTerm(result, *term);
          return {};
        },
        AssigningTerm(result));
  });
}

// The term `form` makes of the part the name `name` reaches through `element`,
// selected from `array`, `width` bits wide: by the choice among positions
// where the call may choose the index, and otherwise at the position the
// description reads now.
auto PositionedTerm(
    const ConstraintWriter& w, hir::ExprId name,
    const PositionedElement& element, const Place& array, std::int64_t width,
    const PartForm& form) -> diag::Result<mir::ExprId> {
  if (element.index.chosen) {
    return ChoiceTerm(w, name, element, array, width, form);
  }
  auto position = PositionReadNow(w, element, array);
  if (!position) return position;
  return TermAtHeldPosition(w, element, array, *position, form);
}

// The term `form` makes of the part the name `name` reaches through `element`,
// `width` bits wide, where the name is reached. Where a handle on the way names
// no object, the term is the error of reading through it (LRM 8.4, 18.5.12).
auto ReachedPositionedTerm(
    const ConstraintWriter& w, hir::ExprId name,
    const PositionedElement& element, std::int64_t width, const PartForm& form)
    -> diag::Result<mir::ExprId> {
  return ReachedTerm(
      w, name, width,
      [&](const ConstraintWriter& at) -> diag::Result<mir::ExprId> {
        auto array = PlaceOf(at, element.from);
        if (!array) return std::unexpected(std::move(array.error()));
        return PositionedTerm(at, name, element, *array, width, form);
      });
}

// The part of an integral value at `position` bits from its least significant
// end, `width` bits wide.
auto PartTerm(
    const ConstraintWriter& w, mir::ExprId whole, mir::ExprId position,
    std::int64_t width) -> mir::ExprId {
  return w.Term(
      BuiltinFn::kConstraintSlice, {whole, position, w.Machine(width)});
}

// Positions as the solver reads them: terms of the problem.
class PositionTermArithmetic {
 public:
  explicit PositionTermArithmetic(const ConstraintWriter& w) : w_(&w) {
  }

  [[nodiscard]] auto Constant(std::int64_t position) const -> mir::ExprId {
    return NumberTerm(*w_, position);
  }
  [[nodiscard]] auto Subtract(mir::ExprId lhs, mir::ExprId rhs) const
      -> mir::ExprId {
    return w_->Term(BuiltinFn::kConstraintSubtract, {lhs, rhs});
  }
  [[nodiscard]] auto Multiply(mir::ExprId lhs, mir::ExprId rhs) const
      -> mir::ExprId {
    return w_->Term(BuiltinFn::kConstraintMultiply, {lhs, rhs});
  }
  [[nodiscard]] auto Add(mir::ExprId lhs, mir::ExprId rhs) const
      -> mir::ExprId {
    return w_->Term(BuiltinFn::kConstraintAdd, {lhs, rhs});
  }

 private:
  const ConstraintWriter* w_;
};

// The receiver a select of `base` numbers its parts by.
auto MapOfSelected(const ConstraintWriter& w, hir::ExprId base)
    -> hir::PositionMap {
  return hir::PositionMapOf(w.Lowerer().Owner().Hir(), HirExpr(w, base).type);
}

auto SelectTerm(
    const ConstraintWriter& w, hir::ExprId id, const hir::RangeSelectExpr& sel)
    -> diag::Result<mir::ExprId> {
  auto whole = TermOf(w, sel.base_value);
  if (!whole) return whole;
  const hir::PositionMap map = MapOfSelected(w, sel.base_value);
  const hir::SliceStart<hir::ExprId> start = hir::SliceStartOf(
      sel.bounds, map, SliceCount(w.Unit(), MirTypeOf(w, id)));
  auto index = PositionTerm(w, start.index);
  if (!index) return index;
  return PartTerm(
      w, *whole,
      hir::PositionOfIndex(map, *index, start.shift, PositionTermArithmetic(w)),
      WidthOf(w, id));
}

// The bounds of `range`, which no random variable decides, evaluated where `w`
// is as the program evaluates them, each a constant term of the type its
// evaluation gives it.
auto EvaluatedBounds(
    const ConstraintWriter& w, const hir::ValueRangeExpr& range,
    source::SpanId span) -> diag::Result<ValueRangeBounds<SymbolicValue>> {
  auto bounds = ValueRangeBoundsOf(w.Lowerer(), w.Frame(), range);
  if (!bounds) return std::unexpected(std::move(bounds.error()));
  const auto term = [&](const std::optional<mir::ExprId>& bound)
      -> diag::Result<std::optional<SymbolicValue>> {
    if (!bound.has_value()) return std::nullopt;
    const mir::TypeId type = w.Block().Get(*bound).type;
    if (!IsIntegralType(w, type)) {
      return Unsupported(
          span,
          "a value that is not integral in a constraint is not yet supported");
    }
    return SymbolicValue{
        .term = w.Term(BuiltinFn::kConstraintConstant, {*bound}), .type = type};
  };
  auto lo = term(bounds->lo);
  if (!lo) return std::unexpected(std::move(lo.error()));
  auto hi = term(bounds->hi);
  if (!hi) return std::unexpected(std::move(hi.error()));
  return ValueRangeBounds<SymbolicValue>{.lo = *lo, .hi = *hi};
}

// The bounds of `[center +/- tolerance]` where a random variable decides the
// center or the tolerance, as terms (LRM 11.4.13): a tolerance no random
// variable decides is taken at the center's type where the constraint is, as
// the program takes it, and the range around the center is made by the
// arithmetic the program uses.
auto ToleranceBounds(
    const ConstraintWriter& w, const hir::AbsoluteToleranceRange& range)
    -> diag::Result<ValueRangeBounds<SymbolicValue>> {
  const ConstraintLowerer lowerer(w);
  const SymbolicDomain domain = lowerer.DomainAt(w.Frame());
  auto center = lowerer.LowerOperand(range.center, w.Frame());
  if (!center) return std::unexpected(std::move(center.error()));
  const SymbolicValue held_center = domain.Held(*center);
  auto tolerance = [&] -> diag::Result<SymbolicValue> {
    if (MentionsVariable(w, range.tolerance)) {
      auto written = lowerer.LowerOperand(range.tolerance, w.Frame());
      if (!written) return written;
      return domain.AtType(*written, held_center.type);
    }
    auto term = EvaluatedTerm(
        w, range.tolerance,
        [&](const ConstraintWriter& at) -> diag::Result<mir::ExprId> {
          auto value = Evaluated(at, range.tolerance);
          if (!value) return value;
          return at.Term(
              BuiltinFn::kConstraintConstant,
              {ToleranceAtCenterType(
                  at.Unit(), at.Frame(), held_center.type, *value)});
        });
    if (!term) return std::unexpected(std::move(term.error()));
    return SymbolicValue{.term = *term, .type = held_center.type};
  }();
  if (!tolerance) return std::unexpected(std::move(tolerance.error()));
  return RangeAroundCenter(w.Unit(), domain, held_center, *tolerance);
}

// The bounds of the value range `id`, each a term of the type it is evaluated
// at. A range no random variable decides is evaluated where the constraint is,
// where it can be (LRM 18.5.12); one a random variable decides states its
// bounds as terms.
auto RangeBounds(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<ValueRangeBounds<SymbolicValue>> {
  const hir::Expr& expr = HirExpr(w, id);
  const auto& range = std::get<hir::ValueRangeExpr>(expr.data);
  if (!MentionsVariable(w, id)) {
    // Each side is held where the range is evaluated and read after it, and
    // its type is the one its evaluation gives it.
    struct HeldBound {
      mir::LocalId local;
      std::optional<mir::TypeId> type;
    };
    const auto held = [&] {
      return HeldBound{.local = w.Bind(w.Machine(0)), .type = std::nullopt};
    };
    HeldBound lo = held();
    HeldBound hi = held();
    auto stated = WhereEvaluable(
        w, id,
        [&](const ConstraintWriter& at) -> diag::Result<void> {
          auto bounds = EvaluatedBounds(at, range, expr.span);
          if (!bounds) return std::unexpected(std::move(bounds.error()));
          for (const auto& [side, bound] :
               {std::pair{&lo, bounds->lo}, std::pair{&hi, bounds->hi}}) {
            if (!bound.has_value()) continue;
            side->type = bound->type;
            at.AssignTerm(side->local, bound->term);
          }
          return {};
        },
        [&](const ConstraintWriter& at,
            mir::ExprId error) -> diag::Result<void> {
          at.AssignTerm(lo.local, error);
          at.AssignTerm(hi.local, error);
          return {};
        });
    if (!stated) return std::unexpected(std::move(stated.error()));
    const auto read =
        [&](const HeldBound& side) -> std::optional<SymbolicValue> {
      if (!side.type.has_value()) return std::nullopt;
      return SymbolicValue{.term = w.ReadTerm(side.local), .type = *side.type};
    };
    return ValueRangeBounds<SymbolicValue>{.lo = read(lo), .hi = read(hi)};
  }
  return std::visit(
      Overloaded{
          [&](const hir::SimpleValueRange& r)
              -> diag::Result<ValueRangeBounds<SymbolicValue>> {
            const ConstraintLowerer lowerer(w);
            const auto bound = [&](const std::optional<hir::ExprId>& written)
                -> diag::Result<std::optional<SymbolicValue>> {
              if (!written.has_value()) return std::nullopt;
              return lowerer.LowerOperand(*written, w.Frame());
            };
            auto lo = bound(r.lo);
            if (!lo) return std::unexpected(std::move(lo.error()));
            auto hi = bound(r.hi);
            if (!hi) return std::unexpected(std::move(hi.error()));
            return ValueRangeBounds<SymbolicValue>{.lo = *lo, .hi = *hi};
          },
          [&](const hir::AbsoluteToleranceRange& r) {
            return ToleranceBounds(w, r);
          },
          [&](const hir::RelativeToleranceRange&)
              -> diag::Result<ValueRangeBounds<SymbolicValue>> {
            return Unsupported(
                expr.span,
                "a relative tolerance range a random variable decides in a "
                "constraint is not yet supported");
          }},
      range.form);
}

// The term of the least or the greatest value the subject `subject` of a
// distribution takes, which a side of an item's range left open with `$`
// stands for (LRM 11.4.13, 18.5.3), at the width and in the order the
// distribution compares at: an extreme of the type the subject is written
// with, taken to that width, except where a signed subject is compared
// unsigned, whose values then reach from zero to all ones.
auto SubjectExtremeTerm(
    const ConstraintWriter& w, hir::ExprId subject, bool greatest)
    -> mir::ExprId {
  const std::int64_t width = WidthOf(w, subject);
  const hir::ExprId written =
      hir::IgnoreImplicitConversions(w.Lowerer().HirExprs(), subject);
  const bool written_signed = IsSigned(w, written);
  if (written_signed && !IsSigned(w, subject)) {
    return NumberTermOfWidth(w, greatest ? -1 : 0, width);
  }
  const auto written_width = static_cast<std::size_t>(WidthOf(w, written));
  // Each bit of a magnitude is set in the greatest value and clear in the
  // least, and a sign bit the other way round.
  const std::size_t magnitude =
      written_signed ? written_width - 1 : written_width;
  std::vector<std::uint64_t> words((written_width + 63) / 64, 0);
  for (std::size_t bit = 0; bit < written_width; ++bit) {
    if ((bit < magnitude) == greatest) {
      words[bit / 64] |= std::uint64_t{1} << (bit % 64);
    }
  }
  const mir::TypeId type = w.Unit().types.Intern(
      mir::Type{mir::IntegralType{
          .bit_width = written_width,
          .signedness = written_signed ? mir::Signedness::kSigned
                                       : mir::Signedness::kUnsigned,
          .state_kind = mir::IntegralStateKind::kTwoState}});
  const mir::ExprId literal = mir::BuildIntegralLiteral(
      w.Unit(), w.Block(), type,
      mir::IntegralConstant{
          .value_words = std::move(words), .state_words = {}});
  return w.Term(
      BuiltinFn::kConstraintResize,
      {w.Term(BuiltinFn::kConstraintConstant, {literal}), w.Machine(width),
       w.Bool(written_signed)});
}

// The term made of an array, written where the writer it is handed is, given
// the array's place.
using ArrayForm = std::function<diag::Result<mir::ExprId>(
    const ConstraintWriter&, const Place& array)>;

// The term `form` makes of the array `array_id` names, `width` bits wide,
// written where the array can be reached.
auto ArrayTerm(
    const ConstraintWriter& w, hir::ExprId array_id, std::int64_t width,
    const ArrayForm& form) -> diag::Result<mir::ExprId> {
  if (IsArraySlice(w, array_id)) {
    return Unsupported(
        HirExpr(w, array_id).span,
        "a slice of an unpacked array in a constraint is not yet supported");
  }
  return ReachedTerm(
      w, array_id, width,
      [&](const ConstraintWriter& at) -> diag::Result<mir::ExprId> {
        auto place = PlaceOf(at, array_id);
        if (!place) return std::unexpected(std::move(place.error()));
        return form(at, *place);
      });
}

using ElementFold = std::function<diag::Result<mir::ExprId>(
    const WalkedElement&, mir::ExprId so_far)>;

// The elements of the array `array`, of the HIR type `type`, folded into one
// term from `start` where `w` is: `fold` answers the term after one more
// element, given the element and the term so far. The elements are those the
// array holds where the description is stated, so a size a step chose is the
// one walked (LRM 18.5.7.1).
auto FoldEachElement(
    const ConstraintWriter& w, const Place& array, hir::TypeId type,
    source::SpanId span, mir::ExprId start, const ElementFold& fold)
    -> diag::Result<mir::ExprId> {
  const mir::LocalId acc = w.Bind(start);
  auto walked = AtEachElement(
      w, array, type, span, [&](const WalkedElement& e) -> diag::Result<void> {
        auto next = fold(e, e.writer->ReadTerm(acc));
        if (!next) return std::unexpected(std::move(next.error()));
        e.writer->AssignTerm(acc, *next);
        return {};
      });
  if (!walked) return std::unexpected(std::move(walked.error()));
  return w.ReadTerm(acc);
}

// Whether `left` matches any single value the unpacked array `array` names
// holds, at any depth, each element the problem holds where `w` is (LRM
// 11.4.13): one membership of `left`, each element named to it at `left`'s
// type. Where a size the call chooses is open, an element matches only where
// the answer holds it, and past what an array holds now, a match is a bit
// nothing constrains until the array is grown.
auto ElementsMatch(
    const ConstraintWriter& w, SymbolicValue left, hir::ExprId array)
    -> diag::Result<mir::ExprId> {
  const mir::LocalId held = w.Bind(left.term);
  const ArrayForm found_in_place =
      [&](const ConstraintWriter& at,
          const Place& place) -> diag::Result<mir::ExprId> {
    const mir::LocalId membership =
        at.Bind(at.Term(BuiltinFn::kConstraintMembership, {at.ReadTerm(held)}));
    const mir::LocalId past_storage = at.Bind(NumberTermOfWidth(at, 0, 1));
    const mir::LocalId whole = at.Bind(NumberTermOfWidth(at, 1, 1));
    auto walked = AtEachSingularElement(
        at, place, HirExpr(at, array).type, HirExpr(at, array).span, whole,
        [&](const WalkedElement& e, mir::ExprId present) -> diag::Result<void> {
          const ConstraintWriter& in = *e.writer;
          const SymbolicDomain domain =
              ConstraintLowerer(in).DomainAt(in.Frame());
          auto value = domain.AtType(
              SymbolicValue{
                  .term = PlaceTerm(in, e.element),
                  .type = in.Lowerer().Owner().TranslateType(e.element_type)},
              left.type);
          if (!value) return std::unexpected(std::move(value.error()));
          in.Effect(
              BuiltinFn::kConstraintMembershipValue,
              {in.ReadTerm(membership), value->term, present});
          return {};
        },
        [&](const ConstraintWriter& in,
            mir::ExprId present) -> diag::Result<void> {
          in.AssignTerm(
              past_storage, in.Term(
                                BuiltinFn::kConstraintSelect,
                                {present,
                                 in.Term(
                                     BuiltinFn::kConstraintUnknown,
                                     {in.ReadTerm(past_storage)}),
                                 in.ReadTerm(past_storage)}));
          return {};
        });
    if (!walked) return std::unexpected(std::move(walked.error()));
    return at.Term(
        BuiltinFn::kConstraintLogicalOr,
        {at.Term(
             BuiltinFn::kConstraintMembershipHolds, {at.ReadTerm(membership)}),
         at.ReadTerm(past_storage)});
  };
  const PartForm found_in = [&](const ConstraintWriter& at) {
    return ArrayTerm(at, array, 1, found_in_place);
  };
  const std::optional<PositionedElement> element =
      PositionedElementOf(w, array);
  return element.has_value()
             ? ReachedPositionedTerm(w, array, *element, 1, found_in)
             : found_in(w);
}

// What a term of `id` is made of where a name's selects reach it: storage a
// variable of the problem is, the size of an array that is one (LRM
// 18.5.7.1), a reduction of an array's elements (LRM 18.5.7.2), or a part of a
// value no random variable lies in.
struct ProblemVariable {};
struct ArraySize {
  hir::ExprId array;
};
struct ReducedElements {
  Reduction reduction;
};
struct HeldPart {};
using ReachedPart =
    std::variant<ProblemVariable, ArraySize, ReducedElements, HeldPart>;

auto ReachedPartOf(const ConstraintWriter& w, hir::ExprId id)
    -> std::optional<ReachedPart> {
  if (NamesVariable(w, id)) {
    return ProblemVariable{};
  }
  if (const std::optional<hir::ExprId> array = SizedArray(w, id)) {
    return ArraySize{.array = *array};
  }
  if (const std::optional<Reduction> reduction = ReducedArray(w, id)) {
    return ReducedElements{.reduction = *reduction};
  }
  const std::optional<hir::Projection> projection = SelectOf(w, id);
  if (projection.has_value() && SelectsPart(w, *projection)) {
    return HeldPart{};
  }
  return std::nullopt;
}

// The name whose selects reach `part`, the part a term of `id` is made of.
auto ReachedNameOf(const ReachedPart& part, hir::ExprId id) -> hir::ExprId {
  return std::visit(
      Overloaded{
          [&](const ProblemVariable&) { return id; },
          [](const ArraySize& p) { return p.array; },
          [](const ReducedElements& p) { return p.reduction.array; },
          [&](const HeldPart&) { return id; }},
      part);
}

// The term of `id`, the size of `array`, an array a variable of the problem is
// (LRM 18.5.7.1).
auto ArraySizeTerm(const ConstraintWriter& w, hir::ExprId id, hir::ExprId array)
    -> diag::Result<mir::ExprId> {
  return ReachedTerm(
      w, array, WidthOf(w, id),
      [&](const ConstraintWriter& at) -> diag::Result<mir::ExprId> {
        auto place = VariablePlaceOf(at, array);
        if (!place) return std::unexpected(std::move(place.error()));
        return SizeTerm(at, *place);
      });
}

// The term of the part `id` selects of a value no random variable lies in --
// of a parameter or what a function returns, within a union (LRM 18.4), a
// character of a string -- read as the description is stated: the value is
// reached, and the part read there.
auto HeldPartTerm(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<mir::ExprId> {
  auto width = IntegralWidthOf(w, id);
  if (!width) return std::unexpected(std::move(width.error()));
  if (std::ranges::any_of(
          PositionsOf(w, ReachOf(w, id)),
          [](const Position& position) { return position.chosen; })) {
    throw InternalError(
        "HeldPartTerm: an integral part at a position a variable of the "
        "problem decides is read at each position it may take -- please "
        "report this as a bug");
  }
  return ReachedTerm(w, id, *width, [&](const ConstraintWriter& at) {
    return ValueTerm(at, id);
  });
}

// Whether the value `id` gives is one the solver holds: an integral or real
// value (LRM 18.3), or a stream of such values, which is its bits.
auto IsSolverValue(const ConstraintWriter& w, hir::ExprId id) -> bool {
  const hir::Expr& expr = HirExpr(w, id);
  if (const auto* stream = std::get_if<hir::StreamingConcatExpr>(&expr.data)) {
    return std::ranges::all_of(
        stream->operands, [&](const hir::StreamOperand& operand) {
          return !operand.with.has_value() && IsSolverValue(w, operand.value);
        });
  }
  return IsIntegral(w, id) ||
         w.Lowerer().Owner().Hir().types.Get(expr.type).IsFloating();
}

// Whether every value the operation `id` reads is one the solver holds. Each
// operand of an operator that may leave one unevaluated is read as a
// condition, for its truth alone (LRM 11.4.7), which the solver holds whatever
// the value it is taken from; and each item of a set membership is matched by
// the rule for its kind (LRM 11.4.13), so only the value matched is asked.
auto ReadsOnlySolverValues(const ConstraintWriter& w, hir::ExprId id) -> bool {
  const auto solver = [&](hir::ExprId operand) {
    return IsSolverValue(w, operand);
  };
  const hir::Expr& expr = HirExpr(w, id);
  if (const auto* binary = std::get_if<hir::BinaryExpr>(&expr.data)) {
    return hir::SkipsAnOperand(binary->op) ||
           (solver(binary->lhs) && solver(binary->rhs));
  }
  if (const auto* chosen = std::get_if<hir::ConditionalExpr>(&expr.data)) {
    return solver(chosen->then_value) && solver(chosen->else_value);
  }
  if (const auto* inside = std::get_if<hir::InsideExpr>(&expr.data)) {
    return solver(inside->lhs);
  }
  return std::ranges::all_of(OperandsEvaluated(w, id), solver);
}

// The term of what the program computes of `id` where the constraint is
// evaluated, `form` making it, `width` bits wide, of the value once the random
// variables `id` reads are chosen; until they are, the value is unknown (LRM
// 18.5.11), and so is whether it can be evaluated.
auto ComputedTerm(
    const ConstraintWriter& w, hir::ExprId id, std::int64_t width,
    const PartForm& form) -> diag::Result<mir::ExprId> {
  return TermStated(w, [&](mir::LocalId result) {
    return WhereComputed(
        w, id, width,
        Assigning(
            result,
            [&](const ConstraintWriter& at) {
              return EvaluatedTerm(at, id, form);
            }),
        AssigningTerm(result));
  });
}

// The term of the value the program computes of `id`.
auto ComputedValueTerm(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<mir::ExprId> {
  auto width = IntegralWidthOf(w, id);
  if (!width) return std::unexpected(std::move(width.error()));
  return ComputedTerm(w, id, *width, [&](const ConstraintWriter& at) {
    return ValueTerm(at, id);
  });
}

// The term of a call's answer. LRM 18.5.11 has a function called before the
// constraints its answer enters are solved, the random variables it is handed
// chosen before them. Lyra reads that of a function the program declares, whose
// body may hold what a constraint cannot. A function whose value the standard
// gives wholly by the integral value it is handed (LRM 6.19.5, 20.8.1, 20.9) is
// an operator of the constraint, which orders nothing.
auto CallTerm(
    const ConstraintWriter& w, hir::ExprId id, const hir::CallExpr& call)
    -> diag::Result<mir::ExprId> {
  const ConstraintLowerer lowerer(w);
  const WalkFrame at = w.Frame().WithSpan(HirExpr(w, id).span);
  const auto term_of =
      [](diag::Result<SymbolicValue> value) -> diag::Result<mir::ExprId> {
    if (!value) return std::unexpected(std::move(value.error()));
    return value->term;
  };
  if (const auto* sys = std::get_if<hir::SystemSubroutineRef>(&call.callee)) {
    const support::SystemSubroutineDesc& desc =
        support::LookupSystemSubroutine(sys->id);
    if (const auto* counted =
            std::get_if<support::BitVectorSystemSubroutineInfo>(
                &desc.semantic)) {
      return term_of(
          LowerBitVectorSystemSubroutineCall(lowerer, at, call, *counted));
    }
  }
  if (const auto* method = std::get_if<hir::EnumMethodRef>(&call.callee)) {
    return term_of(
        LowerEnumMethod(lowerer, at, call, *method, MirTypeOf(w, id)));
  }
  if (const auto* method = std::get_if<hir::BuiltinMethodRef>(&call.callee);
      method != nullptr && method->method == BuiltinFn::kClog2) {
    auto value = TermOf(w, method->receiver.value());
    if (!value) return value;
    return w.Term(BuiltinFn::kConstraintCeilingLog2, {*value});
  }
  return ComputedValueTerm(w, id);
}

// The writer for the `with` clause `clause` at the element `e` (LRM 7.12.4):
// the clause's element is the array's own element there. The element and the
// index are also declared as the variables the clause names, as the closure a
// `with` clause makes elsewhere declares them, so what the constraint reads as
// a value -- the index, an element of an array no variable lies in, an
// argument of a function it calls -- reads them as they are when the
// description is stated.
auto BindIteration(
    const ConstraintWriter& w, const hir::WithClause& clause,
    const WalkedElement& e) -> ConstraintWriter {
  mir::CompilationUnit& unit = w.Unit();
  mir::Builder block = w.Block();
  CallableBindings& bindings = *w.Frame().bindings;
  const mir::LocalId element = bindings.DeclareNamed(
      IteratorOrigin{
          .clause = clause.depth, .role = hir::IterationBindingRole::kElement},
      clause.element_name, w.Lowerer().Owner().TranslateType(e.element_type));
  block.AppendStmt(
      mir::LocalDeclStmt{
          .target = element,
          .init =
              PathValue(unit, block, NamedIn(unit, PathOf(e.element), block))});
  const mir::LocalId index = bindings.Declare(
      IteratorOrigin{
          .clause = clause.depth, .role = hir::IterationBindingRole::kIndex},
      e.index_type);
  block.AppendStmt(
      mir::LocalDeclStmt{
          .target = index, .init = block.ReadLocal(e.index, e.index_type)});
  return w.Iterating(
      ConstraintWriter::Iteration{
          .clause = clause.depth, .element = e.element});
}

// `array.sum()` and its kin (LRM 18.5.7.2): the terms of the keys folded as
// the program folds the keys themselves, each key the element or what the
// `with` clause makes of it, converted to the call's own type.
auto ReductionTerm(
    const ConstraintWriter& w, hir::ExprId id, const Reduction& reduction)
    -> diag::Result<mir::ExprId> {
  const mir::TypeId result = MirTypeOf(w, id);
  const mir::LocalId seeded = w.Bind(w.Bool(false));
  const mir::LocalId start = w.Bind(NumberTermOfWidth(w, 0, WidthOf(w, id)));
  const ElementFold fold =
      [&](const WalkedElement& e,
          mir::ExprId so_far) -> diag::Result<mir::ExprId> {
    const ConstraintWriter& at = *e.writer;
    SymbolicValue key{
        .term = PlaceTerm(at, e.element),
        .type = at.Lowerer().Owner().TranslateType(e.element_type)};
    if (reduction.method->with_clause.has_value()) {
      const hir::WithClause& clause = *reduction.method->with_clause;
      if (!at.Unit().types.Get(e.index_type).IsIntegral()) {
        return Unsupported(
            HirExpr(w, reduction.array).span,
            "a reduction with a 'with' clause over an array whose index is "
            "not integral in a constraint is not yet supported");
      }
      const ConstraintWriter bound = BindIteration(at, clause, e);
      auto term = TermOf(bound, clause.expr);
      if (!term) return term;
      key = SymbolicValue{.term = *term, .type = MirTypeOf(at, clause.expr)};
    }
    auto converted =
        ConstraintLowerer(at).DomainAt(at.Frame()).ValueConversion(key, result);
    if (!converted) return std::unexpected(std::move(converted.error()));
    const mir::LocalId before = at.Bind(so_far);
    const mir::LocalId held = at.Bind(converted->term);
    auto next = TermStated(at, [&](mir::LocalId folded) {
      return WhereHolds(
          at, at.Block().ReadLocal(seeded, at.Unit().builtins.machine_bool),
          [&](const ConstraintWriter& in) -> diag::Result<void> {
            auto combined =
                ConstraintLowerer(in)
                    .DomainAt(in.Frame())
                    .Binary(
                        reduction.op,
                        SymbolicValue{
                            .term = in.ReadTerm(before), .type = result},
                        SymbolicValue{
                            .term = in.ReadTerm(held), .type = result},
                        result);
            if (!combined) {
              return std::unexpected(std::move(combined.error()));
            }
            in.AssignTerm(folded, combined->term);
            return {};
          },
          [&](const ConstraintWriter& in) -> diag::Result<void> {
            in.AssignTerm(folded, in.ReadTerm(held));
            return {};
          });
    });
    at.Assign(seeded, at.Unit().builtins.machine_bool, at.Bool(true));
    return next;
  };
  const hir::Expr& array = HirExpr(w, reduction.array);
  return ArrayTerm(
      w, reduction.array, WidthOf(w, id),
      [&](const ConstraintWriter& at,
          const Place& place) -> diag::Result<mir::ExprId> {
        return TermStated(at, [&](mir::LocalId folded) {
          return WhereSizeIsOpen(
              at, place, array.type,
              // A reduction over an array whose size is open is a value
              // nothing constrains until a step has chosen and held the size
              // (LRM 18.5.7.1, 18.5.7.2).
              [&](const ConstraintWriter& in,
                  const VariablePlace& sized) -> diag::Result<void> {
                IterationWaits(in, sized);
                in.AssignTerm(
                    folded,
                    in.Term(
                        BuiltinFn::kConstraintUnknown, {in.ReadTerm(start)}));
                return {};
              },
              Assigning(folded, [&](const ConstraintWriter& in) {
                return FoldEachElement(
                    in, place, array.type, array.span, in.ReadTerm(start),
                    fold);
              }));
        });
      });
}

// The term of the member `id` reads of a packed tagged union whose term the
// local `whole` holds, given `bits`, the bits the member lies in: those bits
// where the union's tag names the member (LRM 11.9). Where the tag names
// another, the read is the evaluation error it is anywhere (LRM 18.5.12) while
// the description holds every bit of the tag, and zero where the call chooses
// one, as a member through a null handle at a position the call may take is.
auto TaggedMemberTerm(
    const ConstraintWriter& w, hir::ExprId id, mir::LocalId whole,
    const hir::PackedLayout& layout, base::ComponentIndex member,
    mir::ExprId bits) -> diag::Result<mir::ExprId> {
  const auto tag_width = static_cast<std::int64_t>(layout.tag_bits);
  const mir::LocalId tag = w.Bind(PartTerm(
      w, w.ReadTerm(whole),
      NumberTerm(w, static_cast<std::int64_t>(layout.bit_width) - tag_width),
      tag_width));
  auto other = TermStated(w, [&](mir::LocalId result) {
    return WhereHolds(
        w,
        w.Call(
            BuiltinFn::kConstraintChooses, {w.Problem(), w.ReadTerm(tag)},
            w.Unit().builtins.machine_bool),
        Assigning(
            result,
            [&](const ConstraintWriter& at) -> diag::Result<mir::ExprId> {
              return NumberTermOfWidth(at, 0, WidthOf(at, id));
            }),
        Assigning(
            result,
            [&](const ConstraintWriter& at) -> diag::Result<mir::ExprId> {
              return WrongTagTerm(at, id);
            }));
  });
  if (!other) return other;
  const mir::ExprId names_member = w.Term(
      BuiltinFn::kConstraintEqual,
      {w.ReadTerm(tag),
       NumberTermOfWidth(
           w, static_cast<std::int64_t>(member.value), tag_width)});
  return w.Term(BuiltinFn::kConstraintSelect, {names_member, bits, *other});
}

}  // namespace

auto NoObjectTerm(const ConstraintWriter& w, hir::ExprId id) -> mir::ExprId {
  return w.At(w.Frame().WithSpan(HirExpr(w, id).span))
      .Term(BuiltinFn::kConstraintNoObject, {});
}

auto NoInterfaceTerm(const ConstraintWriter& w, hir::ExprId id) -> mir::ExprId {
  return w.At(w.Frame().WithSpan(HirExpr(w, id).span))
      .Term(BuiltinFn::kConstraintNoInterface, {});
}

auto NoElementTerm(const ConstraintWriter& w, hir::ExprId id) -> mir::ExprId {
  return w.At(w.Frame().WithSpan(HirExpr(w, id).span))
      .Term(BuiltinFn::kConstraintNoElement, {});
}

auto WrongTagTerm(const ConstraintWriter& w, hir::ExprId id) -> mir::ExprId {
  return w.At(w.Frame().WithSpan(HirExpr(w, id).span))
      .Term(BuiltinFn::kConstraintWrongTag, {});
}

auto NumberTerm(const ConstraintWriter& w, std::int64_t value) -> mir::ExprId {
  const mir::ExprId literal = mir::BuildIntegralLiteral(
      w.Unit(), w.Block(), w.Unit().builtins.longint_type,
      mir::IntegralConstant{
          .value_words = {static_cast<std::uint64_t>(value)},
          .state_words = {}});
  return w.Term(BuiltinFn::kConstraintConstant, {literal});
}

auto NumberTermOfWidth(
    const ConstraintWriter& w, std::int64_t value, std::int64_t width)
    -> mir::ExprId {
  return w.Term(
      BuiltinFn::kConstraintResize,
      {NumberTerm(w, value), w.Machine(width), w.Bool(true)});
}

auto PlaceTerm(const ConstraintWriter& w, const Place& place) -> mir::ExprId {
  return std::visit(
      Overloaded{
          [&](const VariablePlace& p) {
            const NamedReference named = ReferenceTo(w, p);
            return w.Term(
                BuiltinFn::kConstraintVariable,
                {named.Reference(w.Block()), ValueNow(w, named)});
          },
          [&](const ValuePlace& p) {
            mir::Builder block = w.Block();
            return w.Term(
                BuiltinFn::kConstraintConstant,
                {PathValue(w.Unit(), block, NamedIn(w.Unit(), p.path, block))});
          }},
      place);
}

auto SizeChosenIn(
    const ConstraintWriter& w, const Place& array, hir::TypeId type)
    -> const VariablePlace* {
  const hir::Type& held = w.Lowerer().Owner().Hir().types.Get(type);
  if (!held.Is<hir::DynamicArrayType>() && !held.Is<hir::QueueType>()) {
    return nullptr;
  }
  return std::get_if<VariablePlace>(&array);
}

auto WhereSizeIsOpen(
    const ConstraintWriter& w, const Place& array, hir::TypeId type,
    const SizedStatement& open, const PartStatement& closed)
    -> diag::Result<void> {
  const VariablePlace* sized = SizeChosenIn(w, array, type);
  if (sized == nullptr) {
    return closed(w);
  }
  const mir::ExprId is_open = w.Call(
      BuiltinFn::kConstraintSizeOpen,
      {w.Problem(), ReferenceTo(w, *sized).Reference(w.Block())},
      w.Unit().builtins.machine_bool);
  return WhereHolds(
      w, is_open, [&](const ConstraintWriter& at) { return open(at, *sized); },
      closed);
}

auto SizeTerm(const ConstraintWriter& w, const VariablePlace& array)
    -> mir::ExprId {
  const NamedReference named = ReferenceTo(w, array);
  return w.Term(
      BuiltinFn::kConstraintArraySize,
      {named.Reference(w.Block()), SizeNow(w, named)});
}

auto HoldsTerm(
    const ConstraintWriter& w, const VariablePlace& array, mir::ExprId position)
    -> mir::ExprId {
  return w.Term(
      BuiltinFn::kConstraintHolds,
      {ReferenceTo(w, array).Reference(w.Block()), position});
}

auto PastStorageTerm(const ConstraintWriter& w, const VariablePlace& array)
    -> mir::ExprId {
  return w.Term(
      BuiltinFn::kConstraintPastStorage,
      {ReferenceTo(w, array).Reference(w.Block())});
}

auto PastStorageRead(
    const ConstraintWriter& w, const VariablePlace& array, mir::LocalId absent)
    -> mir::ExprId {
  const mir::ExprId past = PastStorageTerm(w, array);
  return w.Term(
      BuiltinFn::kConstraintSelect,
      {past, w.Term(BuiltinFn::kConstraintUnknown, {w.ReadTerm(absent)}),
       w.ReadTerm(absent)});
}

void IterationWaits(const ConstraintWriter& w, const VariablePlace& array) {
  w.Effect(
      BuiltinFn::kConstraintIterate,
      {ReferenceTo(w, array).Reference(w.Block())});
}

auto DistItemBounds(
    const ConstraintWriter& w, hir::ExprId subject, hir::ExprId value)
    -> diag::Result<std::pair<mir::ExprId, mir::ExprId>> {
  const std::int64_t width = WidthOf(w, subject);
  // A value is extended to the width compared at as its own type is signed.
  const auto at_width = [&](const SymbolicValue& bound) {
    return w.Term(
        BuiltinFn::kConstraintResize,
        {bound.term, w.Machine(width), w.Bool(IsSignedType(w, bound.type))});
  };
  if (!std::holds_alternative<hir::ValueRangeExpr>(HirExpr(w, value).data)) {
    auto single = ConstraintLowerer(w).LowerOperand(value, w.Frame());
    if (!single) return std::unexpected(std::move(single.error()));
    const mir::LocalId held = w.Bind(at_width(*single));
    return std::pair{w.ReadTerm(held), w.ReadTerm(held)};
  }
  auto bounds = RangeBounds(w, value);
  if (!bounds) return std::unexpected(std::move(bounds.error()));
  const auto bound_at = [&](const std::optional<SymbolicValue>& bound,
                            bool greatest) {
    return bound.has_value() ? at_width(*bound)
                             : SubjectExtremeTerm(w, subject, greatest);
  };
  const mir::ExprId lo = bound_at(bounds->lo, false);
  const mir::ExprId hi = bound_at(bounds->hi, true);
  return std::pair{lo, hi};
}

namespace {

// `what` met in a constraint, where the front end refuses it.
[[noreturn]] void ThrowRefusedInConstraint(std::string_view what) {
  throw InternalError(
      std::format(
          "TermOf: {} in a constraint, which the front end refuses -- please "
          "report this as a bug",
          what));
}

}  // namespace

auto ConditionTerm(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<mir::ExprId> {
  if (IsSolverValue(w, id)) {
    return TermOf(w, id);
  }
  return ComputedTerm(
      w, id, 1, [&](const ConstraintWriter& at) { return TruthTerm(at, id); });
}

auto TermOf(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<mir::ExprId> {
  // An expression no variable of the problem stands in is read as the
  // description is stated (LRM 18.3).
  if (!MentionsVariable(w, id)) {
    return ConstantTerm(w, id);
  }
  if (const std::optional<ReachedPart> part = ReachedPartOf(w, id)) {
    // Where the way to the part selects an element at a position the call
    // may choose or the value may not hold, the term is the one at each
    // position it may take.
    const hir::ExprId name = ReachedNameOf(*part, id);
    if (IsIntegral(w, id)) {
      if (const std::optional<PositionedElement> element =
              PositionedElementOf(w, name)) {
        return ReachedPositionedTerm(
            w, name, *element, WidthOf(w, id),
            [&](const ConstraintWriter& at) { return TermOf(at, id); });
      }
    }
    return std::visit(
        Overloaded{
            [&](const ProblemVariable&) { return VariableTerm(w, id); },
            [&](const ArraySize& p) { return ArraySizeTerm(w, id, p.array); },
            [&](const ReducedElements& p) {
              return ReductionTerm(w, id, p.reduction);
            },
            [&](const HeldPart&) { return HeldPartTerm(w, id); }},
        *part);
  }
  // An operation over a value the solver does not hold -- characters, a
  // handle, an unpacked aggregate -- is no part of what it solves (LRM 18.3):
  // the program computes it, as it computes the answer of a function the
  // program declares.
  if (!ReadsOnlySolverValues(w, id)) {
    return ComputedValueTerm(w, id);
  }
  const hir::Expr& expr = HirExpr(w, id);
  // An operator, a conversion, a concatenation and a pattern mean what they
  // mean wherever they are written, so the program's own lowering of each
  // states which operations it is and which operands are evaluated where, and
  // the solver reads those operations in its terms (LRM 18.3).
  const ConstraintLowerer lowerer(w);
  const WalkFrame at = w.Frame().WithSpan(expr.span);
  const auto term_of =
      [](diag::Result<SymbolicValue> value) -> diag::Result<mir::ExprId> {
    if (!value) return std::unexpected(std::move(value.error()));
    return value->term;
  };
  return std::visit(
      Overloaded{
          [&](const hir::UnaryExpr& e) {
            return term_of(LowerHirUnaryExpr(lowerer, at, e, MirTypeOf(w, id)));
          },
          [&](const hir::BinaryExpr& e) {
            return term_of(
                LowerHirBinaryExpr(lowerer, at, e, MirTypeOf(w, id)));
          },
          [&](const hir::ConditionalExpr& e) {
            return term_of(
                LowerHirConditionalExpr(lowerer, at, e, MirTypeOf(w, id)));
          },
          [&](const hir::ConversionExpr& e) {
            return term_of(
                LowerHirConversionExpr(lowerer, at, e, MirTypeOf(w, id)));
          },
          [&](const hir::InsideExpr& e) {
            return term_of(
                LowerHirInsideExpr(lowerer, at, e, MirTypeOf(w, id)));
          },
          [&](const hir::ConcatExpr& e) {
            return term_of(
                LowerHirIntegralConcatExpr(lowerer, at, e, MirTypeOf(w, id)));
          },
          [&](const hir::ElementSelectExpr& e) -> diag::Result<mir::ExprId> {
            auto whole = TermOf(w, e.base_value);
            if (!whole) return whole;
            auto index = PositionTerm(w, e.index);
            if (!index) return index;
            return PartTerm(
                w, *whole,
                hir::PositionOfIndex(
                    MapOfSelected(w, e.base_value), *index, 0,
                    PositionTermArithmetic(w)),
                WidthOf(w, id));
          },
          [&](const hir::RangeSelectExpr& e) -> diag::Result<mir::ExprId> {
            return SelectTerm(w, id, e);
          },
          [&](const hir::CallExpr& e) { return CallTerm(w, id, e); },
          // A member lies where the packed aggregate's layout puts it (LRM
          // 7.2.1, 7.3.1).
          [&](const hir::MemberAccessExpr& e) -> diag::Result<mir::ExprId> {
            const hir::CompilationUnit& hir = w.Lowerer().Owner().Hir();
            const hir::PackedLayout layout = hir::PackedLayoutOf(
                hir, hir.types.Get(HirExpr(w, e.base_value).type));
            auto whole = TermOf(w, e.base_value);
            if (!whole) return whole;
            const auto bits_of = [&](mir::ExprId value) {
              return PartTerm(
                  w, value,
                  NumberTerm(
                      w,
                      static_cast<std::int64_t>(
                          layout.members.at(e.field_index.value).bit_offset)),
                  WidthOf(w, id));
            };
            if (layout.tag_bits == 0) {
              return bits_of(*whole);
            }
            const mir::LocalId held = w.Bind(*whole);
            return TaggedMemberTerm(
                w, id, held, layout, e.field_index, bits_of(w.ReadTerm(held)));
          },
          // A name, a constant and a property are either a variable of the
          // problem or a value the constraint reads, which are answered above.
          [](const hir::PrimaryExpr&) -> diag::Result<mir::ExprId> {
            throw InternalError(
                "Term: a leaf that is neither a variable nor a value -- please "
                "report this as a bug");
          },
          // An operator with side effects is not allowed (LRM 18.5).
          [](const hir::AssignExpr&) -> diag::Result<mir::ExprId> {
            ThrowRefusedInConstraint("an assignment");
          },
          [](const hir::IncDecExpr&) -> diag::Result<mir::ExprId> {
            ThrowRefusedInConstraint("an increment or a decrement");
          },
          [](const hir::CalleeDefaultExpr&) -> diag::Result<mir::ExprId> {
            throw InternalError(
                "Term: an omitted argument's default stands only in the call "
                "omitting it -- please report this as a bug");
          },
          [](const hir::ConstantExpr&) -> diag::Result<mir::ExprId> {
            throw InternalError(
                "Term: a leaf that is neither a variable nor a value -- please "
                "report this as a bug");
          },
          [](const hir::ElaborationConstantExpr&) -> diag::Result<mir::ExprId> {
            throw InternalError(
                "Term: a leaf that is neither a variable nor a value -- please "
                "report this as a bug");
          },
          [](const hir::ResolvedValueExpr&) -> diag::Result<mir::ExprId> {
            throw InternalError(
                "Term: a leaf that is neither a variable nor a value -- please "
                "report this as a bug");
          },
          [](const hir::ValueRangeExpr&) -> diag::Result<mir::ExprId> {
            throw InternalError(
                "Term: a value range stands only in a set membership or a "
                "distribution, which read its bounds -- please report this as "
                "a bug");
          },
          [](const hir::ClassPropertyAccessExpr&) -> diag::Result<mir::ExprId> {
            throw InternalError(
                "Term: a leaf that is neither a variable nor a value -- please "
                "report this as a bug");
          },
          // A static property or method is the one the value's type fixes,
          // and the value is evaluated only for the error it may meet (LRM
          // 18.5.12); it may be a null handle, since only a member that is not
          // static needs an object (LRM 8.4).
          [&](const hir::StaticMemberAccessExpr& e)
              -> diag::Result<mir::ExprId> {
            auto width = IntegralWidthOf(w, id);
            if (!width) return std::unexpected(std::move(width.error()));
            return ComputedTerm(
                w, e.base_value, *width, [&](const ConstraintWriter& at) {
                  return TermOf(at, e.member);
                });
          },
          [](const hir::InterfaceMemberAccessExpr&)
              -> diag::Result<mir::ExprId> {
            throw InternalError(
                "Term: a leaf that is neither a variable nor a value -- please "
                "report this as a bug");
          },
          [](const hir::InterfaceInstanceAccessExpr&)
              -> diag::Result<mir::ExprId> {
            throw InternalError(
                "Term: an interface instance is no integral value, so only "
                "what the program computes reads one -- please report this as "
                "a bug");
          },
          [](const hir::StreamingConcatExpr&) -> diag::Result<mir::ExprId> {
            throw InternalError(
                "Term: a stream stands only as an operand, where its lowering "
                "states what it is read as -- please report this as a bug");
          },
          [&](const hir::ReplicationExpr& e) {
            return term_of(LowerHirIntegralReplicationExpr(
                lowerer, at, e, MirTypeOf(w, id)));
          },
          [&](const hir::AssignmentPatternExpr& e) {
            return term_of(LowerHirIntegralAssignmentPatternExpr(
                lowerer, at, e, MirTypeOf(w, id)));
          },
          [&](const hir::AssignmentPatternReplicationExpr& e) {
            return term_of(LowerHirIntegralAssignmentPatternReplicationExpr(
                lowerer, at, e, MirTypeOf(w, id)));
          },
          [](const hir::DynamicArrayNewExpr&) -> diag::Result<mir::ExprId> {
            ThrowRefusedInConstraint("a 'new[]' expression");
          },
          [](const hir::ClassNewExpr&) -> diag::Result<mir::ExprId> {
            ThrowRefusedInConstraint("a 'new' expression");
          },
          [](const hir::CopyClassExpr&) -> diag::Result<mir::ExprId> {
            ThrowRefusedInConstraint("a copy of an object");
          },
          [](const hir::AssociativeAssignmentPatternExpr&)
              -> diag::Result<mir::ExprId> {
            throw InternalError(
                "Term: an associative array is no integral value, so only a "
                "call the program computes takes one -- please report this as "
                "a bug");
          },
          [&](const hir::AssignmentPatternKeyedExpr& e) {
            return term_of(LowerHirAssignmentPatternKeyedExpr(
                lowerer, at, e, expr.type, MirTypeOf(w, id)));
          },
          [](const hir::TaggedUnionExpr&) -> diag::Result<mir::ExprId> {
            ThrowRefusedInConstraint("a value of a tagged union type");
          },
          [](const hir::DynamicCastExpr&) -> diag::Result<mir::ExprId> {
            ThrowRefusedInConstraint("a '$cast'");
          },
          [](const hir::CovergroupNewExpr&) -> diag::Result<mir::ExprId> {
            ThrowRefusedInConstraint("a 'new' expression");
          },
          [&](const hir::CovergroupMethodCallExpr&) {
            return ComputedValueTerm(w, id);
          },
          [&](const hir::CovergroupOptionsExpr&) {
            return ComputedValueTerm(w, id);
          },
          [&](const hir::RandomizeExpr&) { return ComputedValueTerm(w, id); },
          [](const hir::RandModeSetExpr&) -> diag::Result<mir::ExprId> {
            ThrowRefusedInConstraint("a call that sets a mode");
          },
          [&](const hir::RandModeGetExpr&) { return ComputedValueTerm(w, id); },
          [](const hir::ConstraintModeSetExpr&) -> diag::Result<mir::ExprId> {
            ThrowRefusedInConstraint("a call that sets a mode");
          },
          [&](const hir::ConstraintModeGetExpr&) {
            return ComputedValueTerm(w, id);
          }},
      expr.data);
}

auto ConstraintLowerer::LowerOperand(hir::ExprId id, WalkFrame frame) const
    -> diag::Result<SymbolicValue> {
  const ConstraintWriter w = writer_->At(frame);
  // A stream has no type of its own (LRM 11.4.14), so the bits its lowering
  // joins are what it is read as.
  if (const auto* stream =
          std::get_if<hir::StreamingConcatExpr>(&HirExpr(w, id).data)) {
    return LowerHirStreamingConcatExpr(
        *this, frame.WithSpan(HirExpr(w, id).span), *stream);
  }
  auto term = TermOf(w, id);
  if (!term) return std::unexpected(std::move(term.error()));
  return SymbolicValue{.term = *term, .type = MirTypeOf(w, id)};
}

auto ConstraintLowerer::LowerNamedOperand(hir::ExprId id, WalkFrame frame) const
    -> diag::Result<SymbolicValue> {
  return LowerOperand(id, std::move(frame));
}

auto ConstraintLowerer::HirExprs() const
    -> const base::Arena<hir::Expr, hir::ExprId>& {
  return writer_->Lowerer().HirExprs();
}

auto ConstraintLowerer::Owner() const -> UnitLowerer& {
  return writer_->Lowerer().Owner();
}

auto ValueRangeBoundsOf(
    const ConstraintLowerer& lowerer, const WalkFrame& frame, hir::ExprId range)
    -> diag::Result<ValueRangeBounds<SymbolicValue>> {
  return RangeBounds(lowerer.writer_->At(frame), range);
}

auto AnyElementMatches(
    const ConstraintLowerer& lowerer, const WalkFrame& frame,
    SymbolicValue left, hir::ExprId array) -> diag::Result<SymbolicValue> {
  const ConstraintWriter w = lowerer.writer_->At(frame);
  auto found = ElementsMatch(w, left, array);
  if (!found) return std::unexpected(std::move(found.error()));
  return SymbolicValue{.term = *found, .type = w.Unit().builtins.bit1};
}

// Each element is written as the bits it spans cleared and its value placed
// there, at the position its index names as a select of the array reads it.
auto ElementsInserted(
    const ConstraintLowerer& lowerer, const WalkFrame& frame,
    std::optional<SymbolicValue> fill, hir::TypeId array_type,
    mir::TypeId result_type,
    std::span<const std::pair<SymbolicValue, SymbolicValue>> inserts)
    -> diag::Result<SymbolicValue> {
  const ConstraintWriter w = lowerer.writer_->At(frame);
  const std::int64_t width = WidthOfType(w, result_type);
  const mir::LocalId value =
      w.Bind(fill.has_value() ? fill->term : NumberTermOfWidth(w, 0, width));
  const hir::PositionMap map =
      hir::PositionMapOf(w.Lowerer().Owner().Hir(), array_type);
  for (const auto& [index, element] : inserts) {
    const mir::LocalId position = w.Bind(
        hir::PositionOfIndex(
            map, AsPosition(w, index), 0, PositionTermArithmetic(w)));
    const auto placed = [&](mir::ExprId bits) {
      return w.Term(
          BuiltinFn::kConstraintShiftLeft,
          {w.Term(
               BuiltinFn::kConstraintResize,
               {bits, w.Machine(width), w.Bool(false)}),
           w.ReadTerm(position)});
    };
    const mir::ExprId spanned = placed(w.Term(
        BuiltinFn::kConstraintBitwiseNot,
        {NumberTermOfWidth(w, 0, WidthOfType(w, element.type))}));
    w.AssignTerm(
        value, w.Term(
                   BuiltinFn::kConstraintBitwiseOr,
                   {w.Term(
                        BuiltinFn::kConstraintBitwiseAnd,
                        {w.ReadTerm(value),
                         w.Term(BuiltinFn::kConstraintBitwiseNot, {spanned})}),
                    placed(element.term)}));
  }
  return SymbolicValue{.term = w.ReadTerm(value), .type = result_type};
}

auto ExpressionPredicate(const ConstraintLowerer& lowerer, hir::ExprId id)
    -> Predicate {
  const ConstraintWriter& writer = *lowerer.writer_;
  return Predicate{
      .type = IsSolverValue(writer, id) ? MirTypeOf(writer, id)
                                        : writer.Unit().builtins.bit1,
      .evaluate = [&lowerer,
                   id](const WalkFrame& at) -> diag::Result<mir::ExprId> {
        return ConditionTerm(lowerer.writer_->At(at), id);
      }};
}

auto ClauseSeriesPredicate(
    const ConstraintLowerer& lowerer, const WalkFrame& declared_in,
    std::span<const hir::ConditionClause> clauses) -> Predicate {
  return SeriesWithoutPatterns(lowerer, declared_in, clauses);
}

}  // namespace lyra::lowering::hir_to_mir
