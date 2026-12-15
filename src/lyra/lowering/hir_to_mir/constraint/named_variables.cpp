#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/component_index.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/place.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_definition.hpp"
#include "lyra/hir/with_clause_depth.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/constraint/constraint_writer.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/random_qualifier.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

using support::BuiltinFn;

// The size of `array`, an array whose size the call chooses, wanted ahead of
// the constraints it enters (LRM 18.5.11).
auto WantSize(const ConstraintWriter& w, const VariablePlace& array)
    -> diag::Result<void> {
  w.Effect(BuiltinFn::kConstraintWant, {SizeTerm(w, array)});
  return {};
}

// Each variable of the problem within the variable `place`, of the HIR type
// `type`, wanted ahead of the constraints it enters (LRM 18.5.11): the variable
// itself where it is integral, each element an unpacked array holds once its
// size is chosen (LRM 18.4), and each member a structure's type declares
// random (LRM 18.4). A string, a handle, a chandle, an event and a union are
// never chosen. `named_at` is where the source names it.
auto WantEveryPart(
    const ConstraintWriter& w, const Place& place, hir::TypeId type,
    source::SpanId named_at) -> diag::Result<void> {
  UnitLowerer& unit_lowerer = w.Lowerer().Owner();
  const hir::Type& held = unit_lowerer.Hir().types.Get(type);
  if (w.Unit().types.Get(unit_lowerer.TranslateType(type)).IsIntegral()) {
    w.Effect(BuiltinFn::kConstraintWant, {PlaceTerm(w, place)});
    return {};
  }
  // The solver holds no real random variable: a call listing one is refused
  // where it is written, and one whose object declares one refuses as it
  // starts, so no call that goes on chooses a real and nothing waits on one.
  if (held.IsFloating()) {
    return {};
  }
  // An array whose size is open has its size wanted first; its elements are
  // wanted once a step has chosen and held it.
  if (held.ContainerElementType().has_value()) {
    return WhereSizeIsOpen(
        w, place, type, WantSize, [&](const ConstraintWriter& at) {
          return AtEachElement(
              at, place, type, named_at, [&](const WalkedElement& e) {
                return WantEveryPart(
                    *e.writer, e.element, e.element_type, named_at);
              });
        });
  }
  const auto* structure_type = held.As<hir::UnpackedStructType>();
  if (structure_type == nullptr) {
    return {};
  }
  const hir::UnpackedStructDefinition& structure =
      unit_lowerer.Hir().DefinitionOf(*structure_type);
  for (std::uint32_t i = 0; i < structure.fields.size(); ++i) {
    const hir::UnpackedAggregateField& member = structure.fields[i];
    if (!support::IsRandom(member.random)) {
      continue;
    }
    if (auto r = WantEveryPart(
            w,
            FieldPlace(
                w, place, type, base::ComponentIndex{.value = i}, member.type),
            member.type, named_at);
        !r) {
      return r;
    }
  }
  return {};
}

// Each variable of the problem the part `id`, or the array whose size `id`
// asks, may name, wanted ahead of the constraints it enters (LRM 18.5.11): the
// variables an index it is reached at reads, and the part at each position the
// index may take. A position the selected value does not hold, a part reached
// through a handle that is null or as a member its union's tag does not name,
// and one reached at a position that cannot be evaluated name no variable.
auto WantNamed(const ConstraintWriter& w, hir::ExprId id) -> diag::Result<void>;

// Each variable of the problem `id` names or reads, wanted ahead of the
// constraints it enters (LRM 18.5.11). The variables are found by the text, so
// one written in a value the frame binds is wanted all the same.
auto WantVariablesIn(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<void> {
  if (NamesVariable(w, id) || SizedArray(w, id).has_value()) {
    return WantNamed(w, id);
  }
  return WantVariables(w, id);
}

// The size of `array`, which the HIR expression `named` names, wanted where
// the call chooses it.
auto WantSizeWhereOpen(
    const ConstraintWriter& w, const Place& array, hir::ExprId named)
    -> diag::Result<void> {
  return WhereSizeIsOpen(
      w, array, HirExpr(w, named).type, WantSize, StatesNothing());
}

auto WantNamed(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<void> {
  const std::optional<hir::ExprId> sized = SizedArray(w, id);
  // A value the call never chooses is never wanted, nor reached; only the
  // variables the positions it is selected at are written with are.
  if (!sized.has_value() && !MayHoldChosenValue(w, HirExpr(w, id).type)) {
    return WantVariables(w, id);
  }
  const hir::ExprId name = sized.value_or(id);
  if (const std::optional<PositionedElement> element =
          PositionedElementOf(w, name)) {
    if (auto r = WantVariablesIn(w, element->index.expr); !r) return r;
    const PartStatement want = [&](const ConstraintWriter& at) {
      return WantNamed(at, id);
    };
    const PartStatement reached =
        [&](const ConstraintWriter& at) -> diag::Result<void> {
      auto array = PlaceOf(at, element->from);
      if (!array) return std::unexpected(std::move(array.error()));
      // Whether the array holds the element is its size's to say, which is
      // wanted with it and chosen before it (LRM 18.4).
      if (auto r = WantSizeWhereOpen(at, *array, element->from); !r) {
        return r;
      }
      const PositionStatement at_position = [&](const ConstraintWriter& in,
                                                mir::ExprId position) {
        return AtHeldPosition(
            in, *element, *array, position, want, StatesNothing());
      };
      if (element->index.chosen) {
        auto index_term = IndexTerm(at, *element, *array);
        if (!index_term) return std::unexpected(std::move(index_term.error()));
        return ByIndexChoice(
            at, *element, *index_term,
            [&](const ConstraintWriter& in) {
              return AtEachPosition(in, *element, *array, want);
            },
            at_position);
      }
      auto position = PositionReadNow(at, *element, *array);
      if (!position) return std::unexpected(std::move(position.error()));
      return at_position(at, *position);
    };
    // What the name cannot reach is not wanted; the constraint reading it
    // meets the error.
    return WhereReachable(w, name, reached, StatesNoError(), StatesNoError());
  }
  if (sized.has_value()) {
    const PartStatement size =
        [&](const ConstraintWriter& at) -> diag::Result<void> {
      auto array = PlaceOf(at, *sized);
      if (!array) return std::unexpected(std::move(array.error()));
      return WantSizeWhereOpen(at, *array, *sized);
    };
    return WhereReachable(w, *sized, size, StatesNoError(), StatesNoError());
  }
  // What the name cannot reach is not wanted; the constraint reading it meets
  // the error.
  const PartStatement every =
      [&](const ConstraintWriter& at) -> diag::Result<void> {
    auto place = PlaceOf(at, id);
    if (!place) return std::unexpected(std::move(place.error()));
    const hir::Expr& named = HirExpr(at, id);
    return WantEveryPart(at, *place, named.type, named.span);
  };
  return WhereReachable(w, id, every, StatesNoError(), StatesNoError());
}

// Whether anything under the expression is an element or an index a `with`
// clause around it binds (LRM 7.12.4, 18.5.7.2). One a clause within it binds
// is that clause's own, as a closure's parameter is no variable it captures,
// so `opened` holds the clauses entered on the way down.
auto ReadsIterationAround(
    const ConstraintWriter& w, hir::ExprId id,
    std::vector<hir::WithClauseDepth>& opened) -> bool {
  const hir::Expr& expr = HirExpr(w, id);
  if (const auto* primary = std::get_if<hir::PrimaryExpr>(&expr.data)) {
    const auto* bound = std::get_if<hir::IterationBindingRef>(&primary->data);
    return bound != nullptr && !std::ranges::contains(opened, bound->clause);
  }
  const hir::WithClause* clause = nullptr;
  if (const auto* call = std::get_if<hir::CallExpr>(&expr.data)) {
    if (const auto* method =
            std::get_if<hir::ArrayIteratorMethodRef>(&call->callee);
        method != nullptr && method->with_clause.has_value()) {
      clause = &*method->with_clause;
    }
  }
  return std::ranges::any_of(Operands(w, id), [&](hir::ExprId operand) {
    if (clause == nullptr || operand != clause->expr) {
      return ReadsIterationAround(w, operand, opened);
    }
    opened.push_back(clause->depth);
    const bool reads = ReadsIterationAround(w, operand, opened);
    opened.pop_back();
    return reads;
  });
}

auto ReadsIteration(const ConstraintWriter& w, hir::ExprId id) -> bool {
  std::vector<hir::WithClauseDepth> opened;
  return ReadsIterationAround(w, id, opened);
}

// The value the selects reaching `id` select from at a position a reduction's
// `with` clause binds, the innermost such select's, where one does: the part
// they reach is a different one for each element, and lies in that value.
auto SelectedPerElement(const ConstraintWriter& w, hir::ExprId id)
    -> std::optional<hir::ExprId> {
  std::optional<hir::ExprId> found;
  for (const hir::Projection& projection : ReachOf(w, id).projections) {
    if (std::ranges::any_of(
            PositionsOf(w, projection), [&](const Position& position) {
              return ReadsIteration(w, position.expr);
            })) {
      found = projection.from;
    }
  }
  return found;
}

// Each primary `reached` holds, made where `at` is, copied into a local of
// `w`'s block, which holds the primary `otherwise` holds where `at`'s block
// does not run.
void HoistPrimaries(
    const ConstraintWriter& w, const ConstraintWriter& at,
    std::span<const mir::LocalId> reached, mir::LocalId otherwise,
    std::vector<mir::LocalId>& out) {
  for (const mir::LocalId primary : reached) {
    out.push_back(
        w.Bind(w.Unit().builtins.machine_int64, w.ReadTerm(otherwise)));
    at.AssignTerm(out.back(), at.ReadTerm(primary));
  }
}

// The primaries `id` stands for where the name it reaches its part by is
// reached through `element`, at the position its index holds as the
// description is stated: those of the part there, where the selected value
// holds the position, and otherwise a run of no bits of the variable the value
// lies in, which overlaps only that variable whole, since a position the value
// does not hold names no storage (LRM 7.4.5, 7.8.7). Where the call may choose
// the index, each is placed by it.
auto PrimariesAtPosition(
    const ConstraintWriter& w, hir::ExprId id, const PositionedElement& element,
    std::vector<mir::LocalId>& out, const ErrorStatement& cannot)
    -> diag::Result<void> {
  const mir::TypeId term_type = w.Unit().builtins.machine_int64;
  auto array = PlaceOf(w, element.from);
  if (!array) return std::unexpected(std::move(array.error()));
  // A value no variable is holds no part a primary names.
  const mir::LocalId none = w.Bind(
      term_type,
      std::visit(
          Overloaded{
              [&](const VariablePlace& variable) {
                const NamedReference declared = ReferenceBound(
                    w, DeclaredVariableOf(
                           NamedIn(w.Unit(), variable.path, w.Block())));
                return w.Term(
                    BuiltinFn::kConstraintPrimaryBits,
                    {w.Machine(0), w.Machine(0), declared.Reference(w.Block()),
                     declared.Reference(w.Block())});
              },
              [&](const ValuePlace&) {
                return w.Term(BuiltinFn::kConstraintPrimaryNoPart, {});
              }},
          *array));
  auto position = PositionReadNow(w, element, *array);
  if (!position) return std::unexpected(std::move(position.error()));
  const std::size_t first = out.size();
  auto stated = AtHeldPosition(
      w, element, *array, *position,
      [&](const ConstraintWriter& at) -> diag::Result<void> {
        std::vector<mir::LocalId> held;
        if (auto r = PrimariesOf(at, id, held, cannot); !r) return r;
        HoistPrimaries(w, at, held, none, out);
        return {};
      },
      StatesNothing());
  if (!stated) return stated;
  if (!element.index.chosen) {
    return {};
  }
  auto placing = IndexTerm(w, element, *array);
  if (!placing) return std::unexpected(std::move(placing.error()));
  for (std::size_t i = first; i < out.size(); ++i) {
    w.Effect(
        BuiltinFn::kConstraintPrimaryPlacedBy,
        {w.ReadTerm(out[i]), w.ReadTerm(*placing)});
  }
  return {};
}

// The primaries `id` stands for, where the name reaching its part is reached
// up to the element whose position may vary; what lies past that element is
// reached at each position, `cannot` handed the error where it cannot be.
auto PrimariesReached(
    const ConstraintWriter& w, hir::ExprId id, std::vector<mir::LocalId>& out,
    const ErrorStatement& cannot) -> diag::Result<void> {
  const hir::ExprId name = SizedArray(w, id).value_or(id);
  if (const std::optional<PositionedElement> element =
          PositionedElementOf(w, name)) {
    return PrimariesAtPosition(w, id, *element, out, cannot);
  }
  mir::CompilationUnit& unit = w.Unit();
  const auto bind = [&](const AccessPath& at) {
    return ReferenceBound(w, at).Reference(w.Block());
  };
  const auto add = [&](BuiltinFn fn, std::vector<mir::ExprId> operands) {
    out.push_back(
        w.Bind(unit.builtins.machine_int64, w.Term(fn, std::move(operands))));
    return out.back();
  };
  const auto every_part = [&](const AccessPath& at) {
    add(BuiltinFn::kConstraintPrimaryEveryPart, {bind(DeclaredVariableOf(at))});
  };
  const auto placed_by = [&](mir::LocalId primary,
                             hir::ExprId reached) -> diag::Result<void> {
    for (const Position& position : PositionsOf(w, ReachOf(w, reached))) {
      if (!position.chosen) {
        continue;
      }
      auto term = TermOf(w, position.expr);
      if (!term) return std::unexpected(std::move(term.error()));
      w.Effect(
          BuiltinFn::kConstraintPrimaryPlacedBy, {w.ReadTerm(primary), *term});
    }
    return {};
  };
  // A member of a tagged union lies under the union's tag, not in storage of
  // its own, so no reference names it (LRM 7.3.2, 13.5.2).
  const auto lent = [](const AccessPath& storage) {
    return LendableSteps(storage) == storage.descent.size();
  };
  // The part `part` of the array `array` names, placed by the positions the
  // name `reached` is reached at.
  const auto array_part = [&](const StorageNamed& array, hir::ExprId reached,
                              BuiltinFn part) {
    return placed_by(
        add(part,
            {bind(DeclaredVariableOf(array.settled)), bind(array.settled)}),
        reached);
  };
  if (const std::optional<hir::ExprId> array = SizedArray(w, id)) {
    auto named = NameStorage(w, *array);
    if (!named) return std::unexpected(std::move(named.error()));
    if (!lent(named->storage)) {
      every_part(named->settled);
      return {};
    }
    return array_part(*named, *array, BuiltinFn::kConstraintPrimarySize);
  }
  auto named = NameStorage(w, id);
  if (!named) return std::unexpected(std::move(named.error()));
  if (lent(named->storage) &&
      IsDynamicArrayOrQueueOfNumbers(w, HirExpr(w, id).type)) {
    if (auto size = array_part(*named, id, BuiltinFn::kConstraintPrimarySize);
        !size) {
      return size;
    }
    return array_part(*named, id, BuiltinFn::kConstraintPrimaryElements);
  }
  if (!IsIntegral(w, id)) {
    for (const AccessPath& at :
         VariablesNamed(w, named->settled, HirExpr(w, id).type)) {
      every_part(at);
    }
    return {};
  }
  const mir::Type& stored =
      unit.types.Get(PathValueType(unit, w.Block().Body(), named->storage));
  const bool numbered = !named->bits.has_value() || named->bits->has_value();
  if (!stored.IsIntegral() || !numbered || !lent(named->storage)) {
    every_part(named->settled);
    return {};
  }
  mir::ExprId first = w.Machine(0);
  mir::ExprId count =
      w.Machine(static_cast<std::int64_t>(stored.Integral().bit_width));
  if (named->bits.has_value()) {
    first = (*named->bits)->reached_first;
    count = (*named->bits)->reached_count;
  }
  return placed_by(
      add(BuiltinFn::kConstraintPrimaryBits,
          {first, count, bind(DeclaredVariableOf(named->settled)),
           bind(named->storage)}),
      id);
}

}  // namespace

auto WantVariables(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<void> {
  for (const hir::ExprId operand : Operands(w, id)) {
    if (auto r = WantVariablesIn(w, operand); !r) return r;
  }
  return {};
}

auto NameStorage(const ConstraintWriter& w, hir::ExprId id)
    -> diag::Result<StorageNamed> {
  auto place = PlaceOf(w, id);
  if (!place) return std::unexpected(std::move(place.error()));
  AccessPath settled = NamedIn(w.Unit(), PathOf(*place), w.Block());
  AccessPath storage = StorageOf(settled);
  std::optional<std::expected<PositionsOfPart, UnnumberedPart>> bits;
  if (!settled.descent.WithinValue().empty()) {
    bits = PositionsWithinStorage(w.Unit(), w.Frame(), settled);
  }
  return StorageNamed{
      .settled = std::move(settled),
      .storage = std::move(storage),
      .bits = std::move(bits)};
}

auto PrimariesOf(
    const ConstraintWriter& w, hir::ExprId id, std::vector<mir::LocalId>& out,
    const ErrorStatement& cannot) -> diag::Result<void> {
  const hir::ExprId name = SizedArray(w, id).value_or(id);
  if (!ReachingEvaluates(w, name)) {
    return PrimariesReached(w, id, out, cannot);
  }
  const mir::LocalId none = w.Bind(
      w.Unit().builtins.machine_int64,
      w.Term(BuiltinFn::kConstraintPrimaryNoPart, {}));
  return WhereReachable(
      w, name,
      [&](const ConstraintWriter& at) -> diag::Result<void> {
        std::vector<mir::LocalId> reached;
        if (auto r = PrimariesReached(at, id, reached, cannot); !r) return r;
        HoistPrimaries(w, at, reached, none, out);
        return {};
      },
      StatesNoError(), cannot);
}

auto NamedDirectly(
    const ConstraintWriter& w, hir::ExprId id, std::vector<mir::LocalId>& out)
    -> diag::Result<void> {
  const auto at_positions = [&](hir::ExprId reached) -> diag::Result<void> {
    for (const Position& position : PositionsOf(w, ReachOf(w, reached))) {
      if (auto r = NamedDirectly(w, position.expr, out); !r) return r;
    }
    return {};
  };
  if (const std::optional<hir::ExprId> array = SizedArray(w, id)) {
    if (auto r = PrimariesOf(w, id, out, StatesNoError()); !r) return r;
    return at_positions(*array);
  }
  if (const std::optional<Reduction> reduction = ReducedArray(w, id)) {
    if (auto r = PrimariesOf(w, reduction->array, out, StatesNoError()); !r) {
      return r;
    }
    if (auto r = at_positions(reduction->array); !r) return r;
    for (const hir::ExprId operand : Operands(w, id)) {
      if (operand == reduction->array) {
        continue;
      }
      if (auto r = NamedDirectly(w, operand, out); !r) return r;
    }
    return {};
  }
  if (!NamesPartOfVariable(w, id)) {
    for (const hir::ExprId operand : Operands(w, id)) {
      if (!MentionsVariable(w, operand)) {
        continue;
      }
      if (auto r = NamedDirectly(w, operand, out); !r) return r;
    }
    return {};
  }
  if (const std::optional<hir::ExprId> whole = SelectedPerElement(w, id)) {
    if (auto r = NamedDirectly(w, *whole, out); !r) return r;
  } else if (auto r = PrimariesOf(w, id, out, StatesNoError()); !r) {
    return r;
  }
  return at_positions(id);
}

}  // namespace lyra::lowering::hir_to_mir
