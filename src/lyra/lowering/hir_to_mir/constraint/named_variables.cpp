#include <algorithm>
#include <cstdint>
#include <expected>
#include <functional>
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

// The size of `array`, of the HIR type `type`, added to what the computation
// `computation` reads where the call may choose it and it is open, and `closed`
// written where it is not (LRM 18.5.11).
auto AddReadOfSizeWhereOpen(
    const ConstraintWriter& w, mir::LocalId computation, const Place& array,
    hir::TypeId type, const PartStatement& closed) -> diag::Result<void> {
  return WhereSizeIsOpen(
      w, array, type,
      [&](const ConstraintWriter& at,
          const VariablePlace& sized) -> diag::Result<void> {
        AddRead(at, computation, SizeTerm(at, sized));
        return {};
      },
      closed);
}

// Each variable of the problem within the variable `place`, of the HIR type
// `type`, added to what the computation `computation` reads (LRM 18.5.11): the
// variable itself where it is integral, each element an unpacked array holds
// once its size is chosen (LRM 18.4), and each member a structure's type
// declares random (LRM 18.4). A string, a handle, a chandle, an event and a
// union are never chosen. `named_at` is where the source names it.
auto AddReadsOfEveryPart(
    const ConstraintWriter& w, mir::LocalId computation, const Place& place,
    hir::TypeId type, source::SpanId named_at) -> diag::Result<void> {
  UnitLowerer& unit_lowerer = w.Lowerer().Owner();
  const hir::Type& held = unit_lowerer.Hir().types.Get(type);
  if (w.Unit().types.Get(unit_lowerer.TranslateType(type)).IsIntegral()) {
    AddRead(w, computation, PlaceTerm(w, place));
    return {};
  }
  // The solver holds no real random variable: a call listing one is refused
  // where it is written, and one whose object declares one refuses as it
  // starts, so no call that goes on chooses a real and nothing waits on one.
  if (held.IsFloating()) {
    return {};
  }
  // An array whose size is open has its size read first; its elements are
  // read once a step has chosen and held it.
  if (held.ContainerElementType().has_value()) {
    return AddReadOfSizeWhereOpen(
        w, computation, place, type, [&](const ConstraintWriter& at) {
          return AtEachElement(
              at, place, type, named_at, [&](const WalkedElement& e) {
                return AddReadsOfEveryPart(
                    *e.writer, computation, e.element, e.element_type,
                    named_at);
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
    if (auto r = AddReadsOfEveryPart(
            w, computation,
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
// asks, may name, added to what the computation `computation` reads (LRM
// 18.5.11): what the index it is reached at reads, and the part at each
// position the index may take. A position the selected value does not hold, and
// a part reached through a handle that is null or as a member its union's tag
// does not name, name no variable. Where which part it is is not known yet,
// what that waits for is read in its place.
auto AddReadsOfNamed(
    const ConstraintWriter& w, mir::LocalId computation, hir::ExprId id)
    -> diag::Result<void>;

// Each variable of the problem `id` names or reads, added to what the
// computation `computation` reads (LRM 18.5.11). The variables are found by the
// text, so one written in a value the frame binds is read all the same.
auto AddReadsIn(
    const ConstraintWriter& w, mir::LocalId computation, hir::ExprId id)
    -> diag::Result<void> {
  if (NamesVariable(w, id) || SizedArray(w, id).has_value()) {
    return AddReadsOfNamed(w, computation, id);
  }
  return AddReadsOfOperands(w, computation, id);
}

auto AddReadsOfNamed(
    const ConstraintWriter& w, mir::LocalId computation, hir::ExprId id)
    -> diag::Result<void> {
  const std::optional<hir::ExprId> sized = SizedArray(w, id);
  // A value the call never chooses is never read, nor reached; only the
  // variables that reaching it reads are.
  if (!sized.has_value() && !MayHoldChosenValue(w, HirExpr(w, id).type)) {
    return AddReadsOfOperands(w, computation, id);
  }
  const hir::ExprId name = sized.value_or(id);
  // An error met in reaching the part is none of what is read; the constraint
  // reading the part meets it.
  const TermStatement waits = [&](const ConstraintWriter& at,
                                  mir::ExprId part) -> diag::Result<void> {
    AddRead(at, computation, part);
    return {};
  };
  const auto where_reachable = [&](const PartStatement& then) {
    return WhereReachable(w, name, 1, then, IgnoringTerm(), waits);
  };
  if (const std::optional<PositionedElement> element =
          PositionedElementOf(w, name)) {
    const PartStatement read = [&](const ConstraintWriter& at) {
      return AddReadsOfNamed(at, computation, id);
    };
    const PartStatement reached =
        [&](const ConstraintWriter& at) -> diag::Result<void> {
      auto array = PlaceOf(at, element->from);
      if (!array) return std::unexpected(std::move(array.error()));
      // Whether the array holds the element is its size's to say, which is
      // read with it and chosen before it (LRM 18.4).
      if (auto r = AddReadOfSizeWhereOpen(
              at, computation, *array, HirExpr(at, element->from).type,
              StatesNothing());
          !r) {
        return r;
      }
      const PositionStatement at_position = [&](const ConstraintWriter& in,
                                                mir::ExprId position) {
        return AtHeldPosition(
            in, *element, *array, position, read, StatesNothing());
      };
      if (element->index.chosen) {
        auto index_term = IndexTerm(at, *element, *array);
        if (!index_term) return std::unexpected(std::move(index_term.error()));
        AddRead(at, computation, at.ReadTerm(*index_term));
        return ByIndexChoice(
            at, element->index.expr, *index_term, 1,
            [&](const ConstraintWriter& in) {
              return AtEachPosition(in, *element, *array, read);
            },
            at_position, waits);
      }
      auto position = PositionReadNow(at, *element, *array);
      if (!position) return std::unexpected(std::move(position.error()));
      return at_position(at, *position);
    };
    return where_reachable(reached);
  }
  if (sized.has_value()) {
    const PartStatement size =
        [&](const ConstraintWriter& at) -> diag::Result<void> {
      auto array = PlaceOf(at, *sized);
      if (!array) return std::unexpected(std::move(array.error()));
      return AddReadOfSizeWhereOpen(
          at, computation, *array, HirExpr(at, *sized).type, StatesNothing());
    };
    return where_reachable(size);
  }
  const PartStatement every =
      [&](const ConstraintWriter& at) -> diag::Result<void> {
    auto place = PlaceOf(at, id);
    if (!place) return std::unexpected(std::move(place.error()));
    const hir::Expr& named = HirExpr(at, id);
    return AddReadsOfEveryPart(at, computation, *place, named.type, named.span);
  };
  return where_reachable(every);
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

// A primary that names no part, held in a local.
auto BindNoPart(const ConstraintWriter& w) -> mir::LocalId {
  return w.Bind(
      w.Unit().builtins.machine_int64,
      w.Term(BuiltinFn::kConstraintPrimaryNoPart, {}));
}

// Each part `id` stands for where `w` is, made one the primary `placed` may
// turn out to be.
auto MayBeEachPartOf(
    const ConstraintWriter& w, mir::LocalId placed, hir::ExprId id,
    const TermStatement& cannot) -> diag::Result<void> {
  std::vector<mir::LocalId> parts;
  if (auto r = PrimariesOf(w, id, parts, cannot); !r) return r;
  for (const mir::LocalId part : parts) {
    w.Effect(
        BuiltinFn::kConstraintPrimaryMayBe,
        {w.ReadTerm(placed), w.ReadTerm(part)});
  }
  return {};
}

// What is stated of the parts a primary may turn out to be, handed the primary.
using PlacedStatement =
    std::function<diag::Result<void>(const ConstraintWriter&, mir::LocalId)>;

// What the primaries of a name are at one position, handed the position as a
// value of the index's type and the list they are added to.
using PositionPrimaries = std::function<diag::Result<void>(
    const ConstraintWriter&, mir::ExprId, std::vector<mir::LocalId>&)>;

// The primaries of a name whose way takes a select at `position`, whose term
// `term` holds: where the call chooses it, one primary the call places, `each`
// stating the parts it may turn out to be, and otherwise those at the one
// position it is.
auto PrimariesByChoice(
    const ConstraintWriter& w, hir::ExprId position, mir::LocalId term,
    const PlacedStatement& each, const PositionPrimaries& at_position,
    std::vector<mir::LocalId>& out, const TermStatement& cannot)
    -> diag::Result<void> {
  // It names no part where it is bound, which is what each primary of the other
  // branch holds where that branch does not run.
  const mir::LocalId placed = BindNoPart(w);
  out.push_back(placed);
  return ByIndexChoice(
      w, position, term, 1,
      [&](const ConstraintWriter& at) {
        at.AssignTerm(
            placed,
            at.Term(
                BuiltinFn::kConstraintPrimaryPlacedBy, {at.ReadTerm(term)}));
        return each(at, placed);
      },
      [&](const ConstraintWriter& at, mir::ExprId held) -> diag::Result<void> {
        std::vector<mir::LocalId> reached;
        if (auto r = at_position(at, held, reached); !r) return r;
        HoistPrimaries(w, at, reached, placed, out);
        return {};
      },
      cannot);
}

// The primaries `id` stands for where the name it reaches its part by is
// reached through `element`: at a position, those of the part there, where the
// selected value holds the position, and otherwise a run of no bits of the
// variable the value lies in, which overlaps only that variable whole, since a
// position the value does not hold names no storage (LRM 7.4.5, 7.8.7).
auto PrimariesThroughElement(
    const ConstraintWriter& w, hir::ExprId id, const PositionedElement& element,
    std::vector<mir::LocalId>& out, const TermStatement& cannot)
    -> diag::Result<void> {
  auto array = PlaceOf(w, element.from);
  if (!array) return std::unexpected(std::move(array.error()));
  // A value no variable is holds no part a primary names.
  const mir::LocalId none = w.Bind(
      w.Unit().builtins.machine_int64,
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
  const PositionPrimaries at_position = [&](const ConstraintWriter& at,
                                            mir::ExprId position,
                                            std::vector<mir::LocalId>& there) {
    return AtHeldPosition(
        at, element, *array, position,
        [&](const ConstraintWriter& in) -> diag::Result<void> {
          std::vector<mir::LocalId> held;
          if (auto r = PrimariesOf(in, id, held, cannot); !r) return r;
          HoistPrimaries(at, in, held, none, there);
          return {};
        },
        StatesNothing());
  };
  if (!element.index.chosen) {
    auto position = PositionReadNow(w, element, *array);
    if (!position) return std::unexpected(std::move(position.error()));
    return at_position(w, *position, out);
  }
  auto index_term = IndexTerm(w, element, *array);
  if (!index_term) return std::unexpected(std::move(index_term.error()));
  return PrimariesByChoice(
      w, element.index.expr, *index_term,
      [&](const ConstraintWriter& at,
          mir::LocalId placed) -> diag::Result<void> {
        auto each = AtEachPosition(
            at, element, *array, [&](const ConstraintWriter& in) {
              return MayBeEachPartOf(in, placed, id, cannot);
            });
        if (!each) return each;
        // An element past those the array holds now is one its size may give
        // it.
        return WhereSizeIsOpen(
            at, *array, HirExpr(at, element.from).type,
            [&](const ConstraintWriter& in,
                const VariablePlace&) -> diag::Result<void> {
              in.Effect(
                  BuiltinFn::kConstraintPrimaryMayBe,
                  {in.ReadTerm(placed), in.ReadTerm(none)});
              return {};
            },
            StatesNothing());
      },
      at_position, out, cannot);
}

// The primaries `id` stands for where the select `bits` on the way to it takes
// bits of an integral value at a position the call may choose: they may be any
// of the value's.
auto PrimariesThroughBits(
    const ConstraintWriter& w, hir::ExprId id, const PositionedElement& bits,
    std::vector<mir::LocalId>& out, const TermStatement& cannot)
    -> diag::Result<void> {
  auto position = TermOf(w, bits.index.expr);
  if (!position) return std::unexpected(std::move(position.error()));
  return PrimariesByChoice(
      w, bits.index.expr, w.Bind(w.Unit().builtins.machine_int64, *position),
      [&](const ConstraintWriter& at, mir::LocalId placed) {
        return MayBeEachPartOf(at, placed, bits.from, cannot);
      },
      [&](const ConstraintWriter& at, mir::ExprId held,
          std::vector<mir::LocalId>& there) {
        return WithBound(
            at, bits.index.expr, held, [&](const ConstraintWriter& in) {
              return PrimariesOf(in, id, there, cannot);
            });
      },
      out, cannot);
}

// The primaries `id` stands for, where the name reaching its part is reached
// up to the element whose position may vary; what lies past that element is
// reached at each position.
auto PrimariesReached(
    const ConstraintWriter& w, hir::ExprId id, std::vector<mir::LocalId>& out,
    const TermStatement& cannot) -> diag::Result<void> {
  const hir::ExprId name = SizedArray(w, id).value_or(id);
  if (const std::optional<PositionedElement> element =
          PositionedElementOf(w, name)) {
    return PrimariesThroughElement(w, id, *element, out, cannot);
  }
  if (const std::optional<PositionedElement> bits = ChosenSelectOf(w, name)) {
    return PrimariesThroughBits(w, id, *bits, out, cannot);
  }
  mir::CompilationUnit& unit = w.Unit();
  const auto bind = [&](const AccessPath& at) {
    return ReferenceBound(w, at).Reference(w.Block());
  };
  const auto add = [&](BuiltinFn fn, std::vector<mir::ExprId> operands) {
    out.push_back(
        w.Bind(unit.builtins.machine_int64, w.Term(fn, std::move(operands))));
  };
  const auto every_part = [&](const AccessPath& at) {
    add(BuiltinFn::kConstraintPrimaryEveryPart, {bind(DeclaredVariableOf(at))});
  };
  // A member of a tagged union lies under the union's tag, not in storage of
  // its own, so no reference names it (LRM 7.3.2, 13.5.2).
  const auto lent = [](const AccessPath& storage) {
    return LendableSteps(storage) == storage.descent.size();
  };
  const auto array_part = [&](const StorageNamed& array, BuiltinFn part) {
    add(part, {bind(DeclaredVariableOf(array.settled)), bind(array.settled)});
  };
  if (const std::optional<hir::ExprId> array = SizedArray(w, id)) {
    auto named = NameStorage(w, *array);
    if (!named) return std::unexpected(std::move(named.error()));
    if (!lent(named->storage)) {
      every_part(named->settled);
      return {};
    }
    array_part(*named, BuiltinFn::kConstraintPrimarySize);
    return {};
  }
  auto named = NameStorage(w, id);
  if (!named) return std::unexpected(std::move(named.error()));
  if (lent(named->storage) &&
      IsDynamicArrayOrQueueOfNumbers(w, HirExpr(w, id).type)) {
    array_part(*named, BuiltinFn::kConstraintPrimarySize);
    array_part(*named, BuiltinFn::kConstraintPrimaryElements);
    return {};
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
  add(BuiltinFn::kConstraintPrimaryBits,
      {first, count, bind(DeclaredVariableOf(named->settled)),
       bind(named->storage)});
  return {};
}

}  // namespace

void AddRead(
    const ConstraintWriter& w, mir::LocalId computation, mir::ExprId read) {
  w.Effect(
      BuiltinFn::kConstraintComputationReads, {w.ReadTerm(computation), read});
}

auto AddReadsOfOperands(
    const ConstraintWriter& w, mir::LocalId computation, hir::ExprId id)
    -> diag::Result<void> {
  for (const hir::ExprId operand : Operands(w, id)) {
    if (auto r = AddReadsIn(w, computation, operand); !r) return r;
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
    const TermStatement& cannot) -> diag::Result<void> {
  const hir::ExprId name = SizedArray(w, id).value_or(id);
  if (!ReachingEvaluates(w, name)) {
    return PrimariesReached(w, id, out, cannot);
  }
  const mir::LocalId none = BindNoPart(w);
  return WhereReachable(
      w, name, 1,
      [&](const ConstraintWriter& at) -> diag::Result<void> {
        std::vector<mir::LocalId> reached;
        if (auto r = PrimariesReached(at, id, reached, cannot); !r) return r;
        HoistPrimaries(w, at, reached, none, out);
        return {};
      },
      IgnoringTerm(), cannot);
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
    if (auto r = PrimariesOf(w, id, out, IgnoringTerm()); !r) return r;
    return at_positions(*array);
  }
  if (const std::optional<Reduction> reduction = ReducedArray(w, id)) {
    if (auto r = PrimariesOf(w, reduction->array, out, IgnoringTerm()); !r) {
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
  } else if (auto r = PrimariesOf(w, id, out, IgnoringTerm()); !r) {
    return r;
  }
  return at_positions(id);
}

}  // namespace lyra::lowering::hir_to_mir
