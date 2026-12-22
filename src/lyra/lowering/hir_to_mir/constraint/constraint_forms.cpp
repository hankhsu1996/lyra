#include <cstdint>
#include <expected>
#include <functional>
#include <optional>
#include <span>
#include <string>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diag_code.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/failure_context.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/constraint.hpp"
#include "lyra/hir/constraint_id.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/stmt.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/constraint/constraint_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/constraint/constraint_writer.hpp"
#include "lyra/lowering/hir_to_mir/constraint/randomization.hpp"
#include "lyra/lowering/hir_to_mir/expression/operators.hpp"
#include "lyra/lowering/hir_to_mir/predicate.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/statement/foreach.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

using support::BuiltinFn;

// The constraint `constraint` written where `w` is, under `guard`.
auto LowerConstraintInto(
    const ConstraintWriter& w, const hir::Constraint& constraint,
    std::optional<mir::LocalId> guard) -> diag::Result<void>;

// The term of `guard`, or of a guard that always holds where there is none.
auto GuardTerm(const ConstraintWriter& w, std::optional<mir::LocalId> guard)
    -> mir::ExprId {
  return guard.has_value() ? w.ReadTerm(*guard) : NumberTerm(w, 1);
}

// The width of one singular element of the array `array` names, at any depth,
// which must be integral for the solver to hold it.
auto SingularElementWidth(const ConstraintWriter& w, hir::ExprId array)
    -> diag::Result<std::int64_t> {
  UnitLowerer& unit_lowerer = w.Lowerer().Owner();
  const hir::Expr& named = HirExpr(w, array);
  hir::TypeId element = named.type;
  while (const std::optional<hir::TypeId> inner =
             unit_lowerer.Hir().types.Get(element).ContainerElementType()) {
    element = *inner;
  }
  const mir::TypeId type = unit_lowerer.TranslateType(element);
  if (!IsIntegralType(w, type)) {
    return Unsupported(named.span, "an array whose elements are not integral");
  }
  return WidthOfType(w, type);
}

// The primaries `primaries` holds, as the one list a constraint names.
auto PrimaryList(
    const ConstraintWriter& w, std::span<const mir::LocalId> primaries)
    -> mir::ExprId {
  std::vector<mir::ExprId> parts;
  for (const mir::LocalId primary : primaries) {
    parts.push_back(w.ReadTerm(primary));
  }
  return mir::BuildMachineIntArray(w.Unit(), w.Block(), std::move(parts));
}

// The guard of what lies under `condition` where `guard` already holds: both
// true, the condition true as a condition reads a value of its type.
auto GuardWithin(
    const ConstraintWriter& w, std::optional<mir::LocalId> guard,
    SymbolicValue condition) -> mir::LocalId {
  const mir::ExprId truth =
      ConstraintLowerer(w).DomainAt(w.Frame()).Condition(condition).term;
  return w.Bind(
      w.Unit().builtins.machine_int64,
      guard.has_value()
          ? w.Term(
                BuiltinFn::kConstraintLogicalAnd, {w.ReadTerm(*guard), truth})
          : truth);
}

// `then` written where the problem admits `guard`, a term held in a local:
// where the guard can be evaluated and is not false (LRM 18.5.12). Where it is
// false, the constraints under it are eliminated, and none of them is
// evaluated.
auto WhereAdmitted(
    const ConstraintWriter& w, mir::LocalId guard, const PartStatement& then)
    -> diag::Result<void> {
  mir::Block admitted;
  if (auto r = then(w.At(w.Frame().WithBlock(&admitted))); !r) return r;
  w.Block().AppendIfThen(
      w.Call(
          BuiltinFn::kConstraintAdmits, {w.Problem(), w.ReadTerm(guard)},
          w.Unit().builtins.machine_bool),
      std::move(admitted));
  return {};
}

// The constraints under `body`, written where the problem admits `guard`.
auto LowerGuardedInto(
    const ConstraintWriter& w, hir::ConstraintId body, mir::LocalId guard)
    -> diag::Result<void> {
  return WhereAdmitted(w, guard, [&](const ConstraintWriter& admitted) {
    return LowerConstraintInto(admitted, body, guard);
  });
}

// What an iteration over an array whose size is open states, which is that it
// waits until the size is chosen and held (LRM 18.5.7.1).
auto WaitsForSize() -> SizedStatement {
  return [](const ConstraintWriter& w,
            const VariablePlace& sized) -> diag::Result<void> {
    IterationWaits(w, sized);
    return {};
  };
}

// The expressions a constraint `id` states is the conjunction of, each a
// constraint of its own (LRM 18.5): `a && b` holds exactly where both do.
auto Conjuncts(const ConstraintWriter& w, hir::ExprId id)
    -> std::vector<hir::ExprId> {
  const auto* e = std::get_if<hir::BinaryExpr>(&HirExpr(w, id).data);
  if (e == nullptr || e->op != hir::BinaryOp::kLogicalAnd ||
      w.Frame().Binds(id)) {
    return {id};
  }
  return RunOperands(w.Lowerer().HirExprs(), w.Frame(), *e);
}

// The body of `foreach` once for each tuple of indices of the array `array`,
// which `w` reaches, under `guard` (LRM 18.5.7): in the loops a `foreach`
// statement over the array has, over the elements the array holds once a step
// has chosen and held its size, which until then the constraint waits for (LRM
// 18.5.7.1). While it is stated, a read past those elements cannot be
// evaluated.
auto LowerForeachLoopsInto(
    const ConstraintWriter& w, const hir::ForeachConstraint& foreach,
    std::optional<mir::LocalId> guard) -> diag::Result<void> {
  const PartStatement each =
      [&](const ConstraintWriter& at) -> diag::Result<void> {
    auto loops = LowerForeachLoops(
        at.Lowerer(), at.Frame(), std::nullopt, foreach.array,
        foreach.loop_vars,
        [&](const WalkFrame& in, BreakTarget&) -> diag::Result<mir::Block> {
          mir::Block pass;
          if (auto r = LowerConstraintInto(
                  at.Within(in.WithBlock(&pass), foreach.loop_vars),
                  foreach.body, guard);
              !r) {
            return std::unexpected(std::move(r.error()));
          }
          return pass;
        });
    if (!loops) return std::unexpected(std::move(loops.error()));
    at.Block().AppendStmt(*std::move(loops));
    return {};
  };
  // No one storage is the array where the call chooses a position on the way to
  // it, and its indices are then its declaration's, so it has no size to wait
  // for either.
  if (ChosenSelectOf(w, foreach.array).has_value()) {
    return each(w);
  }
  auto array = PlaceOf(w, foreach.array);
  if (!array) return std::unexpected(std::move(array.error()));
  const auto* variable = std::get_if<VariablePlace>(&*array);
  if (variable == nullptr) {
    return each(w);
  }
  return WhereSizeIsOpen(
      w, *array, HirExpr(w, foreach.array).type, WaitsForSize(),
      [&](const ConstraintWriter& at) -> diag::Result<void> {
        at.Effect(
            BuiltinFn::kConstraintEnterIteration,
            {ReferenceTo(at, *variable).Reference(at.Block())});
        if (auto r = each(at); !r) return r;
        at.Effect(BuiltinFn::kConstraintLeaveIteration, {});
        return {};
      });
}

// `foreach` written where `w` is, under `guard`, and `missing` where its array
// is reached through a read that finds nothing.
auto LowerForeachInto(
    const ConstraintWriter& w, const hir::ForeachConstraint& foreach,
    std::optional<mir::LocalId> guard, const TermStatement& missing)
    -> diag::Result<void>;

// `foreach` where `entry`, on the way to its array, is an element of an
// associative array at a key the call does not choose: iterated with `entry`
// standing for what a read of it names, so that iterating adds no entry (LRM
// 7.8.7, 7.9.11).
auto LowerForeachThroughEntryInto(
    const ConstraintWriter& w, const hir::ForeachConstraint& foreach,
    const PositionedElement& entry, std::optional<mir::LocalId> guard,
    const TermStatement& missing) -> diag::Result<void> {
  const TermStatement fails = Failing(guard);
  const PartStatement at_key =
      [&](const ConstraintWriter& at) -> diag::Result<void> {
    auto from = PlaceOf(at, entry.from);
    if (!from) return std::unexpected(std::move(from.error()));
    auto key = PositionReadNow(at, entry, *from);
    if (!key) return std::unexpected(std::move(key.error()));
    return WithBound(
        at, entry.index.expr, *key,
        [&](const ConstraintWriter& keyed) -> diag::Result<void> {
          const mir::LocalId absent = keyed.Bind(
              MirTypeOf(keyed, entry.select),
              AbsentElement(keyed, entry, *from));
          auto held = HoldsBoundPosition(keyed, entry, *from);
          if (!held) return std::unexpected(std::move(held.error()));
          return WithEntryOrAbsent(
              keyed, entry, *from, absent, *held,
              [&](const ConstraintWriter& named) {
                return LowerForeachInto(named, foreach, guard, missing);
              });
        });
  };
  return WhereNamed(
      w, entry.from, 1,
      [&](const ConstraintWriter& at) {
        return WhereEvaluable(at, entry.index.expr, at_key, fails);
      },
      missing, fails);
}

// The way to the array is settled one select at a time, the one nearest where
// it begins first. Where the indices are the array's own to say and it is
// reached at a position the call may choose, it is the one at whichever
// position the answer takes: each array some position reaches is iterated under
// the condition that the answer takes that position, and one no object holds
// has no element (LRM 8.4, 18.5.7). At a key an associative array does not hold
// it is the array its `default:` clause gives (LRM 7.9.11), and past any other
// array it is an empty one (LRM 7.4.5). The body is written once, whether the
// position is chosen or is held by then.
auto LowerForeachInto(
    const ConstraintWriter& w, const hir::ForeachConstraint& foreach,
    std::optional<mir::LocalId> guard, const TermStatement& missing)
    -> diag::Result<void> {
  const TermStatement fails = Failing(guard);
  const std::optional<PositionedElement> element =
      ChosenSelectOf(w, foreach.array);
  if (const std::optional<PositionedElement> entry = EntrySelectOf(
          w, element.has_value() ? element->from : foreach.array)) {
    return LowerForeachThroughEntryInto(w, foreach, *entry, guard, missing);
  }
  if (!element.has_value() ||
      !ForeachReadsArray(
          w.Lowerer().Owner(), HirExpr(w, foreach.array).type,
          foreach.loop_vars)) {
    return WhereNamed(
        w, foreach.array, 1,
        [&](const ConstraintWriter& at) {
          return LowerForeachLoopsInto(at, foreach, guard);
        },
        missing, fails);
  }
  const hir::ExprId index = element->index.expr;
  const bool keyed = w.Lowerer()
                         .Owner()
                         .Hir()
                         .types.Get(HirExpr(w, element->from).type)
                         .Is<hir::AssociativeArrayType>();
  const PartStatement at_each_position =
      [&](const ConstraintWriter& at) -> diag::Result<void> {
    auto from = PlaceOf(at, element->from);
    if (!from) return std::unexpected(std::move(from.error()));
    auto index_term = IndexTerm(at, *element, *from);
    if (!index_term) return std::unexpected(std::move(index_term.error()));
    // Where the position is held, the answer takes it, so what reaching the
    // array there meets fails the call.
    auto reached = ByIndexChoice(
        at, index, *index_term, 1, StatesNothing(),
        [&](const ConstraintWriter& held, mir::ExprId position) {
          return WithBound(
              held, index, position, [&](const ConstraintWriter& in) {
                return WhereNamed(
                    in, foreach.array, 1, StatesNothing(), missing, fails);
              });
        },
        fails);
    if (!reached) return reached;
    return WhereKnown(
        at, *index_term,
        [&](const ConstraintWriter& known) -> diag::Result<void> {
          const mir::TypeId term_type = known.Unit().builtins.machine_int64;
          // The array one pass reaches, iterated under the condition the local
          // `taken` holds, while which the index reads as `position` does.
          const auto iterate = [&](const ConstraintWriter& in,
                                   mir::LocalId taken, mir::LocalId position) {
            const mir::LocalId there = GuardWithin(
                in, guard,
                SymbolicValue{
                    .term = in.ReadTerm(taken),
                    .type = in.Unit().builtins.bit1});
            return WhereAdmitted(
                in, there,
                [&](const ConstraintWriter& admitted) -> diag::Result<void> {
                  admitted.Effect(
                      BuiltinFn::kConstraintEnterAssumption,
                      {admitted.ReadTerm(*index_term),
                       admitted.ReadTerm(position)});
                  if (auto r = LowerForeachInto(
                          admitted, foreach, there, IgnoringTerm());
                      !r) {
                    return r;
                  }
                  admitted.Effect(BuiltinFn::kConstraintLeaveAssumption, {});
                  return {};
                });
          };
          const auto takes = [&](const ConstraintWriter& in,
                                 mir::LocalId position) {
            return in.Term(
                BuiltinFn::kConstraintEqual,
                {in.ReadTerm(*index_term), in.ReadTerm(position)});
          };
          if (!keyed) {
            return AtEachPosition(
                known, *element, *from,
                [&](const ConstraintWriter& in) -> diag::Result<void> {
                  auto here = TermOf(in, index);
                  if (!here) return std::unexpected(std::move(here.error()));
                  const mir::LocalId position = in.Bind(term_type, *here);
                  return iterate(
                      in, in.Bind(term_type, takes(in, position)), position);
                });
          }
          // Whether the answer takes none of the keys visited so far, which is
          // what the pass for a key not held is stated under; the index is then
          // no one key, and reads as itself.
          const mir::LocalId none =
              known.Bind(term_type, NumberTermOfWidth(known, 1, 1));
          return AtEachEntryAndAbsent(
              known, *element, *from,
              [&](const ConstraintWriter& in,
                  mir::LocalId held) -> diag::Result<void> {
                const mir::LocalId taken =
                    in.Bind(term_type, in.ReadTerm(none));
                const mir::LocalId position =
                    in.Bind(term_type, in.ReadTerm(*index_term));
                auto entry = WhereHolds(
                    in,
                    in.Block().ReadLocal(held, in.Unit().builtins.machine_bool),
                    [&](const ConstraintWriter& at) -> diag::Result<void> {
                      auto here = TermOf(at, index);
                      if (!here)
                        return std::unexpected(std::move(here.error()));
                      at.AssignTerm(position, *here);
                      at.AssignTerm(taken, takes(at, position));
                      at.AssignTerm(
                          none, at.Term(
                                    BuiltinFn::kConstraintLogicalAnd,
                                    {at.ReadTerm(none),
                                     at.Term(
                                         BuiltinFn::kConstraintLogicalNot,
                                         {at.ReadTerm(taken)})}));
                      return {};
                    },
                    StatesNothing());
                if (!entry) return entry;
                return iterate(in, taken, position);
              });
        },
        StatesNothing());
  };
  // Which arrays the positions reach is not settled while the size of what
  // holds them is open.
  return WhereNamed(
      w, element->from, 1,
      [&](const ConstraintWriter& at) -> diag::Result<void> {
        auto from = PlaceOf(at, element->from);
        if (!from) return std::unexpected(std::move(from.error()));
        return WhereSizeIsOpen(
            at, *from, HirExpr(at, element->from).type, WaitsForSize(),
            at_each_position);
      },
      missing, fails);
}

auto LowerConstraintInto(
    const ConstraintWriter& w, const hir::Constraint& constraint,
    std::optional<mir::LocalId> guard) -> diag::Result<void> {
  return std::visit(
      Overloaded{
          [&](const hir::ConstraintList& c) -> diag::Result<void> {
            for (const hir::ConstraintId item : c.items) {
              if (auto r = LowerConstraintInto(w, item, guard); !r) return r;
            }
            return {};
          },
          // LRM 18.5.13.2: a soft constraint names what its own expression
          // reads, never the condition it is under. One whose expression is
          // false is never kept, and one that cannot be evaluated fails the
          // call (LRM 18.5.12), so either is stated no further.
          [&](const hir::ExpressionConstraint& c) -> diag::Result<void> {
            // Each conjunct is evaluated where none before it is held false,
            // and where one is, the conjunction is false whatever the others
            // give, an evaluation error included, as `&&` is (LRM 18.5.12,
            // Figure 18-3); otherwise each is a constraint of its own.
            if (!c.is_soft) {
              const ConstraintLowerer lowerer(w);
              std::vector<Predicate> conjuncts;
              for (const hir::ExprId conjunct : Conjuncts(w, c.condition)) {
                conjuncts.push_back(ExpressionPredicate(lowerer, conjunct));
              }
              auto searched = SearchTerms(w, SettledBy::kFalseTerm, conjuncts);
              if (!searched) {
                return std::unexpected(std::move(searched.error()));
              }
              const auto require = [&](std::span<const mir::LocalId> terms) {
                return [&, terms](
                           const ConstraintWriter& at) -> diag::Result<void> {
                  for (const mir::LocalId term : terms) {
                    at.Effect(
                        BuiltinFn::kConstraintRequire,
                        {Guarded(at, guard, at.ReadTerm(term))});
                  }
                  return {};
                };
              };
              return WhereHolds(
                  w, HeldAs(w, w.ReadTerm(searched->answer), false),
                  require(std::span(&searched->answer, 1)),
                  require(searched->operands));
            }
            auto term = ConditionTerm(w, c.condition);
            if (!term) return std::unexpected(std::move(term.error()));
            const mir::LocalId held =
                w.Bind(w.Unit().builtins.machine_int64, *term);
            return WhereAdmitted(
                w, held, [&](const ConstraintWriter& at) -> diag::Result<void> {
                  std::vector<mir::LocalId> named;
                  if (auto r = NamedDirectly(at, c.condition, named); !r) {
                    return r;
                  }
                  at.Effect(
                      BuiltinFn::kConstraintPrefer,
                      {Guarded(at, guard, at.ReadTerm(held)),
                       PrimaryList(at, named)});
                  return {};
                });
          },
          // LRM 18.5.3: each item's bounds at the subject's width, compared
          // as the subject is, and its weight as the value it reads. A soft
          // one names its subject and what its items read (LRM 18.5.13.2).
          [&](const hir::DistConstraint& c) -> diag::Result<void> {
            auto subject = TermOf(w, c.subject);
            if (!subject) return std::unexpected(std::move(subject.error()));
            std::vector<mir::ExprId> operands{
                *subject, GuardTerm(w, guard), w.Bool(IsSigned(w, c.subject))};
            if (c.is_soft) {
              std::vector<hir::ExprId> read{c.subject};
              for (const hir::DistItem& item : c.items) {
                read.push_back(item.value);
                if (item.weight.has_value()) read.push_back(*item.weight);
              }
              if (c.default_weight.has_value()) {
                read.push_back(*c.default_weight);
              }
              std::vector<mir::LocalId> named;
              for (const hir::ExprId expr : read) {
                if (auto r = NamedDirectly(w, expr, named); !r) {
                  return r;
                }
              }
              operands.push_back(PrimaryList(w, named));
            }
            const mir::LocalId distribution = w.Bind(
                w.Unit().builtins.machine_int64,
                w.Term(
                    c.is_soft ? BuiltinFn::kConstraintSoftDistribution
                              : BuiltinFn::kConstraintDistribution,
                    std::move(operands)));
            const auto weight_of = [&](std::optional<hir::ExprId> weight)
                -> diag::Result<mir::ExprId> {
              return weight.has_value()
                         ? TermOf(w, *weight)
                         : diag::Result<mir::ExprId>{NumberTerm(w, 1)};
            };
            for (const hir::DistItem& item : c.items) {
              auto bounds = DistItemBounds(w, c.subject, item.value);
              if (!bounds) return std::unexpected(std::move(bounds.error()));
              auto weight = weight_of(item.weight);
              if (!weight) return std::unexpected(std::move(weight.error()));
              w.Effect(
                  BuiltinFn::kConstraintDistributionItem,
                  {w.ReadTerm(distribution), bounds->first, bounds->second,
                   *weight, w.Bool(!item.weight_per_range)});
            }
            if (c.default_weight.has_value()) {
              auto weight = weight_of(c.default_weight);
              if (!weight) return std::unexpected(std::move(weight.error()));
              w.Effect(
                  BuiltinFn::kConstraintDistributionDefault,
                  {w.ReadTerm(distribution), *weight});
            }
            return {};
          },
          [&](const hir::ImplicationConstraint& c) -> diag::Result<void> {
            const ConstraintLowerer lowerer(w);
            const Predicate predicate =
                ExpressionPredicate(lowerer, c.predicate);
            auto term = predicate.evaluate(w.Frame());
            if (!term) return std::unexpected(std::move(term.error()));
            return LowerGuardedInto(
                w, c.body,
                GuardWithin(
                    w, guard,
                    SymbolicValue{.term = *term, .type = predicate.type}));
          },
          [&](const hir::ConditionalConstraint& c) -> diag::Result<void> {
            const ConstraintLowerer lowerer(w);
            const Predicate predicate =
                ExpressionPredicate(lowerer, c.predicate);
            auto term = predicate.evaluate(w.Frame());
            if (!term) return std::unexpected(std::move(term.error()));
            const mir::LocalId held =
                w.Bind(w.Unit().builtins.machine_int64, *term);
            if (auto r = LowerGuardedInto(
                    w, c.then_body,
                    GuardWithin(
                        w, guard,
                        SymbolicValue{
                            .term = w.ReadTerm(held), .type = predicate.type}));
                !r) {
              return r;
            }
            if (!c.else_body.has_value()) {
              return {};
            }
            return LowerGuardedInto(
                w, *c.else_body,
                GuardWithin(
                    w, guard,
                    SymbolicValue{
                        .term = w.Term(
                            BuiltinFn::kConstraintLogicalNot,
                            {w.ReadTerm(held)}),
                        .type = w.Unit().builtins.bit1}));
          },
          // LRM 18.5.4: an array stands for each of its elements, which
          // only the running program counts.
          [&](const hir::UniquenessConstraint& c) -> diag::Result<void> {
            const mir::LocalId set = w.Bind(
                w.Unit().builtins.machine_int64,
                w.Term(BuiltinFn::kConstraintUniqueSet, {}));
            // A member is one where `present` holds.
            const auto member = [&](const ConstraintWriter& at,
                                    mir::ExprId term, mir::ExprId present) {
              at.Effect(
                  BuiltinFn::kConstraintUniqueMember,
                  {at.ReadTerm(set), term, present});
            };
            const auto always = [](const ConstraintWriter& at) {
              return NumberTerm(at, 1);
            };
            for (const hir::ExprId item : c.items) {
              if (IsIntegral(w, item)) {
                auto term = TermOf(w, item);
                if (!term) return std::unexpected(std::move(term.error()));
                member(w, *term, always(w));
                continue;
              }
              auto element_width = SingularElementWidth(w, item);
              if (!element_width) {
                return std::unexpected(std::move(element_width.error()));
              }
              // An array that cannot be reached, or one past the elements the
              // call chooses, cannot be evaluated (LRM 18.5.12), and which
              // array a name through a computed value names is not known until
              // the value is (LRM 18.5.11). The set is told of either as one
              // member standing for the array's elements.
              const TermStatement stand_in =
                  [&](const ConstraintWriter& at,
                      mir::ExprId term) -> diag::Result<void> {
                member(at, term, always(at));
                return {};
              };
              // The members the array `item` names stand for, each a member
              // where the term the local `present` holds says the answer holds
              // that array.
              std::function<diag::Result<void>(
                  const ConstraintWriter&, mir::LocalId)>
                  walk_where;
              walk_where = [&](const ConstraintWriter& at,
                               mir::LocalId present) -> diag::Result<void> {
                const std::optional<PositionedElement> element =
                    PositionedElementOf(at, item);
                if (!element.has_value()) {
                  if (IsArraySlice(at, item)) {
                    return Unsupported(
                        HirExpr(at, item).span, "a slice of an unpacked array");
                  }
                  // Each leaf element of the array is a member (LRM 18.5.4).
                  // A row past the array's elements is bound to the value a
                  // read of it gives, so its leaves are values. Where a size
                  // the call chooses is open, an element is a member where
                  // the answer holds it, and the elements past what an array
                  // holds now stand as one value nothing constrains, a member
                  // where the answer holds any of them, until the array is
                  // grown (LRM 18.4).
                  auto array = PlaceOf(at, item);
                  if (!array) return std::unexpected(std::move(array.error()));
                  const hir::Expr& named = HirExpr(at, item);
                  return AtEachSingularElement(
                      at, *array, named.type, named.span, present,
                      [&](const WalkedElement& e,
                          mir::ExprId present) -> diag::Result<void> {
                        member(
                            *e.writer, PlaceTerm(*e.writer, e.element),
                            present);
                        return {};
                      },
                      [&](const ConstraintWriter& in,
                          mir::ExprId present) -> diag::Result<void> {
                        member(
                            in,
                            in.Term(
                                BuiltinFn::kConstraintUnknown,
                                {NumberTermOfWidth(in, 0, *element_width)}),
                            present);
                        return {};
                      });
                }
                if (element->index.chosen) {
                  return Unsupported(
                      HirExpr(at, item).span,
                      "a unique array at a position a variable of the problem "
                      "decides");
                }
                auto array = PlaceOf(at, element->from);
                if (!array) return std::unexpected(std::move(array.error()));
                auto read = PositionReadNow(at, *element, *array);
                if (!read) return std::unexpected(std::move(read.error()));
                const mir::TypeId position_type = at.Block().Get(*read).type;
                const mir::LocalId position = at.Bind(position_type, *read);
                const PartStatement held = [&](const ConstraintWriter& in) {
                  return walk_where(in, present);
                };
                // Both of `present` and `also`, bound for what reads it.
                const auto present_and = [&](const ConstraintWriter& in,
                                             mir::ExprId also) {
                  return in.Bind(
                      in.Unit().builtins.machine_int64,
                      in.Term(
                          BuiltinFn::kConstraintLogicalAnd,
                          {in.ReadTerm(present), also}));
                };
                // An array at a position of an array whose size is open is
                // the answer's own where the answer's size holds that
                // position; past what the array holds now, its elements stand
                // as one value nothing constrains, a member where the answer
                // holds any of them, until the array is grown (LRM 18.4).
                return WhereSizeIsOpen(
                    at, *array, HirExpr(at, element->from).type,
                    [&](const ConstraintWriter& in,
                        const VariablePlace& sized) -> diag::Result<void> {
                      return AtHeldPosition(
                          in, *element, *array,
                          in.Block().ReadLocal(position, position_type),
                          [&](const ConstraintWriter& x) -> diag::Result<void> {
                            auto count = BoundPosition(x, *element);
                            if (!count) {
                              return std::unexpected(std::move(count.error()));
                            }
                            const mir::LocalId holds = x.Bind(
                                x.Unit().builtins.machine_int64,
                                HoldsTerm(x, sized, *count));
                            if (auto r = walk_where(
                                    x, present_and(x, x.ReadTerm(holds)));
                                !r) {
                              return r;
                            }
                            // Where the answer's size does not hold the
                            // position, the members are what a read past the
                            // array gives (LRM 7.4.5).
                            return WithBound(
                                x, element->select,
                                AbsentElement(x, *element, *array),
                                [&](const ConstraintWriter& y) {
                                  return walk_where(
                                      y,
                                      present_and(
                                          y,
                                          y.Term(
                                              BuiltinFn::kConstraintLogicalNot,
                                              {y.ReadTerm(holds)})));
                                });
                          },
                          [&](const ConstraintWriter& x) -> diag::Result<void> {
                            const mir::LocalId past =
                                present_and(x, PastStorageTerm(x, sized));
                            member(
                                x,
                                x.Term(
                                    BuiltinFn::kConstraintUnknown,
                                    {NumberTermOfWidth(x, 0, *element_width)}),
                                x.ReadTerm(past));
                            return {};
                          });
                    },
                    [&](const ConstraintWriter& in) {
                      return AtHeldPosition(
                          in, *element, *array,
                          in.Block().ReadLocal(position, position_type), held,
                          [&](const ConstraintWriter& x) {
                            return WithoutElement(
                                x, *element, *array, held,
                                [&](const ConstraintWriter& y) {
                                  return stand_in(
                                      y, NoElementTerm(y, element->select));
                                });
                          });
                    });
              };
              const PartStatement walk = [&](const ConstraintWriter& at) {
                return walk_where(
                    at, at.Bind(
                            at.Unit().builtins.machine_int64,
                            NumberTermOfWidth(at, 1, 1)));
              };
              if (auto r = WhereNamed(
                      w, item, *element_width, walk, stand_in, stand_in);
                  !r) {
                return r;
              }
            }
            w.Effect(
                BuiltinFn::kConstraintUniqueRequire,
                {w.ReadTerm(set), GuardTerm(w, guard)});
            return {};
          },
          // An array that cannot be reached cannot be iterated, which fails the
          // call where the constraint applies (LRM 18.5.12).
          [&](const hir::ForeachConstraint& c) {
            return LowerForeachInto(w, c, guard, Failing(guard));
          },
          // LRM 18.5.9: every item of the first list before every item of
          // the second. An item reached through a null handle, or as a member
          // its union's tag does not name, names no part, and one whose
          // position cannot be evaluated fails the call (LRM 8.4, 11.9,
          // 18.5.12).
          [&](const hir::SolveBeforeConstraint& c) -> diag::Result<void> {
            const TermStatement fails = Failing(guard);
            const auto primaries = [&](std::span<const hir::ExprId> items)
                -> diag::Result<std::vector<mir::LocalId>> {
              std::vector<mir::LocalId> out;
              for (const hir::ExprId item : items) {
                if (auto r = PrimariesOf(w, item, out, fails); !r) {
                  return std::unexpected(std::move(r.error()));
                }
              }
              return out;
            };
            auto before = primaries(c.solve);
            if (!before) return std::unexpected(std::move(before.error()));
            auto after = primaries(c.after);
            if (!after) return std::unexpected(std::move(after.error()));
            for (const mir::LocalId b : *before) {
              for (const mir::LocalId a : *after) {
                w.Effect(
                    BuiltinFn::kConstraintSolveBefore,
                    {w.ReadTerm(b), w.ReadTerm(a)});
              }
            }
            return {};
          },
          // LRM 18.5.13.2: a whole array or structure names every part of
          // it. An element that is a dynamic array or queue of integral or
          // real values is its size and the elements it holds; any other that
          // is not integral lies at positions no primary keeps apart from the
          // rest of its array. A disable under a condition drops only where
          // the condition holds. A part reached through a null handle, or as
          // a member its union's tag does not name, names nothing, and one
          // whose position cannot be evaluated fails the call there (LRM 8.4,
          // 11.9, 18.5.12).
          [&](const hir::DisableSoftConstraint& c) -> diag::Result<void> {
            if (!IsIntegral(w, c.target) &&
                !IsDynamicArrayOrQueueOfNumbers(w, HirExpr(w, c.target).type) &&
                !PositionsOf(w, ReachOf(w, c.target)).empty()) {
              return diag::Fail(
                  HirExpr(w, c.target).span,
                  diag::DiagCode::kUnsupportedExpressionForm,
                  "'disable soft' naming an element that is neither integral "
                  "nor a dynamic array or queue of integral or real values is "
                  "not yet supported");
            }
            std::vector<mir::LocalId> targets;
            if (auto r = PrimariesOf(w, c.target, targets, Failing(guard));
                !r) {
              return r;
            }
            for (const mir::LocalId target : targets) {
              w.Effect(
                  BuiltinFn::kConstraintDisableSoft,
                  {w.ReadTerm(target), GuardTerm(w, guard)});
            }
            return {};
          }},
      constraint.data);
}

}  // namespace

auto LowerConstraintInto(
    const ConstraintWriter& w, hir::ConstraintId id,
    std::optional<mir::LocalId> guard) -> diag::Result<void> {
  const hir::Constraint& constraint = w.Lowerer().HirBody().constraints.Get(id);
  const diag::FailureContext at(constraint.span);
  return LowerConstraintInto(
      w.At(w.Frame().WithSpan(constraint.span)), constraint, guard);
}

auto LowerConstraintStmt(
    ProcessLowerer& lowerer, const WalkFrame& frame,
    std::optional<std::string> label, const hir::ConstraintStmt& stmt)
    -> diag::Result<mir::Stmt> {
  mir::Block body;
  if (auto r = LowerConstraintInto(
          ConstraintWriter(lowerer, frame.WithBlock(&body)), stmt.constraints,
          std::nullopt);
      !r) {
    return std::unexpected(std::move(r.error()));
  }
  const mir::BlockId scope = frame.Builder().AddScope(std::move(body));
  return mir::Stmt{
      .label = std::move(label), .data = mir::BlockStmt{.scope = scope}};
}

}  // namespace lyra::lowering::hir_to_mir
