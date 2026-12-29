#include <cstdint>
#include <expected>
#include <functional>
#include <optional>
#include <utility>
#include <variant>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/constraint/constraint_writer.hpp"
#include "lyra/lowering/hir_to_mir/constraint/randomization.hpp"
#include "lyra/lowering/hir_to_mir/default_value.hpp"
#include "lyra/lowering/hir_to_mir/expression/calls.hpp"
#include "lyra/lowering/hir_to_mir/statement/foreach.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/block_id.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/condition.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/value_operations.hpp"
#include "lyra/source/span_id.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

using support::BuiltinFn;

// `read`, written where `w` is, in the frame the index of `element`, selected
// from `array`, needs when it is read apart from its select: there a `$` is
// the last index of the queue the select is taken from (LRM 7.10.1).
template <class Read>
auto InIndexFrame(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array, const Read& read) -> decltype(read(w)) {
  if (!w.Lowerer()
           .Owner()
           .Hir()
           .types.Get(HirExpr(w, element.from).type)
           .Is<hir::QueueType>()) {
    return read(w);
  }
  return read(w.At(w.Frame().WithSelectedQueue(&PathOf(array))));
}

// `state` written with the element `element` selects from `array` standing for
// what a read of it gives, as a constraint reads a part no storage holds (LRM
// 7.4.5, 7.8.6): the element is read through the array's place, at the index
// the frame holds.
auto WithElementRead(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array, const PartStatement& state) -> diag::Result<void> {
  auto index = Evaluated(w, element.index.expr);
  if (!index) return std::unexpected(std::move(index.error()));
  const Place part = ElementPlace(
      w, array, HirExpr(w, element.from).type, *index,
      MirTypeOf(w, element.select));
  mir::Builder block = w.Block();
  return WithBound(
      w, element.select,
      PathValue(w.Unit(), block, NamedIn(w.Unit(), PathOf(part), block)),
      state);
}

// The type of one element of an array of the type `array_type`, where it is an
// unpacked array of any kind.
auto ElementTypeOf(const ConstraintWriter& w, hir::TypeId array_type)
    -> std::optional<hir::TypeId> {
  return w.Lowerer().Owner().Hir().types.Get(array_type).ContainerElementType();
}

// The local a loop over the positions of an array leaves each in, and its type.
struct VisitedPosition {
  mir::LocalId local;
  mir::TypeId type;
};

// The local a loop over the positions of what `element` selects from visits
// each in, declared where `w` is.
auto PositionVisited(
    const ConstraintWriter& w, const PositionedElement& element)
    -> diag::Result<VisitedPosition> {
  mir::Builder block = w.Block();
  const std::optional<mir::TypeId> type =
      IndexTypeOf(w.Lowerer().Owner(), HirExpr(w, element.from).type);
  if (!type.has_value()) {
    return Unsupported(
        HirExpr(w, element.index.expr).span,
        "a position a variable of the problem decides in an array whose index "
        "is a wildcard in a constraint is not yet supported");
  }
  return VisitedPosition{
      .local = w.Bind(block.Add(BuildDefaultValueExpr(w.Unit(), block, *type))),
      .type = *type};
}

// The visited `position` as the index of `element` holds it.
auto AsIndex(
    const ConstraintWriter& w, mir::Builder block,
    const PositionedElement& element, const VisitedPosition& position)
    -> mir::ExprId {
  return ConvertToType(
      w.Unit(), block, block.ReadLocal(position.local, position.type),
      MirTypeOf(w, element.index.expr));
}

// Whether the type of the index of `element` can hold the visited `position`.
auto FitsIndex(
    const ConstraintWriter& w, mir::Builder block,
    const PositionedElement& element, const VisitedPosition& position)
    -> mir::ExprId {
  return mir::BuildMachineIntComparison(
      w.Unit(), block, mir::BinaryOp::kEquality,
      BuildToInt64Call(w.Unit(), block, AsIndex(w, block, element, position)),
      BuildToInt64Call(
          w.Unit(), block, block.ReadLocal(position.local, position.type)));
}

}  // namespace

auto AtEachSingularElement(
    const ConstraintWriter& w, const Place& array, hir::TypeId type,
    source::SpanId array_at, mir::LocalId present,
    const PresentElementStatement& each, const PastElementsStatement& past)
    -> diag::Result<void> {
  const auto both = [&](const ConstraintWriter& at, mir::ExprId also) {
    return at.Term(
        BuiltinFn::kConstraintLogicalAnd, {at.ReadTerm(present), also});
  };
  // `held_at` answers the local holding whether the answer holds an element.
  const auto elements =
      [&](const ConstraintWriter& at,
          const std::function<mir::LocalId(const WalkedElement&)>& held_at) {
        return AtEachElement(
            at, array, type, array_at,
            [&](const WalkedElement& e) -> diag::Result<void> {
              const ConstraintWriter& in = *e.writer;
              const mir::LocalId held = held_at(e);
              if (ElementTypeOf(in, e.element_type).has_value()) {
                return AtEachSingularElement(
                    in, e.element, e.element_type, array_at, held, each, past);
              }
              if (!in.Unit()
                       .types
                       .Get(in.Lowerer().Owner().TranslateType(e.element_type))
                       .IsIntegral()) {
                return Unsupported(
                    array_at,
                    "an array whose elements are not integral in a constraint "
                    "is not yet supported");
              }
              return each(e, in.ReadTerm(held));
            });
      };
  return WhereSizeIsOpen(
      w, array, type,
      [&](const ConstraintWriter& at,
          const VariablePlace& sized) -> diag::Result<void> {
        if (auto r = past(at, both(at, PastStorageTerm(at, sized))); !r) {
          return r;
        }
        return elements(at, [&](const WalkedElement& e) {
          const ConstraintWriter& in = *e.writer;
          mir::Builder block = in.Block();
          return in.Bind(both(
              in, HoldsTerm(
                      in, sized,
                      BuildToInt64Call(
                          in.Unit(), block,
                          block.ReadLocal(e.index, e.index_type)))));
        });
      },
      [&](const ConstraintWriter& at) {
        return elements(at, [&](const WalkedElement&) { return present; });
      });
}

auto PositionReadNow(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array) -> diag::Result<mir::ExprId> {
  return InIndexFrame(w, element, array, [&](const ConstraintWriter& at) {
    return Evaluated(at, element.index.expr);
  });
}

auto HoldsBoundPosition(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array) -> diag::Result<mir::ExprId> {
  auto index = Evaluated(w, element.index.expr);
  if (!index) return index;
  return BuildHoldsIndexExpr(
      w.Lowerer().Owner(), w.Frame(), HirExpr(w, element.from).type,
      NamedIn(w.Unit(), PathOf(array), w.Block()), *index);
}

auto AtHeldPosition(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array, mir::ExprId position, const PartStatement& held,
    const PartStatement& not_held) -> diag::Result<void> {
  return WithBound(
      w, element.index.expr, position,
      [&](const ConstraintWriter& at) -> diag::Result<void> {
        auto holds = HoldsBoundPosition(at, element, array);
        if (!holds) return std::unexpected(std::move(holds.error()));
        return WhereHolds(at, *holds, held, not_held);
      });
}

auto BoundPosition(const ConstraintWriter& w, const PositionedElement& element)
    -> diag::Result<mir::ExprId> {
  auto index = Evaluated(w, element.index.expr);
  if (!index) return index;
  mir::Builder block = w.Block();
  return BuildToInt64Call(w.Unit(), block, *index);
}

auto WithoutElement(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array, const PartStatement& state,
    const PartStatement& missing) -> diag::Result<void> {
  const PartStatement read = [&](const ConstraintWriter& at) {
    return WithElementRead(at, element, array, state);
  };
  return std::visit(
      Overloaded{
          [&](const VariablePlace& variable) -> diag::Result<void> {
            const mir::ExprId fails = w.Call(
                BuiltinFn::kConstraintPastEndFails,
                {w.Problem(), ReferenceTo(w, variable).Reference(w.Block())},
                w.Unit().builtins.machine_bool);
            return WhereHolds(w, fails, missing, read);
          },
          [&](const ValuePlace&) { return read(w); }},
      array);
}

auto TermAtHeldPosition(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array, mir::ExprId position, const PartForm& form)
    -> diag::Result<mir::ExprId> {
  const VariablePlace* sized =
      SizeChosenIn(w, array, HirExpr(w, element.from).type);
  // The position is evaluated once, ahead of the branch on whether the size is
  // open, since either arm reads it.
  const mir::TypeId position_type = w.Block().Get(position).type;
  const mir::LocalId held_position = w.Bind(position);
  const auto at_position = [&](const ConstraintWriter& at,
                               const PartStatement& held,
                               const PartStatement& not_held) {
    return AtHeldPosition(
        at, element, array, at.Block().ReadLocal(held_position, position_type),
        held, not_held);
  };
  return TermStated(w, [&](mir::LocalId result) {
    const PartStatement assign = Assigning(result, form);
    const PartStatement missing =
        [&](const ConstraintWriter& in) -> diag::Result<void> {
      in.AssignTerm(result, NoElementTerm(in, element.select));
      return {};
    };
    const PartStatement closed = [&](const ConstraintWriter& at) {
      return at_position(at, assign, [&](const ConstraintWriter& in) {
        return WithoutElement(in, element, array, assign, missing);
      });
    };
    if (sized == nullptr) {
      return closed(w);
    }
    // What a read past the array gives, which a position the answer's size
    // does not hold reads (LRM 7.4.5).
    const auto absent =
        [&](const ConstraintWriter& at) -> diag::Result<mir::LocalId> {
      auto term = WithBound(
          at, element.select, AbsentElement(at, element, array), form);
      if (!term) return std::unexpected(std::move(term.error()));
      return at.Bind(*term);
    };
    const PartStatement held =
        [&](const ConstraintWriter& at) -> diag::Result<void> {
      auto present = form(at);
      if (!present) return std::unexpected(std::move(present.error()));
      const mir::LocalId element_term = at.Bind(*present);
      auto past = absent(at);
      if (!past) return std::unexpected(std::move(past.error()));
      auto count = BoundPosition(at, element);
      if (!count) return std::unexpected(std::move(count.error()));
      at.AssignTerm(
          result, at.Term(
                      BuiltinFn::kConstraintSelect,
                      {HoldsTerm(at, *sized, *count), at.ReadTerm(element_term),
                       at.ReadTerm(*past)}));
      return {};
    };
    const PartStatement past_storage =
        [&](const ConstraintWriter& at) -> diag::Result<void> {
      auto past = absent(at);
      if (!past) return std::unexpected(std::move(past.error()));
      at.AssignTerm(result, PastStorageRead(at, *sized, *past));
      return {};
    };
    return WhereSizeIsOpen(
        w, array, HirExpr(w, element.from).type,
        [&](const ConstraintWriter& at, const VariablePlace&) {
          return at_position(at, held, past_storage);
        },
        closed);
  });
}

auto IndexTerm(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array) -> diag::Result<mir::LocalId> {
  return InIndexFrame(
      w, element, array,
      [&](const ConstraintWriter& at) -> diag::Result<mir::LocalId> {
        auto index = TermOf(at, element.index.expr);
        if (!index) return std::unexpected(std::move(index.error()));
        return at.Bind(*index);
      });
}

auto UnnamedPart(const ConstraintWriter& w, mir::ExprId why, std::int64_t width)
    -> mir::ExprId {
  return w.Term(BuiltinFn::kConstraintUnnamedPart, {why, w.Machine(width)});
}

auto WhereKnown(
    const ConstraintWriter& w, mir::LocalId term, const PartStatement& then,
    const PartStatement& unknown) -> diag::Result<void> {
  return WhereHolds(
      w,
      w.Call(
          BuiltinFn::kConstraintKnown, {w.Problem(), w.ReadTerm(term)},
          w.Unit().builtins.machine_bool),
      then, unknown);
}

auto ByIndexChoice(
    const ConstraintWriter& w, hir::ExprId position, mir::LocalId term,
    std::int64_t width, const PartStatement& chosen,
    const PositionStatement& held, const TermStatement& cannot)
    -> diag::Result<void> {
  mir::CompilationUnit& unit = w.Unit();
  if (WidthOf(w, position) > 64) {
    return Unsupported(
        HirExpr(w, position).span,
        "a position wider than 64 bits a variable of the problem decides in a "
        "constraint is not yet supported");
  }
  const PartStatement at_held_value = [&](const ConstraintWriter& in) {
    mir::Builder block = in.Block();
    const mir::ExprId held_value =
        in.Term(BuiltinFn::kConstraintHeldValue, {in.ReadTerm(term)});
    return held(
        in, block.Add(
                mir::MakeBuiltinCall(
                    unit, block.Body(), BuiltinFn::kIntegralFromInt,
                    std::nullopt, {held_value}, MirTypeOf(w, position))));
  };
  return WhereKnown(
      w, term,
      [&](const ConstraintWriter& known) {
        return WhereHolds(
            known,
            known.Call(
                BuiltinFn::kConstraintChooses,
                {known.Problem(), known.ReadTerm(term)},
                unit.builtins.machine_bool),
            chosen, at_held_value);
      },
      [&](const ConstraintWriter& in) {
        return cannot(in, UnnamedPart(in, in.ReadTerm(term), width));
      });
}

auto EachIndexLoop(
    const ConstraintWriter& w, hir::TypeId type, const SettledPath& settled,
    mir::LocalId index, mir::TypeId index_type, mir::BlockId body)
    -> mir::Stmt {
  mir::CompilationUnit& unit = w.Unit();
  return BuildDimensionLoopStmt(
      w.Lowerer().Owner(), w.Frame(), type,
      [&](const WalkFrame& at) {
        mir::Builder named = at.Builder();
        return PathValue(unit, named, NamedIn(unit, settled, named));
      },
      [&](const WalkFrame& at) {
        return AccessPath{
            .owner = at.Builder().LocalPlace(index, index_type), .descent = {}};
      },
      body, std::nullopt);
}

auto AtEachPosition(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array, const PartStatement& each) -> diag::Result<void> {
  mir::Builder block = w.Block();
  const auto position = PositionVisited(w, element);
  if (!position) return std::unexpected(std::move(position.error()));

  mir::Block pass;
  mir::Builder pass_block = block.Into(pass);
  const mir::ExprId fits = FitsIndex(w, pass_block, element, *position);
  mir::Block fitting;
  const ConstraintWriter in_fitting = w.At(w.Frame().WithBlock(&fitting));
  if (auto r = WithBound(
          in_fitting, element.index.expr,
          AsIndex(w, in_fitting.Block(), element, *position), each);
      !r) {
    return r;
  }
  pass_block.AppendIfThen(fits, std::move(fitting));

  block.AppendStmt(EachIndexLoop(
      w, HirExpr(w, element.from).type, PathOf(array), position->local,
      position->type, block.AddScope(std::move(pass))));
  return {};
}

auto AbsentElement(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array) -> mir::ExprId {
  return BuildAbsentElementExpr(
      w.Lowerer().Owner(), w.Frame(), HirExpr(w, element.from).type,
      NamedIn(w.Unit(), PathOf(array), w.Block()),
      MirTypeOf(w, element.select));
}

auto WithEntryOrAbsent(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array, mir::LocalId absent, mir::ExprId held,
    const PartStatement& then) -> diag::Result<void> {
  const mir::TypeId type = MirTypeOf(w, element.select);
  mir::Builder block = w.Block();
  const NamedReference elsewhere = ReferenceBound(
      w, AccessPath{.owner = block.LocalPlace(absent, type), .descent = {}});
  // Naming the entry adds one where the array holds none (LRM 7.8.7), so it is
  // named only on the arm that has found it.
  BlockBuilder entry(w.Frame());
  const ConstraintWriter at = w.At(entry.Frame());
  auto key = Evaluated(at, element.index.expr);
  if (!key) return std::unexpected(std::move(key.error()));
  const Place there =
      ElementPlace(at, array, HirExpr(w, element.from).type, *key, type);
  const NamedReference here =
      ReferenceBound(at, NamedIn(w.Unit(), PathOf(there), at.Block()));
  return WithBound(
      w, element.select,
      block.Add(
          mir::Expr{
              .data =
                  mir::ConditionalExpr{
                      .condition = held,
                      .then_value =
                          block.Add(entry.Build(here.Reference(at.Block()))),
                      .else_value = elsewhere.Reference(block)},
              .type = elsewhere.reference_type}),
      then);
}

auto AtEachEntryAndAbsent(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array, const EntryStatement& each) -> diag::Result<void> {
  mir::CompilationUnit& unit = w.Unit();
  const mir::TypeId flag = unit.builtins.machine_bool;
  const auto key = PositionVisited(w, element);
  if (!key) return std::unexpected(std::move(key.error()));
  // Whether the traversal `step` finds an entry, whose key it leaves in `key`.
  const auto finds = [&](const ConstraintWriter& at, BuiltinFn step) {
    BlockBuilder steps(at.Frame());
    mir::Builder block = at.Block();
    const mir::ExprId entries = PathValue(
        unit, steps.Body(), NamedIn(unit, PathOf(array), steps.Body()));
    return ReduceToCondition(
        unit, block,
        block.Add(BuildAssociativeTraversal(
            unit, steps, step, entries,
            AccessPath{
                .owner = steps.Body().LocalPlace(key->local, key->type),
                .descent = {}},
            key->type, unit.builtins.int_type)));
  };
  const mir::LocalId absent = w.Bind(AbsentElement(w, element, array));
  const mir::LocalId held = w.Bind(finds(w, BuiltinFn::kAssocFirst));
  const mir::LocalId more = w.Bind(w.Bool(false));

  mir::Block pass;
  const ConstraintWriter in = w.At(w.Frame().WithBlock(&pass));
  const auto read = [&](const ConstraintWriter& at, mir::LocalId local) {
    return at.Block().ReadLocal(local, flag);
  };
  const mir::LocalId reached = in.Bind(in.Bool(true));
  auto fits = WhereHolds(
      in, read(in, held),
      [&](const ConstraintWriter& at) -> diag::Result<void> {
        at.Assign(reached, flag, FitsIndex(at, at.Block(), element, *key));
        return {};
      },
      StatesNothing());
  if (!fits) return fits;
  auto stated = WhereHolds(
      in, read(in, reached),
      [&](const ConstraintWriter& at) {
        return WithBound(
            at, element.index.expr, AsIndex(at, at.Block(), element, *key),
            [&](const ConstraintWriter& keyed) {
              return WithEntryOrAbsent(
                  keyed, element, array, absent, read(keyed, held),
                  [&](const ConstraintWriter& named) {
                    return each(named, held);
                  });
            });
      },
      StatesNothing());
  if (!stated) return stated;
  in.Assign(more, flag, read(in, held));
  auto next = WhereHolds(
      in, read(in, held),
      [&](const ConstraintWriter& at) -> diag::Result<void> {
        at.Assign(held, flag, finds(at, BuiltinFn::kAssocNext));
        return {};
      },
      StatesNothing());
  if (!next) return next;
  w.Block().AppendStmt(
      mir::DoWhileStmt{
          .condition = read(w, more),
          .scope = w.Block().AddScope(std::move(pass))});
  return {};
}

auto AtEachElement(
    const ConstraintWriter& w, const Place& array, hir::TypeId type,
    source::SpanId span, const ElementStatement& each) -> diag::Result<void> {
  UnitLowerer& unit_lowerer = w.Lowerer().Owner();
  mir::CompilationUnit& unit = w.Unit();
  mir::Builder block = w.Block();
  const std::optional<hir::TypeId> element = ElementTypeOf(w, type);
  if (!element.has_value()) {
    throw InternalError(
        "AtEachElement: iterates a type that is no unpacked array -- please "
        "report this as a bug");
  }
  const std::optional<mir::TypeId> held_index = IndexTypeOf(unit_lowerer, type);
  if (!held_index.has_value()) {
    return Unsupported(
        span,
        "an array whose index is a wildcard in a constraint is not yet "
        "supported");
  }
  const mir::TypeId index_type = *held_index;
  const mir::LocalId index_local =
      w.Bind(block.Add(BuildDefaultValueExpr(unit, block, index_type)));

  mir::Block pass;
  const ConstraintWriter in_pass = w.At(w.Frame().WithBlock(&pass));
  if (auto r = each(
          WalkedElement{
              .writer = &in_pass,
              .element = ElementPlace(
                  in_pass, array, type,
                  in_pass.Block().ReadLocal(index_local, index_type),
                  unit_lowerer.TranslateType(*element)),
              .element_type = *element,
              .index = index_local,
              .index_type = index_type});
      !r) {
    return r;
  }
  block.AppendStmt(EachIndexLoop(
      w, type, PathOf(array), index_local, index_type,
      block.AddScope(std::move(pass))));
  return {};
}

}  // namespace lyra::lowering::hir_to_mir
