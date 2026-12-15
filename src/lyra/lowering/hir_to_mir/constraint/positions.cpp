#include <expected>
#include <functional>
#include <optional>
#include <utility>
#include <variant>

#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/constraint/constraint_writer.hpp"
#include "lyra/lowering/hir_to_mir/default_value.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/statement/foreach.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/stmt.hpp"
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
                    array_at, "an array whose elements are not integral");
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
          return in.Bind(
              in.Unit().builtins.machine_int64,
              both(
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

auto AtHeldPosition(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array, mir::ExprId position, const PartStatement& held,
    const PartStatement& not_held) -> diag::Result<void> {
  return WithBound(
      w, element.index.expr, position,
      [&](const ConstraintWriter& at) -> diag::Result<void> {
        auto index = Evaluated(at, element.index.expr);
        if (!index) return std::unexpected(std::move(index.error()));
        mir::Builder block = at.Block();
        const mir::ExprId holds = BuildHoldsIndexExpr(
            w.Lowerer().Owner(), at.Frame(), HirExpr(w, element.from).type,
            NamedIn(at.Unit(), PathOf(array), block), *index);
        return WhereHolds(at, holds, held, not_held);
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
  const mir::LocalId held_position = w.Bind(position_type, position);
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
          at, element.select,
          BuildAbsentElementExpr(
              at.Lowerer().Owner(), at.Frame(), HirExpr(at, element.from).type,
              NamedIn(at.Unit(), PathOf(array), at.Block()),
              MirTypeOf(at, element.select)),
          form);
      if (!term) return std::unexpected(std::move(term.error()));
      return at.Bind(at.Unit().builtins.machine_int64, *term);
    };
    const PartStatement held =
        [&](const ConstraintWriter& at) -> diag::Result<void> {
      auto present = form(at);
      if (!present) return std::unexpected(std::move(present.error()));
      const mir::LocalId element_term =
          at.Bind(at.Unit().builtins.machine_int64, *present);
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
        return at.Bind(at.Unit().builtins.machine_int64, *index);
      });
}

auto ByIndexChoice(
    const ConstraintWriter& w, const PositionedElement& element,
    mir::LocalId index_term, const PartStatement& chosen,
    const PositionStatement& held) -> diag::Result<void> {
  mir::CompilationUnit& unit = w.Unit();
  if (WidthOf(w, element.index.expr) > 64) {
    return Unsupported(
        HirExpr(w, element.index.expr).span,
        "a position wider than 64 bits a variable of the problem decides");
  }
  const PartStatement at_held_value = [&](const ConstraintWriter& in) {
    mir::Builder block = in.Block();
    const mir::ExprId held_value =
        in.Term(BuiltinFn::kConstraintHeldValue, {in.ReadTerm(index_term)});
    return held(
        in,
        block.Add(
            mir::MakeBuiltinCall(
                unit, block.Body(), BuiltinFn::kIntegralFromInt, std::nullopt,
                {held_value}, MirTypeOf(w, element.index.expr))));
  };
  return WhereHolds(
      w,
      w.Call(
          BuiltinFn::kConstraintChooses, {w.Problem(), w.ReadTerm(index_term)},
          unit.builtins.machine_bool),
      chosen, at_held_value);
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
  UnitLowerer& unit_lowerer = w.Lowerer().Owner();
  mir::CompilationUnit& unit = w.Unit();
  mir::Builder block = w.Block();
  const hir::TypeId base_type = HirExpr(w, element.from).type;
  const std::optional<mir::TypeId> position_type =
      IndexTypeOf(unit_lowerer, base_type);
  if (!position_type.has_value()) {
    return Unsupported(
        HirExpr(w, element.index.expr).span,
        "a position a variable of the problem decides in an array whose index "
        "is a wildcard");
  }
  const mir::TypeId index_type = MirTypeOf(w, element.index.expr);
  const mir::LocalId position = w.Bind(
      *position_type,
      block.Add(BuildDefaultValueExpr(unit, block, *position_type)));

  mir::Block pass;
  mir::Builder pass_block = block.Into(pass);
  const mir::ExprId fits = mir::BuildMachineIntComparison(
      unit, pass_block, mir::BinaryOp::kEquality,
      BuildToInt64Call(
          unit, pass_block,
          ConvertToType(
              unit, pass_block, pass_block.ReadLocal(position, *position_type),
              index_type)),
      BuildToInt64Call(
          unit, pass_block, pass_block.ReadLocal(position, *position_type)));
  mir::Block fitting;
  const ConstraintWriter in_fitting = w.At(w.Frame().WithBlock(&fitting));
  mir::Builder fitting_block = in_fitting.Block();
  if (auto r = WithBound(
          in_fitting, element.index.expr,
          ConvertToType(
              unit, fitting_block,
              fitting_block.ReadLocal(position, *position_type), index_type),
          each);
      !r) {
    return r;
  }
  pass_block.AppendIfThen(fits, std::move(fitting));

  block.AppendStmt(EachIndexLoop(
      w, base_type, PathOf(array), position, *position_type,
      block.AddScope(std::move(pass))));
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
    return Unsupported(span, "this kind of array");
  }
  const std::optional<mir::TypeId> held_index = IndexTypeOf(unit_lowerer, type);
  if (!held_index.has_value()) {
    return Unsupported(span, "an array whose index is a wildcard");
  }
  const mir::TypeId index_type = *held_index;
  const mir::LocalId index_local = w.Bind(
      index_type, block.Add(BuildDefaultValueExpr(unit, block, index_type)));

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
