#include <expected>
#include <optional>
#include <utility>
#include <variant>

#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/diag/source_span.hpp"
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
            const mir::ExprId chosen = w.Call(
                BuiltinFn::kConstraintChoosesElementsOf,
                {w.Problem(), ReferenceTo(w, variable).Reference(w.Block())},
                w.Unit().builtins.machine_bool);
            return WhereHolds(w, chosen, missing, read);
          },
          [&](const ValuePlace&) { return read(w); }},
      array);
}

auto TermAtHeldPosition(
    const ConstraintWriter& w, const PositionedElement& element,
    const Place& array, mir::ExprId position, const PartForm& form)
    -> diag::Result<mir::ExprId> {
  return TermStated(w, [&](mir::LocalId result) {
    const PartStatement assign = Assigning(result, form);
    const PartStatement not_held = [&](const ConstraintWriter& at) {
      return WithoutElement(
          at, element, array, assign,
          [&](const ConstraintWriter& in) -> diag::Result<void> {
            in.AssignTerm(result, NoElementTerm(in, element.select));
            return {};
          });
    };
    return AtHeldPosition(w, element, array, position, assign, not_held);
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
    diag::SourceSpan span, const ElementStatement& each) -> diag::Result<void> {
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

auto AtEachSingularElement(
    const ConstraintWriter& w, const Place& array, hir::TypeId type,
    diag::SourceSpan span, const ElementStatement& each) -> diag::Result<void> {
  return AtEachElement(
      w, array, type, span, [&](const WalkedElement& e) -> diag::Result<void> {
        const ConstraintWriter& at = *e.writer;
        if (ElementTypeOf(at, e.element_type).has_value()) {
          return AtEachSingularElement(
              at, e.element, e.element_type, span, each);
        }
        if (!at.Unit()
                 .types.Get(at.Lowerer().Owner().TranslateType(e.element_type))
                 .IsIntegral()) {
          return Unsupported(span, "an array whose elements are not integral");
        }
        return each(e);
      });
}

}  // namespace lyra::lowering::hir_to_mir
