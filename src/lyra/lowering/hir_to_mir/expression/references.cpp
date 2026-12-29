#include "lyra/lowering/hir_to_mir/expression/references.hpp"

#include <optional>
#include <string>
#include <string_view>
#include <utility>
#include <variant>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/binary_op.hpp"
#include "lyra/hir/class_ref.hpp"
#include "lyra/hir/integral_constant.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/subroutine.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/endpoint.hpp"
#include "lyra/lowering/hir_to_mir/expression/calls.hpp"
#include "lyra/lowering/hir_to_mir/expression/operators.hpp"
#include "lyra/lowering/hir_to_mir/expression/view_names.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/real_literal.hpp"
#include "lyra/lowering/hir_to_mir/runtime_call.hpp"
#include "lyra/lowering/hir_to_mir/self_ref.hpp"
#include "lyra/lowering/hir_to_mir/static_cell_binding.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_object_access.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/enclosing_hops.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/integral_constant.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/value/integral_words.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// A scope named as an argument of an assertion control task is read only by
// that task's own lowering (LRM 20.11), which never asks it for a value.
auto ScopeIsNoValue() -> diag::Result<mir::Expr> {
  throw InternalError(
      "a scope an assertion control task names was lowered as a value, which "
      "only that task's own lowering reads");
}

auto LowerHirIntegerLiteral(
    const UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const hir::IntegerLiteral& i, mir::TypeId type) -> mir::Expr {
  mir::Builder block = frame.Builder();
  return block.Get(
      mir::BuildIntegralLiteral(
          unit_lowerer.Unit(), block, type, LowerHirIntegralConstant(i.value)));
}

// LRM 5.9: a string literal's bytes as the integer constant they denote, the
// first byte most significant.
auto StringBytesToConstant(
    std::string_view text, const mir::IntegralType& integral)
    -> mir::IntegralConstant {
  mir::IntegralConstant held = mir::BlankIntegralConstant(integral);
  value::FromBytes(
      value::IntegralView{
          .value = held.value_words,
          .unknown = held.state_words,
          .width = integral.bit_width},
      text);
  return held;
}

}  // namespace

auto BuildStringLiteral(
    const mir::CompilationUnit& unit, mir::Builder block, std::string_view text,
    mir::TypeId type) -> mir::Expr {
  const auto& ty = unit.types.Get(type);
  if (ty.IsIntegral()) {
    return block.Get(
        mir::BuildIntegralLiteral(
            unit, block, type, StringBytesToConstant(text, ty.Integral())));
  }
  return block.Get(BuildStringValueExpr(unit, block, std::string(text)));
}

namespace {

auto LowerHirStringLiteral(
    const UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const hir::StringLiteral& s, mir::TypeId type) -> mir::Expr {
  return BuildStringLiteral(
      unit_lowerer.Unit(), frame.Builder(), s.value, type);
}

// The object a `randomize() with` call randomizes (LRM 18.7), which the call
// evaluated once and holds for the constraints written with it.
auto LowerHirRandomizedObject(const WalkFrame& frame, mir::TypeId type)
    -> mir::Expr {
  if (!frame.randomized_object.has_value()) {
    throw InternalError(
        "LowerHirRandomizedObject: the object a randomize call randomizes is "
        "named outside the constraints written with the call");
  }
  return mir::MakeCopyExpr(
      frame.Builder().LocalPlace(*frame.randomized_object, type), type);
}

// LRM 7.10.1 `$`: the index of the last element of the queue the enclosing
// select is taken from, which is one less than how many elements it holds. The
// select evaluated the queue once, and this reads that.
auto LowerHirQueueLastIndex(
    UnitLowerer& unit_lowerer, const WalkFrame& frame, mir::TypeId type)
    -> mir::Expr {
  if (frame.selected_queue == nullptr) {
    throw InternalError(
        "LowerHirQueueLastIndex: `$` stands under no select taken from a "
        "queue");
  }
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  mir::Builder block = frame.Builder();
  const mir::ExprId size = block.Add(BuildBuiltinMethodCall(
      unit, block, support::BuiltinFn::kSize,
      PathValue(unit, block, NamedIn(unit, *frame.selected_queue, block)), {},
      type));
  return BuildMirBinaryExpr(
      unit, block, hir::BinaryOp::kSub, size,
      mir::BuildIntLiteral(unit, block, 1), type);
}

auto LowerHirRealLiteral(
    const UnitLowerer& unit_lowerer, const WalkFrame& frame,
    const hir::RealLiteral& r, mir::TypeId type) -> mir::Expr {
  mir::Builder block = frame.Builder();
  return block.Get(
      BuildRealLiteral(unit_lowerer.Unit(), block, type, r.value.Value()));
}

auto LowerRoutedObjectRefExpr(
    const StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    const hir::RoutedObjectRef& reference, mir::TypeId type) -> mir::Expr {
  return InterfaceValueOf(
      lowerer.Owner().Unit(), frame.Builder(),
      lowerer.RouteEnd(frame, reference.id), type);
}

// The pattern that declares the identifier is its binding origin, so the read
// is the ordinary body-binding read of that origin -- the clause lowering
// materialized it before the arm it guards was walked.
auto LowerPatternVarRefExpr(WalkFrame frame, const hir::PatternVarRef& r)
    -> mir::Expr {
  const BodyBindingRef ref =
      frame.bindings->EnsureCarrier(PatternOrigin{.pattern = r.pattern});
  return frame.bindings->MakeBindingPlace(ref, frame.Builder());
}

// LRM 7.12.4: a with-clause iteration reference reads the variable the
// method's loop holds the named clause's element or index in. It is found by
// the clause's identity and role, and resolved by the same rule as any binding
// of the body: read directly, and captured where the reference lies in a
// closure the clause's expression makes. The read's type is the binding's own,
// so the caller supplies none.
auto LowerIterationBindingRefExpr(
    const hir::IterationBindingRef& ref, WalkFrame frame) -> mir::Expr {
  return frame.bindings->MakeBindingPlace(
      frame.bindings->EnsureCarrier(
          IteratorOrigin{.clause = ref.clause, .role = ref.role}),
      frame.Builder());
}

// The variable a subroutine keeps for every call that `origin` names,
// as the one this body made for its own call: the body a constant function
// call runs makes each anew (LRM 13.4.3). Nothing where this body made none,
// which every other body is.
auto CallLocalOf(const WalkFrame& frame, const SubroutineStaticOrigin& origin)
    -> std::optional<mir::Expr> {
  if (!frame.bindings->Provides(origin)) return std::nullopt;
  return frame.bindings->MakeBindingPlace(
      frame.bindings->EnsureCarrier(origin), frame.Builder());
}

// The static property a reference reaches, whichever run-time class it
// reaches it in.
auto StaticPropertyOf(const hir::StaticPropertyRef& reference)
    -> hir::ClassStaticPropertyTarget {
  return std::visit(
      Overloaded{
          [](const hir::RunTimeClassStaticTarget& t) { return t.property; },
          [](const hir::ClassStaticPropertyTarget& t) { return t; }},
      reference.target);
}

// The same for the variable `reference` reaches, where it is one of the
// reader's own scope: a variable a subroutine keeps is that scope's own data
// object, reached with no step.
auto CallLocalOf(
    const ProcessLowerer& process, const WalkFrame& frame,
    const hir::RoutedValueRef& reference) -> std::optional<mir::Expr> {
  const hir::ValueRoute& route =
      process.EnclosingScopeLowerer().HirScope().routes.values.Get(
          reference.id);
  const auto* own = std::get_if<hir::InUnitBase>(&route.base);
  const auto* object = std::get_if<hir::StructuralDataObjectLeaf>(&route.leaf);
  if (own == nullptr || own->hops.value != 0 || !route.steps.empty() ||
      object == nullptr) {
    return std::nullopt;
  }
  return CallLocalOf(frame, SubroutineStaticOrigin{.variable = object->object});
}

}  // namespace

auto LowerRoutedValueRefExpr(
    const StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    const hir::RoutedValueRef& reference) -> mir::Expr {
  return EndpointCellExpr(
      frame, lowerer.Owner().Unit(), BindEndpoint(lowerer, frame, reference));
}

auto LowerProceduralVarRefExpr(
    ProcessLowerer& process, const WalkFrame& frame, hir::ProceduralVarId var)
    -> mir::Expr {
  const ProceduralVarBinding& var_binding = process.LookupProceduralVar(var);
  return std::visit(
      Overloaded{
          // A lifetime-extended automatic (LRM 6.21) lives in a shared cell;
          // the read reaches it through the handle, a carrier the resolver
          // makes available in this body (a by-value, owning copy inside a
          // detached branch).
          [&](const PromotedVarBinding& promoted) {
            return PromotedVarPlace(
                process.Owner().Unit().types, frame, promoted);
          },
          // An ordinary automatic local: resolve its carrier in this body -- a
          // direct local in the declaring body, a captured field in a closure
          // -- and read it. The reference's value-versus-cell shape follows the
          // materialized binding's type, which the dispatcher dereferences when
          // it is a cell.
          [&](const AutomaticVarBinding&) {
            const BodyBindingRef ref =
                frame.bindings->EnsureCarrier(ProceduralOrigin{.var = var});
            return frame.bindings->MakeBindingPlace(ref, frame.Builder());
          }},
      var_binding);
}

// A variable of a unit's namespace (LRM 26.2) is reached without a `self`-based
// route: a namespace has no instance for a receiver to arrive through. The
// result is the variable's observable-cell type, so the dispatcher reaches its
// value one dereference further, exactly as a signal's cell.
auto LowerNamespaceValueRefExpr(
    UnitLowerer& unit_lowerer, const hir::NamespaceValueRef& r) -> mir::Expr {
  return mir::Expr{
      .data =
          mir::ReferenceExpr{
              .target =
                  mir::StaticVariableRef{
                      .variable = unit_lowerer.NamespaceVariable(r)}},
      .type = unit_lowerer.NamespaceCellType(r)};
}

auto LowerSubroutineVariableExpr(
    ProcessLowerer& process, const WalkFrame& frame,
    const hir::SubroutineVariable& variable) -> mir::Expr {
  return std::visit(
      Overloaded{
          [&](hir::ProceduralVarId var) {
            return LowerProceduralVarRefExpr(process, frame, var);
          },
          [&](const hir::RoutedValueRef& routed) {
            if (auto made = CallLocalOf(process, frame, routed)) {
              return *std::move(made);
            }
            return LowerRoutedValueRefExpr(
                process.EnclosingScopeLowerer(), frame, routed);
          },
          [&](const hir::NamespaceValueRef& kept) {
            if (auto made = CallLocalOf(
                    frame, SubroutineStaticOrigin{.variable = kept})) {
              return *std::move(made);
            }
            return LowerNamespaceValueRefExpr(process.Owner(), kept);
          }},
      variable);
}

auto LowerHirIntegralConstant(const hir::IntegralConstant& c)
    -> mir::IntegralConstant {
  return mir::IntegralConstant{
      .value_words = c.value_words, .state_words = c.state_words};
}

// A static property (LRM 8.9) belongs to the type rather than to an object of
// it, so it is reached without a receiver: in the run-time class the reference
// names, where the class is a type of instances (LRM 8.25), and otherwise in
// the one cell the class keeps. The reference names the cell rather than the
// value it holds, so the dispatcher reads through it the way it does any other
// cell.
template <typename Lowerer>
auto LowerStaticPropertyRefExpr(
    Lowerer& lowerer, const WalkFrame& frame, const hir::StaticPropertyRef& r)
    -> mir::Expr {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  const hir::ClassStaticPropertyTarget property = StaticPropertyOf(r);
  const mir::TypeId cell_type = unit_lowerer.StaticCellTypeOf(property);
  return std::visit(
      Overloaded{
          [&](const hir::RunTimeClassStaticTarget& t) -> mir::Expr {
            return BuildRunTimeClassStaticAccess(
                unit_lowerer.Unit(), frame.Builder(),
                BuildReachedRunTimeClass(lowerer, frame, t.run_time_class),
                unit_lowerer.StaticsFieldOf(property), cell_type);
          },
          [&](const hir::ClassStaticPropertyTarget& t) -> mir::Expr {
            return BuildStaticStorageAccess(
                unit_lowerer.Unit(), frame,
                unit_lowerer.TranslateStaticPropertyTarget(t), cell_type,
                mir::EnclosingHops{});
          }},
      r.target);
}

template auto LowerStaticPropertyRefExpr(
    ProcessLowerer&, const WalkFrame&, const hir::StaticPropertyRef&)
    -> mir::Expr;
template auto LowerStaticPropertyRefExpr(
    const StructuralScopeLowerer&, const WalkFrame&,
    const hir::StaticPropertyRef&) -> mir::Expr;

auto LowerHirPrimaryExprProc(
    ProcessLowerer& process, WalkFrame frame, const hir::Primary& p,
    mir::TypeId result_type) -> diag::Result<mir::Expr> {
  // A reference to an enclosing-scope declaration resolves against the body's
  // structural scope; it appears only in a structural body, so the scope is
  // reached lazily and a class method body never requests it.
  return std::visit<diag::Result<mir::Expr>>(
      Overloaded{
          [&](const hir::IntegerLiteral& i) -> mir::Expr {
            return LowerHirIntegerLiteral(
                process.Owner(), frame, i, result_type);
          },
          [&](const hir::StringLiteral& s) -> mir::Expr {
            return LowerHirStringLiteral(
                process.Owner(), frame, s, result_type);
          },
          [&](const hir::RealLiteral& r) -> mir::Expr {
            return LowerHirRealLiteral(process.Owner(), frame, r, result_type);
          },
          [](const hir::NullLiteral&) -> mir::Expr {
            throw InternalError(
                "hir_to_mir: `null` is lowered apart from the conversion it is "
                "the operand of -- please report this as a bug");
          },
          [&](const hir::ThisHandle&) -> mir::Expr {
            return BuildThisHandle(frame);
          },
          [&](const hir::RandomizedObject&) -> mir::Expr {
            return LowerHirRandomizedObject(frame, result_type);
          },
          [&](const hir::QueueLastIndex&) -> mir::Expr {
            return LowerHirQueueLastIndex(process.Owner(), frame, result_type);
          },
          [&](const hir::ProceduralVarRef& l) -> mir::Expr {
            return LowerProceduralVarRefExpr(process, frame, l.var);
          },
          [&](const hir::PatternVarRef& r) -> mir::Expr {
            return LowerPatternVarRefExpr(frame, r);
          },
          [&](const hir::ClassPropertyRef& r) -> diag::Result<mir::Expr> {
            const mir::ExprId self_ref =
                frame.Builder().Add(MakeSelfRefExpr(frame));
            return BuildClassPropertyAccess(
                process, frame, self_ref, r.target, result_type);
          },
          [&](const hir::StaticPropertyRef& r) -> mir::Expr {
            if (auto made = CallLocalOf(
                    frame,
                    SubroutineStaticOrigin{.variable = StaticPropertyOf(r)})) {
              return *std::move(made);
            }
            return LowerStaticPropertyRefExpr(process, frame, r);
          },
          [&](const hir::RoutedValueRef& c) -> mir::Expr {
            if (auto made = CallLocalOf(process, frame, c)) {
              return *std::move(made);
            }
            return LowerRoutedValueRefExpr(
                process.EnclosingScopeLowerer(), frame, c);
          },
          [&](const hir::RoutedViewPlaceRef& v) -> diag::Result<mir::Expr> {
            return LowerViewNameValue(
                process, frame, ViewNameUseOf(process, v), result_type);
          },
          [&](const hir::RoutedViewValueRef& v) -> diag::Result<mir::Expr> {
            return LowerViewNameValue(
                process, frame, ViewNameUseOf(process, v), result_type);
          },
          [&](const hir::RoutedObjectRef& o) -> mir::Expr {
            return LowerRoutedObjectRefExpr(
                process.EnclosingScopeLowerer(), frame, o, result_type);
          },
          [&](const hir::ScopeArgumentRef&) -> diag::Result<mir::Expr> {
            return ScopeIsNoValue();
          },
          [&](const hir::IterationBindingRef& r) -> mir::Expr {
            return LowerIterationBindingRefExpr(r, frame);
          },
          [&](const hir::NamespaceValueRef& r) -> mir::Expr {
            if (auto made =
                    CallLocalOf(frame, SubroutineStaticOrigin{.variable = r})) {
              return *std::move(made);
            }
            return LowerNamespaceValueRefExpr(process.Owner(), r);
          },
      },
      p);
}

auto LowerHirPrimaryExprStructural(
    const StructuralScopeLowerer& lowerer, WalkFrame frame,
    const hir::Primary& p, mir::TypeId result_type) -> diag::Result<mir::Expr> {
  return std::visit<diag::Result<mir::Expr>>(
      Overloaded{
          [&](const hir::IntegerLiteral& i) -> mir::Expr {
            return LowerHirIntegerLiteral(
                lowerer.Owner(), frame, i, result_type);
          },
          [&](const hir::StringLiteral& s) -> mir::Expr {
            return LowerHirStringLiteral(
                lowerer.Owner(), frame, s, result_type);
          },
          [&](const hir::RealLiteral& r) -> mir::Expr {
            return LowerHirRealLiteral(lowerer.Owner(), frame, r, result_type);
          },
          [](const hir::NullLiteral&) -> mir::Expr {
            throw InternalError(
                "hir_to_mir: `null` is lowered apart from the conversion it is "
                "the operand of -- please report this as a bug");
          },
          [](const hir::ThisHandle&) -> mir::Expr {
            throw InternalError(
                "LowerHirPrimaryExprStructural: HIR ThisHandle does not appear "
                "in structural expressions");
          },
          [](const hir::RandomizedObject&) -> mir::Expr {
            throw InternalError(
                "LowerHirPrimaryExprStructural: the object a randomize call "
                "randomizes does not appear in structural expressions");
          },
          [&](const hir::QueueLastIndex&) -> mir::Expr {
            return LowerHirQueueLastIndex(lowerer.Owner(), frame, result_type);
          },
          [](const hir::ProceduralVarRef&) -> mir::Expr {
            throw InternalError(
                "LowerHirPrimaryExprStructural: HIR ProceduralVarRef does not "
                "appear in structural expressions");
          },
          [&](const hir::PatternVarRef& r) -> mir::Expr {
            return LowerPatternVarRefExpr(frame, r);
          },
          [](const hir::ClassPropertyRef&) -> mir::Expr {
            throw InternalError(
                "LowerHirPrimaryExprStructural: HIR ClassPropertyRef does not "
                "appear in structural expressions");
          },
          [&](const hir::StaticPropertyRef& r) -> mir::Expr {
            return LowerStaticPropertyRefExpr(lowerer, frame, r);
          },
          [&](const hir::RoutedValueRef& c) -> mir::Expr {
            return LowerRoutedValueRefExpr(lowerer, frame, c);
          },
          [&](const hir::RoutedViewPlaceRef& v) -> diag::Result<mir::Expr> {
            return LowerViewNameValue(
                lowerer, frame, ViewNameUseOf(lowerer, v), result_type);
          },
          [&](const hir::RoutedViewValueRef& v) -> diag::Result<mir::Expr> {
            return LowerViewNameValue(
                lowerer, frame, ViewNameUseOf(lowerer, v), result_type);
          },
          [&](const hir::RoutedObjectRef& o) -> mir::Expr {
            return LowerRoutedObjectRefExpr(lowerer, frame, o, result_type);
          },
          [&](const hir::ScopeArgumentRef&) -> diag::Result<mir::Expr> {
            return ScopeIsNoValue();
          },
          [&](const hir::IterationBindingRef& r) -> mir::Expr {
            return LowerIterationBindingRefExpr(r, frame);
          },
          [&](const hir::NamespaceValueRef& r) -> mir::Expr {
            return LowerNamespaceValueRefExpr(lowerer.Owner(), r);
          },
      },
      p);
}

}  // namespace lyra::lowering::hir_to_mir
