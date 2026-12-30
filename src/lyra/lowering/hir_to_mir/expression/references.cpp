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
#include "lyra/hir/expr.hpp"
#include "lyra/hir/integral_constant.hpp"
#include "lyra/hir/interface_member_access.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/procedural_var_id.hpp"
#include "lyra/hir/published_member.hpp"
#include "lyra/hir/published_modport.hpp"
#include "lyra/hir/published_scope.hpp"
#include "lyra/hir/scope_class_id.hpp"
#include "lyra/hir/structural_scope.hpp"
#include "lyra/hir/subroutine.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/endpoint.hpp"
#include "lyra/lowering/hir_to_mir/expression/calls.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/operators.hpp"
#include "lyra/lowering/hir_to_mir/expression/view_names.hpp"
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
#include "lyra/mir/type_builders.hpp"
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

// The same for the static of a class `reference` reaches. One the
// specialization settles is of another class than the reader's, whose methods'
// variables the reader makes none of.
auto CallLocalOf(
    const WalkFrame& frame, const hir::StaticPropertyRef& reference)
    -> std::optional<mir::Expr> {
  return std::visit(
      Overloaded{
          [&](const hir::RunTimeClassStaticTarget& t) {
            return CallLocalOf(
                frame, SubroutineStaticOrigin{.variable = t.property});
          },
          [&](const hir::ClassStaticPropertyTarget& t) {
            return CallLocalOf(frame, SubroutineStaticOrigin{.variable = t});
          },
          [](const hir::ResolvedStaticTarget&) -> std::optional<mir::Expr> {
            return std::nullopt;
          }},
      reference.target);
}

// The same for the variable `reference` reaches, where it is one of the
// reader's own scope: a variable a subroutine keeps is that scope's own data
// object, reached with no step.
auto CallLocalOf(
    const ExprLowerer& lowerer, const WalkFrame& frame,
    const hir::RoutedValueRef& reference) -> std::optional<mir::Expr> {
  const hir::ValueRoute& route =
      lowerer.EnclosingScopeLowerer().HirScope().routes.values.Get(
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

auto PublishedStorageOf(const ExprLowerer& lowerer, const hir::Expr& expr)
    -> std::optional<hir::PublishedStorage> {
  const auto signature_of =
      [&](hir::ScopeClassId scope) -> const hir::ScopeClassSignature& {
    return lowerer.Owner().Hir().scope_classes.Signature(scope);
  };
  if (const auto view = ViewNameUseOf(lowerer, expr)) {
    const hir::ScopeClassSignature& scope = signature_of(view->scope_class);
    const hir::ViewDefinedPlace& place = scope.ViewPlace(view->name);
    if (!scope.IsOnePlace(place)) return std::nullopt;
    return scope.members.Get(place.parts.front().member).storage;
  }
  if (const auto* primary = std::get_if<hir::PrimaryExpr>(&expr.data)) {
    const auto* routed = std::get_if<hir::RoutedValueRef>(&primary->data);
    if (routed == nullptr) return std::nullopt;
    return hir::CellOf(lowerer.EnclosingScopeLowerer()
                           .HirScope()
                           .routes.values.Get(routed->id)
                           .leaf)
        .storage;
  }
  const auto* access = std::get_if<hir::InterfaceMemberAccessExpr>(&expr.data);
  if (access == nullptr) return std::nullopt;
  const auto* member = std::get_if<hir::PublishedMemberId>(&access->component);
  if (member == nullptr) return std::nullopt;
  return signature_of(access->scope_class).members.Get(*member).storage;
}

auto NamesConstant(const ExprLowerer& lowerer, const hir::Expr& expr) -> bool {
  const std::optional<hir::PublishedStorage> storage =
      PublishedStorageOf(lowerer, expr);
  return storage.has_value() &&
         std::holds_alternative<hir::ConstantStorage>(*storage);
}

auto LowerRoutedValueRefExpr(
    const StructuralScopeLowerer& lowerer, const WalkFrame& frame,
    const hir::RoutedValueRef& reference) -> mir::Expr {
  return EndpointCellExpr(
      frame, lowerer.Owner().Unit(), BindEndpoint(lowerer, frame, reference));
}

auto LowerProceduralVarRefExpr(
    const ExprLowerer& lowerer, const WalkFrame& frame,
    hir::ProceduralVarId var) -> mir::Expr {
  const ProceduralVarBinding& var_binding = lowerer.LookupProceduralVar(var);
  return std::visit(
      Overloaded{
          // A lifetime-extended automatic (LRM 6.21) lives in a shared cell;
          // the read reaches it through the handle, a carrier the resolver
          // makes available in this body (a by-value, owning copy inside a
          // detached branch).
          [&](const PromotedVarBinding& promoted) {
            return PromotedVarPlace(
                lowerer.Owner().Unit().types, frame, promoted);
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
    const ExprLowerer& lowerer, const WalkFrame& frame,
    const hir::SubroutineVariable& variable) -> mir::Expr {
  return std::visit(
      Overloaded{
          [&](hir::ProceduralVarId var) {
            return LowerProceduralVarRefExpr(lowerer, frame, var);
          },
          [&](const hir::RoutedValueRef& routed) {
            if (auto made = CallLocalOf(lowerer, frame, routed)) {
              return *std::move(made);
            }
            return LowerRoutedValueRefExpr(
                lowerer.EnclosingScopeLowerer(), frame, routed);
          },
          [&](const hir::NamespaceValueRef& kept) {
            if (auto made = CallLocalOf(
                    frame, SubroutineStaticOrigin{.variable = kept})) {
              return *std::move(made);
            }
            return LowerNamespaceValueRefExpr(lowerer.Owner(), kept);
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
// names, where the class has any (LRM 8.25); in the one cell the class keeps,
// where it has none; and where the specialization the code runs as settles
// which property it is, in the cell the run-time class of that code resolves.
// The reference names the cell rather than the value it holds, so the
// dispatcher reads through it the way it does any other cell.
auto LowerStaticPropertyRefExpr(
    const ExprLowerer& lowerer, const WalkFrame& frame,
    const hir::StaticPropertyRef& r) -> mir::Expr {
  UnitLowerer& unit_lowerer = lowerer.Owner();
  mir::CompilationUnit& unit = unit_lowerer.Unit();
  return std::visit(
      Overloaded{
          [&](const hir::RunTimeClassStaticTarget& t) -> mir::Expr {
            return BuildRunTimeClassStaticAccess(
                unit, frame.Builder(),
                BuildReachedRunTimeClass(lowerer, frame, t.run_time_class),
                unit_lowerer.StaticsFieldOf(t.property),
                unit_lowerer.StaticCellTypeOf(t.property));
          },
          [&](const hir::ClassStaticPropertyTarget& t) -> mir::Expr {
            return BuildStaticStorageAccess(
                unit, frame, unit_lowerer.TranslateStaticPropertyTarget(t),
                unit_lowerer.StaticCellTypeOf(t), mir::EnclosingHops{});
          },
          [&](const hir::ResolvedStaticTarget& t) -> mir::Expr {
            return BuildResolvedStaticAccess(
                unit, frame, t.position,
                mir::ObservableCellOf(
                    unit.types,
                    unit_lowerer.TranslateType(
                        frame.ResolvedMembers().statics.Get(t.position).type)));
          }},
      r.target);
}

auto LowerHirPrimaryExpr(
    ExprLowerer& lowerer, WalkFrame frame, const hir::Primary& p,
    mir::TypeId result_type) -> diag::Result<mir::Expr> {
  // Only a reference to a scope's declaration asks for the scope the code
  // counts its hops from, so code counting from none never does.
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
          [&](const hir::NullLiteral&) -> mir::Expr {
            return mir::Expr{.data = mir::NullLiteral{}, .type = result_type};
          },
          [&](const hir::ThisHandle&) -> mir::Expr {
            return BuildThisHandle(frame);
          },
          [&](const hir::RandomizedObject&) -> mir::Expr {
            return LowerHirRandomizedObject(frame, result_type);
          },
          [&](const hir::QueueLastIndex&) -> mir::Expr {
            return LowerHirQueueLastIndex(lowerer.Owner(), frame, result_type);
          },
          [&](const hir::ProceduralVarRef& l) -> mir::Expr {
            return LowerProceduralVarRefExpr(lowerer, frame, l.var);
          },
          [&](const hir::PatternVarRef& r) -> mir::Expr {
            return LowerPatternVarRefExpr(frame, r);
          },
          [&](const hir::ClassPropertyRef& r) -> diag::Result<mir::Expr> {
            const mir::ExprId self_ref =
                frame.Builder().Add(MakeSelfRefExpr(frame));
            return BuildClassPropertyAccess(
                lowerer.Owner(), frame, self_ref, r.target, result_type);
          },
          [&](const hir::StaticPropertyRef& r) -> mir::Expr {
            if (auto made = CallLocalOf(frame, r)) return *std::move(made);
            return LowerStaticPropertyRefExpr(lowerer, frame, r);
          },
          [&](const hir::RoutedValueRef& c) -> mir::Expr {
            if (auto made = CallLocalOf(lowerer, frame, c)) {
              return *std::move(made);
            }
            return LowerRoutedValueRefExpr(
                lowerer.EnclosingScopeLowerer(), frame, c);
          },
          [&](const hir::RoutedViewPlaceRef& v) -> diag::Result<mir::Expr> {
            return LowerViewNameValue(
                lowerer, frame, ViewNameUseOf(lowerer, v), result_type);
          },
          [&](const hir::RoutedObjectRef& o) -> mir::Expr {
            return LowerRoutedObjectRefExpr(
                lowerer.EnclosingScopeLowerer(), frame, o, result_type);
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
            return LowerNamespaceValueRefExpr(lowerer.Owner(), r);
          },
          [&](const hir::OpaqueValueRef& r) -> diag::Result<mir::Expr> {
            if (!frame.Binds(r.source)) {
              throw InternalError(
                  "LowerHirPrimaryExpr: a value named again is held by no "
                  "construct around it -- please report this as a bug");
            }
            return lowerer.LowerAsPlace(
                lowerer.HirExprs().Get(r.source), frame);
          },
      },
      p);
}

}  // namespace lyra::lowering::hir_to_mir
