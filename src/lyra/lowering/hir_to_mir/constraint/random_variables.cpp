#include <algorithm>
#include <cstddef>
#include <cstdint>
#include <expected>
#include <iterator>
#include <optional>
#include <ranges>
#include <span>
#include <utility>
#include <variant>
#include <vector>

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
#include "lyra/hir/param_direction.hpp"
#include "lyra/hir/place.hpp"
#include "lyra/hir/primary.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_definition.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/value_ref.hpp"
#include "lyra/hir/with_clause_depth.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/callee_interface.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/constraint/constraint_writer.hpp"
#include "lyra/lowering/hir_to_mir/constraint/randomization.hpp"
#include "lyra/lowering/hir_to_mir/endpoint.hpp"
#include "lyra/lowering/hir_to_mir/expression/selects.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/random_qualifier.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// Whether a part of a value of the HIR type `type` may be a random variable of
// its own: an element of an unpacked array of any kind, or a member of an
// unpacked structure (LRM 18.4). Those are storage of their own; a union's
// member is never random, its union not being one (LRM 18.4), and bits of an
// integral value are that value's.
auto PartsMayBeRandom(const ConstraintWriter& w, hir::TypeId type) -> bool {
  const hir::Type& held = w.Lowerer().Owner().Hir().types.Get(type);
  return held.ContainerElementType().has_value() ||
         held.Is<hir::UnpackedStructType>();
}

auto PositionOf(const ConstraintWriter& w, hir::ExprId expr) -> Position {
  return Position{
      .expr = expr, .chosen = IsIntegral(w, expr) && MentionsVariable(w, expr)};
}

// The root an expression the frame binds is: the storage it names where it is
// bound to a reference, and otherwise the value it was bound to.
auto BoundRoot(const ConstraintWriter& w, hir::ExprId id) -> Root {
  const BoundExpr& bound =
      *std::ranges::find(w.Frame().bound_exprs, id, &BoundExpr::expr);
  CallableBindings& bindings = *w.Frame().bindings;
  const mir::TypeId held =
      bindings.TypeOf(bindings.EnsureCarrier(bound.origin));
  if (w.Unit().types.Get(held).FindValueType().has_value()) {
    return StorageRoot{};
  }
  return HeldValueRoot{};
}

// The root `id` is where a name's selects begin there.
auto RootOf(const ConstraintWriter& w, hir::ExprId id) -> Root {
  const hir::Expr& expr = HirExpr(w, id);
  if (w.Frame().Binds(id)) {
    return BoundRoot(w, id);
  }
  const auto* primary = std::get_if<hir::PrimaryExpr>(&expr.data);
  if (primary == nullptr) {
    return TemporaryRoot{.expr = id};
  }
  const Root storage = StorageRoot{};
  const Root held = HeldValueRoot{};
  return std::visit(
      Overloaded{
          [&](const hir::IntegerLiteral&) { return held; },
          [&](const hir::StringLiteral&) { return held; },
          [&](const hir::RealLiteral&) { return held; },
          [&](const hir::NullLiteral&) { return held; },
          [&](const hir::ThisHandle&) { return held; },
          [&](const hir::RandomizedObject&) { return held; },
          [&](const hir::QueueLastIndex&) { return held; },
          [&](const hir::ProceduralVarRef& r) {
            return w.IsLoopVar(r.var) ? held : storage;
          },
          [&](const hir::ClassPropertyRef&) { return storage; },
          [&](const hir::StaticPropertyRef&) { return storage; },
          [&](const hir::RoutedValueRef&) { return storage; },
          [&](const hir::RoutedViewPlaceRef&) {
            return WholeRoutedTarget(
                       w.Lowerer().Owner(),
                       w.Lowerer().EnclosingScopeLowerer().HirScope(), expr)
                           .has_value()
                       ? storage
                       : held;
          },
          [&](const hir::RoutedObjectRef&) { return held; },
          [&](const hir::ScopeArgumentRef&) { return held; },
          [&](const hir::IterationBindingRef& r) -> Root {
            switch (r.role) {
              case hir::IterationBindingRole::kElement:
                return IterationElementRoot{.clause = r.clause};
              case hir::IterationBindingRole::kIndex:
                return held;
            }
            std::unreachable();
          },
          [&](const hir::PatternVarRef&) { return held; },
          [&](const hir::NamespaceValueRef&) { return storage; },
          [&](const hir::OpaqueValueRef&) { return held; }},
      primary->data);
}

// What one select alone settles of whether the part lies in a variable of the
// problem: a property of an object is storage of its own, whatever handle
// reaches it; a component of an interface is never random (LRM 18.4); a slice
// is several elements (LRM 7.4.5); an element or a member
// of a value whose parts cannot be random lies in none; any other select
// leaves it to the selects further in.
enum class SelectSettles : std::uint8_t {
  kInVariable,
  kOutsideVariable,
  kNothing
};

auto SettlesOf(const ConstraintWriter& w, const hir::Projection& projection)
    -> SelectSettles {
  const auto part_of_whole = [&] {
    return PartsMayBeRandom(w, HirExpr(w, projection.from).type)
               ? SelectSettles::kNothing
               : SelectSettles::kOutsideVariable;
  };
  return std::visit(
      Overloaded{
          [](const hir::PropertyProjection&) {
            return SelectSettles::kInVariable;
          },
          [](const hir::InterfaceComponentProjection&) {
            return SelectSettles::kOutsideVariable;
          },
          [](const hir::SubsliceProjection&) {
            return SelectSettles::kOutsideVariable;
          },
          [&](const hir::IndexProjection&) { return part_of_whole(); },
          [&](const hir::FieldProjection&) { return part_of_whole(); }},
      projection.kind);
}

// Whether `projections`, the outermost first, taken from `root` reach storage a
// variable of the problem is: a name, a property, or an element or a member of
// a variable whose parts are its own. Bits of an integral value are not; they
// are that value's.
auto LiesInVariable(
    const ConstraintWriter& w, const Root& root,
    std::span<const hir::Projection> projections) -> bool {
  for (const hir::Projection& projection : projections) {
    switch (SettlesOf(w, projection)) {
      case SelectSettles::kInVariable:
        return true;
      case SelectSettles::kOutsideVariable:
        return false;
      case SelectSettles::kNothing:
        break;
    }
  }
  return std::visit(
      Overloaded{
          [](const StorageRoot&) { return true; },
          [](const HeldValueRoot&) { return false; },
          [](const TemporaryRoot&) { return false; },
          [&](const IterationElementRoot& r) {
            // Outside a pass the element is no one part; a reading of the
            // clause's text takes what it selects per element as a whole.
            const ConstraintWriter::Iteration* iteration =
                w.FindIteration(r.clause);
            return iteration != nullptr &&
                   std::holds_alternative<VariablePlace>(iteration->element);
          }},
      root);
}

// What reaching the part `name` names reads, that a variable of the problem may
// stand in: the positions its selects are taken at, the value they begin from
// where that is computed rather than named, and the one a static member is
// named through. It is all that is read of the string, array or object a method
// acts on, where the method is not an operation over integral values: such a
// method reads characters, keys, a length or the object's state, none a value
// the call chooses (LRM 18.4), and the size of an array the call chooses is
// asked by `size()`, which names the array (LRM 18.5.7.1).
auto ReachReads(const ConstraintWriter& w, hir::ExprId name)
    -> std::vector<hir::ExprId> {
  const Reach reach = ReachOf(w, name);
  std::vector<hir::ExprId> reads;
  for (const Position& position : PositionsOf(w, reach)) {
    reads.push_back(position.expr);
  }
  if (const auto* temporary = std::get_if<TemporaryRoot>(&reach.root)) {
    reads.push_back(temporary->expr);
  }
  if (reach.ignored.has_value()) {
    reads.push_back(*reach.ignored);
  }
  return reads;
}

// The path `whole` names, `step` taken further, settled where `w` is.
auto Descended(
    const ConstraintWriter& w, const SettledPath& whole, DescentStep step)
    -> SettledPath {
  return SettledForRead(
      w.Unit(), w.Frame(),
      DescendInto(NamedIn(w.Unit(), whole, w.Block()), std::move(step)));
}

// The path `projections`, the outermost first, reach from the part `from`
// names, each position on the way evaluated where `w` is.
auto PathAlong(
    const ConstraintWriter& w, const SettledPath& from,
    std::span<const hir::Projection> projections) -> diag::Result<SettledPath> {
  UnitLowerer& unit_lowerer = w.Lowerer().Owner();
  SettledPath at = from;
  for (const hir::Projection& projection : std::views::reverse(projections)) {
    const hir::Expr& select = HirExpr(w, projection.select);
    auto step = std::visit(
        Overloaded{
            [&](const hir::IndexProjection&) {
              return LowerSelectStep(
                  w.Lowerer(), w.Frame(),
                  std::get<hir::ElementSelectExpr>(select.data),
                  MirTypeOf(w, projection.select));
            },
            [&](const hir::SubsliceProjection&) {
              return LowerSelectStep(
                  w.Lowerer(), w.Frame(),
                  std::get<hir::RangeSelectExpr>(select.data),
                  MirTypeOf(w, projection.select));
            },
            [&](const hir::FieldProjection& p) -> diag::Result<DescentStep> {
              return MemberStep(
                  unit_lowerer, w.Block(),
                  unit_lowerer.Hir().types.Get(
                      HirExpr(w, projection.from).type),
                  p.field, MirTypeOf(w, projection.select));
            },
            [](const hir::PropertyProjection&) -> diag::Result<DescentStep> {
              throw InternalError(
                  "PathAlong: a property is named from the object its handle "
                  "was bound to, never from the element holding the handle -- "
                  "please report this as a bug");
            },
            [](const hir::InterfaceComponentProjection&)
                -> diag::Result<DescentStep> {
              throw InternalError(
                  "PathAlong: a component of an interface is named from the "
                  "instance its handle was bound to, never from the element "
                  "holding the handle -- please report this as a bug");
            }},
        projection.kind);
    if (!step) return std::unexpected(std::move(step.error()));
    at = Descended(w, at, *std::move(step));
  }
  return at;
}

}  // namespace

auto MayHoldChosenValue(const ConstraintWriter& w, hir::TypeId type) -> bool {
  const hir::CompilationUnit& hir = w.Lowerer().Owner().Hir();
  const hir::Type& held = hir.types.Get(type);
  if (const auto* structure = held.As<hir::UnpackedStructType>()) {
    return std::ranges::any_of(
        hir.DefinitionOf(*structure).fields,
        [&](const hir::UnpackedAggregateField& member) {
          return support::IsRandom(member.random) &&
                 MayHoldChosenValue(w, member.type);
        });
  }
  if (held.Is<hir::DynamicArrayType>() || held.Is<hir::QueueType>()) {
    return true;
  }
  if (const std::optional<hir::TypeId> element = held.ContainerElementType()) {
    return MayHoldChosenValue(w, *element);
  }
  if (const auto* packed = held.As<hir::PackedUnionType>()) {
    return !packed->tagged;
  }
  return w.Unit()
             .types.Get(w.Lowerer().Owner().TranslateType(type))
             .IsIntegral() ||
         held.IsFloating();
}

auto IsDynamicArrayOrQueueOfNumbers(const ConstraintWriter& w, hir::TypeId type)
    -> bool {
  const hir::Type& held = w.Lowerer().Owner().Hir().types.Get(type);
  const auto number = [&](hir::TypeId element) {
    return MayHoldChosenValue(w, element) && !PartsMayBeRandom(w, element);
  };
  if (const auto* array = held.As<hir::DynamicArrayType>()) {
    return number(array->element_type);
  }
  if (const auto* queue = held.As<hir::QueueType>()) {
    return number(queue->element_type);
  }
  return false;
}

auto PositionsOf(const ConstraintWriter& w, const hir::Projection& projection)
    -> std::vector<Position> {
  return std::visit(
      Overloaded{
          [&](const hir::IndexProjection& p) -> std::vector<Position> {
            return {PositionOf(w, p.index)};
          },
          [&](const hir::SubsliceProjection& p) {
            std::vector<Position> bounds;
            hir::ReachRangeBounds(
                p.bounds, [&](hir::ExprId bound, hir::OperandSlot) {
                  bounds.push_back(PositionOf(w, bound));
                });
            return bounds;
          },
          [](const hir::FieldProjection&) -> std::vector<Position> {
            return {};
          },
          [](const hir::PropertyProjection&) -> std::vector<Position> {
            return {};
          },
          [](const hir::InterfaceComponentProjection&)
              -> std::vector<Position> { return {}; }},
      projection.kind);
}

auto SelectOf(const ConstraintWriter& w, hir::ExprId id)
    -> std::optional<hir::Projection> {
  const auto* call = std::get_if<hir::CallExpr>(&HirExpr(w, id).data);
  const auto* callee =
      call == nullptr
          ? nullptr
          : std::get_if<hir::PublishedScopeMethodRef>(&call->callee);
  const auto* held = callee == nullptr || !callee->view_name.has_value()
                         ? nullptr
                         : hir::HeldInstanceOf(call->callee);
  if (held != nullptr) {
    return hir::Projection{
        .select = id,
        .from = held->handle,
        .kind = hir::InterfaceComponentProjection{}};
  }
  return hir::ProjectionOf(w.Lowerer().HirExprs(), id);
}

auto SelectsPart(const ConstraintWriter& w, const hir::Projection& projection)
    -> bool {
  return !IsIntegral(w, projection.from);
}

auto ReachOf(const ConstraintWriter& w, hir::ExprId name) -> Reach {
  if (w.Frame().Binds(name)) {
    return Reach{
        .root = BoundRoot(w, name), .projections = {}, .ignored = std::nullopt};
  }
  hir::Place place = hir::PlaceOf(w.Lowerer().HirExprs(), name);
  while (std::optional<hir::Projection> select = SelectOf(w, place.base)) {
    hir::Place further = hir::PlaceOf(w.Lowerer().HirExprs(), select->from);
    place.projections.push_back(*std::move(select));
    std::ranges::move(
        further.projections, std::back_inserter(place.projections));
    place.base = further.base;
    place.ignored = further.ignored;
  }
  const auto bound = std::ranges::find_if(
      place.projections,
      [&](const hir::Projection& p) { return w.Frame().Binds(p.from); });
  if (bound != place.projections.end()) {
    const Root root = BoundRoot(w, bound->from);
    place.projections.erase(std::next(bound), place.projections.end());
    return Reach{
        .root = root,
        .projections = std::move(place.projections),
        .ignored = std::nullopt};
  }
  return Reach{
      .root = RootOf(w, place.base),
      .projections = std::move(place.projections),
      .ignored = place.ignored};
}

auto PositionsOf(const ConstraintWriter& w, const Reach& reach)
    -> std::vector<Position> {
  std::vector<Position> out;
  for (const hir::Projection& projection : reach.projections) {
    std::ranges::move(PositionsOf(w, projection), std::back_inserter(out));
  }
  return out;
}

auto TemporaryOf(const ConstraintWriter& w, hir::ExprId name)
    -> std::optional<hir::ExprId> {
  const Root root = ReachOf(w, name).root;
  if (const auto* temporary = std::get_if<TemporaryRoot>(&root)) {
    return temporary->expr;
  }
  return std::nullopt;
}

auto NamesVariable(const ConstraintWriter& w, hir::ExprId id) -> bool {
  const Reach reach = ReachOf(w, id);
  return LiesInVariable(w, reach.root, reach.projections);
}

auto SizedArray(const ConstraintWriter& w, hir::ExprId id)
    -> std::optional<hir::ExprId> {
  const auto* call = std::get_if<hir::CallExpr>(&HirExpr(w, id).data);
  if (call == nullptr) {
    return std::nullopt;
  }
  const auto* method = std::get_if<hir::BuiltinMethodRef>(&call->callee);
  if (method == nullptr || method->method != support::BuiltinFn::kSize ||
      !method->receiver.has_value() || !NamesVariable(w, *method->receiver)) {
    return std::nullopt;
  }
  return method->receiver;
}

auto ReducedArray(const ConstraintWriter& w, hir::ExprId id)
    -> std::optional<Reduction> {
  const auto* call = std::get_if<hir::CallExpr>(&HirExpr(w, id).data);
  if (call == nullptr || call->arguments.empty() ||
      !call->arguments.front().has_value()) {
    return std::nullopt;
  }
  const auto* method = std::get_if<hir::ArrayIteratorMethodRef>(&call->callee);
  if (method == nullptr ||
      (!NamesVariable(w, *call->arguments.front()) &&
       !(method->with_clause.has_value() &&
         MentionsVariable(w, method->with_clause->expr)))) {
    return std::nullopt;
  }
  const std::optional<hir::BinaryOp> op = hir::ReducingOperator(method->method);
  if (!op.has_value()) {
    return std::nullopt;
  }
  return Reduction{
      .method = method, .op = *op, .array = *call->arguments.front()};
}

auto OperandsEvaluated(const ConstraintWriter& w, hir::ExprId id)
    -> std::vector<hir::ExprId> {
  const hir::Expr& expr = HirExpr(w, id);
  std::optional<hir::ExprId> per_element;
  if (const auto* call = std::get_if<hir::CallExpr>(&expr.data)) {
    if (const auto* method =
            std::get_if<hir::ArrayIteratorMethodRef>(&call->callee);
        method != nullptr && method->with_clause.has_value()) {
      per_element = method->with_clause->expr;
    }
  }
  std::vector<hir::ExprId> out;
  const auto visit = [&](hir::ExprId operand) {
    if (operand != per_element) {
      out.push_back(operand);
    }
  };
  hir::ForEachOperand(
      expr.data, hir::EvaluatedOperands<decltype(visit)>{
                     .trees = w.Lowerer().HirCode().Trees(), .visit = &visit});
  return out;
}

auto Operands(const ConstraintWriter& w, hir::ExprId id)
    -> std::vector<hir::ExprId> {
  const hir::Expr& expr = HirExpr(w, id);
  const auto evaluated = [&] { return OperandsEvaluated(w, id); };
  return std::visit(
      Overloaded{
          [&](const hir::PrimaryExpr&) { return evaluated(); },
          [&](const hir::UnaryExpr&) { return evaluated(); },
          [&](const hir::BinaryExpr&) { return evaluated(); },
          [&](const hir::ConditionalExpr&) { return evaluated(); },
          [&](const hir::AssignExpr&) { return evaluated(); },
          [&](const hir::IncDecExpr&) { return evaluated(); },
          [&](const hir::CallExpr& e) -> std::vector<hir::ExprId> {
            std::vector<hir::ExprId> out;
            if (const auto* m = std::get_if<hir::MethodCallRef>(&e.callee)) {
              out = ReachReads(w, m->receiver);
            }
            if (const auto* held = hir::HeldInstanceOf(e.callee)) {
              out = ReachReads(w, held->handle);
            }
            // An operation over integral values reads the bits of the value
            // it is handed, which a variable of the problem may be, as an
            // argument is (LRM 18.5.11).
            if (const auto* m = std::get_if<hir::BuiltinMethodRef>(&e.callee);
                m != nullptr && m->receiver.has_value()) {
              out = support::RuntimeEntryOf(m->method).integral.has_value()
                        ? std::vector<hir::ExprId>{*m->receiver}
                        : ReachReads(w, *m->receiver);
            }
            for (const std::optional<hir::ExprId>& argument : e.arguments) {
              if (argument.has_value()) out.push_back(*argument);
            }
            if (const auto* m =
                    std::get_if<hir::ArrayIteratorMethodRef>(&e.callee);
                m != nullptr && m->with_clause.has_value()) {
              out.push_back(m->with_clause->expr);
            }
            return out;
          },
          [&](const hir::CalleeDefaultExpr&) { return evaluated(); },
          [&](const hir::ConversionExpr&) { return evaluated(); },
          [&](const hir::ConstantExpr&) { return evaluated(); },
          [&](const hir::ElaborationConstantExpr&) { return evaluated(); },
          [&](const hir::ResolvedValueExpr&) { return evaluated(); },
          [&](const hir::ValueRangeExpr&) { return evaluated(); },
          [&](const hir::InsideExpr&) { return evaluated(); },
          [&](const hir::ElementSelectExpr&) { return evaluated(); },
          [&](const hir::RangeSelectExpr&) { return evaluated(); },
          [&](const hir::MemberAccessExpr&) { return evaluated(); },
          [&](const hir::ClassPropertyAccessExpr&) {
            return ReachReads(w, id);
          },
          [&](const hir::StaticMemberAccessExpr&) { return evaluated(); },
          [&](const hir::InterfaceMemberAccessExpr&) {
            return ReachReads(w, id);
          },
          [&](const hir::InterfaceInstanceAccessExpr&) { return evaluated(); },
          [&](const hir::ConcatExpr&) { return evaluated(); },
          [&](const hir::StreamingConcatExpr&) { return evaluated(); },
          [&](const hir::ReplicationExpr&) { return evaluated(); },
          [&](const hir::AssignmentPatternExpr&) { return evaluated(); },
          [&](const hir::AssignmentPatternReplicationExpr&) {
            return evaluated();
          },
          [&](const hir::DynamicArrayNewExpr&) { return evaluated(); },
          [&](const hir::ClassNewExpr&) { return evaluated(); },
          [&](const hir::CopyClassExpr&) { return evaluated(); },
          [&](const hir::AssociativeAssignmentPatternExpr&) {
            return evaluated();
          },
          [&](const hir::AssignmentPatternKeyedExpr&) { return evaluated(); },
          [&](const hir::TaggedUnionExpr&) { return evaluated(); },
          [&](const hir::DynamicCastExpr&) { return evaluated(); },
          [&](const hir::CovergroupNewExpr&) { return evaluated(); },
          [&](const hir::CovergroupMethodCallExpr&) { return evaluated(); },
          [&](const hir::CovergroupOptionsExpr&) { return evaluated(); },
          [&](const hir::RandomizeExpr&) { return evaluated(); },
          [&](const hir::RandModeSetExpr&) { return evaluated(); },
          // The call asks the variable's mode, never its value (LRM 18.8).
          [&](const hir::RandModeGetExpr& e) {
            return ReachReads(w, e.target.variable);
          },
          [&](const hir::ConstraintModeSetExpr&) { return evaluated(); },
          [&](const hir::ConstraintModeGetExpr&) { return evaluated(); }},
      expr.data);
}

auto MentionsVariable(const ConstraintWriter& w, hir::ExprId id) -> bool {
  if (w.Frame().Binds(id)) {
    return false;
  }
  if ((NamesVariable(w, id) && MayHoldChosenValue(w, HirExpr(w, id).type)) ||
      SizedArray(w, id).has_value() || ReducedArray(w, id).has_value()) {
    return true;
  }
  return std::ranges::any_of(Operands(w, id), [&](hir::ExprId operand) {
    return MentionsVariable(w, operand);
  });
}

auto ReferenceBound(const ConstraintWriter& w, const AccessPath& at)
    -> NamedReference {
  const mir::TypeId value_type = PathValueType(w.Unit(), w.Block().Body(), at);
  const mir::TypeId reference_type =
      *ParamTypeOf(w.Unit(), value_type, hir::ParamDirection::kRef);
  const mir::LocalId reference = w.Bind(AtType(
      w.Unit(), w.Block(), PathReference(w.Unit(), w.Block(), at),
      reference_type));
  return NamedReference{
      .local = reference, .reference_type = reference_type, .type = value_type};
}

auto IsArraySlice(const ConstraintWriter& w, hir::ExprId id) -> bool {
  const auto* select = std::get_if<hir::RangeSelectExpr>(&HirExpr(w, id).data);
  return select != nullptr && !IsIntegral(w, select->base_value);
}

auto PlaceOf(const ConstraintWriter& w, hir::ExprId name)
    -> diag::Result<Place> {
  const Reach reach = ReachOf(w, name);
  const auto from_text = [&] -> diag::Result<SettledPath> {
    auto path = w.Lowerer().LowerLhsExpr(HirExpr(w, name), w.Frame());
    if (!path) return std::unexpected(std::move(path.error()));
    return SettledForRead(w.Unit(), w.Frame(), *std::move(path));
  };
  auto settled = std::visit(
      Overloaded{
          [&](const StorageRoot&) { return from_text(); },
          [&](const HeldValueRoot&) { return from_text(); },
          [](const TemporaryRoot&) -> diag::Result<SettledPath> {
            throw InternalError(
                "PlaceOf: a part of a computed value is named before the "
                "value is held -- please report this as a bug");
          },
          [&](const IterationElementRoot& r) {
            return PathAlong(
                w, PathOf(w.IterationOf(r.clause).element), reach.projections);
          }},
      reach.root);
  if (!settled) return std::unexpected(std::move(settled.error()));
  if (LiesInVariable(w, reach.root, reach.projections)) {
    return VariablePlace{.path = *std::move(settled)};
  }
  return ValuePlace{.path = *std::move(settled)};
}

auto VariablePlaceOf(const ConstraintWriter& w, hir::ExprId name)
    -> diag::Result<VariablePlace> {
  auto place = PlaceOf(w, name);
  if (!place) return std::unexpected(std::move(place.error()));
  if (const auto* variable = std::get_if<VariablePlace>(&*place)) {
    return *variable;
  }
  throw InternalError(
      "VariablePlaceOf: the name names no variable of the problem -- please "
      "report this as a bug");
}

auto ElementPlace(
    const ConstraintWriter& w, const Place& array, hir::TypeId array_type,
    mir::ExprId index, mir::TypeId element_type) -> Place {
  const auto element = [&](const SettledPath& path) {
    return Descended(
        w, path,
        ElementStep(
            w.Lowerer().Owner(), w.Block(), array_type, index, element_type));
  };
  return std::visit(
      Overloaded{
          [&](const VariablePlace& p) -> Place {
            return VariablePlace{.path = element(p.path)};
          },
          [&](const ValuePlace& p) -> Place {
            return ValuePlace{.path = element(p.path)};
          }},
      array);
}

auto FieldPlace(
    const ConstraintWriter& w, const Place& structure,
    hir::TypeId structure_type, base::ComponentIndex field,
    hir::TypeId field_type) -> Place {
  UnitLowerer& unit_lowerer = w.Lowerer().Owner();
  const auto member = [&](const SettledPath& path) {
    return Descended(
        w, path,
        MemberStep(
            unit_lowerer, w.Block(),
            unit_lowerer.Hir().types.Get(structure_type), field,
            unit_lowerer.TranslateType(field_type)));
  };
  return std::visit(
      Overloaded{
          [&](const VariablePlace& p) -> Place {
            return VariablePlace{.path = member(p.path)};
          },
          [&](const ValuePlace& p) -> Place {
            return ValuePlace{.path = member(p.path)};
          }},
      structure);
}

auto ReferenceTo(const ConstraintWriter& w, const VariablePlace& place)
    -> NamedReference {
  return ReferenceBound(w, NamedIn(w.Unit(), place.path, w.Block()));
}

auto DeclaredVariableOf(const AccessPath& at) -> AccessPath {
  AccessPath declared{.owner = at.owner, .descent = {}};
  for (const StorageStep& step : at.descent.ToStorage()) {
    const bool declares_its_part = std::visit(
        Overloaded{
            [](const StepToComponent&) { return true; },
            [](const StepToElement&) { return false; },
            [](const StepToAssocElement&) { return false; },
            [](const StepToTaggedMember&) { return false; }},
        step.to);
    if (!declares_its_part) {
      break;
    }
    declared.descent.Append(AsDescentStep(step));
  }
  return declared;
}

auto VariablesNamed(
    const ConstraintWriter& w, const AccessPath& at, hir::TypeId type)
    -> std::vector<AccessPath> {
  UnitLowerer& unit_lowerer = w.Lowerer().Owner();
  const hir::Type& held = unit_lowerer.Hir().types.Get(type);
  const auto* declared = held.As<hir::UnpackedStructType>();
  if (declared == nullptr) {
    return {at};
  }
  const hir::UnpackedStructDefinition& structure =
      unit_lowerer.Hir().DefinitionOf(*declared);
  std::vector<AccessPath> out;
  for (std::uint32_t i = 0; i < structure.fields.size(); ++i) {
    const hir::TypeId member = structure.fields[i].type;
    AccessPath deeper = at;
    deeper.descent.Append(MemberStep(
        unit_lowerer, w.Block(), held, base::ComponentIndex{.value = i},
        unit_lowerer.TranslateType(member)));
    std::ranges::move(
        VariablesNamed(w, deeper, member), std::back_inserter(out));
  }
  return out;
}

auto NamesPartOfVariable(const ConstraintWriter& w, hir::ExprId id) -> bool {
  const Reach reach = ReachOf(w, id);
  const std::span<const hir::Projection> projections = reach.projections;
  for (std::size_t from = 0; from <= projections.size(); ++from) {
    if (LiesInVariable(w, reach.root, projections.subspan(from))) {
      return true;
    }
  }
  return false;
}

auto PositionedElementOf(const ConstraintWriter& w, hir::ExprId id)
    -> std::optional<PositionedElement> {
  std::optional<PositionedElement> found;
  for (const hir::Projection& projection : ReachOf(w, id).projections) {
    if (const auto* p = std::get_if<hir::IndexProjection>(&projection.kind);
        p != nullptr && SelectsPart(w, projection) &&
        !w.Frame().Binds(p->index)) {
      found = PositionedElement{
          .select = projection.select,
          .from = projection.from,
          .index = PositionOf(w, p->index)};
    }
  }
  return found;
}

auto EntrySelectOf(const ConstraintWriter& w, hir::ExprId name)
    -> std::optional<PositionedElement> {
  std::optional<PositionedElement> found;
  for (const hir::Projection& projection : ReachOf(w, name).projections) {
    if (const auto* p = std::get_if<hir::IndexProjection>(&projection.kind);
        p != nullptr && w.Lowerer()
                            .Owner()
                            .Hir()
                            .types.Get(HirExpr(w, projection.from).type)
                            .Is<hir::AssociativeArrayType>()) {
      found = PositionedElement{
          .select = projection.select,
          .from = projection.from,
          .index = PositionOf(w, p->index)};
    }
  }
  return found;
}

auto ChosenSelectOf(const ConstraintWriter& w, hir::ExprId name)
    -> std::optional<PositionedElement> {
  std::optional<PositionedElement> found;
  for (const hir::Projection& projection : ReachOf(w, name).projections) {
    for (const Position& position : PositionsOf(w, projection)) {
      if (position.chosen) {
        found = PositionedElement{
            .select = projection.select,
            .from = projection.from,
            .index = position};
      }
    }
  }
  return found;
}

}  // namespace lyra::lowering::hir_to_mir
