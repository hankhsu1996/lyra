#include "lyra/lowering/hir_to_mir/expression/array_iterator_method.hpp"

#include <cstddef>
#include <expected>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/with_clause_id.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/closure_builder.hpp"
#include "lyra/lowering/hir_to_mir/container_bodies.hpp"
#include "lyra/lowering/hir_to_mir/entry_walk.hpp"
#include "lyra/lowering/hir_to_mir/expression/selects.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/sensitivity_wait.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/value_operations.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_interface.hpp"
#include "lyra/support/builtin_fn.hpp"

namespace lyra::lowering::hir_to_mir {

namespace {

// The array the method acts on, which the source writes before the method's
// name and the call carries as its leading argument.
auto ArrayOperand(const hir::CallExpr& c) -> hir::ExprId {
  if (c.arguments.empty() || !c.arguments.front().has_value()) {
    throw InternalError(
        "LowerArrayIteratorMethod: an array method reached lowering without "
        "the array it acts on");
  }
  return *c.arguments.front();
}

// The operation of the array's type a call of `method` names: the form taking
// the key a `with` clause gives each entry where the call writes one. A
// locator and `map` require the clause (LRM 7.12.1, 7.12.5), so each has that
// form alone.
auto OperationOf(const hir::ArrayIteratorMethodRef& ref) -> support::BuiltinFn {
  using hir::ArrayIteratorMethod;
  using support::BuiltinFn;
  const bool keyed = ref.with_clause.has_value();
  const auto either = [&](BuiltinFn plain, BuiltinFn with) {
    return keyed ? with : plain;
  };
  const auto clause_required = [&](BuiltinFn with) {
    if (!keyed) {
      throw InternalError(
          "LowerArrayIteratorMethod: a method whose `with` clause is required "
          "reached lowering without one");
    }
    return with;
  };
  switch (ref.method) {
    case ArrayIteratorMethod::kSort:
      return either(BuiltinFn::kSort, BuiltinFn::kSortWith);
    case ArrayIteratorMethod::kRsort:
      return either(BuiltinFn::kRsort, BuiltinFn::kRsortWith);
    case ArrayIteratorMethod::kSum:
      return either(BuiltinFn::kSum, BuiltinFn::kSumWith);
    case ArrayIteratorMethod::kProduct:
      return either(BuiltinFn::kProduct, BuiltinFn::kProductWith);
    case ArrayIteratorMethod::kAnd:
      return either(BuiltinFn::kAnd, BuiltinFn::kAndWith);
    case ArrayIteratorMethod::kOr:
      return either(BuiltinFn::kOr, BuiltinFn::kOrWith);
    case ArrayIteratorMethod::kXor:
      return either(BuiltinFn::kXor, BuiltinFn::kXorWith);
    case ArrayIteratorMethod::kFind:
      return clause_required(BuiltinFn::kFind);
    case ArrayIteratorMethod::kFindIndex:
      return clause_required(BuiltinFn::kFindIndex);
    case ArrayIteratorMethod::kFindFirst:
      return clause_required(BuiltinFn::kFindFirst);
    case ArrayIteratorMethod::kFindFirstIndex:
      return clause_required(BuiltinFn::kFindFirstIndex);
    case ArrayIteratorMethod::kFindLast:
      return clause_required(BuiltinFn::kFindLast);
    case ArrayIteratorMethod::kFindLastIndex:
      return clause_required(BuiltinFn::kFindLastIndex);
    case ArrayIteratorMethod::kMin:
      return either(BuiltinFn::kMin, BuiltinFn::kMinWith);
    case ArrayIteratorMethod::kMax:
      return either(BuiltinFn::kMax, BuiltinFn::kMaxWith);
    case ArrayIteratorMethod::kUnique:
      return either(BuiltinFn::kUnique, BuiltinFn::kUniqueWith);
    case ArrayIteratorMethod::kUniqueIndex:
      return either(BuiltinFn::kUniqueIndex, BuiltinFn::kUniqueIndexWith);
    case ArrayIteratorMethod::kMap:
      return clause_required(BuiltinFn::kMap);
  }
  throw InternalError("LowerArrayIteratorMethod: unknown array method");
}

// Whether the method answers the indices of the entries it collects (LRM
// 7.12.1), which an array whose declaration numbers its entries otherwise
// than its positions renumbers.
auto AnswersIndices(hir::ArrayIteratorMethod method) -> bool {
  switch (method) {
    case hir::ArrayIteratorMethod::kFindIndex:
    case hir::ArrayIteratorMethod::kFindFirstIndex:
    case hir::ArrayIteratorMethod::kFindLastIndex:
    case hir::ArrayIteratorMethod::kUniqueIndex:
      return true;
    case hir::ArrayIteratorMethod::kSort:
    case hir::ArrayIteratorMethod::kRsort:
    case hir::ArrayIteratorMethod::kSum:
    case hir::ArrayIteratorMethod::kProduct:
    case hir::ArrayIteratorMethod::kAnd:
    case hir::ArrayIteratorMethod::kOr:
    case hir::ArrayIteratorMethod::kXor:
    case hir::ArrayIteratorMethod::kFind:
    case hir::ArrayIteratorMethod::kFindFirst:
    case hir::ArrayIteratorMethod::kFindLast:
    case hir::ArrayIteratorMethod::kMin:
    case hir::ArrayIteratorMethod::kMax:
    case hir::ArrayIteratorMethod::kUnique:
    case hir::ArrayIteratorMethod::kMap:
      return false;
  }
  throw InternalError("LowerArrayIteratorMethod: unknown array method");
}

// What a key closure is handed of an entry: a read-only reference to the
// element, and the entry's index as the array's type names it -- a position,
// or an associative array's index.
struct KeyParameters {
  mir::LocalId element;
  mir::TypeId element_type;
  mir::LocalId index;
  mir::TypeId index_type;
};

auto AddKeyParameters(
    const mir::CompilationUnit& unit, ClosureBuilder& closure,
    mir::TypeId array_type) -> KeyParameters {
  const mir::TypeId element =
      unit.types.Get(array_type).ContainerElementType().value();
  const mir::TypeId index = mir::ElementIndexType(unit.types, array_type);
  return KeyParameters{
      .element = closure.AddParam(ReferenceTo(unit, element)),
      .element_type = element,
      .index = closure.AddParam(index),
      .index_type = index};
}

// The index a clause sees of the entry at `parameters.index` of an array of
// `array_type`, at the type the program sees an index at: an associative
// array's index as it is, and otherwise the position numbered as the array's
// declaration numbers it (LRM 7.12.4).
auto SeenIndex(
    const mir::CompilationUnit& unit, mir::Builder body,
    const KeyParameters& parameters, mir::TypeId array_type,
    const std::optional<hir::UnpackedRange>& declared) -> mir::ExprId {
  return IndexAtPosition(
      unit, body, declared,
      ConvertToType(
          unit, body, body.ReadLocal(parameters.index, parameters.index_type),
          mir::SeenIndexType(unit, array_type)));
}

// The closure a `with` clause is (LRM 7.12): handed an entry's element and
// where it is, it binds the clause's element and index names to them and
// answers what the clause's expression does, within the evaluation the call
// is part of: what it reads is reported where the call's reads are, and a
// function it calls within a constant function call is one too (LRM 13.4.3).
template <ExprLowerer Lowerer>
auto LowerKeyClosure(
    Lowerer& lowerer, const WalkFrame& frame, const hir::WithClause& clause,
    mir::TypeId array_type, const std::optional<hir::UnpackedRange>& declared)
    -> diag::Result<mir::Expr> {
  UnitLowerer& owner = lowerer.Owner();
  mir::CompilationUnit& unit = owner.Unit();
  ClosureBuilder closure(unit, frame, support::ClosureKind::kFnMut);
  const KeyParameters parameters = AddKeyParameters(unit, closure, array_type);
  const WalkFrame inner =
      ClosureFrameWithin(owner, frame, closure, frame.evaluation_context);
  mir::Builder body = inner.Builder();
  const mir::LocalId element = inner.bindings->DeclareNamed(
      IteratorOrigin{
          .clause = clause.id, .role = hir::IterationBindingRole::kElement},
      clause.element_name, parameters.element_type);
  body.AppendStmt(
      mir::LocalDeclStmt{
          .target = element,
          .init = body.AsValue(
              unit.types, body.Deref(
                              unit.types,
                              body.ReadLocal(
                                  parameters.element,
                                  ReferenceTo(unit, parameters.element_type)),
                              parameters.element_type))});
  const mir::LocalId index = inner.bindings->Declare(
      IteratorOrigin{
          .clause = clause.id, .role = hir::IterationBindingRole::kIndex},
      mir::SeenIndexType(unit, array_type));
  body.AppendStmt(
      mir::LocalDeclStmt{
          .target = index,
          .init = SeenIndex(unit, body, parameters, array_type, declared)});
  auto key = lowerer.LowerExpr(lowerer.HirExprs().Get(clause.expr), inner);
  if (!key) return std::unexpected(std::move(key.error()));
  return closure.Build(body.Add(*std::move(key)));
}

// `positions`, a queue of `int` positions of an array whose declaration
// numbers its entries from `declared`'s left bound (LRM 7.4.5, 7.12.4), as
// the indices that declaration gives them: the queue's own `map`, at a closure
// renumbering each.
auto Renumbered(
    UnitLowerer& owner, const WalkFrame& frame, mir::ExprId positions,
    const hir::UnpackedRange& declared) -> mir::ExprId {
  mir::CompilationUnit& unit = owner.Unit();
  mir::Builder block = frame.Builder();
  const mir::TypeId queue = block.Get(positions).type;
  ClosureBuilder closure(unit, frame, support::ClosureKind::kFnMut);
  const KeyParameters parameters = AddKeyParameters(unit, closure, queue);
  mir::Builder body = closure.Body();
  const mir::ExprId held = body.AsValue(
      unit.types,
      body.Deref(
          unit.types,
          body.ReadLocal(
              parameters.element, ReferenceTo(unit, parameters.element_type)),
          parameters.element_type));
  const mir::ExprId renumbered =
      IndexAtPosition(unit, body, std::optional(declared), held);
  mir::Expr made_closure = closure.Build(renumbered);
  const mir::TypeId closure_type = made_closure.type;
  const mir::LocalId made =
      DeclareLocal(frame, block.Add(std::move(made_closure)));
  const mir::LocalId kept = DeclareLocal(frame, positions);
  return block.Add(*ContainerOperationCall(
      unit, block, support::BuiltinFn::kMap, block.LocalPlace(kept, queue),
      {block.LocalPlace(made, closure_type)}, queue, {closure_type}));
}

// Whether the program can let go of storage on the way to `expr` while a call
// runs: an element of an array sized while the program runs, which a removal,
// a resize or an assignment ends (LRM 13.5.2), a member of a tagged union,
// which writing another member ends (LRM 7.3.2), or a property of an object,
// whose last handle the program may drop (LRM 8.29), or a part of any of them.
template <ExprLowerer Lowerer>
auto LiesWhereTheProgramCanLetGo(Lowerer& lowerer, const hir::Expr& expr)
    -> bool {
  const auto base_lies = [&](hir::ExprId base) {
    return LiesWhereTheProgramCanLetGo(lowerer, lowerer.HirExprs().Get(base));
  };
  if (const auto* element = std::get_if<hir::ElementSelectExpr>(&expr.data)) {
    const hir::Type& array = lowerer.Owner().Hir().types.Get(
        lowerer.HirExprs().Get(element->base_value).type);
    return array.template As<hir::DynamicArrayType>() != nullptr ||
           array.template As<hir::QueueType>() != nullptr ||
           array.template As<hir::AssociativeArrayType>() != nullptr ||
           base_lies(element->base_value);
  }
  if (const auto* range = std::get_if<hir::RangeSelectExpr>(&expr.data)) {
    return base_lies(range->base_value);
  }
  if (const auto* member = std::get_if<hir::MemberAccessExpr>(&expr.data)) {
    return mir::IsTaggedUnion(
               lowerer.Owner().Unit(),
               lowerer.Owner().TranslateType(
                   lowerer.HirExprs().Get(member->base_value).type)) ||
           base_lies(member->base_value);
  }
  return std::holds_alternative<hir::ClassPropertyAccessExpr>(expr.data);
}

// The object an ordering changes at `path`, kept until the call returns (LRM
// 13.5.2): as many of its steps as a reference may take bound as one, held in
// a local of the frame's block with each lease it takes, and the object
// changed through that binding where it lies -- or, where steps no reference
// takes remain after it, in a copy written back through it once the call has
// run, so nothing beyond the binding is reached while the clause runs.
auto KeptForTheCall(
    const mir::CompilationUnit& unit, const WalkFrame& frame, AccessPath path)
    -> ChangedObject {
  const std::size_t lent = LendableSteps(path);
  const std::span<const DescentStep> steps = path.descent.Steps();
  AccessPath prefix{.owner = path.owner, .descent = {}};
  for (const DescentStep& step : steps.first(lent)) {
    prefix.descent.Append(step);
  }
  AccessPath bound{
      .owner = MaterializedTemporary(
          frame, PathBoundReference(
                     unit, frame.Builder(), prefix,
                     [&](mir::ExprId leased) {
                       return MaterializedTemporary(frame, leased);
                     })),
      .descent = {}};
  for (const DescentStep& step : steps.subspan(lent)) {
    bound.descent.Append(step);
  }
  if (bound.descent.empty()) {
    return ChangedObject{
        .changed = std::move(bound), .written_back = std::nullopt};
  }
  return CopiedChangedObject(unit, frame, std::move(bound));
}

}  // namespace

template <ExprLowerer Lowerer>
auto LowerArrayIteratorMethod(
    Lowerer& lowerer, WalkFrame frame, const hir::CallExpr& c,
    const hir::ArrayIteratorMethodRef& ref, mir::TypeId result_type)
    -> diag::Result<mir::Expr> {
  UnitLowerer& owner = lowerer.Owner();
  mir::CompilationUnit& unit = owner.Unit();
  const hir::Expr& operand = lowerer.HirExprs().Get(ArrayOperand(c));
  BlockBuilder steps(frame);
  mir::Builder body = steps.Body();

  // The array where it lies, or held as the value a computation yields for
  // the call. An ordering changes a view of storage in a copy written back once
  // it has run (LRM 7.3, 7.4.6). A `with` clause runs the program's code while
  // the method reads the array, so one lying where the program can let go of
  // it is kept for the call: an ordering, which changes it, binds as much of
  // the way to it as a `ref` argument may be bound, leasing what lies there --
  // a write forms what it reaches (LRM 7.8.7) -- and a method that reads it
  // reads a copy, since a read forms nothing (LRM 7.8.6).
  const support::BuiltinFn operation = OperationOf(ref);
  const bool changes_it = support::RuntimeEntryOf(operation).mutates_receiver;
  const bool kept_for_the_call = ref.with_clause.has_value() &&
                                 LiesWhereTheProgramCanLetGo(lowerer, operand);
  std::optional<ChangedObject> changed;
  mir::ExprId receiver{};
  if (changes_it) {
    auto path = LowerChangedPath(lowerer, steps.Frame(), operand);
    if (!path) return std::unexpected(std::move(path.error()));
    changed = kept_for_the_call
                  ? KeptForTheCall(unit, steps.Frame(), *std::move(path))
                  : ChangedAt(unit, steps.Frame(), *std::move(path));
    receiver = PathPlace(unit, body, changed->changed);
  } else if (kept_for_the_call) {
    auto value = lowerer.LowerExpr(operand, steps.Frame());
    if (!value) return std::unexpected(std::move(value.error()));
    receiver =
        MaterializedTemporary(steps.Frame(), body.Add(*std::move(value)));
  } else {
    auto object = lowerer.LowerAsPlace(operand, steps.Frame());
    if (!object) return std::unexpected(std::move(object.error()));
    receiver = body.Add(*std::move(object));
  }
  const mir::TypeId array_type = body.Get(receiver).type;
  const std::optional<hir::UnpackedRange> declared =
      DeclaredRangeOf(owner, operand.type);

  std::vector<mir::TypeId> arguments;
  std::vector<mir::ExprId> operands;
  if (ref.with_clause.has_value()) {
    auto closure = LowerKeyClosure(
        lowerer, steps.Frame(), *ref.with_clause, array_type, declared);
    if (!closure) return std::unexpected(std::move(closure.error()));
    const mir::TypeId closure_type = closure->type;
    const mir::LocalId held =
        DeclareLocal(steps.Frame(), body.Add(*std::move(closure)));
    arguments.push_back(closure_type);
    operands.push_back(body.LocalPlace(held, closure_type));
  }
  mir::ExprId answered = body.Add(*ContainerOperationCall(
      unit, body, operation, receiver, operands, result_type, arguments));
  if (AnswersIndices(ref.method) && RenumbersPositions(declared)) {
    answered = Renumbered(owner, steps.Frame(), answered, *declared);
  }
  if (changed.has_value() && changed->written_back.has_value()) {
    body.AppendStmt(mir::ExprStmt{.expr = answered});
    return steps.Build(body.Add(BuildStoreExpr(
        unit, body, *changed->written_back, body.Read(receiver))));
  }
  return steps.Build(answered);
}

template auto LowerArrayIteratorMethod(
    ProcessLowerer&, WalkFrame, const hir::CallExpr&,
    const hir::ArrayIteratorMethodRef&, mir::TypeId) -> diag::Result<mir::Expr>;
template auto LowerArrayIteratorMethod(
    const StructuralScopeLowerer&, WalkFrame, const hir::CallExpr&,
    const hir::ArrayIteratorMethodRef&, mir::TypeId) -> diag::Result<mir::Expr>;

}  // namespace lyra::lowering::hir_to_mir
