#include "lyra/lowering/hir_to_mir/expression/array_iterator_method.hpp"

#include <algorithm>
#include <cstddef>
#include <expected>
#include <optional>
#include <span>
#include <utility>
#include <variant>
#include <vector>

#include "lyra/base/internal_error.hpp"
#include "lyra/base/overloaded.hpp"
#include "lyra/diag/diagnostic.hpp"
#include "lyra/hir/array_iterator_method.hpp"
#include "lyra/hir/expr.hpp"
#include "lyra/hir/expr_id.hpp"
#include "lyra/hir/place.hpp"
#include "lyra/hir/subroutine_ref.hpp"
#include "lyra/hir/type.hpp"
#include "lyra/hir/type_id.hpp"
#include "lyra/hir/with_clause_depth.hpp"
#include "lyra/lowering/hir_to_mir/access_path.hpp"
#include "lyra/lowering/hir_to_mir/binding_origin.hpp"
#include "lyra/lowering/hir_to_mir/block_builder.hpp"
#include "lyra/lowering/hir_to_mir/callable_bindings.hpp"
#include "lyra/lowering/hir_to_mir/cast_lowering.hpp"
#include "lyra/lowering/hir_to_mir/closure_builder.hpp"
#include "lyra/lowering/hir_to_mir/entry_walk.hpp"
#include "lyra/lowering/hir_to_mir/expression/expr_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/expression/selects.hpp"
#include "lyra/lowering/hir_to_mir/process_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/sensitivity_wait.hpp"
#include "lyra/lowering/hir_to_mir/snapshot_local.hpp"
#include "lyra/lowering/hir_to_mir/structural_scope_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/unit_lowerer.hpp"
#include "lyra/lowering/hir_to_mir/value_operations.hpp"
#include "lyra/lowering/hir_to_mir/walk_frame.hpp"
#include "lyra/mir/binary_op.hpp"
#include "lyra/mir/builder.hpp"
#include "lyra/mir/compilation_unit.hpp"
#include "lyra/mir/expr.hpp"
#include "lyra/mir/expr_builders.hpp"
#include "lyra/mir/expr_id.hpp"
#include "lyra/mir/local.hpp"
#include "lyra/mir/stmt.hpp"
#include "lyra/mir/type.hpp"
#include "lyra/mir/type_id.hpp"
#include "lyra/mir/type_interface.hpp"
#include "lyra/support/builtin_fn.hpp"
#include "lyra/support/callable_bounds.hpp"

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
// 7.12.1), which are renumbered where the program numbers the array's entries
// otherwise than by their positions.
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

// How the program numbers the entries of the array a call acts on: as the
// range of its type, raised by `lowest_index`, an `int` the call's block
// holds, where that range is counted from zero in place of the one the program
// gives the array, which is then the lowest index of that one.
struct EntryNumbering {
  std::optional<hir::UnpackedRange> declared;
  std::optional<mir::ExprId> lowest_index;
};

auto Renumbers(const EntryNumbering& numbering) -> bool {
  return RenumbersPositions(numbering.declared) ||
         numbering.lowest_index.has_value();
}

// The index the program names the entry at `position`, an `int`, by, in the
// body of `closure`, which the block `outer` names builds.
auto NumberedIndex(
    UnitLowerer& owner, const WalkFrame& outer, ClosureBuilder& closure,
    mir::Builder body, const EntryNumbering& numbering, mir::ExprId position)
    -> mir::ExprId {
  const mir::CompilationUnit& unit = owner.Unit();
  const mir::ExprId numbered =
      IndexAtPosition(unit, body, numbering.declared, position);
  if (!numbering.lowest_index.has_value()) {
    return numbered;
  }
  return body.Add(
      mir::MakeBinary(
          unit, body.Body(), mir::BinaryOp::kAdd, numbered,
          SnapshotValueIntoClosure(
              owner, outer, closure, *numbering.lowest_index),
          unit.builtins.int_type));
}

// The closure a `with` clause is (LRM 7.12): handed an entry's element and
// where it is, it binds the clause's element and index names to them and
// answers what the clause's expression does, within the evaluation the call
// is part of: what it reads is reported where the call's reads are, and a
// function it calls within a constant function call is one too (LRM 13.4.3).
template <ExprLowerer Lowerer>
auto LowerKeyClosure(
    Lowerer& lowerer, const WalkFrame& frame, const hir::WithClause& clause,
    mir::TypeId array_type, const EntryNumbering& numbering)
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
          .clause = clause.depth, .role = hir::IterationBindingRole::kElement},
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
  // The index the clause sees is at the type the program sees an index at: an
  // associative array's index as it is, and otherwise the position numbered
  // as the program numbers the array's entries (LRM 7.12.4).
  const mir::LocalId index = inner.bindings->Declare(
      IteratorOrigin{
          .clause = clause.depth, .role = hir::IterationBindingRole::kIndex},
      mir::SeenIndexType(unit, array_type));
  const mir::ExprId seen = NumberedIndex(
      owner, frame, closure, body, numbering,
      ConvertToType(
          unit, body, body.ReadLocal(parameters.index, parameters.index_type),
          mir::SeenIndexType(unit, array_type)));
  body.AppendStmt(mir::LocalDeclStmt{.target = index, .init = seen});
  auto key = lowerer.LowerExpr(lowerer.HirExprs().Get(clause.expr), inner);
  if (!key) return std::unexpected(std::move(key.error()));
  return closure.Build(body.Add(*std::move(key)));
}

// `positions`, a queue of `int` positions of an array, as the indices the
// program numbers its entries by (LRM 7.4.5, 7.12.4): the queue's own `map`,
// at a closure renumbering each.
auto Renumbered(
    UnitLowerer& owner, const WalkFrame& frame, mir::ExprId positions,
    const EntryNumbering& numbering) -> mir::ExprId {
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
  mir::Expr made_closure = closure.Build(
      NumberedIndex(owner, frame, closure, body, numbering, held));
  const mir::TypeId closure_type = made_closure.type;
  const mir::LocalId made =
      DeclareLocal(frame, block.Add(std::move(made_closure)));
  const mir::LocalId kept = DeclareLocal(frame, positions);
  return block.Add(*mir::ContainerOperationCall(
      unit, block, support::BuiltinFn::kMap, block.LocalPlace(kept, queue),
      {block.LocalPlace(made, closure_type)}, queue, {closure_type}));
}

// Whether the program can let go of storage on the way to `expr` while a call
// runs: an element of an array sized while the program runs, which a removal,
// a resize or an assignment ends (LRM 13.5.2), a member of a tagged union,
// which writing another member ends (LRM 7.3.2), or a property of an object,
// whose last handle the program may drop (LRM 8.29), or a part of any of them.
template <ExprLowerer Lowerer>
auto LiesWhereTheProgramCanLetGo(Lowerer& lowerer, hir::ExprId id) -> bool {
  UnitLowerer& owner = lowerer.Owner();
  const auto ends_storage = [&](const hir::Projection& projection) {
    const hir::TypeId from = lowerer.HirExprs().Get(projection.from).type;
    return std::visit(
        Overloaded{
            [&](const hir::IndexProjection&) {
              const hir::Type& array = owner.Hir().types.Get(from);
              return array.template As<hir::DynamicArrayType>() != nullptr ||
                     array.template As<hir::QueueType>() != nullptr ||
                     array.template As<hir::AssociativeArrayType>() != nullptr;
            },
            [](const hir::SubsliceProjection&) { return false; },
            [&](const hir::FieldProjection&) {
              return mir::IsTaggedUnion(
                  owner.Unit(), owner.TranslateType(from));
            },
            [](const hir::PropertyProjection&) { return true; }},
        projection.kind);
  };
  return std::ranges::any_of(
      hir::PlaceOf(lowerer.HirExprs(), id).projections, ends_storage);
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
  const std::vector<DescentStep> steps = path.descent.Steps();
  AccessPath prefix{.owner = path.owner, .descent = {}};
  for (const DescentStep& step : std::span(steps).first(lent)) {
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
  for (const DescentStep& step : std::span(steps).subspan(lent)) {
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
  // it has run (LRM 7.3, 7.4.5). A `with` clause runs the program's code while
  // the method reads the array, so one lying where the program can let go of
  // it is kept for the call: an ordering, which changes it, binds as much of
  // the way to it as a `ref` argument may be bound, leasing what lies there --
  // a write forms what it reaches (LRM 7.8.7) -- and a method that reads it
  // reads a copy, since a read forms nothing (LRM 7.8.6).
  const support::BuiltinFn operation = OperationOf(ref);
  const bool changes_it = support::RuntimeEntryOf(operation).mutates_receiver;
  const bool kept_for_the_call =
      ref.with_clause.has_value() &&
      LiesWhereTheProgramCanLetGo(lowerer, ArrayOperand(c));
  std::optional<ChangedObject> changed;
  mir::ExprId receiver{};
  if (changes_it) {
    auto path = lowerer.LowerLhsExpr(operand, steps.Frame());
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
  std::optional<mir::ExprId> lowest_index;
  if (ref.lowest_index.has_value()) {
    auto lowest = lowerer.LowerExpr(
        lowerer.HirExprs().Get(*ref.lowest_index), steps.Frame());
    if (!lowest) return std::unexpected(std::move(lowest.error()));
    lowest_index = EvaluatedOnce(steps.Frame(), body.Add(*std::move(lowest)));
  }
  const EntryNumbering numbering{
      .declared = DeclaredRangeOf(owner, operand.type),
      .lowest_index = lowest_index};

  std::vector<mir::TypeId> arguments;
  std::vector<mir::ExprId> operands;
  if (ref.with_clause.has_value()) {
    auto closure = LowerKeyClosure(
        lowerer, steps.Frame(), *ref.with_clause, array_type, numbering);
    if (!closure) return std::unexpected(std::move(closure.error()));
    const mir::TypeId closure_type = closure->type;
    const mir::LocalId held =
        DeclareLocal(steps.Frame(), body.Add(*std::move(closure)));
    arguments.push_back(closure_type);
    operands.push_back(body.LocalPlace(held, closure_type));
  }
  mir::ExprId answered = body.Add(*mir::ContainerOperationCall(
      unit, body, operation, receiver, operands, result_type, arguments));
  if (AnswersIndices(ref.method) && Renumbers(numbering)) {
    answered = Renumbered(owner, steps.Frame(), answered, numbering);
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
